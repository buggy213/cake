//! Basic Register Allocator
//! 
//! This is the pretty much the most basic register allocator possible (local register allocator).
//! For values which are defined in a block and live-out (through dominance, not just block param),
//! they get a dedicated stack slot ("dom-slot"). The value is spilled to the dom-slot just after its def.
//!
//! All block parameters also get a dedicated stack slot ("phi-slot").
//! In the predecessor block(s), a value passed as a block param is spilled to the phi-slot just after its def. 
//! 
//! Within a single basic block, it just does linear scan allocation with MIN-based spilling. 
//! No effort is made to coalesce different stack spill slots. 
//! Handling of operand constraints is also highly crude
//! Constraints are only satisfied immediately before they need to be (with no consideration of latency)
//! In order:
//! 1. Stack constraints are handled by allocating a stack slot (or using an existing one)
//! 2. Fixed register constraints are then handled by spilling existing contents (if any) then moving
//!    the correct values if it's a use
//! 3. Reg constraint is handled by allocating a physical register (or using existing assigned preg)
//!   - If allocation fails, then choose a value to spill based on MIN, ensuring that fixed register constraint
//!     is not violated
//! 4. `Any` constraint is handled by allocating a physical register (or using existing assigned preg)
//!   - If allocation fails, then just use a spill slot (ideally an existing one)
//! 5. Reuse constraints is just handled by allocating a physical register and copying to it IF 
//!    the reused use is not the final use of a vreg
//!   - If allocation fails, then just use a spill slot (ideally an existing one)
//! 
//! It is used for testing and to bring up the register allocator interface

use std::{collections::BTreeSet, ops::Bound};

use cake_util::{IndexVec, index_vec};
use rustc_hash::FxHashMap;
use smallvec::{SmallVec, smallvec};

use crate::regalloc::{
    AllocatorInput, AllocatorOutput, Block, BlockAssignment, BlockPoint, Edit, Inst, MachineEnv, Operand, OperandConstraint, OperandKind, OperandLocation, OperandPos, PReg, PRegSet, RegisterAllocator, SpillSlot, SpillSlotRef, VReg, liveness
};

struct BasicAllocator {
    spill_slots: IndexVec<SpillSlotRef, SpillSlot>,
    assignments: IndexVec<Block, BlockAssignment>,
    edits: IndexVec<Block, Vec<Edit>>,

    phi_slots: IndexVec<Block, Vec<SpillSlotRef>>,
    dom_slots: FxHashMap<VReg, SpillSlotRef>,
    liveness: liveness::Liveness,

    machine: MachineEnv,
}

/// Within a block, the Points where a VReg is used with any constraint other than `Stack`
type LocalUses = FxHashMap<VReg, BTreeSet<BlockPoint>>;

/// Context needed for local allocation on one block
struct AllocatorContext {
    vreg_by_preg: FxHashMap<PReg, VReg>,
    preg_by_vreg: FxHashMap<VReg, PReg>,
    stack: FxHashMap<VReg, SpillSlotRef>,
    local_uses: LocalUses
}

/// Compute local uses within a block
fn block_uses(f: &impl AllocatorInput, block: Block) -> LocalUses {
    let mut kills = LocalUses::default();

    let block_insts = f.block_insts(block);
    for (point, &inst) in block_insts.iter().enumerate() {
        let inst_operands = f.inst_operands(inst);
        for operand in inst_operands {
            match operand.kind {
                OperandKind::Use if operand.constraint != OperandConstraint::Stack => {
                    let point = point as u32;
                    let point = match operand.pos {
                        OperandPos::Early => BlockPoint(2 * point),
                        OperandPos::Late => BlockPoint(2 * point + 1)
                    };
                
                    if let Some(use_set) = kills.get_mut(&operand.vreg) {
                        use_set.insert(point);
                    } else {
                        let use_set = BTreeSet::from([point]);
                        kills.insert(operand.vreg, use_set);
                    }
                },
                _ => ()
            }
        }
    }

    kills
}

enum SpillResult {
    AlreadySpilled(SpillSlotRef),
    NewSpill(PReg, SpillSlotRef)
}

impl SpillResult {
    fn spill_slot(&self) -> SpillSlotRef {
        match self {
            SpillResult::AlreadySpilled(spill_slot_ref) => *spill_slot_ref,
            SpillResult::NewSpill(preg, spill_slot_ref) => *spill_slot_ref,
        }
    }
}

/// Potentially spill a vreg
/// Returns `AlreadySpilled` if stack already has the value, otherwise creates a spill slot and returns `NewSpill`
fn spill(
    spill_slots: &mut IndexVec<SpillSlotRef, SpillSlot>,
    ctx: &mut AllocatorContext,
    vreg: VReg
) -> SpillResult {
    match ctx.stack.get(&vreg) {
        Some(&slot_ref) => SpillResult::AlreadySpilled(slot_ref),
        None => {
            assert!(ctx.preg_by_vreg.contains_key(&vreg), "must be in register");
            let spill_slot = SpillSlot { class: vreg.class };
            let slot_ref = spill_slots.push(spill_slot);

            SpillResult::NewSpill(ctx.preg_by_vreg[&vreg], slot_ref)
        }
    }
}

/// Output type of [`AllocatorContext::find_scratch_preg`]
/// 
/// `Free` variant is the good case: there was a free register that can be used
/// as a scratch register
/// 
/// `EmergencyRemat` variant means the PReg has a shadow copy already on the stack,
/// so you can either evict it and use as a scratch register, then rematerialize it 
/// (or defer that to a later instruction)
/// 
/// `EmergencySpill` variant means we couldn't find any PReg with a shadow copy on the stack
/// so you have to spill it
enum ScratchPReg {
    Free(PReg),
    EmergencyRemat(PReg, VReg, SpillSlotRef),
    EmergencySpill(PReg, VReg),
}

impl AllocatorContext {
    /// Evict a vreg from current registers, returning the associated preg (if any)
    fn evict_vreg(
        &mut self,
        vreg: VReg,
    ) -> Option<PReg> {
        if let Some(preg) = self.preg_by_vreg.remove(&vreg) {
            self.vreg_by_preg.remove(&preg);
            return Some(preg)
        }

        None
    }

    /// Evict a preg from current registers, returning the associated vreg (if any)
    fn evict_preg(
        &mut self,
        preg: PReg
    ) -> Option<VReg> {
        if let Some(vreg) = self.vreg_by_preg.remove(&preg) {
            self.preg_by_vreg.remove(&vreg);
            return Some(vreg)
        }

        None
    }
    
    fn assign(&mut self, preg: PReg, vreg: VReg) {
        assert!(!self.vreg_by_preg.contains_key(&preg));
        assert!(!self.preg_by_vreg.contains_key(&vreg));

        self.vreg_by_preg.insert(preg, vreg);
        self.preg_by_vreg.insert(vreg, preg);
    }

    fn assigned_pregs(&self, class: u32) -> PRegSet {
        let mut used = PRegSet { class, bits: 0 };
        for &p in self.vreg_by_preg.keys() {
            if p.class == class {
                used.bits |= 1 << p.id;
            }
        }

        used
    }

    /// See [`ScratchPReg`]
    fn find_scratch_preg() -> ScratchPReg {
        todo!()
    }
}

impl BasicAllocator {
    /// Core allocation loop for a single instruction in a basic block. See module doc comment for details.
    /// Calls must be in block instruction order
    fn allocate_inst(
        &mut self, 
        f: &impl AllocatorInput, 
        ctx: &mut AllocatorContext, 
        block: Block,
        inst_idx: usize,
        inst: Inst
    ) {
        let inst_operands = f.inst_operands(inst);
        let mut operand_assigns: SmallVec<[Option<OperandLocation>; 8]> = smallvec![None; inst_operands.len()];
        let block_edits = &mut self.edits[block];

        // "does an early def die immediately?"
        let mut early_def_used: SmallVec<[bool; 8]> = smallvec![false; inst_operands.len()];
        for (operand_idx, operand) in inst_operands.iter().enumerate() {
            if operand.kind != OperandKind::Def || operand.pos != OperandPos::Early {
                continue
            }

            let local_used = ctx.local_uses.contains_key(&operand.vreg);
            let dom_used = self.dom_slots.contains_key(&operand.vreg);
            let phi_used = f.block_successors(block)
                .iter()
                .enumerate()
                .map(|(idx, _)| f.branch_params(block, idx))
                .map(|params| params.contains(&operand.vreg))
                .any(|x| x);

            early_def_used[operand_idx] = local_used || dom_used || phi_used;
        };
        let early_def_used = early_def_used;
        
        // "is this a reused operand? in other words, is this operand the target of a reuse constraint"
        let mut reused: SmallVec<[bool; 8]> = smallvec![false; inst_operands.len()];
        for operand in inst_operands {
            if let OperandConstraint::Reuse(reuse_idx) = operand.constraint {
                assert!(reuse_idx < inst_operands.len() as u32, "bad reuse constraint");
                reused[reuse_idx as usize] = true;
            }
        }
        let reused = reused;

        // Eligible PReg's for allocation, each with an associated preference (lower = more preferred)
        struct PRegPreferences {
            eligible: PRegSet,
            pref_val: [u32; 32],
        }

        // When we have a choice of register to assign, there's 4 categories
        // 1. preferred pregs (from machine definition) which are currently free
        // 2. free pregs
        // 3. eligible pregs that aren't blocked by a clobber or a different operand
        // we greedily pick in order 1 > 2 > 3, where items in 3 are additionally given preference based on
        // how far their next local use is
        fn compute_preg_preferences(
            class: u32, 
            machine: &MachineEnv, 
            blocked: &[PRegSet],
            ctx: &AllocatorContext,
            point: BlockPoint,
        ) -> PRegPreferences {
            let (all_pregs, all_preferred) = match class {
                0 => (
                    PRegSet::union(machine.int_preferred_regset, machine.int_nonpreferred_regset),
                    machine.int_preferred_regset,
                    
                ),
                1 => (
                    PRegSet::union(machine.fp_preferred_regset, machine.fp_nonpreferred_regset),
                    machine.fp_preferred_regset,
                ),
                _ => panic!("unhandled reg class")
            };

            let all_free = ctx.assigned_pregs(class).complement().intersect(all_pregs);

            let mut eligible = all_pregs;
            for &blocked_set in blocked {
                eligible = PRegSet::minus(eligible, blocked_set);
            }

            let mut prefs = [0; 32];
            for eligible_reg in eligible {
                if all_free.contains_preg(eligible_reg) {
                    if all_preferred.contains_preg(eligible_reg) {
                        prefs[eligible_reg.id as usize] = 0;
                    }
                    else {
                        prefs[eligible_reg.id as usize] = 1;
                    }
                }
                else {
                    let Some(&current_value) = ctx.vreg_by_preg.get(&eligible_reg) else {
                        panic!("preg has no associated vreg, but it isn't free (?)")
                    };

                    let next = point.next_inst();
                    let mut next_use = ctx.local_uses[&current_value].range(
                        (Bound::Included(next), Bound::Unbounded)
                    );

                    let &min = next_use.next()
                        .expect("vreg has no next use, but it isn't free (?)");

                    let dist = min.0 - point.0;
                    let pref = u32::wrapping_sub(0, 65536) - dist;
                    prefs[eligible_reg.id as usize] = pref;
                }
            }

            PRegPreferences { eligible, pref_val: prefs }
        }
        
        // When we only have one register to assign, it is the only eligible one
        fn fixed_preg_preference(
            preg: PReg
        ) -> PRegPreferences {
            
            PRegPreferences { 
                eligible: PRegSet::singleton(preg),
                pref_val: [0; 32]
            }
        }

        // Pick a preg in greedy order, as described above
        fn pick_preg(preferences: &PRegPreferences) -> Option<PReg> {
            preferences.eligible.into_iter()
                .min_by_key(|preg| preferences.pref_val[preg.id as usize])
        }

        // 1. Stack constraints
        let point = BlockPoint(inst_idx as u32 * 2);
        for (idx, operand) in inst_operands.iter().enumerate() {
            if operand.constraint != OperandConstraint::Stack { continue }
            
            let spill_result = spill(&mut self.spill_slots, ctx, operand.vreg);
            if let SpillResult::NewSpill(src, dst) = spill_result {
                block_edits.push(Edit::RegToStack { point, src, dst })
            }

            let stack_slot = spill_result.spill_slot();
            operand_assigns[idx] = Some(OperandLocation::Stack(stack_slot));
        }

        // sets to track which registers have been allocated for operands of this instruction
        // and are thus blocked for further allocations. late sets are initialized with the clobber set
        struct BlockedRegs {
            int_early: PRegSet,
            fp_early: PRegSet,
            int_late: PRegSet,
            fp_late: PRegSet
        }

        let mut blocked_regs = BlockedRegs {
            int_early: PRegSet::empty(0),
            fp_early: PRegSet::empty(1),
            int_late: f.inst_int_clobbers(inst),
            fp_late: f.inst_fp_clobbers(inst)
        };
        
        // early operands conflict with eachother
        // late operands conflict with eachother
        // late uses conflict with early operands
        //   because we have to put it in the fixed spot before the instruction
        // late defs conflict with early defs
        //   if the early def is used at all (local use or dom-slot save or phi-slot save)
        // early reused uses conflict with late operands
        //   because the operand reusing it must be a late def and must occupy the same reg
        fn conflicts<'a>(
            operand_idx: usize,
            operand: &Operand,
            blocked_regs: &'a mut BlockedRegs,
            early_def_used: &[bool],
            reused: &[bool],
        ) -> SmallVec<[&'a mut PRegSet; 4]> {
            let mut conflicts = smallvec![];
            match (operand.vreg.class, operand.kind, operand.pos) {
                (0, OperandKind::Use, OperandPos::Late) => {
                    conflicts.extend([&mut blocked_regs.int_early, &mut blocked_regs.int_late])
                },
                (1, OperandKind::Use, OperandPos::Late) => {
                    conflicts.extend([&mut blocked_regs.fp_early, &mut blocked_regs.fp_late])
                },
                (0, OperandKind::Def, OperandPos::Early) if early_def_used[operand_idx] => {
                    conflicts.extend([&mut blocked_regs.int_early, &mut blocked_regs.int_late])
                },
                (1, OperandKind::Def, OperandPos::Early) if early_def_used[operand_idx] => {
                    conflicts.extend([&mut blocked_regs.fp_early, &mut blocked_regs.fp_late])
                },
                (0, OperandKind::Use, OperandPos::Early) if reused[operand_idx] => {
                    conflicts.extend([&mut blocked_regs.int_early, &mut blocked_regs.int_late])
                },
                (1, OperandKind::Use, OperandPos::Early) if reused[operand_idx] => {
                    conflicts.extend([&mut blocked_regs.fp_early, &mut blocked_regs.fp_late])
                },
                (0, _, OperandPos::Early) => conflicts.push(&mut blocked_regs.int_early),
                (1, _, OperandPos::Early) => conflicts.push(&mut blocked_regs.fp_early),
                (0, _, OperandPos::Late) => conflicts.push(&mut blocked_regs.int_late),
                (1, _, OperandPos::Late) => conflicts.push(&mut blocked_regs.fp_late),
                _ => panic!("unhandled reg class")
            }
            
            conflicts
        }

        fn assign_operand_to_preg(
            operand: &Operand,
            ctx: &mut AllocatorContext,
            point: BlockPoint,
            block_edits: &mut Vec<Edit>, 
            spill_slots: &mut IndexVec<SpillSlotRef, SpillSlot>,
            prefs: PRegPreferences,
        ) -> PReg {
            // if the operand constraint is already satisfied by current register (which means operand must be a use), 
            // then bail out
            if let Some(&preg) = ctx.preg_by_vreg.get(&operand.vreg) 
                && prefs.eligible.contains_preg(preg) {
                return preg
            }

            let Some(dst_preg) = pick_preg(&prefs) else {
                panic!("error: constraint not satisfiable")
            };

            // spill and evict existing contents, if any
            if let Some(&dst_preg_contents) = ctx.vreg_by_preg.get(&dst_preg) {
                if let SpillResult::NewSpill(_, slot) = spill(spill_slots, ctx, dst_preg_contents) {
                    block_edits.push(Edit::RegToStack {
                        point,
                        src: dst_preg,
                        dst: slot,
                    })
                }

                _ = ctx.evict_preg(dst_preg);
            }

            // if it's a def, we're done
            if operand.kind == OperandKind::Def {
                return dst_preg
            }

            // move the value in
            if let Some(&preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                block_edits.push(Edit::RegToReg { 
                    point, 
                    src: preg, 
                    dst: dst_preg, 
                });

                _ = ctx.evict_preg(preg);
                ctx.assign(dst_preg, operand.vreg);
            }
            else {
                let Some(&slot) = ctx.stack.get(&operand.vreg) else {
                    panic!("value missing")
                };

                block_edits.push(Edit::StackToReg {
                    point,
                    src: slot,
                    dst: dst_preg,
                });

                ctx.assign(dst_preg, operand.vreg);
            }

            dst_preg
        }

        // 2. Fixed register constraints
        for (idx, operand) in inst_operands.iter().enumerate() {
            let OperandConstraint::Fixed(fixed_reg) = operand.constraint else {
                continue
            };

            let conflicts = 
                conflicts(idx, operand, &mut blocked_regs, &early_def_used, &reused);
            for s in conflicts {
                assert!(!s.contains_preg(fixed_reg), "error: constraint not satisfiable");
                s.add_preg(fixed_reg);
            }

            let prefs = fixed_preg_preference(fixed_reg);

            let assigned_preg = 
                assign_operand_to_preg(operand, ctx, point, block_edits, &mut self.spill_slots,prefs);

            assert!(assigned_preg == fixed_reg);
            operand_assigns[idx] = Some(OperandLocation::Reg(fixed_reg));
        }

        // 3 must come before 4 and 5, since poor choices when allocating for 4 and 5 can make allocation fail
        // e.g. suppose there's only two registers r0 and r1. an instruction clobbers r1 and has two operands
        // an early reg-constrained use and a late reg-constrained use.
        // If the early reg-constrained use is assigned to r0, then allocation fails. However, assigning the late use to r0,
        // then the early use to r1 means allocation succeeds (though we will need to spill if r1 is live through)
        // Essentially, we are allocating everything in order of most to least restrictive:
        //   fixed regs > conflicts with early and late assignments > 
        //   conflicts with early assignments, conflicts with late assignments > spillable
        // 4 must also come before 5, as the spill logic in `assign_operand_to_preg` doesn't work if the def is processed
        // before the use

        // 3. Late reg-constrained uses + Early non-dead reg-constrained defs + Early reused reg-constrained uses
        // 4. Early non-reused reg-constrained uses + Early dead reg-constrained defs
        // 5. Late reg-constrained defs
        let mut reg_constrained: SmallVec<[(usize, Operand); 8]> = inst_operands.iter()
            .copied()
            .enumerate()
            .filter(|(_, operand)| operand.constraint == OperandConstraint::Reg)
            .collect();
        let sort_priority = |(idx, operand): &(usize, Operand)| {
            match operand {
                Operand { pos: OperandPos::Late, kind: OperandKind::Use, constraint: OperandConstraint::Reg, .. } => 0,
                Operand { pos: OperandPos::Early, kind: OperandKind::Def, constraint: OperandConstraint::Reg, .. }
                    if early_def_used[*idx] => 0,
                Operand { pos: OperandPos::Early, kind: OperandKind::Use, constraint: OperandConstraint::Reg, .. }
                    if reused[*idx] => 0,
                Operand { pos: OperandPos::Early, kind: OperandKind::Def, constraint: OperandConstraint::Reg, .. } => 1,
                Operand { pos: OperandPos::Early, kind: OperandKind::Use, constraint: OperandConstraint::Reg, .. } => 1,
                Operand { pos: OperandPos::Late, kind: OperandKind::Def, constraint: OperandConstraint::Reg, .. } => 2,
                _ => unreachable!()
            }
        };

        reg_constrained.sort_by_key(sort_priority);

        for (idx, operand) in reg_constrained {
            let conflicts = 
                conflicts(idx, &operand, &mut blocked_regs, &early_def_used, &reused);
            let conflicts_copy: SmallVec<[PRegSet; 4]> = conflicts.iter()
                .map(|&x| x.clone())
                .collect();

            let prefs = compute_preg_preferences(
                operand.vreg.class, 
                &self.machine, 
                &conflicts_copy,
                ctx,
                point
            );

            let chosen_preg = 
                assign_operand_to_preg(&operand, ctx, point, block_edits, &mut self.spill_slots, prefs);
            
            for s in conflicts {
                assert!(!s.contains_preg(chosen_preg), "preg was already allocated to a different operand");
                s.add_preg(chosen_preg);
            }
            operand_assigns[idx] = Some(OperandLocation::Reg(chosen_preg));
        }

        // 6. Reuse / `Any` constraints. These are the least restrictive constraints, 
        //    since we can always just rely on spilling. We also need to process `Reuse` after its target operand,
        //    because we require that the pointee use operand has already been assigned a register
        for (idx, operand) in inst_operands.iter().enumerate() {
            if operand_assigns[idx].is_some() { continue }
            assert!(matches!(operand.constraint, OperandConstraint::Any | OperandConstraint::Reuse(_)));

            let operand_to_assign;
            let operand_to_assign_idx;

            // if we are reusing a different operand, only go to the effort of finding a new location for the original
            // if it is still live after the instruction (i.e. only if local_uses has later elements; it's not a def, 
            // so we don't need to save it to a phi-slot or a dom-slot)
            if let OperandConstraint::Reuse(reuse_idx) = operand.constraint {
                let Operand { 
                    pos: OperandPos::Early, 
                    kind: OperandKind::Use, 
                    vreg, 
                    constraint: OperandConstraint::Reg 
                } = inst_operands[reuse_idx as usize] else {
                    panic!("reuse operand target is invalid");
                };

                let later_uses = ctx.local_uses[&vreg].range(
                    (Bound::Excluded(&point), Bound::Unbounded)
                );

                if later_uses.next().is_none() {
                    let reused_preg = ctx.evict_vreg(vreg)
                        .expect("reused reg should have been assigned a preg");
                    ctx.assign(reused_preg, operand.vreg);
                    operand_assigns[idx] = Some(OperandLocation::Reg(reused_preg));
                    continue
                }
                else {
                    // we need to re-assign the reused operand. it conflicts with both early and late,
                    // since the whole point is that it's live through the instruction, so if we can't find anything
                    operand_to_assign = inst_operands[reuse_idx as usize];
                    operand_to_assign_idx = reuse_idx as usize;
                }
            }
            else {
                operand_to_assign = *operand;
                operand_to_assign_idx = idx;
            }

            let conflicts = 
                conflicts(idx, &operand_to_assign, &mut blocked_regs, &early_def_used, &reused);
            let conflicts_copied: SmallVec<[PRegSet; 4]> = conflicts.iter()
                .map(|&x| x.clone())
                .collect();

            let prefs = compute_preg_preferences(
                operand.vreg.class, 
                &self.machine, 
                &conflicts_copied,
                ctx,
                point,
            );

            operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
        }

        // Spill any pregs which got clobbered
        let all_clobbers = std::iter::chain(
            f.inst_int_clobbers(inst),
            f.inst_fp_clobbers(inst)
        );
        for clobbered_preg in all_clobbers {
            if let Some(&clobbered_vreg) = ctx.vreg_by_preg.get(&clobbered_preg) {
                if let SpillResult::NewSpill(_, slot) = spill(&mut self.spill_slots, ctx, clobbered_vreg) {
                    block_edits.push(Edit::RegToStack { 
                        point, 
                        src: clobbered_preg, 
                        dst: slot
                    });
                }

                _ = ctx.evict_preg(clobbered_preg);
            }
        }
        
        // Free all operands which have no further uses in the block
        // Track the preg / vreg associated with defs which need to be put into dom-slot / phi-slot
        // as they cannot be used as emergency scratch register for stack-to-stack moves
        let mut unavailable_for_scratch: SmallVec<[(VReg, PReg); 4]> = smallvec![];
        for operand in inst_operands {
            let next_inst = point.next_inst();
            let has_future_uses = ctx.local_uses[&operand.vreg]
                .range((Bound::Included(next_inst), Bound::Unbounded))
                .next()
                .is_some();

            if !has_future_uses {
                let preg = ctx.evict_vreg(operand.vreg);
                if let Some(preg) = preg && operand.kind == OperandKind::Def {
                    let needs_save =
                        
                }
            }
        }

        // For all defs (which were not immediately dead): if needed, place into phi-slot or dom-slot after 
        // the instruction
        let point = BlockPoint(2 * inst_idx as u32 + 1);
        let mut emergency_scratch: Option<PReg> = None;
        for operand in inst_operands {
            if operand.kind != OperandKind::Def { continue }

            fn save_to_slot(
                operand: &Operand,
                point: BlockPoint,
                slot: SpillSlotRef,
                ctx: &mut AllocatorContext, 
                block_edits: &mut Vec<Edit>,
                unavailable_for_scratch: &mut SmallVec<[(VReg, PReg); 4]>
            ) {
                let def_preg = if let Some(&def_preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                    def_preg
                } 
                else if let Some(&def_preg) = unavailable_for_scratch.iter()
                    .find_map(|(v, p)| (*v == operand.vreg).then_some(p)) {
                    def_preg
                }
                else {
                    // this case should only be possible if def has a stack constraint or an `Any` constraint
                    // that got put onto stack
                    assert!(ctx.stack.contains_key(&operand.vreg));

                    // TODO: find an emergency scratch register by spilling in case nothing is free
                    todo!()
                };

                block_edits.push(Edit::RegToStack { 
                    point, 
                    src: def_preg, 
                    dst: slot
                });
            }
            
            if let Some(dom_slot) = self.dom_slots.get(&operand.vreg) {
                save_to_slot(operand, point, *dom_slot, ctx, block_edits, &mut unavailable_for_scratch)
            }
            
        }
        
        let block_assignment = &mut self.assignments[block];
        let block_idx = block_assignment.indices.len();
        assert!(operand_assigns.iter().all(|a| a.is_some()), "all operands should be assigned");
        assert!(f.block_insts(block)[block_idx] == inst, "assignment indexing is wrong");

        block_assignment.add_assignments(operand_assigns.iter().map(|x| x.unwrap()));
    }

    /// Core allocation loop for a single basic block. See module doc comment for details
    fn allocate_block(&mut self, f: &impl AllocatorInput, block: Block) {
        let mut stack: FxHashMap<VReg, SpillSlotRef> = FxHashMap::default();
        let mut preg_by_vreg: FxHashMap<VReg, PReg> = FxHashMap::default();
        let mut vreg_by_preg: FxHashMap<PReg, VReg> = FxHashMap::default();

        // At the beginning of the function, block params are in phi-slots and live-ins are in dom-slots
        let phi_slots = std::iter::zip(f.block_params(block), &self.phi_slots[block])
            .map(|(&x, &y)| (x, y));
            
        stack.extend(phi_slots);
        
        let dom_slots = self.liveness.live_ins[block].iter()
            .map(|&x| (x, self.dom_slots[&x]));

        stack.extend(dom_slots);

        let block_insts = f.block_insts(block);
        for (i, &inst) in block_insts.iter().enumerate() {
            let block_assignment = &mut self.assignments[block];
            block_assignment.indices.push(block_assignment.assignment_flat.len());
            
            let block_edits = &mut self.edits[block];

            let inst_operands = f.inst_operands(inst);

            let mut early_uses: SmallVec<[Operand; 4]> = SmallVec::new();
            let mut early_defs: SmallVec<[Operand; 4]> = SmallVec::new();
            let mut late_uses: SmallVec<[Operand; 4]> = SmallVec::new();
            let mut late_defs: SmallVec<[Operand; 4]> = SmallVec::new();

            for &operand in inst_operands {
                match (operand.pos, operand.kind) {
                    (OperandPos::Early, OperandKind::Use) => early_uses.push(operand),
                    (OperandPos::Early, OperandKind::Def) => early_defs.push(operand),
                    (OperandPos::Late, OperandKind::Use) => late_uses.push(operand),
                    (OperandPos::Late, OperandKind::Def) => late_defs.push(operand),
                }
            }

            // Accomodate early_uses and early_defs
            let point = BlockPoint(2 * i as u32);

            
            
        }
    }
}

impl RegisterAllocator for BasicAllocator {
    fn allocate(f: &impl AllocatorInput, machine: MachineEnv) -> AllocatorOutput {
        // Compute liveness
        let liveness_info = liveness::compute_liveness(f);
        
        // Setup all phi-slots and dom-slots, then allocate block-by-block
        let mut spill_slots = index_vec![];

        let mut phi_slots = index_vec![Vec::new(); f.num_blocks()];
        for (block, block_phi_slots) in Block::enumerate_mut(&mut phi_slots) {
            let block_params = f.block_params(block);
            for &param in block_params {
                let phi_slot = SpillSlot { class: param.class };
                block_phi_slots.push(spill_slots.push(phi_slot));
            }
        }

        let mut dom_slots = FxHashMap::default();
        for (_block, block_live_outs) in Block::enumerate(&liveness_info.live_outs) {
            for &live_out in block_live_outs.iter() {
                if dom_slots.contains_key(&live_out) {
                    continue
                }
                let dom_slot = SpillSlot { class: live_out.class };
                dom_slots.insert(live_out, spill_slots.push(dom_slot));
            }
        }

        let mut allocator = BasicAllocator {
            spill_slots,
            assignments: index_vec![BlockAssignment::new(); f.num_blocks()],
            edits: index_vec![Vec::new(); f.num_blocks()],
            phi_slots,
            dom_slots,
            liveness: liveness_info,
            machine
        };

        for block in 0..f.num_blocks() {
            let block = Block(block as u32);
            allocator.allocate_block(f, block);
        }


        todo!()
    }
}
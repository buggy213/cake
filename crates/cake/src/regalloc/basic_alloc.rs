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

use std::collections::BTreeSet;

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

        macro_rules! asdf {
            () => {
                
            };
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
        // late sets are initialized with the clobber set
        let mut fixed_int_early = PRegSet::empty(0);
        let mut fixed_fp_early = PRegSet::empty(1);
        let mut fixed_int_late = PRegSet::empty(0);
        let mut fixed_fp_late = PRegSet::empty(1);

        fixed_int_late = PRegSet::union(fixed_int_late, f.inst_int_clobbers(inst));
        fixed_fp_late = PRegSet::union(fixed_fp_late, f.inst_fp_clobbers(inst));

        // 2. Fixed register constraints
        for (idx, operand) in inst_operands.iter().enumerate() {
            let OperandConstraint::Fixed(fixed_reg) = operand.constraint else {
                continue
            };

            // check if the fixed constraint is satisfiable:
            //   fixed early operands conflict with eachother
            //   fixed late operands conflict with eachother
            //   fixed late uses conflict with fixed early operands
            //     because we have to put it in the fixed spot before the instruction
            //   fixed late defs conflict with fixed early defs
            //     if the early def is used at all (local use or dom-slot save or phi-slot save)
            let conflict = match (fixed_reg.class, operand.pos) {
                (0, OperandPos::Early) => &mut fixed_int_early,
                (1, OperandPos::Early) => &mut fixed_fp_early,
                (0, OperandPos::Late) => &mut fixed_int_late,
                (1, OperandPos::Late) => &mut fixed_fp_late,
                _ => panic!("unhandled reg class")
            };

            assert!(!conflict.contains_preg(fixed_reg), "error: constraint not satisfiable");
            conflict.add_preg(fixed_reg);

            if operand.kind == OperandKind::Use && operand.pos == OperandPos::Late {
                let conflict = match fixed_reg.class {
                    0 => &mut fixed_int_early,
                    1 => &mut fixed_fp_early,
                    _ => panic!("unhandled reg class")
                };

                assert!(!conflict.contains_preg(fixed_reg), "error: constraint not satisfiable");
                conflict.add_preg(fixed_reg);
            }

            if operand.kind == OperandKind::Def && operand.pos == OperandPos::Early {
                let conflict = match fixed_reg.class {
                    0 => &mut fixed_int_late,
                    1 => &mut fixed_fp_late,
                    _ => panic!("unhandled reg class")
                };

                assert!(!conflict.contains_preg(fixed_reg), "error: constraint not satisfiable");
                conflict.add_preg(fixed_reg);
            }

            // if the operand constraint is already satisfied (use), bail out
            if let Some(&preg) = ctx.preg_by_vreg.get(&operand.vreg) && preg == fixed_reg {
                operand_assigns[idx] = Some(OperandLocation::Reg(preg));
                continue
            }

            // spill and evict existing contents, if any
            if let Some(&fixed_reg_contents) = ctx.vreg_by_preg.get(&fixed_reg) {
                if let SpillResult::NewSpill(_, slot) = spill(&mut self.spill_slots, ctx, fixed_reg_contents) {
                    block_edits.push(Edit::RegToStack {
                        point,
                        src: fixed_reg,
                        dst: slot,
                    })
                }

                _ = ctx.evict_preg(fixed_reg);
            }

            // if it's a def, we're done
            if operand.kind == OperandKind::Def {
                operand_assigns[idx] = Some(OperandLocation::Reg(fixed_reg));
                continue
            }

            // move the value in
            if let Some(&preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                block_edits.push(Edit::RegToReg { 
                    point, 
                    src: preg, 
                    dst: fixed_reg, 
                });

                _ = ctx.evict_preg(preg);
                ctx.assign(fixed_reg, operand.vreg);
            }
            else {
                let Some(&slot) = ctx.stack.get(&operand.vreg) else {
                    panic!("value missing")
                };

                block_edits.push(Edit::StackToReg {
                    point,
                    src: slot,
                    dst: fixed_reg,
                });

                ctx.assign(fixed_reg, operand.vreg);
            }

            operand_assigns[idx] = Some(OperandLocation::Reg(fixed_reg));
        }

        // 3 and 4 must come before 5 and 6, since poor choices when allocating for 5 and 6 can make allocation fail
        // e.g. suppose there's only two registers r0 and r1. an instruction clobbers r1 and has two operands
        // an early reg-constrained use and a late reg-constrained use.
        // If the early reg-constrained use is assigned to r0, then allocation fails
        // Essentially, we are allocating everything in order of most to least restrictive:
        //   fixed regs > conflicts with early and late assignments > 
        //   conflicts with early assignments, conflicts with late assignments > spillable
        //
        // when we have a choice of register to assign, there's 4 categories
        // 1. eligible pregs that aren't blocked by a clobber or a different operand
        // 2. preferred pregs (from machine definition) which are currently free
        // 3. free pregs
        // 4. preferred pregs
        // we greedily pick in order 2 > 3 > 4 > 1

        struct PRegPreferences {
            eligible: PRegSet,
            preferred_free: PRegSet,
            free: PRegSet,
            preferred: PRegSet,
        }

        fn compute_preg_preferences(
            class: u32, 
            machine: &MachineEnv, 
            blocked: &[PRegSet],
            ctx: &AllocatorContext,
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

            PRegPreferences { 
                eligible, 
                preferred_free: all_preferred.intersect(all_free).intersect(eligible), 
                free: all_free.intersect(eligible), 
                preferred: all_preferred.intersect(eligible) 
            }
        }

        fn pick_preg(preferences: &PRegPreferences) -> Option<PReg> {
            preferences.preferred_free.first()
                .or_else(|| preferences.free.first())
                .or_else(|| preferences.preferred.first())
                .or_else(|| preferences.eligible.first())
        }
        

        // 3. Late reg-constrained uses
        // 4. Early non-dead reg-constrained defs
        for (idx, operand) in inst_operands.iter().enumerate() {
            if !matches!(operand,
                Operand { pos: OperandPos::Late, kind: OperandKind::Use, vreg, constraint: OperandConstraint::Reg }
                | Operand { pos: OperandPos::Early, kind: OperandKind::Def, vreg, constraint: OperandConstraint::Reg }
            ) { continue }

            if operand.pos == OperandPos::Early && !early_def_used[idx] { continue }

            let blocked = match operand.vreg.class {
                0 => &mut [fixed_int_early, fixed_int_late],
                1 => &mut [fixed_fp_early, fixed_fp_late],
                _ => panic!("unhandled reg class")
            };

            let preg_preferences = compute_preg_preferences(
                operand.vreg.class, 
                &self.machine, 
                blocked,
                ctx
            );

            // if we are already in an eligible register, bail out
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg)
                && preg_preferences.eligible.contains_preg(current_preg) {
                    
                for s in blocked {
                    s.add_preg(current_preg);
                }
                operand_assigns[idx] = Some(OperandLocation::Reg(current_preg));
                continue
            }

            // otherwise, pick an eligible register and move the value into it
            let Some(dst_preg) = pick_preg(&preg_preferences) else {
                panic!("error: reg constraint is unsatisfiable")
            };

            // spill and evict existing contents, if any
            if let Some(&dst_preg_contents) = ctx.vreg_by_preg.get(&dst_preg) {
                if let SpillResult::NewSpill(_, slot) = spill(&mut self.spill_slots, ctx, dst_preg_contents) {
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
                operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
                continue
            }

            // move the value in
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                block_edits.push(Edit::RegToReg { 
                    point, 
                    src: current_preg, 
                    dst: dst_preg 
                });

                _ = ctx.evict_preg(current_preg);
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

            operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
        }

        // 5. Early reg-constrained uses + Early dead reg-constrained defs
        // 6. Late reg-constrained defs
        for (idx, operand) in inst_operands.iter().enumerate() {
            if !matches!(operand,
                Operand { pos: OperandPos::Early, kind: OperandKind::Use, vreg, constraint: OperandConstraint::Reg }
                | Operand { pos: OperandPos::Early, kind: OperandKind::Def, vreg, constraint: OperandConstraint::Reg }
                | Operand { pos: OperandPos::Late, kind: OperandKind::Def, vreg, constraint: OperandConstraint::Reg }
            ) { continue }

            let blocked = match (operand.pos, operand.vreg.class) {
                (OperandPos::Early, 0) => &mut [fixed_int_early],
                (OperandPos::Late, 0) => &mut [fixed_int_late],
                (OperandPos::Early, 1) => &mut [fixed_fp_early],
                (OperandPos::Late, 1) => &mut [fixed_fp_late],
                _ => panic!("unhandled reg class")
            };

            let preg_preferences = compute_preg_preferences(
                operand.vreg.class, 
                &self.machine, 
                blocked,
                ctx
            );

            // if we are already in an eligible register, bail out
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg)
                && preg_preferences.eligible.contains_preg(current_preg) {
                    
                for s in blocked {
                    s.add_preg(current_preg);
                }
                operand_assigns[idx] = Some(OperandLocation::Reg(current_preg));
                continue
            }

            // otherwise, pick an eligible register
            let Some(dst_preg) = pick_preg(&preg_preferences) else {
                panic!("error: reg constraint is unsatisfiable")
            };

            // spill and evict existing contents, if any
            if let Some(&dst_preg_contents) = ctx.vreg_by_preg.get(&dst_preg) {
                if let SpillResult::NewSpill(_, slot) = spill(&mut self.spill_slots, ctx, dst_preg_contents) {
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
                operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
                continue
            }

            // move the value in
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                block_edits.push(Edit::RegToReg { 
                    point, 
                    src: current_preg, 
                    dst: dst_preg 
                });

                _ = ctx.evict_preg(current_preg);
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

            operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
        }

        // 7. Reuse / `Any` constraints. These are the least restrictive constraints, 
        //    since we can always just rely on spilling
        for (idx, operand) in inst_operands.iter().enumerate() {
            if operand_assigns[idx].is_some() { continue }
            assert!(matches!(operand.constraint, OperandConstraint::Any | OperandConstraint::Reuse(_)));

            let blocked = match (operand.pos, operand.vreg.class) {
                (OperandPos::Early, 0) => &mut [fixed_int_early],
                (OperandPos::Late, 0) => &mut [fixed_int_late],
                (OperandPos::Early, 1) => &mut [fixed_fp_early],
                (OperandPos::Late, 1) => &mut [fixed_fp_late],
                _ => panic!("unhandled reg class")
            };

            let preg_preferences = compute_preg_preferences(
                operand.vreg.class, 
                &self.machine, 
                blocked,
                ctx
            );

            // if we are already in an eligible register, bail out
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg)
                && preg_preferences.eligible.contains_preg(current_preg) {
                    
                for s in blocked {
                    s.add_preg(current_preg);
                }
                operand_assigns[idx] = Some(OperandLocation::Reg(current_preg));
                continue
            }

            // otherwise, pick an eligible register
            let Some(dst_preg) = pick_preg(&preg_preferences) else {
                panic!("error: reg constraint is unsatisfiable")
            };

            // spill and evict existing contents, if any
            if let Some(&dst_preg_contents) = ctx.vreg_by_preg.get(&dst_preg) {
                if let SpillResult::NewSpill(_, slot) = spill(&mut self.spill_slots, ctx, dst_preg_contents) {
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
                operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
                continue
            }

            // move the value in
            if let Some(&current_preg) = ctx.preg_by_vreg.get(&operand.vreg) {
                block_edits.push(Edit::RegToReg { 
                    point, 
                    src: current_preg, 
                    dst: dst_preg 
                });

                _ = ctx.evict_preg(current_preg);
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

            operand_assigns[idx] = Some(OperandLocation::Reg(dst_preg));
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
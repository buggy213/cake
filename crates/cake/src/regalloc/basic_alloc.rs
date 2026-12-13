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
    AllocatorInput, AllocatorOutput, Block, BlockAssignment, BlockPoint, Edit, Inst, Operand, OperandConstraint, OperandKind, OperandLocation, OperandPos, PReg, RegisterAllocator, SpillSlot, SpillSlotRef, VReg, liveness
};

struct BasicAllocator {
    spill_slots: IndexVec<SpillSlotRef, SpillSlot>,
    assignments: IndexVec<Block, BlockAssignment>,
    edits: IndexVec<Block, Vec<Edit>>,

    phi_slots: IndexVec<Block, Vec<SpillSlotRef>>,
    dom_slots: FxHashMap<VReg, SpillSlotRef>,
}

/// Within a block, the Points where a VReg is used with any constraint other than `Stack`
type LocalUses = FxHashMap<VReg, BTreeSet<BlockPoint>>;

/// Context needed for local allocation on one block
struct AllocatorContext {
    vreg_by_preg: [VReg; 32],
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

/// Spill a vreg from currently allocated registers.
/// Returns `AlreadySpilled` if stack already has the value, otherwise creates a spill slot and returns `NewSpill`
fn spill(
    stack: &mut FxHashMap<VReg, SpillSlotRef>,
    spill_slots: &mut IndexVec<SpillSlotRef, SpillSlot>,
    preg_by_vreg: &mut FxHashMap<VReg, PReg>,
    vreg: VReg
) -> SpillResult {
    match stack.get(&vreg) {
        Some(&slot_ref) => SpillResult::AlreadySpilled(slot_ref),
        None => {
            assert!(preg_by_vreg.contains_key(&vreg), "must be in register");
            let spill_slot = SpillSlot { class: vreg.class };
            let slot_ref = spill_slots.push(spill_slot);

            SpillResult::NewSpill(preg_by_vreg[&vreg], slot_ref)
        }
    }
}

/// Evict a vreg from current registers, returning the associated preg (if any)
fn evict_vreg(
    preg_by_vreg: &mut FxHashMap<VReg, PReg>,
    vreg_by_preg: &mut FxHashMap<PReg, VReg>,
    vreg: VReg,
) -> Option<PReg> {
    if let Some(preg) = preg_by_vreg.remove(&vreg) {
        vreg_by_preg.remove(&preg);
        return Some(preg)
    }

    None
}

/// Evict a preg from current registers, returning the associated vreg (if any)
fn evict_preg(
    preg_by_vreg: &mut FxHashMap<VReg, PReg>,
    vreg_by_preg: &mut FxHashMap<PReg, VReg>,
    preg: PReg
) -> Option<VReg> {
    if let Some(vreg) = vreg_by_preg.remove(&preg) {
        preg_by_vreg.remove(&vreg);
        return Some(vreg)
    }

    None
}

struct Filter<'ops> {
    kind: Option<OperandKind>,
    constraint: Option<OperandConstraint>,
    pos: Option<OperandPos>,
    ops: &'ops [Operand]
}

impl<'ops> Iterator for Filter<'ops> {
    type Item = (usize, &'ops Operand);

    fn next(&mut self) -> Option<Self::Item> {
        todo!()
    }
}

fn filter_operands<'ops>(
    ops: &'ops [Operand], 
    kind: Option<OperandKind>, 
    constraint: Option<OperandConstraint>, 
    pos: Option<OperandPos>
) -> Filter<'ops> {
    Filter { kind, constraint, pos, ops }
}

impl BasicAllocator {
    /// Core allocation loop for a single instruction in a basic block. See module doc comment for details.
    /// Calls must be in block instruction order
    fn allocate_inst(&mut self, f: &impl AllocatorInput, block: Block, inst: Inst) {
        let inst_operands = f.inst_operands(inst);
        let operand_assigns: SmallVec<[Option<OperandLocation>; 8]> = smallvec![None; inst_operands.len()];
        
        
        
        let block_assignment = &mut self.assignments[block];
        let block_idx = block_assignment.indices.len();
        assert!(operand_assigns.iter().all(|a| a.is_some()), "all operands should be assigned");
        assert!(f.block_insts(block)[block_idx] == inst, "assignment indexing is wrong");

        block_assignment.add_assignments(operand_assigns.iter().map(|x| x.unwrap()));
    }

    /// Core allocation loop for a single basic block. See module doc comment for details
    fn allocate_block(&mut self, f: &impl AllocatorInput, liveness: &liveness::Liveness, block: Block) {
        let mut stack: FxHashMap<VReg, SpillSlotRef> = FxHashMap::default();
        let mut preg_by_vreg: FxHashMap<VReg, PReg> = FxHashMap::default();
        let mut vreg_by_preg: FxHashMap<PReg, VReg> = FxHashMap::default();

        // At the beginning of the function, block params are in phi-slots and live-ins are in dom-slots
        let phi_slots = std::iter::zip(f.block_params(block), &self.phi_slots[block])
            .map(|(&x, &y)| (x, y));
            
        stack.extend(phi_slots);
        
        let dom_slots = liveness.live_ins[block].iter()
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

            
            // 1. Stack constraints
            for early_use in &early_uses {
                if early_use.constraint != OperandConstraint::Stack { continue }
                
                let spill_result = spill(&mut stack, &mut self.spill_slots, &mut preg_by_vreg, early_use.vreg);
                if let SpillResult::NewSpill(src, dst) = spill_result {
                    block_edits.push(Edit::RegToStack { point, src, dst })
                }
                
                // TODO: indexing is wrong
                block_assignment.assignment_flat.push(OperandLocation::Stack(spill_result.spill_slot()));
            }
            for early_def in &early_defs {
                if early_def.constraint != OperandConstraint::Stack { continue }

                let spill_slot = SpillSlot { class: early_def.vreg.class };
                let slot_ref = self.spill_slots.push(spill_slot);

                block_assignment.assignment_flat.push(OperandLocation::Stack(slot_ref));
            }

            // 2. Fixed register constraint
            for early_use in &early_uses {
                let OperandConstraint::Fixed(fixed_reg) = early_use.constraint else {
                    continue
                };

                if let Some(vreg) = evict_preg(&mut preg_by_vreg, &mut vreg_by_preg, fixed_reg) {
                    if let SpillResult::NewSpill(_, slot) = spill(&mut stack, &mut self.spill_slots, &mut preg_by_vreg, vreg) {
                        block_edits.push(Edit::RegToStack { point, src: fixed_reg, dst: slot });
                    }
                }

                if preg_by_vreg.contains_key(&early_use.vreg) {
                    
                }
            }

            for early_def in &early_defs {
                let OperandConstraint::Fixed(fixed_reg) = early_def.constraint else {
                    continue
                };

                if let Some(vreg) = evict_preg(&mut preg_by_vreg, &mut vreg_by_preg, fixed_reg) {
                    if let SpillResult::NewSpill(_, slot) = spill(&mut stack, &mut self.spill_slots, &mut preg_by_vreg, vreg) {
                        block_edits.push(Edit::RegToStack { point, src: fixed_reg, dst: slot });
                    }
                }
            }
        }
    }
}

impl RegisterAllocator for BasicAllocator {
    fn allocate(f: &impl AllocatorInput) -> AllocatorOutput {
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
        };

        for block in 0..f.num_blocks() {
            let block = Block(block as u32);
            allocator.allocate_block(f, &liveness_info, block);
        }


        todo!()
    }
}
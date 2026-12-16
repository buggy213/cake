//! Register allocator interface. Uses a pull-based approach to query the IR through a set of traits,
//! and a push-based approach to apply edits to the IR at the end, similar to Cranelift's RegAlloc2.
//! The intent is that this makes it easier to retarget the register allocator.
//! 
//! The interface expects a basic-block CFG style intermediate representation


use cake_util::{IndexVec, make_type_idx};

make_type_idx!(Block, u32, NEW);
make_type_idx!(Inst, u32, NEW);

/// We model control flow as only branches (jumps count as single-target branches) and returns
pub(crate) enum BlockTerminator {
    Branch,
    Return
}

const MAX_CLASS: u32 = 4;

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct VReg {
    pub(crate) class: u32,
    pub(crate) id: u32
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct PReg {
    pub(crate) class: u32,
    pub(crate) id: u32
}

/// A bitset for multiple physical registers; currently this encoding limits us to <= 32 phys registers,
/// which is enough for x86 (and probably most architectures?)
#[derive(Clone, Copy)]
pub(crate) struct PRegSet {
    pub(crate) class: u32,
    pub(crate) bits: u32
}

impl PRegSet {
    pub(super) fn empty(class: u32) -> PRegSet {
        PRegSet { class, bits: 0 }
    }

    pub(super) fn singleton(preg: PReg) -> PRegSet {
        PRegSet { class: preg.class, bits: 1 << preg.id }
    }

    pub(super) fn add_preg(&mut self, preg: PReg) -> bool {
        assert!(preg.class == self.class);

        let already_present = (self.bits >> preg.id) & 1;
        self.bits |= 1 << preg.id;
        already_present == 0
    }

    pub(super) fn remove_preg(&mut self, preg: PReg) -> bool {
        assert!(preg.class == self.class);

        let already_present = (self.bits >> preg.id) & 1;
        self.bits &= !(1 << preg.id);
        already_present != 0
    }

    pub(super) fn contains_preg(self, preg: PReg) -> bool {
        assert!(preg.class == self.class);

        let already_present = (self.bits >> preg.id) & 1;
        already_present != 0
    }

    pub(super) fn complement(self) -> Self {
        PRegSet { class: self.class, bits: !self.bits }
    }

    pub(super) fn union(self, other: PRegSet) -> Self {
        assert!(self.class == other.class);

        PRegSet { class: self.class, bits: self.bits | other.bits }
    }

    pub(super) fn intersect(self, other: PRegSet) -> Self {
        assert!(self.class == other.class);

        PRegSet { class: self.class, bits: self.bits & other.bits }
    }

    pub(super) fn minus(self, other: PRegSet) -> Self {
        assert!(self.class == other.class);

        PRegSet { class: self.class, bits: self.bits & !other.bits }
    }

    pub(super) fn is_empty(self) -> bool {
        self.bits == 0
    }

    pub(super) fn first(self) -> Option<PReg> {
        let ctz = self.bits.trailing_zeros();
        if ctz >= 32 { return None }
        Some(PReg { class: self.class, id: ctz })
    }
}

struct PRegSetIter {
    current_bit: Option<u32>,
    set: PRegSet,
}

impl IntoIterator for PRegSet {
    type Item = PReg;

    type IntoIter = PRegSetIter;

    fn into_iter(self) -> Self::IntoIter {
        todo!()
    }
}

impl Iterator for PRegSetIter {
    type Item = PReg;

    fn next(&mut self) -> Option<Self::Item> {
        if let Some(current_bit) = self.current_bit {
            // all 1's from current_bit down to zero (both ends inclusive)
            let mask = (1 << (current_bit + 1)) - 1;
            let masked = self.set.bits & !mask;
            self.current_bit = Some(masked.trailing_zeros());
        }
        else {
            self.current_bit = Some(self.set.bits.trailing_zeros());
        }

        if self.current_bit == Some(32) { return None }

        Some(PReg {
            class: self.set.class,
            id: self.current_bit.unwrap()
        })
    }
}

/// Where an operand is used relative to an instruction
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum OperandPos {
    Early,
    Late
}

/// What kind of operand it is (use or def)
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum OperandKind {
    Use,
    Def
}

/// Constraint on where the operand must live
/// For many instructions, this will be `Reg`. However, when addressing mode permits, some instructions
/// can cheaply read from the stack without an additional load instruction, so in the case that regalloc
/// needs to spill something, it's best to allow this flexibility. 
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum OperandConstraint {
    Any,
    Reg,
    Stack,
    Fixed(PReg),
    Reuse(u32)
}

#[derive(Clone, Copy)]
pub(crate) struct Operand {
    pub(crate) pos: OperandPos,
    pub(crate) kind: OperandKind,
    pub(crate) vreg: VReg,
    pub(crate) constraint: OperandConstraint
}

/// A unique location within a block. We use the common ordering scheme where the i-th instruction in a block
/// is associated with 2i (before) and 2i+1 (after).
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub(crate) struct BlockPoint(u32);

impl BlockPoint {
    pub(super) fn next_inst(self) -> BlockPoint {
        BlockPoint(self.0 + 2 - self.0 % 2)
    }
}

/// A regalloc-induced move between one location and another. 
/// Regalloc is guaranteed not to produce memory-to-memory moves
#[derive(Clone)]
pub(crate) enum Edit {
    RegToStack {
        point: BlockPoint,
        src: PReg,
        dst: SpillSlotRef
    },
    StackToReg {
        point: BlockPoint,
        src: SpillSlotRef,
        dst: PReg
    },
    RegToReg {
        point: BlockPoint,
        src: PReg,
        dst: PReg,
    },
}

/// Spill slots are uniform per register class.
/// This is somewhat wasteful at the moment, as it means all SSE registers need to spill 16 bytes, but
/// dealing with register aliasing is kinda hard, so it's fine for now
pub(crate) struct SpillSlot {
    pub(crate) class: u32
}
make_type_idx!(SpillSlotRef, SpillSlot);

/// IR queries that serve as input to allocator. Most expect a slice of values, which may require
/// some preprocessing on the IR to achieve. Note that branch_params should not overlap with operands

pub(crate) trait AllocatorInput {
    fn block_terminator(&self, block: Block) -> BlockTerminator;
    fn block_successors(&self, block: Block) -> &[Block];
    fn block_preds(&self, block: Block) -> &[Block];
    
    fn num_blocks(&self) -> usize;
    fn num_insts(&self, block: Block) -> usize;
    fn block_insts(&self, block: Block) -> &[Inst];

    fn block_params(&self, block: Block) -> &[VReg];
    fn branch_params(&self, block: Block, succ: usize) -> &[VReg];

    fn inst_operands(&self, inst: Inst) -> &[Operand];
    fn inst_int_clobbers(&self, inst: Inst) -> PRegSet;
    fn inst_fp_clobbers(&self, inst: Inst) -> PRegSet;
}

#[derive(Clone, Copy)]
pub(crate) enum OperandLocation {
    Reg(PReg),
    Stack(SpillSlotRef)
}

/// An assignment of where each operand ended up within the instructions in one block
/// Optimized for linear traversal
#[derive(Clone)]
pub(crate) struct BlockAssignment {
    // instruction i's operand j is placed in assignment_flat[indices[i]+j]
    pub(crate) assignment_flat: Vec<OperandLocation>,
    pub(crate) indices: Vec<usize>,
}

impl BlockAssignment {
    pub(super) fn new() -> BlockAssignment {
        BlockAssignment { assignment_flat: vec![], indices: vec![] }
    }

    pub(super) fn add_assignments(&mut self, operand_assigns: impl ExactSizeIterator<Item = OperandLocation>) {
        self.indices.push(self.assignment_flat.len());
        self.assignment_flat.extend(operand_assigns);
    }
}

pub(crate) struct AllocatorOutput {
    pub(crate) spill_slots: IndexVec<SpillSlotRef, SpillSlot>,
    pub(crate) assignments: IndexVec<Block, BlockAssignment>,
    pub(crate) edits: IndexVec<Block, Vec<Edit>>,
}

/// Each register class is split into "preferred" and "nonpreferred" subsets; where possible,
/// the register allocator will try to stick to the "preferred" subset. In practice, this is intended
/// to be a cheap heuristic that guides regalloc to prefer callee-saved registers.
pub(crate) struct MachineEnv {
    int_preferred_regset: PRegSet,
    fp_preferred_regset: PRegSet,

    int_nonpreferred_regset: PRegSet,
    fp_nonpreferred_regset: PRegSet,  
}

pub(crate) trait RegisterAllocator {
    fn allocate(f: &impl AllocatorInput, machine: MachineEnv) -> AllocatorOutput;
}

mod liveness;
// Implementations of the register allocator
pub(crate) mod basic_alloc;

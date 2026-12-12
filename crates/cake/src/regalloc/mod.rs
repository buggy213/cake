//! Register allocator interface. Uses a pull-based approach to query the IR through a set of traits,
//! and a push-based approach to apply edits to the IR at the end, similar to Cranelift's RegAlloc2

use cake_util::{IndexVec, make_type_idx};

use crate::cir::Type;

pub(crate) struct VReg {
    class: u32,
    id: u32
}
pub(crate) struct PReg {
    class: u32,
    id: u32
}

pub(crate) struct ProgramPoint(u32);

/// A regalloc-induced move between one location and another. 
/// Regalloc is guaranteed not to produce memory-to-memory moves
pub(crate) enum Edit {
    RegToStack {
        program_point: u32,
        src: PReg,
        dst: SpillSlotRef
    },
    StackToReg {
        program_point: u32,
        src: SpillSlotRef,
        dst: PReg
    },
    RegToReg {
        program_point: u32,
        src: PReg,
        dst: PReg,
    },
}

pub(crate) struct SpillSlot(Type);
make_type_idx!(SpillSlotRef, SpillSlot);


pub(crate) struct RegisterAllocatorOutput {
    spill_slots: IndexVec<SpillSlotRef, SpillSlot>,
    
}

pub(crate) trait RegisterAllocator {
    fn allocate(&mut self);
}


pub(crate) struct MachineEnv {
    int_preferred_regset: (),
    fp_preferred_regset: (),

    int_nonpreferred_regset: (),
    fp_nonpreferred_regset: (),  
}

// Implementations of the register allocator
pub(crate) mod basic_alloc;

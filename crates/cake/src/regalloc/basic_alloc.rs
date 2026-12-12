//! Basic Register Allocator
//! 
//! This is the pretty much the most basic register allocator possible (local register allocator).
//! For values which are defined in a block and live-out (through dominance, not just block param),
//! they get a dedicated stack slot ("dom-slot"). The value is spilled to the dom-slot just after
//! it's last use in the block.
//! Correspondingly, for values which are live-in to a block, they are loaded from the dom-slot just
//! before their first use.
//! All block parameters also get a dedicated stack slot ("phi-slot").
//! In the predecessor block(s), a value passed as a block param is spilled to the phi-slot just after 
//! it's last use to the phi-slot, and in the successor block they are loaded from the phi-slot
//! just before first use. 
//! 
//! Within a single basic block, it just does linear scan allocation with MIN-based spilling. 
//! No effort is made to coalesce different stack spill slots. 
//! 
//! It is used for testing and to bring up the register allocator interface

use cake_util::IndexVec;
use rustc_hash::FxHashMap;

use crate::regalloc::{
    AllocatorInput, AllocatorOutput, Block, Inst, RegisterAllocator, SpillSlotRef, VReg
};

struct BasicAllocator {
    phi_slots: IndexVec<Block, Vec<SpillSlotRef>>,
    dom_slots: FxHashMap<VReg, SpillSlotRef>
}

impl RegisterAllocator for BasicAllocator {
    fn allocate(f: &impl AllocatorInput) -> AllocatorOutput {
        todo!()
    }
}
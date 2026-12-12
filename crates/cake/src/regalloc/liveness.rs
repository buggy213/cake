//! Liveness calculation for register allocator
//! 
//! Uses the textbook dataflow-based algorithm

use cake_util::IndexVec;

use crate::regalloc::{Block, VReg};


struct Liveness {
    live_ins: IndexVec<Block, Vec<VReg>>,
    live_outs: IndexVec<Block, Vec<VReg>>,
}
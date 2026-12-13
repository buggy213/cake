//! Liveness calculation for register allocator
//! 
//! Uses the textbook dataflow-based algorithm to compute liveness

use std::collections::VecDeque;

use cake_util::{IndexVec, index_vec};
use rustc_hash::FxHashSet;

use crate::regalloc::{AllocatorInput, Block, OperandKind, VReg};

pub(super) struct Liveness {
    pub(super) live_ins: IndexVec<Block, FxHashSet<VReg>>,
    pub(super) live_outs: IndexVec<Block, FxHashSet<VReg>>,
}

/// Computes the join for liveness analysis (live_out = union of all successor live_in's)
fn liveness_join(f: &impl AllocatorInput, liveness: &mut Liveness, block: Block) {
    let live_out = &mut liveness.live_outs[block];
    for &succ in f.block_successors(block) {
        let succ_live_in = &liveness.live_ins[succ];
        live_out.extend(succ_live_in);
    }
}

/// Computes the transfer function for liveness analysis (use = live, def = kill)
/// Block params are defs at the start of the block
fn liveness_transfer(f: &impl AllocatorInput, liveness: &mut Liveness, block: Block) {
    let live_in = &mut liveness.live_ins[block];
    let live_out = &liveness.live_outs[block];
    live_in.extend(live_out);

    let block_insts = f.block_insts(block);
    for &inst in block_insts.iter().rev() {
        let inst_operands = f.inst_operands(inst);
        for operand in inst_operands {
            match operand.kind {
                OperandKind::Use => {
                    live_in.insert(operand.vreg);
                },
                OperandKind::Def => {
                    live_in.remove(&operand.vreg);
                },
            }
        }
    }

    let block_params = f.block_params(block);
    for &bp in block_params {
        live_in.remove(&bp);
    }
}

pub(super) fn compute_liveness(f: &impl AllocatorInput) -> Liveness {
    let mut liveness = Liveness {
        live_ins: index_vec![Default::default(); f.num_blocks()],
        live_outs: index_vec![Default::default(); f.num_blocks()]
    };
    
    let mut on_worklist: IndexVec<Block, bool> = index_vec![true; f.num_blocks()];
    let mut worklist: VecDeque<Block> = Block::iter(&on_worklist).collect();
    
    while !worklist.is_empty() {
        let block = worklist.pop_front().unwrap();
        on_worklist[block] = false;

        let initial_size = liveness.live_ins[block].len();

        liveness_join(f, &mut liveness, block);
        liveness_transfer(f, &mut liveness, block);

        let changed = liveness.live_ins[block].len() != initial_size;
        if changed {
            for &pred in f.block_preds(block) {
                if !on_worklist[pred] {
                    worklist.push_back(pred);
                    on_worklist[pred] = true;
                }
            }
        }
    }

    liveness
}
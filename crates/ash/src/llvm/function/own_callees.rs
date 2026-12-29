//! Loop callees in a private-module promotion.
//!
//! A function promoted into a module of its own leaves every callee a
//! declaration bound to code the host already holds, so a call its loop still
//! makes after AIR's inliner survives as a call. The shared module avoids
//! that by lowering the callee beside the root, and it is the one path whose
//! cost grows with everything promoted so far.
//!
//! This lowers the direct callees of the root's loops into the private module
//! instead, as internal copies the middle end can inline and then drop. A copy
//! it keeps is not exported, so the engine cannot hand it back by name and the
//! jit map never takes it for the function it copies. The count and the size
//! are capped; anything over a cap stays a declaration.
//! Under hot reload the copies would freeze bodies a reload replaces, so
//! nothing is lowered there.
//! `ASH_OWN_MODULE_CALLEES=0` leaves every callee a declaration; safe to run
//! with.

use anyhow::Result;
use inkwell::module::Linkage;

use super::{FuncPtr, JITModule};
use crate::opcodes::Opcode;
use crate::types::HLFunction;

/// Callees lowered beside one root.
const MAX_CALLEES: usize = 8;
/// Ops in one lowered callee.
const MAX_CALLEE_OPS: usize = 600;
/// Ops across every callee lowered beside one root.
const MAX_TOTAL_OPS: usize = 2000;

/// Whether the body holds a try/catch, which the middle end must not inline
/// or reshape (`shield_trap_functions_in`).
pub(super) fn body_has_trap(f: &HLFunction) -> bool {
    match f.air_body() {
        Some(air) => air.has_trap,
        None => f
            .ops()
            .iter()
            .any(|op| matches!(op, Opcode::Trap { .. } | Opcode::EndTrap { .. })),
    }
}

pub(super) fn enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var("ASH_OWN_MODULE_CALLEES").map_or(true, |v| v != "0"))
}

impl<'ctx> JITModule<'ctx> {
    /// Drop from the queue the callees `root` calls only outside its loops.
    /// An entry that lowers one makes it a candidate for inlining into code
    /// that runs once per call, and what stays a declaration is a slot call.
    pub(super) fn leave_cold_entry_callees(&mut self, root: usize) {
        if self.hot_reload || !enabled() || self.pending_compilations.is_empty() {
            return;
        }
        let bytecode = std::sync::Arc::clone(&self.bytecode);
        let Some(FuncPtr::Fun(root_slot)) = self.findexes.get(&root).cloned() else {
            return;
        };
        let cold: std::collections::HashSet<usize> = crate::llvm::air::outside_loop_callees(
            &bytecode,
            &bytecode.functions[root_slot],
            false,
        )
        .into_iter()
        .collect();
        let before = self.pending_compilations.len();
        self.pending_compilations.retain(|i| !cold.contains(i));
        if Self::bundle_log() && self.pending_compilations.len() < before {
            eprintln!(
                "[tier] entry of {root} leaves {} callee(s) outside its loops as calls",
                before - self.pending_compilations.len()
            );
        }
    }

    /// Lower the bodies of `root`'s loop callees into the module being built.
    ///
    /// Each copy is renamed for this module and made internal, so it cannot
    /// answer a by-name lookup for the function it copies, and a copy the
    /// middle end inlines everywhere is dropped instead of emitted. Returns
    /// how many were lowered.
    pub(super) fn lower_loop_callees(&mut self, root: usize, modname: &str) -> Result<usize> {
        if self.hot_reload || !enabled() {
            return Ok(0);
        }
        let bytecode = std::sync::Arc::clone(&self.bytecode);
        let Some(FuncPtr::Fun(root_slot)) = self.findexes.get(&root).cloned() else {
            return Ok(0);
        };
        let wanted =
            crate::llvm::air::loop_callees(&bytecode, &bytecode.functions[root_slot], false);

        let log = Self::bundle_log();
        let mut lowered = Vec::new();
        let mut total_ops = 0usize;
        for callee in wanted {
            if lowered.len() == MAX_CALLEES {
                break;
            }
            let Some(FuncPtr::Fun(slot)) = self.findexes.get(&callee).cloned() else {
                continue;
            };
            let raw = &bytecode.functions[slot];
            let ops = raw.op_count();
            let shape = raw.shape(&bytecode.types);
            if ops > MAX_CALLEE_OPS
                || total_ops + ops > MAX_TOTAL_OPS
                || shape.jit_unsupported
                || body_has_trap(raw)
            {
                continue;
            }
            // Only a callee the root's lowering declared: one it did not
            // reach has nothing in this module to define.
            let Some(&decl) = self.func_cache.get(&callee) else {
                continue;
            };
            if decl.count_basic_blocks() != 0 {
                continue;
            }
            if let Err(e) = self.compile_function(callee) {
                // AIR refusing a callee happens before any IR is built, so
                // the declaration is untouched and the call stays a call. A
                // body that failed part way is not recoverable.
                if decl.count_basic_blocks() != 0 {
                    return Err(e);
                }
                if log {
                    eprintln!("[tier] findex={root} callee {callee} left a call: {e:#}");
                }
                continue;
            }
            if log {
                eprintln!("[tier] lower findex={callee} (beside {root}, private module)");
            }
            total_ops += ops;
            crate::llvm::air::note_lowered_callee(callee);
            decl.as_global_value()
                .set_name(&format!("{modname}$callee{callee}"));
            decl.set_linkage(Linkage::Internal);
            lowered.push(callee);
        }
        crate::profile::count("own-module callee bodies", lowered.len() as u64);
        Ok(lowered.len())
    }
}

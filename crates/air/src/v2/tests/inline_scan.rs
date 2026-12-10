//! The inliner's scan over a caller: each call site is judged once per run, and every site it can take
//! is taken, including the ones that an earlier inline moved into a new block.

use super::*;
use std::cell::RefCell;

/// A module that records which callees the inliner asked about.
struct Asked {
    tables: ModuleTables,
    /// Callees reported as far over any budget by opcode count alone.
    huge: Vec<usize>,
    ops: RefCell<Vec<usize>>,
    bodies: RefCell<Vec<usize>>,
}

impl Asked {
    fn new(tables: ModuleTables, huge: Vec<usize>) -> Self {
        Asked {
            tables,
            huge,
            ops: RefCell::default(),
            bodies: RefCell::default(),
        }
    }
}

impl ModuleInfo for Asked {
    fn native(&self, findex: usize) -> Option<NativeImport> {
        self.tables.native(findex)
    }
    fn is_float(&self, ty: TypeRef) -> bool {
        self.tables.is_float(ty)
    }
    fn callee(&self, findex: usize) -> Option<CalleeBody> {
        self.bodies.borrow_mut().push(findex);
        self.tables.callee(findex)
    }
    fn callee_ops(&self, findex: usize) -> Option<usize> {
        self.ops.borrow_mut().push(findex);
        self.huge.contains(&findex).then_some(1 << 20)
    }
}

fn asked(log: &RefCell<Vec<usize>>, findex: usize) -> usize {
    log.borrow().iter().filter(|&&n| n == findex).count()
}

fn call_targets(f: &Function) -> Vec<usize> {
    f.blocks
        .iter()
        .flat_map(|b| b.instrs.iter())
        .filter_map(|i| match i {
            Instr::Call { fun, .. } => Some(*fun),
            _ => None,
        })
        .collect()
}

/// A call to 8 followed by three calls to 7, in one block.
fn caller() -> (Vec<Opcode>, Vec<TypeRef>) {
    let call = |dst, fun, arg| Opcode::Call1 {
        dst: Reg(dst),
        fun: RefFun(fun),
        arg0: Reg(arg),
    };
    (
        vec![
            call(1, 8, 0),
            call(2, 7, 1),
            call(3, 7, 2),
            call(4, 7, 3),
            Opcode::Ret { ret: Reg(4) },
        ],
        vec![t(0); 5],
    )
}

#[test]
fn a_refused_site_is_judged_once_per_run() {
    let (ops, tys) = caller();
    let info = Asked::new(bodies(&[(7, fix_callee_inner())]), vec![8]);
    let mut f = lower(&ops, &tys).expect("lower");
    let stats = run_pass(&mut f, &Inlining::new(&info), PassOptions::default());
    assert_eq!(stats.inlined, 3, "{}", f.dump());
    assert_eq!(call_targets(&f), vec![8], "{}", f.dump());
    assert_eq!(
        asked(&info.ops, 8),
        1,
        "the call to 8 sits before every inline and is refused each time"
    );
    assert_eq!(asked(&info.bodies, 7), 1, "one body serves all three sites");
}

#[test]
fn sites_after_a_split_block_are_still_taken() {
    // Each inline moves the rest of the block into a new block at the end of the function.
    let (ops, tys) = caller();
    let info = bodies(&[(7, fix_callee_inner()), (8, fix_callee_inner())]);
    let mut f = lower(&ops, &tys).expect("lower");
    let stats = run_pass(&mut f, &Inlining::new(&info), PassOptions::default());
    assert_eq!(stats.inlined, 4, "{}", f.dump());
    assert!(call_targets(&f).is_empty(), "{}", f.dump());
}

#[test]
fn the_body_cache_serves_a_second_run() {
    let (ops, tys) = caller();
    let info = Asked::new(bodies(&[(7, fix_callee_inner())]), vec![8]);
    let pass = Inlining::new(&info);
    let mut f = lower(&ops, &tys).expect("lower");
    run_pass(&mut f, &pass, PassOptions::default());
    let again = run_pass(&mut f, &pass, PassOptions::default());
    assert_eq!(again.inlined, 0, "{}", f.dump());
    assert_eq!(asked(&info.bodies, 7), 1);
}

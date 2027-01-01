//! Differential tests: the slot array against the layout it replaced (`bytes_reference`). Both
//! tables see the same operations and must agree on every result, on the size, and on the order
//! of keys and values, which is the order a Haxe program sees.

use super::bytes_reference as old;
use super::hb_tests::{boxed, utf16};
use super::hi64_tests::Mutator;
use super::*;
use crate::hl::{hl_hb_map, vdynamic};

struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }

    fn below(&mut self, n: usize) -> usize {
        (self.next() % n as u64) as usize
    }
}

unsafe fn value(d: *mut vdynamic) -> Option<i32> {
    unsafe {
        if d.is_null() {
            None
        } else {
            Some((*d).v.i)
        }
    }
}

unsafe fn text(mut p: *const u16) -> Vec<u16> {
    unsafe {
        let mut out = Vec::new();
        while *p != 0 {
            out.push(*p);
            p = p.add(1);
        }
        out
    }
}

/// Both tables hold the same entries and list them in the same order.
unsafe fn assert_same(new: *mut hl_hb_map, reference: *mut hl_hb_map, context: &str) {
    unsafe {
        assert_eq!(hlp_hbsize(new), old::ref_size(reference), "{context}: size");
        let (new_keys, old_keys) = (hlp_hbkeys(new), old::ref_keys(reference));
        let (new_values, old_values) = (hlp_hbvalues(new), old::ref_values(reference));
        let n = (*new_keys).size as usize;
        assert_eq!(n, (*old_keys).size as usize, "{context}: key count");
        for i in 0..n {
            let a = *crate::types::hl_aptr::<*const u16>(new_keys).add(i);
            let b = *crate::types::hl_aptr::<*const u16>(old_keys).add(i);
            assert_eq!(text(a), text(b), "{context}: key {i}");
            let a = *crate::types::hl_aptr::<*mut vdynamic>(new_values).add(i);
            let b = *crate::types::hl_aptr::<*mut vdynamic>(old_values).add(i);
            assert_eq!(value(a), value(b), "{context}: value {i}");
        }
    }
}

/// `ops` random operations over `universe` keys, compared after every `check_every`.
unsafe fn run(seed: u64, universe: usize, ops: usize, check_every: usize) {
    unsafe {
        let _gc = Mutator::enter();
        let mut keys: Vec<Vec<u16>> = (0..universe)
            .map(|i| utf16(&format!("k{i}-{}", "ab".repeat(i % 9))))
            .collect();
        let (new, reference) = (hlp_hballoc(), old::ref_alloc());
        let mut rng = Rng(seed | 1);
        for step in 0..ops {
            let key = keys[rng.below(universe)].as_mut_ptr() as *mut hl::uchar;
            match rng.below(100) {
                0..=39 => {
                    // The counting idiom: read a key, then write the same key.
                    assert_eq!(
                        value(hlp_hbget(new, key)),
                        value(old::ref_get(reference, key)),
                        "step {step}: get"
                    );
                    let d = boxed(step as i32);
                    hlp_hbset(new, key, d);
                    old::ref_set(reference, key, d);
                }
                40..=59 => {
                    let d = boxed(step as i32);
                    hlp_hbset(new, key, d);
                    old::ref_set(reference, key, d);
                }
                60..=74 => assert_eq!(
                    value(hlp_hbget(new, key)),
                    value(old::ref_get(reference, key)),
                    "step {step}: get"
                ),
                75..=84 => assert_eq!(
                    hlp_hbexists(new, key),
                    old::ref_exists(reference, key),
                    "step {step}: exists"
                ),
                85..=98 => assert_eq!(
                    hlp_hbremove(new, key),
                    old::ref_remove(reference, key),
                    "step {step}: remove"
                ),
                _ => {
                    if rng.below(20) == 0 {
                        hlp_hbclear(new);
                        old::ref_clear(reference);
                    }
                }
            }
            if step % check_every == 0 {
                assert_same(new, reference, &format!("seed {seed} step {step}"));
            }
        }
        assert_same(new, reference, &format!("seed {seed} end"));
    }
}

/// A collection at every allocation, in a process of its own: a resize must keep each array
/// it has just stored reachable through the header, and the other tests' heaps must not be
/// able to hide a missing barrier. Quarantine never reuses a block, so it is dropped for the
/// child: with a collection per allocation it would exhaust the heap.
#[test]
fn a_collection_at_every_allocation_leaves_both_tables_in_agreement() {
    let status = std::process::Command::new(std::env::current_exe().unwrap())
        .args([
            "--exact",
            "maps::bytes_diff_tests::a_small_key_set_with_removals_agrees_with_the_old_layout",
            "--test-threads=1",
        ])
        .env("ASH_GC_STRESS", "1")
        .env_remove("ASH_GC_QUARANTINE")
        .status()
        .expect("re-run the test binary");
    assert!(status.success(), "child test process failed: {status}");
}

#[test]
fn inserting_keys_one_by_one_lists_them_in_the_old_order_at_every_size() {
    let _gc = Mutator::enter();
    unsafe {
        let mut keys: Vec<Vec<u16>> = (0..700).map(|i| utf16(&format!("key{i}"))).collect();
        let (new, reference) = (hlp_hballoc(), old::ref_alloc());
        for (i, key) in keys.iter_mut().enumerate() {
            let d = boxed(i as i32);
            hlp_hbset(new, key.as_mut_ptr() as *mut hl::uchar, d);
            old::ref_set(reference, key.as_mut_ptr() as *mut hl::uchar, d);
            assert_same(new, reference, &format!("after {} keys", i + 1));
        }
    }
}

#[test]
fn a_small_key_set_with_removals_agrees_with_the_old_layout() {
    for seed in 1..=4 {
        unsafe { run(seed, 24, 20_000, 1) };
    }
}

#[test]
fn a_key_set_that_crosses_the_index_width_agrees_with_the_old_layout() {
    for seed in 1..=3 {
        unsafe { run(seed, 300, 30_000, 25) };
    }
}

#[test]
fn a_large_key_set_that_grows_through_every_resize_agrees_with_the_old_layout() {
    for seed in 1..=2 {
        unsafe { run(seed, 5_000, 60_000, 500) };
    }
}

/// How the random sets reach the table that may hold its values unboxed.
#[derive(Clone, Copy)]
enum Sets {
    /// `hlp_hbset_i32`.
    Typed,
    /// Typed, boxed, and now and then null, which turns an unboxed map into a boxed one.
    Mixed,
}

/// Both tables hold the same entries and list them in the same order.
unsafe fn assert_twins(typed: *mut hl_hb_map, plain: *mut hl_hb_map, context: &str) {
    unsafe {
        assert_eq!(hlp_hbsize(typed), hlp_hbsize(plain), "{context}: size");
        let (typed_keys, plain_keys) = (hlp_hbkeys(typed), hlp_hbkeys(plain));
        let (typed_values, plain_values) = (hlp_hbvalues(typed), hlp_hbvalues(plain));
        let n = (*typed_keys).size as usize;
        assert_eq!(n, (*plain_keys).size as usize, "{context}: key count");
        for i in 0..n {
            let a = *crate::types::hl_aptr::<*const u16>(typed_keys).add(i);
            let b = *crate::types::hl_aptr::<*const u16>(plain_keys).add(i);
            assert_eq!(text(a), text(b), "{context}: key {i}");
            let a = *crate::types::hl_aptr::<*mut vdynamic>(typed_values).add(i);
            let b = *crate::types::hl_aptr::<*mut vdynamic>(plain_values).add(i);
            assert_eq!(value(a), value(b), "{context}: value {i}");
        }
    }
}

/// `ops` random operations on a table that takes typed sets and on one that only ever takes
/// boxes, which is the layout the old-layout tests above already hold to HashLink's order.
unsafe fn run_twins(seed: u64, universe: usize, ops: usize, check_every: usize, sets: Sets) {
    unsafe {
        let _gc = Mutator::enter();
        let mut keys: Vec<Vec<u16>> = (0..universe)
            .map(|i| utf16(&format!("k{i}-{}", "ab".repeat(i % 9))))
            .collect();
        let (typed, plain) = (hlp_hballoc(), hlp_hballoc());
        let mut rng = Rng(seed | 1);
        for step in 0..ops {
            let key = keys[rng.below(universe)].as_mut_ptr() as *mut hl::uchar;
            match rng.below(100) {
                0..=59 => {
                    // The counting idiom reads a key and then writes it.
                    if rng.below(3) == 0 {
                        assert_eq!(
                            value(hlp_hbget(typed, key)),
                            value(hlp_hbget(plain, key)),
                            "step {step}: get"
                        );
                    }
                    let v = step as i32;
                    let pick = match sets {
                        Sets::Typed => 0,
                        Sets::Mixed => rng.below(100),
                    };
                    match pick {
                        0..=69 => hlp_hbset_i32(typed, key, v),
                        70..=96 => hlp_hbset(typed, key, boxed(v)),
                        _ => {
                            hlp_hbset(typed, key, std::ptr::null_mut());
                            hlp_hbset(plain, key, std::ptr::null_mut());
                            continue;
                        }
                    }
                    hlp_hbset(plain, key, boxed(v));
                }
                60..=74 => assert_eq!(
                    value(hlp_hbget(typed, key)),
                    value(hlp_hbget(plain, key)),
                    "step {step}: get"
                ),
                75..=84 => assert_eq!(
                    hlp_hbexists(typed, key),
                    hlp_hbexists(plain, key),
                    "step {step}: exists"
                ),
                85..=98 => assert_eq!(
                    hlp_hbremove(typed, key),
                    hlp_hbremove(plain, key),
                    "step {step}: remove"
                ),
                _ => {
                    if rng.below(20) == 0 {
                        hlp_hbclear(typed);
                        hlp_hbclear(plain);
                    }
                }
            }
            if step % check_every == 0 {
                assert_twins(typed, plain, &format!("seed {seed} step {step}"));
            }
        }
        assert_twins(typed, plain, &format!("seed {seed} end"));
    }
}

#[test]
fn typed_sets_on_a_small_key_set_list_as_boxed_sets_do() {
    for seed in 1..=4 {
        unsafe { run_twins(seed, 24, 20_000, 250, Sets::Typed) };
    }
}

#[test]
fn typed_sets_that_cross_the_index_width_list_as_boxed_sets_do() {
    for seed in 1..=3 {
        unsafe { run_twins(seed, 300, 30_000, 250, Sets::Typed) };
    }
}

#[test]
fn typed_sets_that_grow_through_every_resize_list_as_boxed_sets_do() {
    for seed in 1..=2 {
        unsafe { run_twins(seed, 5_000, 60_000, 500, Sets::Typed) };
    }
}

#[test]
fn typed_boxed_and_null_sets_mixed_list_as_boxed_sets_do() {
    for seed in 1..=4 {
        unsafe { run_twins(seed, 24, 20_000, 250, Sets::Mixed) };
        unsafe { run_twins(seed, 300, 30_000, 250, Sets::Mixed) };
    }
}

#[test]
fn typed_keys_inserted_one_by_one_list_as_boxed_keys_do_at_the_sizes_that_resize() {
    let _gc = Mutator::enter();
    unsafe {
        let mut keys: Vec<Vec<u16>> = (0..700).map(|i| utf16(&format!("key{i}"))).collect();
        let (typed, plain) = (hlp_hballoc(), hlp_hballoc());
        let checked = [
            1, 2, 3, 4, 5, 7, 8, 16, 32, 64, 127, 128, 129, 130, 255, 256, 257, 700,
        ];
        for (i, key) in keys.iter_mut().enumerate() {
            let key = key.as_mut_ptr() as *mut hl::uchar;
            hlp_hbset_i32(typed, key, i as i32);
            hlp_hbset(plain, key, boxed(i as i32));
            if checked.contains(&(i + 1)) {
                assert_twins(typed, plain, &format!("after {} keys", i + 1));
            }
        }
    }
}

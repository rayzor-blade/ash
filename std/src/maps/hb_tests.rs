//! The get-then-set memo of `hlp_hbget` and `hlp_hbset`: a set that follows a hit on the same
//! map and key pointer reuses the slot, and every case where the slot no longer belongs to the
//! key falls back to the full probe.

use super::hi64_tests::Mutator;
use super::*;
use crate::hl::{hl_hb_map, vdynamic};

pub(super) fn utf16(s: &str) -> Vec<u16> {
    s.encode_utf16().chain(Some(0)).collect()
}

pub(super) unsafe fn boxed(v: i32) -> *mut vdynamic {
    unsafe {
        let mut raw = v;
        let d =
            crate::cast::hlp_make_dyn(&mut raw as *mut i32 as *mut c_void, crate::types::hlt_i32());
        assert!(!d.is_null(), "hlp_make_dyn returned null for {v}");
        d
    }
}

unsafe fn put(m: *mut hl_hb_map, key: &mut [u16], v: i32) {
    unsafe { hlp_hbset(m, key.as_mut_ptr() as *mut hl::uchar, boxed(v)) }
}

unsafe fn get(m: *mut hl_hb_map, key: &mut [u16]) -> Option<i32> {
    unsafe {
        let d = hlp_hbget(m, key.as_mut_ptr() as *mut hl::uchar);
        if d.is_null() {
            None
        } else {
            Some((*d).v.i)
        }
    }
}

#[test]
fn a_set_after_a_get_of_an_equal_key_updates_the_entry() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut stored = utf16("GGTA");
        let mut probe = utf16("GGTA");
        put(m, &mut stored, 1);
        assert_eq!(get(m, &mut probe), Some(1));
        put(m, &mut probe, 2);
        assert_eq!(get(m, &mut stored), Some(2));
        assert_eq!(hlp_hbsize(m), 1);
    }
}

#[test]
fn a_set_after_a_get_of_a_removed_key_inserts_it_again() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut key = utf16("AC");
        put(m, &mut key, 1);
        assert_eq!(get(m, &mut key), Some(1));
        assert!(hlp_hbremove(m, key.as_mut_ptr() as *mut hl::uchar));
        put(m, &mut key, 3);
        assert_eq!(get(m, &mut key), Some(3));
        assert_eq!(hlp_hbsize(m), 1);
    }
}

#[test]
fn the_memo_does_not_carry_a_hit_to_another_map() {
    let _gc = Mutator::enter();
    unsafe {
        let (a, b) = (hlp_hballoc(), hlp_hballoc());
        let mut key = utf16("T");
        put(a, &mut key, 1);
        assert_eq!(get(a, &mut key), Some(1));
        put(b, &mut key, 5);
        assert_eq!(get(a, &mut key), Some(1));
        assert_eq!(get(b, &mut key), Some(5));
        assert_eq!((hlp_hbsize(a), hlp_hbsize(b)), (1, 1));
    }
}

#[test]
fn the_memo_survives_a_resize_of_the_map() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut key = utf16("first");
        put(m, &mut key, 1);
        assert_eq!(get(m, &mut key), Some(1));
        let mut others: Vec<Vec<u16>> = (0..300).map(|i| utf16(&format!("k{i}"))).collect();
        for (i, k) in others.iter_mut().enumerate() {
            put(m, k, i as i32);
        }
        put(m, &mut key, 9);
        assert_eq!(get(m, &mut key), Some(9));
        assert_eq!(hlp_hbsize(m), 301);
        for (i, k) in others.iter_mut().enumerate() {
            assert_eq!(get(m, k), Some(i as i32));
        }
    }
}

#[test]
fn a_key_buffer_that_changes_after_the_get_does_not_match_the_old_entry() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut stored = utf16("aa");
        let mut probe = utf16("aa");
        put(m, &mut stored, 1);
        assert_eq!(get(m, &mut probe), Some(1));
        probe[0] = 'b' as u16;
        probe[1] = 'b' as u16;
        put(m, &mut probe, 2);
        assert_eq!(get(m, &mut stored), Some(1));
        assert_eq!(get(m, &mut probe), Some(2));
        assert_eq!(hlp_hbsize(m), 2);
    }
}

#[test]
fn a_set_after_a_missed_get_inserts() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut key = utf16("missing");
        assert_eq!(get(m, &mut key), None);
        put(m, &mut key, 4);
        assert_eq!(get(m, &mut key), Some(4));
        assert_eq!(hlp_hbsize(m), 1);
    }
}

/// Whether this target keeps integers unboxed.
const RAW_EXPECTED: bool = cfg!(target_pointer_width = "64");

unsafe fn put_int(m: *mut hl_hb_map, key: &mut [u16], v: i32) {
    unsafe { hlp_hbset_i32(m, key.as_mut_ptr() as *mut hl::uchar, v) }
}

unsafe fn get_int(m: *mut hl_hb_map, key: &mut [u16]) -> Option<i32> {
    unsafe {
        let mut out = 0;
        hlp_hbget_i32(m, key.as_mut_ptr() as *mut hl::uchar, &mut out).then_some(out)
    }
}

unsafe fn values_of(m: *mut hl_hb_map) -> Vec<Option<i32>> {
    unsafe {
        let a = hlp_hbvalues(m);
        let at = crate::types::hl_aptr::<*mut vdynamic>(a);
        (0..(*a).size as usize)
            .map(|i| {
                let d = *at.add(i);
                (!d.is_null()).then(|| (*d).v.i)
            })
            .collect()
    }
}

fn keys(n: usize) -> Vec<Vec<u16>> {
    (0..n).map(|i| utf16(&format!("key{i}"))).collect()
}

fn payload(i: usize) -> i32 {
    (i as i32).wrapping_mul(7919).wrapping_sub(100_000)
}

#[test]
fn integers_set_unboxed_read_back_through_every_reader() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut ks = keys(400);
        for (i, k) in ks.iter_mut().enumerate() {
            put_int(m, k, payload(i));
        }
        assert_eq!(bytes::is_raw(m), RAW_EXPECTED);
        assert_eq!(hlp_hbsize(m), 400);
        for (i, k) in ks.iter_mut().enumerate() {
            assert_eq!(get_int(m, k), Some(payload(i)));
            assert_eq!(get(m, k), Some(payload(i)));
            assert!(hlp_hbexists(m, k.as_mut_ptr() as *mut hl::uchar));
        }
        assert_eq!(values_of(m).len(), 400);
        for (i, k) in ks.iter_mut().enumerate().filter(|(i, _)| i % 2 == 0) {
            assert!(hlp_hbremove(m, k.as_mut_ptr() as *mut hl::uchar));
            assert_eq!(get_int(m, k), None);
            assert_eq!(get(m, k), None, "key {i}");
        }
        for (i, k) in ks.iter_mut().enumerate().filter(|(i, _)| i % 2 == 1) {
            assert_eq!(get_int(m, k), Some(payload(i)));
        }
        assert_eq!(hlp_hbsize(m), 200);
    }
}

#[test]
fn the_extremes_of_an_int_survive_the_unboxed_word() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut ks = keys(5);
        let extremes = [i32::MIN, -1, 0, 1, i32::MAX];
        for (k, v) in ks.iter_mut().zip(extremes) {
            put_int(m, k, v);
        }
        for (k, v) in ks.iter_mut().zip(extremes) {
            assert_eq!(get_int(m, k), Some(v));
            assert_eq!(get(m, k), Some(v));
        }
    }
}

#[test]
fn a_box_of_an_integer_set_into_an_unboxed_map_stays_unboxed() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut key = utf16("k");
        put_int(m, &mut key, 1);
        put(m, &mut key, 2);
        assert_eq!(bytes::is_raw(m), RAW_EXPECTED);
        assert_eq!(get_int(m, &mut key), Some(2));
        assert_eq!(hlp_hbsize(m), 1);
    }
}

#[test]
fn a_value_that_is_not_an_integer_boxes_the_whole_map() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut ks = keys(60);
        for (i, k) in ks.iter_mut().enumerate() {
            put_int(m, k, payload(i));
        }
        let mut odd = utf16("odd");
        hlp_hbset(m, odd.as_mut_ptr() as *mut hl::uchar, ptr::null_mut());
        assert!(!bytes::is_raw(m));
        assert_eq!(hlp_hbsize(m), 61);
        assert_eq!(get(m, &mut odd), None);
        assert!(hlp_hbexists(m, odd.as_mut_ptr() as *mut hl::uchar));
        for (i, k) in ks.iter_mut().enumerate() {
            assert_eq!(get(m, k), Some(payload(i)));
            assert_eq!(get_int(m, k), Some(payload(i)));
        }
        // the map stays boxed while it holds entries
        put_int(m, &mut ks[0], 5);
        assert!(!bytes::is_raw(m));
        assert_eq!(get_int(m, &mut ks[0]), Some(5));

        let m = hlp_hballoc();
        put_int(m, &mut ks[0], 1);
        let mut f = 1.5f64;
        let d =
            crate::cast::hlp_make_dyn(&mut f as *mut f64 as *mut c_void, crate::types::hlt_f64());
        hlp_hbset(m, ks[1].as_mut_ptr() as *mut hl::uchar, d);
        assert!(!bytes::is_raw(m));
        assert_eq!(get_int(m, &mut ks[0]), Some(1));
        assert_eq!(hlp_hbget(m, ks[1].as_mut_ptr() as *mut hl::uchar), d);
    }
}

#[test]
fn a_map_that_holds_boxes_keeps_them_for_integers() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut key = utf16("k");
        put(m, &mut key, 1);
        put_int(m, &mut key, 2);
        assert!(!bytes::is_raw(m));
        assert_eq!(get(m, &mut key), Some(2));
        assert_eq!(get_int(m, &mut key), Some(2));
    }
}

#[test]
fn a_map_with_no_entries_takes_integers_unboxed() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut ks = keys(3);
        for k in ks.iter_mut() {
            put(m, k, 1);
        }
        for k in ks.iter_mut() {
            assert!(hlp_hbremove(m, k.as_mut_ptr() as *mut hl::uchar));
        }
        assert!(!bytes::is_raw(m));
        put_int(m, &mut ks[0], 9);
        assert_eq!(bytes::is_raw(m), RAW_EXPECTED);
        assert_eq!(get_int(m, &mut ks[0]), Some(9));

        hlp_hbclear(m);
        assert!(!bytes::is_raw(m));
        assert_eq!(get_int(m, &mut ks[0]), None);
        put(m, &mut ks[1], 4);
        assert_eq!(get(m, &mut ks[1]), Some(4));
    }
}

#[test]
fn unboxed_values_survive_collections_and_the_boxing_of_the_map() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hballoc();
        let mut ks = keys(3000);
        for (i, k) in ks.iter_mut().enumerate() {
            put_int(m, k, payload(i));
        }
        for round in 0..200_000 {
            std::hint::black_box(boxed(round));
        }
        crate::gc::hlp_gc_major();
        crate::gc::hlp_gc_major();
        for (i, k) in ks.iter_mut().enumerate() {
            assert_eq!(get_int(m, k), Some(payload(i)), "key {i} after collecting");
        }
        let mut odd = utf16("odd");
        hlp_hbset(m, odd.as_mut_ptr() as *mut hl::uchar, ptr::null_mut());
        for round in 0..200_000 {
            std::hint::black_box(boxed(round));
        }
        crate::gc::hlp_gc_major();
        crate::gc::hlp_gc_major();
        for (i, k) in ks.iter_mut().enumerate() {
            assert_eq!(get(m, k), Some(payload(i)), "key {i} after boxing");
        }
    }
}

/// Every operation of a random run goes to the table and to a plain Rust map; the readers
/// are checked against the model as they go and the whole table at the end of each round.
/// `typed` sets use `hlp_hbset_i32`; the rest box, and a few set null.
unsafe fn run_model(seed: u64, universe: usize, ops: usize, typed: bool) {
    use std::collections::HashMap;
    unsafe {
        let _gc = Mutator::enter();
        let mut ks = keys(universe);
        let mut model: HashMap<usize, Option<i32>> = HashMap::new();
        let m = hlp_hballoc();
        let mut state = seed | 1;
        let mut next = || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        for step in 0..ops {
            let i = (next() % universe as u64) as usize;
            let k = ks[i].as_mut_ptr() as *mut hl::uchar;
            match next() % 100 {
                0..=44 => {
                    let v = step as i32 - 1000;
                    if typed && next() % 8 != 0 {
                        hlp_hbset_i32(m, k, v);
                    } else {
                        hlp_hbset(m, k, boxed(v));
                    }
                    model.insert(i, Some(v));
                }
                45..=47 => {
                    hlp_hbset(m, k, ptr::null_mut());
                    model.insert(i, None);
                }
                48..=69 => {
                    let want = model.get(&i).copied().flatten();
                    assert_eq!(get(m, &mut ks[i]), want, "step {step}: get");
                    assert_eq!(get_int(m, &mut ks[i]), want, "step {step}: get_i32");
                }
                70..=79 => assert_eq!(
                    hlp_hbexists(m, k),
                    model.contains_key(&i),
                    "step {step}: exists"
                ),
                80..=96 => assert_eq!(
                    hlp_hbremove(m, k),
                    model.remove(&i).is_some(),
                    "step {step}: remove"
                ),
                _ => {
                    if next() % 20 == 0 {
                        hlp_hbclear(m);
                        model.clear();
                    }
                }
            }
            assert_eq!(hlp_hbsize(m), model.len() as i32, "step {step}: size");
            if step % 50 == 0 {
                let mut seen: Vec<Option<i32>> = values_of(m);
                let mut want: Vec<Option<i32>> = model.values().copied().collect();
                seen.sort();
                want.sort();
                assert_eq!(seen, want, "step {step}: values");
            }
        }
    }
}

#[test]
fn a_table_agrees_with_a_plain_map_under_typed_and_boxed_sets() {
    for seed in 1..=3 {
        unsafe {
            run_model(seed, 24, 20_000, true);
            run_model(seed, 300, 20_000, true);
            run_model(seed, 24, 20_000, false);
        }
    }
}

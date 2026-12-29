//! An int map whose values are `Int` keeps them unboxed: `hlp_hiset_i32` stores the integer in the
//! slot, and every other reader and writer gives the answer a boxed map would.

use super::hi64_tests::Mutator;
use super::*;
use crate::hl::vdynamic;

const RAW_EXPECTED: bool = bytes::RAW_VALUES;

unsafe fn boxed(v: i32) -> *mut vdynamic {
    unsafe { bytes::box_int(v) }
}

unsafe fn boxed_float(v: f64) -> *mut vdynamic {
    unsafe {
        let mut raw = v;
        crate::cast::hlp_make_dyn(&mut raw as *mut f64 as *mut c_void, crate::types::hlt_f64())
    }
}

unsafe fn is_raw(m: *mut c_void) -> bool {
    unsafe { (*(m as *mut RootedMap)).raw }
}

unsafe fn get(m: *mut c_void, key: i32) -> Option<i32> {
    unsafe {
        let d = hlp_higet(m, key);
        (!d.is_null()).then(|| (*d).v.i)
    }
}

unsafe fn get_int(m: *mut c_void, key: i32) -> Option<i32> {
    unsafe {
        let mut out = 0;
        hlp_higet_i32(m, key, &mut out).then_some(out)
    }
}

unsafe fn values_of(m: *mut c_void) -> Vec<Option<i32>> {
    unsafe {
        let a = hlp_hivalues(m);
        let at = crate::types::hl_aptr::<*mut vdynamic>(a);
        (0..(*a).size as usize)
            .map(|i| {
                let d = *at.add(i);
                (!d.is_null()).then(|| (*d).v.i)
            })
            .collect()
    }
}

unsafe fn keys_of(m: *mut c_void) -> Vec<i32> {
    unsafe {
        let a = hlp_hikeys(m);
        let at = crate::types::hl_aptr::<i32>(a);
        let mut keys: Vec<i32> = (0..(*a).size as usize).map(|i| *at.add(i)).collect();
        keys.sort();
        keys
    }
}

fn key(i: usize) -> i32 {
    (i as i32) * 3 - 200
}

fn payload(i: usize) -> i32 {
    (i as i32).wrapping_mul(7919).wrapping_sub(100_000)
}

#[test]
fn integers_set_unboxed_read_back_through_every_reader() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        for i in 0..400 {
            hlp_hiset_i32(m, key(i), payload(i));
        }
        assert_eq!(is_raw(m), RAW_EXPECTED);
        assert_eq!(hlp_hisize(m), 400);
        for i in 0..400 {
            assert_eq!(get_int(m, key(i)), Some(payload(i)));
            assert_eq!(get(m, key(i)), Some(payload(i)));
            assert!(hlp_hiexists(m, key(i)));
        }
        assert_eq!(get_int(m, 8), None);
        assert_eq!(get(m, 8), None);
        let mut want: Vec<Option<i32>> = (0..400).map(|i| Some(payload(i))).collect();
        let mut seen = values_of(m);
        want.sort();
        seen.sort();
        assert_eq!(seen, want);
        assert_eq!(keys_of(m), (0..400).map(key).collect::<Vec<_>>());
    }
}

#[test]
fn the_extremes_of_an_int_survive_the_unboxed_word() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        let extremes = [i32::MIN, i32::MAX, 0, -1, 1, 0x7fff_0000, i32::MIN + 1];
        for (i, &v) in extremes.iter().enumerate() {
            hlp_hiset_i32(m, i as i32, v);
        }
        for (i, &v) in extremes.iter().enumerate() {
            assert_eq!(get_int(m, i as i32), Some(v));
            assert_eq!(get(m, i as i32), Some(v));
        }
    }
}

#[test]
fn a_box_of_an_integer_set_into_an_unboxed_map_stays_unboxed() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        hlp_hiset_i32(m, 1, 10);
        hlp_hiset(m, 2, boxed(20));
        assert_eq!(is_raw(m), RAW_EXPECTED);
        assert_eq!(get(m, 1), Some(10));
        assert_eq!(get(m, 2), Some(20));
        hlp_hiset(m, 1, boxed(11));
        assert_eq!(get_int(m, 1), Some(11));
    }
}

#[test]
fn a_value_that_is_not_an_integer_boxes_the_whole_map() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        for i in 0..50 {
            hlp_hiset_i32(m, i, payload(i as usize));
        }
        hlp_hiset(m, 100, ptr::null_mut());
        assert!(!is_raw(m));
        for i in 0..50 {
            assert_eq!(get(m, i), Some(payload(i as usize)));
            assert_eq!(get_int(m, i), Some(payload(i as usize)));
        }
        assert_eq!(get(m, 100), None);
        assert!(hlp_hiexists(m, 100));
        hlp_hiset_i32(m, 101, 5);
        assert_eq!(get(m, 101), Some(5));

        let f = hlp_hialloc();
        hlp_hiset_i32(f, 1, 3);
        hlp_hiset(f, 2, boxed_float(2.5));
        assert!(!is_raw(f));
        assert_eq!(get(f, 1), Some(3));
        let mut out = 0;
        assert!(hlp_higet_i32(f, 2, &mut out));
        assert_eq!(out, 2);
    }
}

#[test]
fn a_map_that_holds_boxes_keeps_them_for_integers() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        hlp_hiset(m, 1, boxed(10));
        hlp_hiset_i32(m, 2, 20);
        assert!(!is_raw(m));
        assert_eq!(get(m, 1), Some(10));
        assert_eq!(get_int(m, 2), Some(20));
    }
}

#[test]
fn a_map_with_no_entries_takes_integers_unboxed() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        hlp_hiset(m, 1, boxed(10));
        assert!(!is_raw(m));
        assert!(hlp_hiremove(m, 1));
        hlp_hiset_i32(m, 2, 20);
        assert_eq!(is_raw(m), RAW_EXPECTED);

        hlp_hiclear(m);
        assert!(!is_raw(m));
        assert_eq!(hlp_hisize(m), 0);
        hlp_hiset(m, 3, boxed(30));
        hlp_hiclear(m);
        hlp_hiset_i32(m, 4, 40);
        assert_eq!(is_raw(m), RAW_EXPECTED);
        assert_eq!(get(m, 4), Some(40));
        assert_eq!(get(m, 3), None);
    }
}

#[test]
fn unboxed_values_survive_collections_and_the_boxing_of_the_map() {
    let _gc = Mutator::enter();
    unsafe {
        let m = hlp_hialloc();
        for i in 0..2000 {
            hlp_hiset_i32(m, key(i), payload(i));
        }
        crate::gc::hlp_gc_major();
        for i in 0..2000 {
            assert_eq!(get_int(m, key(i)), Some(payload(i)), "key {i}");
        }
        hlp_hiset(m, 100_000, ptr::null_mut());
        crate::gc::hlp_gc_major();
        for i in 0..2000 {
            assert_eq!(get(m, key(i)), Some(payload(i)), "boxed key {i}");
        }
    }
}

/// Every operation of a random run goes to the map and to a plain Rust map; the readers are
/// checked against the model as they go and the values at the end of each round. `typed` sets use
/// `hlp_hiset_i32`; the rest box, and a few set null.
unsafe fn run_model(seed: u64, universe: usize, ops: usize, typed: bool) {
    use std::collections::HashMap;
    unsafe {
        let _gc = Mutator::enter();
        let mut model: HashMap<i32, Option<i32>> = HashMap::new();
        let m = hlp_hialloc();
        let mut state = seed | 1;
        let mut next = || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state
        };
        for step in 0..ops {
            let k = key((next() % universe as u64) as usize);
            match next() % 100 {
                0..=44 => {
                    let v = step as i32 - 1000;
                    if typed && next() % 8 != 0 {
                        hlp_hiset_i32(m, k, v);
                    } else {
                        hlp_hiset(m, k, boxed(v));
                    }
                    model.insert(k, Some(v));
                }
                45..=47 => {
                    hlp_hiset(m, k, ptr::null_mut());
                    model.insert(k, None);
                }
                48..=69 => {
                    let want = model.get(&k).copied().flatten();
                    assert_eq!(get(m, k), want, "step {step}: get");
                    assert_eq!(get_int(m, k), want, "step {step}: get_i32");
                }
                70..=79 => assert_eq!(
                    hlp_hiexists(m, k),
                    model.contains_key(&k),
                    "step {step}: exists"
                ),
                80..=96 => assert_eq!(
                    hlp_hiremove(m, k),
                    model.remove(&k).is_some(),
                    "step {step}: remove"
                ),
                _ => {
                    if next() % 20 == 0 {
                        hlp_hiclear(m);
                        model.clear();
                    }
                }
            }
            assert_eq!(hlp_hisize(m), model.len() as i32, "step {step}: size");
            if step % 50 == 0 {
                let mut seen = values_of(m);
                let mut want: Vec<Option<i32>> = model.values().copied().collect();
                seen.sort();
                want.sort();
                assert_eq!(seen, want, "step {step}: values");
            }
        }
    }
}

#[test]
fn a_map_agrees_with_a_plain_map_under_typed_and_boxed_sets() {
    for seed in 1..=3 {
        unsafe {
            run_model(seed, 24, 20_000, true);
            run_model(seed, 300, 20_000, true);
            run_model(seed, 300, 20_000, false);
        }
    }
}

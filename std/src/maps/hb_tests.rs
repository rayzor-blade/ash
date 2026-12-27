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

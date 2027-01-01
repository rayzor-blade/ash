//! The BytesMap natives as they were before the slot array, kept as the oracle of the
//! differential tests: separate `entries`, `nexts` and `values` arrays. Nothing outside the tests
//! calls it.

#![allow(dead_code)]

use std::{
    mem,
    os::raw::c_void,
    ptr::{self, NonNull},
};

use super::bytes::{
    hl_freelist_add, hl_freelist_add_range, hl_freelist_get, hl_freelist_init, H_PRIMES,
    H_SIZE_INIT,
};
use crate::hl::{self, hl_hb_map};

fn allocate_map(initial_capacity: usize) -> Option<NonNull<hl::hl_hb_map>> {
    let map_size = mem::size_of::<hl::hl_hb_map>();
    let map_ptr = crate::rt::gc_alloc(map_size)?;

    // Initialize the map struct to zero first
    unsafe {
        std::ptr::write_bytes(map_ptr.as_ptr(), 0, map_size);
        let map = &mut *(map_ptr.as_ptr() as *mut hl::hl_hb_map);

        // When initial_capacity is 0, leave all pointers null.
        // hbset checks values.is_null() and goes to the resize path.
        if initial_capacity > 0 {
            let cells_size = initial_capacity * mem::size_of::<*mut ::std::os::raw::c_void>();
            let nexts_size = initial_capacity * mem::size_of::<*mut ::std::os::raw::c_void>();
            let entries_size = initial_capacity * mem::size_of::<hl::hl_hb_entry>();
            let values_size = initial_capacity * mem::size_of::<hl::hl_hb_value>();

            // Cells, nexts and entries hold only ints; values holds the pointers.
            let cells_ptr = crate::rt::gc_alloc_noptr(cells_size)?;
            let nexts_ptr = crate::rt::gc_alloc_noptr(nexts_size)?;
            let entries_ptr = crate::rt::gc_alloc_noptr(entries_size)?;
            let values_ptr = crate::rt::gc_alloc(values_size)?;

            map.cells = cells_ptr.as_ptr() as *mut c_void;
            map.nexts = nexts_ptr.as_ptr() as *mut c_void;
            map.entries = entries_ptr.as_ptr() as *mut hl::hl_hb_entry;
            map.values = values_ptr.as_ptr() as *mut hl::hl_hb_value;
            map.ncells = initial_capacity as i32;
            map.maxentries = initial_capacity as i32;

            std::ptr::write_bytes(map.cells, 0, cells_size);
            std::ptr::write_bytes(map.nexts, 0, nexts_size);
        }

        map.lfree = hl::hl_free_list {
            buckets: std::ptr::null_mut(),
            head: 0,
            nbuckets: 0,
        };
        map.nentries = 0;
    }

    NonNull::new(map_ptr.as_ptr() as *mut hl::hl_hb_map)
}

mod hl_hb {
    use crate::{obj::hlp_hash_gen, ucs2::ucmp};

    use super::*;

    pub type MKeyType = *mut hl::uchar;

    pub fn hb_filter(key: MKeyType) -> MKeyType {
        key
    }

    pub fn hb_hash(key: MKeyType) -> u32 {
        unsafe { hlp_hash_gen(key, false) as u32 }
    }

    pub trait HbMap {
        fn match_entry(&self, c: usize, hash: u32, key: MKeyType) -> bool;
        fn get_key(&self, c: usize) -> MKeyType;
        fn set_entry(&mut self, c: usize, hash: u32, key: MKeyType);
        fn erase_entry(&mut self, c: usize);
    }

    impl HbMap for *mut hl::hl_hb_map {
        fn match_entry(&self, c: usize, hash: u32, key: MKeyType) -> bool {
            unsafe {
                (**self).entries.add(c).read().hash == hash
                    && ucmp((**self).values.add(c).read().key, key) == 0
            }
        }

        fn get_key(&self, c: usize) -> MKeyType {
            unsafe { (**self).values.add(c).read().key }
        }

        fn set_entry(&mut self, c: usize, hash: u32, key: MKeyType) {
            unsafe {
                (**self).entries.add(c).write(hl::hl_hb_entry { hash });
                (**self).values.add(c).write(hl::hl_hb_value {
                    key,
                    value: std::ptr::null_mut(),
                });
            }
        }

        fn erase_entry(&mut self, c: usize) {
            unsafe {
                (**self).values.add(c).write(hl::hl_hb_value {
                    key: std::ptr::null_mut(),
                    value: std::ptr::null_mut(),
                });
            }
        }
    }
}

const _MLIMIT: i32 = 128;

trait HbMapExt {
    fn m_index(&self, ckey: u32) -> i32;
    fn m_next(&self, ckey: u32) -> i32;
}

impl HbMapExt for *mut hl::hl_hb_map {
    fn m_index(&self, ckey: u32) -> i32 {
        unsafe {
            if (**self).maxentries < _MLIMIT {
                // `i8`, not `c_char`: this array holds signed indices with
                // -1 for end of chain, and `c_char` is UNSIGNED on
                // aarch64-linux (and arm, riscv, powerpc, s390x). There the
                // sentinel reads back as 255, every chain walk finds it
                // non-negative, and `hlp_hbset` loops forever on a cell that
                // does not exist. x86-64, macOS, Windows and wasm32 all have
                // it signed, which is why only one CI runner hung.
                ((*(*self)).cells as *const i8).add(ckey as usize).read() as i32
            } else {
                ((*(*self)).cells as *const i32).add(ckey as usize).read()
            }
        }
    }

    fn m_next(&self, ckey: u32) -> i32 {
        unsafe {
            if (**self).maxentries < _MLIMIT {
                ((*(*self)).nexts as *const i8).add(ckey as usize).read() as i32
            } else {
                ((*(*self)).nexts as *const i32).add(ckey as usize).read()
            }
        }
    }
}

pub(super) unsafe fn ref_alloc() -> *mut hl::hl_hb_map {
    let allocated_map = allocate_map(0).expect("could not allocate bytes map");
    // Deliberately NOT pre-marked. Setting mark bits at allocation time
    // poisoned the first collection after it: the tracer only scans lines
    // whose mark bit it just flipped, so a line marked here was treated as
    // already-visited and its interior pointers were never followed — the
    // map struct survived while every array it pointed to was swept. A
    // 16k-entry StringMap then answered null for ~5k keys after hbget
    // SIGSEGV'd on the freed entries (unit-suite Null access, "hang" at
    // 20k). Maps are reached like everything else: conservatively, through
    // whatever references the map struct.
    allocated_map.as_ptr()
}

pub(super) unsafe fn ref_set(
    mut m: *mut hl::hl_hb_map,
    key: *mut hl::uchar,
    value: *mut hl::vdynamic,
) {
    unsafe {
        use hl_hb::HbMap;
        if env_flag!("ASH_MAP_TRACE") {
            let k = if key.is_null() {
                String::new()
            } else {
                let mut out = String::new();
                let mut p = key;
                while *p != 0 {
                    out.push(char::from_u32(*p as u32).unwrap_or('?'));
                    p = p.add(1);
                }
                out
            };
            eprintln!(
                "[hbset] map={:#x} key={k:?} val={:#x}",
                m as usize, value as usize
            );
        }

        let mut c;
        let hash = hl_hb::hb_hash(key);
        let mut ckey = 0u32;
        if !(*m).values.is_null() {
            ckey = hash % (*m).ncells as u32;
            c = m.m_index(ckey);
            while c >= 0 {
                if m.match_entry(c as usize, hash, key) {
                    (*(*m).values.wrapping_add(c as usize)).value = value;
                    crate::gc::write_barrier((*m).values.wrapping_add(c as usize) as usize);
                    return;
                }
                c = m.m_next(c as u32);
            }
        }

        c = hl_freelist_get(&mut (*m).lfree);
        if c < 0 {
            hl_hb_resize(m);
            crate::gc::write_barrier_range(m as usize, std::mem::size_of::<hl::hl_hb_map>());
            ckey = hash % (*m).ncells as u32;
            c = hl_freelist_get(&mut (*m).lfree);
        }
        m.set_entry(c as usize, hash, key);
        crate::gc::write_barrier((*m).entries.wrapping_add(c as usize) as usize);
        // nexts[c] = cells[ckey] (old head of chain), then cells[ckey] = c
        if (*m).maxentries < _MLIMIT {
            let src = ((*m).cells as *const i8).wrapping_add(ckey as usize);
            let dst = ((*m).nexts as *mut i8).wrapping_add(c as usize);
            ptr::write(dst, ptr::read(src));
            ptr::write(((*m).cells as *mut i8).wrapping_add(ckey as usize), c as i8);
        } else {
            let src = ((*m).cells as *const i32).wrapping_add(ckey as usize);
            let dst = ((*m).nexts as *mut i32).wrapping_add(c as usize);
            ptr::write(dst, ptr::read(src));
            ptr::write(((*m).cells as *mut i32).wrapping_add(ckey as usize), c);
        }
        (*(*m).values.wrapping_add(c as usize)).value = value;
        crate::gc::write_barrier((*m).values.wrapping_add(c as usize) as usize);
        (*m).nentries += 1;
    }
}

unsafe fn hl_hb_resize(m: *mut hl::hl_hb_map) {
    unsafe {
        // save. The old arrays are reached only from here once `m` points at
        // the new ones, and the allocations below can collect.
        let mut old = ptr::read(m);
        crate::gc::keep_scanned(&old);
        let resize_trace = env_flag!("ASH_MAP_RESIZE_TRACE");

        if (*m).nentries != (*m).maxentries {
            panic!("assert");
        }

        // resize
        let mut i = 0;
        let nentries = if (*m).maxentries != 0 {
            (((*m).maxentries * 3) + 1) >> 1
        } else {
            H_SIZE_INIT
        };
        let mut ncells = nentries >> 2;

        while H_PRIMES[i] < ncells as u32 {
            i += 1;
        }
        ncells = H_PRIMES[i] as i32;

        let ksize = if nentries < _MLIMIT {
            1
        } else {
            mem::size_of::<i32>()
        };
        (*m).entries =
            crate::rt::gc_alloc_noptr(nentries as usize * mem::size_of::<hl::hl_hb_entry>())
                .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
                .as_ptr() as *mut hl::hl_hb_entry;
        crate::gc::write_barrier(&raw mut (*m).entries as usize);
        (*m).values = crate::rt::gc_alloc(nentries as usize * mem::size_of::<hl::hl_hb_value>())
            .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
            .as_ptr() as *mut hl::hl_hb_value;
        crate::gc::write_barrier(&raw mut (*m).values as usize);
        (*m).maxentries = nentries;

        if old.ncells == ncells && (nentries < _MLIMIT || old.maxentries >= _MLIMIT) {
            // simply expand
            (*m).nexts = crate::rt::gc_alloc_noptr(nentries as usize * ksize)
                .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
                .as_ptr() as *mut c_void;
            crate::gc::write_barrier(&raw mut (*m).nexts as usize);
            ptr::copy_nonoverlapping(old.entries, (*m).entries, old.maxentries as usize);
            ptr::copy_nonoverlapping(old.values, (*m).values, old.maxentries as usize);
            ptr::copy_nonoverlapping(old.nexts, (*m).nexts, old.maxentries as usize * ksize);
            ptr::write_bytes(
                (*m).values.add(old.maxentries as usize),
                0,
                (nentries - old.maxentries) as usize,
            );
            hl_freelist_add_range(
                &mut (*m).lfree,
                old.maxentries,
                (*m).maxentries - old.maxentries,
            );
        } else {
            // expand and remap
            (*m).cells = crate::rt::gc_alloc_noptr((ncells + nentries) as usize * ksize)
                .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
                .as_ptr() as *mut c_void;
            crate::gc::write_barrier(&raw mut (*m).cells as usize);
            (*m).nexts = (*m).cells.add(ncells as usize * ksize);
            (*m).ncells = ncells;
            (*m).nentries = 0;
            ptr::write_bytes((*m).cells, 0xFF, ncells as usize * ksize);
            // Zero the values array — count is in ELEMENTS, not bytes
            // (write_bytes multiplies by size_of::<T>() internally)
            ptr::write_bytes((*m).values, 0, nentries as usize);
            hl_freelist_init(&mut (*m).lfree);
            hl_freelist_add_range(&mut (*m).lfree, 0, (*m).maxentries);
            for i in 0..old.ncells {
                let mut c = if old.maxentries < _MLIMIT {
                    *(old.cells as *const i8).add(i as usize) as i32
                } else {
                    *(old.cells as *const i32).add(i as usize)
                };
                while c >= 0 {
                    let _old: *mut hl_hb_map = &mut old;
                    ref_set(m, get_key(_old, c), (*old.values.add(c as usize)).value);
                    c = _old.m_next(c as u32);
                }
            }
        }
        if resize_trace {
            eprintln!(
                "[hb-resize] map={:#x} maxentries {}->{} ncells {}->{} entries={:#x}+{:#x} values={:#x}+{:#x} cells={:#x} nexts={:#x}",
                m as usize,
                old.maxentries,
                (*m).maxentries,
                old.ncells,
                (*m).ncells,
                (*m).entries as usize,
                (*m).maxentries as usize * mem::size_of::<hl::hl_hb_entry>(),
                (*m).values as usize,
                (*m).maxentries as usize * mem::size_of::<hl::hl_hb_value>(),
                (*m).cells as usize,
                (*m).nexts as usize,
            );
        }
    }
}

unsafe fn get_key(m: *mut hl::hl_hb_map, c: i32) -> *mut hl::uchar {
    unsafe { (*((*m).values.add(c as usize))).key }
}

pub(super) unsafe fn ref_get(m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> *mut hl::vdynamic {
    unsafe {
        use hl_hb::HbMap;

        if m.is_null() || (*m).values.is_null() {
            return ptr::null_mut();
        }
        let hash = hl_hb::hb_hash(key);
        let ckey = hash % (*m).ncells as u32;
        let mut c = m.m_index(ckey);
        while c >= 0 {
            if m.match_entry(c as usize, hash, key) {
                return (*(*m).values.add(c as usize)).value;
            }
            c = m.m_next(c as u32);
        }
        ptr::null_mut()
    }
}

pub(super) unsafe fn ref_exists(m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> bool {
    unsafe {
        use hl_hb::HbMap;

        if m.is_null() || (*m).values.is_null() {
            return false;
        }
        let hash = hl_hb::hb_hash(key);
        let ckey = hash % (*m).ncells as u32;
        let mut c = m.m_index(ckey);
        while c >= 0 {
            if m.match_entry(c as usize, hash, key) {
                return true;
            }
            c = m.m_next(c as u32);
        }
        false
    }
}

pub(super) unsafe fn ref_remove(mut m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> bool {
    unsafe {
        use hl_hb::HbMap;

        if m.is_null() || (*m).values.is_null() {
            return false;
        }
        let hash = hl_hb::hb_hash(key);
        let ckey = hash % (*m).ncells as u32;
        let mut c = m.m_index(ckey);
        let mut prev: i32 = -1;
        while c >= 0 {
            if m.match_entry(c as usize, hash, key) {
                // Unlink from chain
                let next = m.m_next(c as u32);
                if prev < 0 {
                    // Head of chain: cells[ckey] = next
                    if (*m).maxentries < _MLIMIT {
                        ptr::write(
                            ((*m).cells as *mut i8).wrapping_add(ckey as usize),
                            next as i8,
                        );
                    } else {
                        ptr::write(((*m).cells as *mut i32).wrapping_add(ckey as usize), next);
                    }
                } else {
                    // Middle/end of chain: nexts[prev] = next
                    if (*m).maxentries < _MLIMIT {
                        ptr::write(
                            ((*m).nexts as *mut i8).wrapping_add(prev as usize),
                            next as i8,
                        );
                    } else {
                        ptr::write(((*m).nexts as *mut i32).wrapping_add(prev as usize), next);
                    }
                }
                m.erase_entry(c as usize);
                hl_freelist_add(&mut (*m).lfree, c);
                (*m).nentries -= 1;
                return true;
            }
            prev = c;
            c = m.m_next(c as u32);
        }
        false
    }
}

pub(super) unsafe fn ref_keys(m: *mut hl::hl_hb_map) -> *mut hl::varray {
    unsafe {
        let count = if m.is_null() { 0 } else { (*m).nentries };
        let a = crate::array::hlp_alloc_array(crate::types::hlt_bytes(), count);
        if m.is_null() || count == 0 {
            return a;
        }
        let mut p = 0;
        for i in 0..(*m).ncells {
            let mut c = if (*m).maxentries < _MLIMIT {
                *((*m).cells as *const i8).add(i as usize) as i32
            } else {
                *((*m).cells as *const i32).add(i as usize)
            };
            while c >= 0 {
                let key = (*(*m).values.add(c as usize)).key;
                *(crate::types::hl_aptr::<*mut hl::vbyte>(a)).add(p) = key as *mut hl::vbyte;
                p += 1;
                c = m.m_next(c as u32);
            }
        }
        a
    }
}

pub(super) unsafe fn ref_values(m: *mut hl::hl_hb_map) -> *mut hl::varray {
    unsafe {
        let count = if m.is_null() { 0 } else { (*m).nentries };
        let a = crate::array::hlp_alloc_array(crate::types::hlt_dyn(), count);
        if m.is_null() || count == 0 {
            return a;
        }
        let mut p = 0;
        for i in 0..(*m).ncells {
            let mut c = if (*m).maxentries < _MLIMIT {
                *((*m).cells as *const i8).add(i as usize) as i32
            } else {
                *((*m).cells as *const i32).add(i as usize)
            };
            while c >= 0 {
                let val = (*(*m).values.add(c as usize)).value;
                *(crate::types::hl_aptr::<*mut hl::vdynamic>(a)).add(p) = val;
                p += 1;
                c = m.m_next(c as u32);
            }
        }
        a
    }
}

/// Upstream _MNAME(clear) (maps.h): zero the whole map header. That is also
/// the shape `allocate_map(0)` hands back, so the cleared map takes the same
/// resize-on-first-set path a fresh one does; the cell/entry/value arrays it
/// dropped are ordinary GC allocations and are reclaimed by the collector.
pub(super) unsafe fn ref_clear(m: *mut hl::hl_hb_map) {
    unsafe {
        if m.is_null() {
            return;
        }
        ptr::write_bytes(m as *mut u8, 0, mem::size_of::<hl::hl_hb_map>());
    }
}

/// Upstream _MNAME(size) (maps.h).
pub(super) unsafe fn ref_size(m: *mut hl::hl_hb_map) -> i32 {
    unsafe {
        if m.is_null() {
            0
        } else {
            (*m).nentries
        }
    }
}

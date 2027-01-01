//! The table behind the BytesMap natives (`hlp_hb*`, exported from `maps.rs`) and `StringMap`.
//!
//! A chained hash table with HashLink's cell counts, growth steps and chain order, so keys come
//! back in the order HashLink returns them. Each entry keeps its hash, chain links, key and value
//! in one `Slot`, so a chain step reads one cache line.
//!
//! Every slot is on two chains. The iteration chains (`cells`, `next`) have HashLink's cell counts
//! and fix the order of `keys` and `values`. The lookup chains (`lcells`, `lnext`) have about one
//! slot per cell, so `get`, `set` and `exists` walk one or two slots.

use std::{mem, ptr};

use crate::{hl, obj::hlp_hash_gen, ucs2::ucmp};

/// One table entry. A free slot has a null key. Its size is a power of two, so a slot never
/// straddles a cache line.
#[repr(C)]
#[derive(Clone, Copy)]
struct Slot {
    key: *mut hl::uchar,
    value: *mut hl::vdynamic,
    hash: u32,
    /// Index of the next slot of the iteration chain, or -1.
    next: i32,
    /// Index of the next slot of the lookup chain, or -1.
    lnext: i32,
}

#[cfg(target_pointer_width = "64")]
const _: () = assert!(mem::size_of::<Slot>() == 32);

/// The table header behind the opaque `hl_hb_map` pointer. `cells[hash % ncells]` is the first
/// slot of an iteration chain and `lcells[lookup_cell(hash, lshift)]` the first slot of a lookup
/// chain; a new slot goes in front of both.
#[repr(C)]
struct Map {
    cells: *mut i32,
    slots: *mut Slot,
    lcells: *mut i32,
    lfree: hl::hl_free_list,
    ncells: i32,
    nentries: i32,
    maxentries: i32,
    /// 32 minus the base-2 logarithm of the lookup cell count.
    lshift: u32,
    /// Every value is an `Int` held in the slot's value word instead of a box. Only `set_i32`
    /// turns it on; a value that is not an `Int` turns it off.
    raw: bool,
}

/// Whether a map may hold its `Int` values unboxed. A 32-bit word in a scanned slot can look
/// like a heap address there, so only 64-bit targets do.
pub(super) const RAW_VALUES: bool = cfg!(target_pointer_width = "64");

pub(super) fn raw_word(v: i32) -> *mut hl::vdynamic {
    v as u32 as usize as *mut hl::vdynamic
}

pub(super) fn raw_value(word: *mut hl::vdynamic) -> i32 {
    word as usize as u32 as i32
}

pub(super) unsafe fn box_int(mut v: i32) -> *mut hl::vdynamic {
    unsafe {
        crate::cast::hlp_make_dyn(
            &raw mut v as *mut std::os::raw::c_void,
            crate::types::hlt_i32(),
        )
    }
}

/// The integer in a box of kind `Int`; `None` for null and for every other box.
pub(super) unsafe fn int_in(value: *mut hl::vdynamic) -> Option<i32> {
    unsafe {
        (!value.is_null() && (*(*value).t).kind == hl::hl_type_kind_HI32).then(|| (*value).v.i)
    }
}

/// The entry count at which HashLink widened its chain indexes from one byte to four. Growing past
/// it with an unchanged cell count rebuilds the table, which reverses each chain; the rebuild is
/// kept so that keys iterate in HashLink's order.
const MLIMIT: i32 = 128;

pub static H_SIZE_INIT: i32 = 3;

// successive primes that double every time
pub static H_PRIMES: [u32; 28] = [
    7, 17, 37, 79, 163, 331, 673, 1361, 2729, 5471, 10949, 21911, 43853, 87613, 175229, 350459,
    700919, 1401857, 2803727, 5607457, 11214943, 22429903, 44859823, 89719661, 179424673,
    373587883, 776531401, 1611623773,
];

thread_local! {
    /// Map, key pointer and slot of this thread's last `get` hit. A `set` of the same
    /// map and key pointer reuses the slot after comparing the slot's stored key by content.
    static LAST_HIT: std::cell::Cell<[usize; 3]> = const { std::cell::Cell::new([0; 3]) };
}

pub(super) unsafe fn hl_freelist_add_range(f: *mut hl::hl_free_list, pos: i32, count: i32) {
    unsafe {
        if (*f).buckets.is_null() {
            // Special handling for continuous space
            if (*f).nbuckets == 0 {
                (*f).head = pos;
                (*f).nbuckets = count;
                return;
            } else if (*f).head + (*f).nbuckets == pos {
                (*f).nbuckets += count;
                return;
            } else if pos + count == (*f).head {
                (*f).head -= count;
                (*f).nbuckets += count;
                return;
            } else {
                let cur_pos = (*f).head;
                let cur_count = (*f).nbuckets;
                (*f).head = 0;
                (*f).nbuckets = 0;
                hl_freelist_resize(f, 2);
                if cur_count != 0 {
                    hl_freelist_add_range(f, cur_pos, cur_count);
                }
            }
        }

        let mut b = (*f).buckets;
        let mut prev: *mut hl::hl_free_bucket = ptr::null_mut();

        while b < (*f).buckets.offset((*f).head as isize) {
            if (*b).pos > pos {
                break;
            }
            prev = b;
            b = b.offset(1);
        }

        if b < (*f).buckets.offset((*f).head as isize) && (*b).pos == pos + count {
            (*b).pos -= count;
            (*b).count += count;

            // Merge
            if !prev.is_null() && (*prev).pos + (*prev).count == (*b).pos {
                (*prev).count += (*b).count;
                ptr::copy(
                    b.offset(1),
                    b,
                    ((*f)
                        .buckets
                        .offset((*f).head as isize)
                        .offset_from(b.offset(1))) as usize,
                );
                (*f).head -= 1;
            }
            return;
        }

        if !prev.is_null() && (*prev).pos + (*prev).count == pos {
            (*prev).count += count;
            return;
        }

        // Insert
        if (*f).head == (*f).nbuckets {
            let pos = b.offset_from((*f).buckets) as i32;
            hl_freelist_resize(f, (((*f).nbuckets * 3) + 1) >> 1);
            b = (*f).buckets.offset(pos as isize);
        }

        ptr::copy(
            b,
            b.offset(1),
            ((*f).buckets.offset((*f).head as isize).offset_from(b)) as usize,
        );
        (*b).pos = pos;
        (*b).count = count;
        (*f).head += 1;
    }
}

pub(super) unsafe fn hl_freelist_add(f: *mut hl::hl_free_list, pos: i32) {
    unsafe {
        hl_freelist_add_range(f, pos, 1);
    }
}

pub(super) unsafe fn hl_freelist_get(f: *mut hl::hl_free_list) -> i32 {
    unsafe {
        if (*f).buckets.is_null() {
            if (*f).nbuckets == 0 {
                return -1;
            }
            (*f).nbuckets -= 1;
            (*f).head += 1;
            return (*f).head - 1;
        }

        if (*f).head == 0 {
            return -1;
        }

        let b = (*f).buckets.offset(((*f).head - 1) as isize);
        (*b).count -= 1;
        let p = (*b).pos + (*b).count;
        if (*b).count == 0 {
            (*f).head -= 1;
            if (*f).head < ((*f).nbuckets >> 1) {
                hl_freelist_resize(f, (*f).nbuckets >> 1);
            }
        }
        p
    }
}

pub(super) unsafe fn hl_freelist_init(f: *mut hl::hl_free_list) {
    unsafe {
        ptr::write_bytes(f, 0, 1);
    }
}

unsafe fn hl_freelist_resize(f: *mut hl::hl_free_list, new_size: i32) {
    unsafe {
        let new_buckets =
            crate::rt::gc_alloc_noptr(mem::size_of::<hl::hl_free_bucket>() * new_size as usize)
                .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
                .as_ptr() as *mut hl::hl_free_bucket;

        ptr::copy_nonoverlapping((*f).buckets, new_buckets, (*f).head as usize);

        (*f).buckets = new_buckets;
        crate::gc::write_barrier(&raw mut (*f).buckets as usize);
        (*f).nbuckets = new_size;
    }
}

unsafe fn hash_of(key: *mut hl::uchar) -> u32 {
    unsafe { hlp_hash_gen(key, false) as u32 }
}

/// The first slot of the iteration chain `hash` belongs to, as -1 for an empty chain. `m` has slots.
unsafe fn chain_head(m: *mut Map, hash: u32) -> *mut i32 {
    unsafe { (*m).cells.add((hash % (*m).ncells as u32) as usize) }
}

/// The lookup cell of `hash` in a table of `2^(32 - shift)` cells: the top bits of a
/// multiplicative mix, so every bit of the hash takes part.
#[inline(always)]
fn lookup_cell(hash: u32, shift: u32) -> usize {
    (hash.wrapping_mul(0x9E37_79B1) >> shift) as usize
}

/// The first slot of the lookup chain `hash` belongs to, as -1 for an empty chain. `m` has slots.
#[inline(always)]
unsafe fn lookup_head(m: *mut Map, hash: u32) -> *mut i32 {
    unsafe { (*m).lcells.add(lookup_cell(hash, (*m).lshift)) }
}

#[inline]
pub(super) unsafe fn alloc() -> *mut hl::hl_hb_map {
    // The header is not marked at allocation: the tracer scans only lines whose mark bit it flips
    // itself, so a header marked here would keep its arrays unscanned.
    let size = mem::size_of::<Map>();
    let header = crate::rt::gc_alloc(size).expect("could not allocate bytes map");
    unsafe {
        ptr::write_bytes(header.as_ptr(), 0, size);
    }
    header.as_ptr() as *mut hl::hl_hb_map
}

#[inline]
pub(super) unsafe fn set(m: *mut hl::hl_hb_map, key: *mut hl::uchar, value: *mut hl::vdynamic) {
    unsafe {
        let m = m as *mut Map;
        if (*m).raw {
            match int_in(value) {
                Some(v) => return set_word(m, key, raw_word(v)),
                None => demote(m),
            }
        }
        set_word(m, key, value)
    }
}

/// `set` of an `Int` value. A map with no entries takes the integers unboxed; one that has boxed
/// values keeps them boxed.
#[inline]
pub(super) unsafe fn set_i32(m: *mut hl::hl_hb_map, key: *mut hl::uchar, value: i32) {
    unsafe {
        let m = m as *mut Map;
        if !(*m).raw {
            if !RAW_VALUES || (*m).nentries != 0 {
                return set_word(m, key, box_int(value));
            }
            (*m).raw = true;
        }
        set_word(m, key, raw_word(value))
    }
}

/// Gives every value of a raw map its box, the form every other reader expects.
#[cold]
unsafe fn demote(m: *mut Map) {
    unsafe {
        for i in 0..(*m).maxentries as usize {
            let slot = (*m).slots.add(i);
            if !(*slot).key.is_null() {
                (*slot).value = box_int(raw_value((*slot).value));
                crate::gc::write_barrier(&raw mut (*slot).value as usize);
            }
        }
        (*m).raw = false;
    }
}

/// Stores `value` in `slot`; a raw map holds no pointer there, so it needs no barrier.
#[inline(always)]
unsafe fn store_value(m: *mut Map, slot: *mut Slot, value: *mut hl::vdynamic) {
    unsafe {
        (*slot).value = value;
        if !(*m).raw {
            crate::gc::write_barrier(&raw mut (*slot).value as usize);
        }
    }
}

/// `set` with the value as the table holds it: a box, or an integer when the map is raw.
unsafe fn set_word(m: *mut Map, key: *mut hl::uchar, value: *mut hl::vdynamic) {
    unsafe {
        if env_flag!("ASH_MAP_TRACE") {
            eprintln!(
                "[hbset] map={:#x} key={:#x} val={:#x}",
                m as usize, key as usize, value as usize
            );
        }

        // A slot with a stored key is linked: removal erases the key and a rebuild zeroes every slot.
        if !key.is_null() {
            let [last_map, last_key, last_slot] = LAST_HIT.get();
            if last_map == m as usize
                && last_key == key as usize
                && !(*m).slots.is_null()
                && last_slot < (*m).maxentries as usize
            {
                let slot = (*m).slots.add(last_slot);
                if !(*slot).key.is_null() && ucmp((*slot).key, key) == 0 {
                    store_value(m, slot, value);
                    return;
                }
            }
        }

        let hash = hash_of(key);
        if !(*m).slots.is_null() {
            let mut c = *lookup_head(m, hash);
            while c >= 0 {
                let slot = (*m).slots.add(c as usize);
                if (*slot).hash == hash && ucmp((*slot).key, key) == 0 {
                    store_value(m, slot, value);
                    return;
                }
                c = (*slot).lnext;
            }
        }
        insert_new(m, key, hash, value);
    }
}

/// Links a slot for a key that is not in the table, growing the table when it is full.
unsafe fn insert_new(m: *mut Map, key: *mut hl::uchar, hash: u32, value: *mut hl::vdynamic) {
    unsafe {
        let mut c = hl_freelist_get(&raw mut (*m).lfree);
        if c < 0 {
            resize(m);
            c = hl_freelist_get(&raw mut (*m).lfree);
        }
        let head = chain_head(m, hash);
        let lhead = lookup_head(m, hash);
        let slot = (*m).slots.add(c as usize);
        *slot = Slot {
            key,
            value,
            hash,
            next: *head,
            lnext: *lhead,
        };
        *head = c;
        *lhead = c;
        crate::gc::write_barrier(&raw mut (*slot).key as usize);
        if !(*m).raw {
            crate::gc::write_barrier(&raw mut (*slot).value as usize);
        }
        (*m).nentries += 1;
    }
}

unsafe fn resize(m: *mut Map) {
    unsafe {
        // The old arrays are reached only from `old` once `m` points at the new ones, and the
        // allocations below can collect.
        let old = ptr::read(m);
        crate::gc::keep_scanned(&old);

        if (*m).nentries != (*m).maxentries {
            panic!("assert");
        }

        let nentries = if old.maxentries != 0 {
            ((old.maxentries * 3) + 1) >> 1
        } else {
            H_SIZE_INIT
        };
        let mut ncells = nentries >> 2;
        let mut i = 0;
        while H_PRIMES[i] < ncells as u32 {
            i += 1;
        }
        ncells = H_PRIMES[i] as i32;

        let slots = crate::rt::gc_alloc(nentries as usize * mem::size_of::<Slot>())
            .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
            .as_ptr() as *mut Slot;
        // Each array is barriered as it is stored: the next allocation can collect, and an old
        // header is rescanned only through its dirty cards.
        (*m).slots = slots;
        crate::gc::write_barrier(&raw mut (*m).slots as usize);
        (*m).maxentries = nentries;

        // One lookup cell per slot, rounded up to a power of two. The lookup chains are relinked
        // below, whichever way the iteration chains are kept.
        let lcount = (nentries as usize).next_power_of_two().max(4);
        let lcells = crate::rt::gc_alloc_noptr(lcount * mem::size_of::<i32>())
            .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
            .as_ptr() as *mut i32;
        ptr::write_bytes(lcells, 0xFF, lcount);
        (*m).lcells = lcells;
        crate::gc::write_barrier(&raw mut (*m).lcells as usize);
        (*m).lshift = 32 - lcount.trailing_zeros();

        if old.ncells == ncells && (nentries < MLIMIT || old.maxentries >= MLIMIT) {
            // Same cells: the slots keep their indexes and iteration chains.
            ptr::copy_nonoverlapping(old.slots, slots, old.maxentries as usize);
            ptr::write_bytes(
                slots.add(old.maxentries as usize),
                0,
                (nentries - old.maxentries) as usize,
            );
            crate::gc::write_barrier_range(
                slots as usize,
                old.maxentries as usize * mem::size_of::<Slot>(),
            );
            hl_freelist_add_range(
                &raw mut (*m).lfree,
                old.maxentries,
                nentries - old.maxentries,
            );
            // The iteration chains reach exactly the linked slots.
            for i in 0..(*m).ncells {
                let mut c = *(*m).cells.add(i as usize);
                while c >= 0 {
                    let slot = slots.add(c as usize);
                    let lhead = lookup_head(m, (*slot).hash);
                    (*slot).lnext = *lhead;
                    *lhead = c;
                    c = (*slot).next;
                }
            }
        } else {
            let cells = crate::rt::gc_alloc_noptr(ncells as usize * mem::size_of::<i32>())
                .unwrap_or_else(|| crate::rt::out_of_memory("a hash map"))
                .as_ptr() as *mut i32;
            ptr::write_bytes(cells, 0xFF, ncells as usize);
            (*m).cells = cells;
            crate::gc::write_barrier(&raw mut (*m).cells as usize);
            (*m).ncells = ncells;
            (*m).nentries = 0;
            ptr::write_bytes(slots, 0, nentries as usize);
            hl_freelist_init(&raw mut (*m).lfree);
            hl_freelist_add_range(&raw mut (*m).lfree, 0, nentries);
            // Walking the old cells in order and pushing each slot in front of its new chain is
            // what fixes the order of the keys after a rebuild.
            for i in 0..old.ncells {
                let mut c = *old.cells.add(i as usize);
                while c >= 0 {
                    let slot = old.slots.add(c as usize);
                    insert_new(m, (*slot).key, (*slot).hash, (*slot).value);
                    c = (*slot).next;
                }
            }
        }
        if env_flag!("ASH_MAP_RESIZE_TRACE") {
            eprintln!(
                "[hb-resize] map={:#x} maxentries {}->{} ncells {}->{} slots={:#x}+{:#x} cells={:#x}",
                m as usize,
                old.maxentries,
                (*m).maxentries,
                old.ncells,
                (*m).ncells,
                (*m).slots as usize,
                (*m).maxentries as usize * mem::size_of::<Slot>(),
                (*m).cells as usize,
            );
        }
    }
}

/// The slot holding `key`, and the memo for the `set` that follows.
#[inline(always)]
unsafe fn find(m: *mut Map, key: *mut hl::uchar) -> *mut Slot {
    unsafe {
        if m.is_null() || (*m).slots.is_null() {
            return ptr::null_mut();
        }
        let hash = hash_of(key);
        let mut c = *lookup_head(m, hash);
        while c >= 0 {
            let slot = (*m).slots.add(c as usize);
            if (*slot).hash == hash && ucmp((*slot).key, key) == 0 {
                LAST_HIT.set([m as usize, key as usize, c as usize]);
                return slot;
            }
            c = (*slot).lnext;
        }
        ptr::null_mut()
    }
}

#[inline]
pub(super) unsafe fn get(m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> *mut hl::vdynamic {
    unsafe {
        let m = m as *mut Map;
        let slot = find(m, key);
        if slot.is_null() {
            ptr::null_mut()
        } else if (*m).raw {
            box_int(raw_value((*slot).value))
        } else {
            (*slot).value
        }
    }
}

/// `get` for a map of `Int`: the value under `key` is written to `out` as an integer, and the
/// answer is whether there is one. A key that is absent and a key that holds null are the same
/// answer, as they are for `get`.
#[inline]
pub(super) unsafe fn get_i32(m: *mut hl::hl_hb_map, key: *mut hl::uchar, out: *mut i32) -> bool {
    unsafe {
        let m = m as *mut Map;
        let slot = find(m, key);
        if slot.is_null() {
            return false;
        }
        let v = (*slot).value;
        if (*m).raw {
            *out = raw_value(v);
            return true;
        }
        if v.is_null() {
            return false;
        }
        *out = if (*(*v).t).kind == hl::hl_type_kind_HI32 {
            (*v).v.i
        } else {
            crate::cast::hlp_dyn_toint(v)
        };
        true
    }
}

#[inline]
pub(super) unsafe fn exists(m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> bool {
    unsafe {
        let m = m as *mut Map;
        if m.is_null() || (*m).slots.is_null() {
            return false;
        }
        let hash = hash_of(key);
        let mut c = *lookup_head(m, hash);
        while c >= 0 {
            let slot = (*m).slots.add(c as usize);
            if (*slot).hash == hash && ucmp((*slot).key, key) == 0 {
                return true;
            }
            c = (*slot).lnext;
        }
        false
    }
}

#[inline]
pub(super) unsafe fn remove(m: *mut hl::hl_hb_map, key: *mut hl::uchar) -> bool {
    unsafe {
        let m = m as *mut Map;
        if m.is_null() || (*m).slots.is_null() {
            return false;
        }
        let hash = hash_of(key);
        // The link that points at `c`: a cell, or the `lnext` of the slot before it.
        let mut llink = lookup_head(m, hash);
        while *llink >= 0 {
            let c = *llink;
            let slot = (*m).slots.add(c as usize);
            if (*slot).hash == hash && ucmp((*slot).key, key) == 0 {
                *llink = (*slot).lnext;
                // Every linked slot is on its iteration chain, so the walk finds it.
                let mut link = chain_head(m, hash);
                while *link != c {
                    link = &raw mut (*(*m).slots.add(*link as usize)).next;
                }
                *link = (*slot).next;
                *slot = Slot {
                    key: ptr::null_mut(),
                    value: ptr::null_mut(),
                    hash: 0,
                    next: -1,
                    lnext: -1,
                };
                hl_freelist_add(&raw mut (*m).lfree, c);
                (*m).nentries -= 1;
                return true;
            }
            llink = &raw mut (*slot).lnext;
        }
        false
    }
}

/// Calls `visit` for every slot in iteration order: cells in index order, each chain from its head.
unsafe fn for_each_slot(m: *mut Map, mut visit: impl FnMut(&Slot)) {
    unsafe {
        for i in 0..(*m).ncells {
            let mut c = *(*m).cells.add(i as usize);
            while c >= 0 {
                let slot = (*m).slots.add(c as usize);
                visit(&*slot);
                c = (*slot).next;
            }
        }
    }
}

#[inline]
pub(super) unsafe fn keys(m: *mut hl::hl_hb_map) -> *mut hl::varray {
    unsafe {
        let m = m as *mut Map;
        let count = if m.is_null() { 0 } else { (*m).nentries };
        let a = crate::array::hlp_alloc_array(crate::types::hlt_bytes(), count);
        if m.is_null() || count == 0 {
            return a;
        }
        let out = crate::types::hl_aptr::<*mut hl::vbyte>(a);
        let mut p = 0;
        for_each_slot(m, |slot| {
            *out.add(p) = slot.key as *mut hl::vbyte;
            p += 1;
        });
        a
    }
}

#[inline]
pub(super) unsafe fn values(m: *mut hl::hl_hb_map) -> *mut hl::varray {
    unsafe {
        let m = m as *mut Map;
        let count = if m.is_null() { 0 } else { (*m).nentries };
        let a = crate::array::hlp_alloc_array(crate::types::hlt_dyn(), count);
        if m.is_null() || count == 0 {
            return a;
        }
        let out = crate::types::hl_aptr::<*mut hl::vdynamic>(a);
        let mut p = 0;
        let raw = (*m).raw;
        for_each_slot(m, |slot| {
            if raw {
                // the array can be old by now, and the box is new
                *out.add(p) = box_int(raw_value(slot.value));
                crate::gc::write_barrier(out.add(p) as usize);
            } else {
                *out.add(p) = slot.value;
            }
            p += 1;
        });
        a
    }
}

/// Zeroes the header, the shape `alloc` hands back, so the cleared map takes the same
/// grow-on-first-set path a fresh one does. The arrays it dropped are ordinary GC allocations.
#[inline]
pub(super) unsafe fn clear(m: *mut hl::hl_hb_map) {
    unsafe {
        if m.is_null() {
            return;
        }
        ptr::write_bytes(m as *mut u8, 0, mem::size_of::<Map>());
    }
}

#[inline]
pub(super) unsafe fn size(m: *mut hl::hl_hb_map) -> i32 {
    unsafe {
        if m.is_null() {
            0
        } else {
            (*(m as *mut Map)).nentries
        }
    }
}

/// Whether the map holds its values unboxed.
#[cfg(test)]
pub(super) unsafe fn is_raw(m: *mut hl::hl_hb_map) -> bool {
    unsafe { (*(m as *mut Map)).raw }
}

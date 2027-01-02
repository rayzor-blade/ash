// `static mut` + raw-pointer access is this module's deliberate story (the
// VM's single-threaded invariant): `static_mut_refs` demands the
// `&raw`/deref spelling, and these two style lints then flag exactly that
// spelling. The trio cannot all be satisfied at once.
#![allow(clippy::deref_addrof, dangerous_implicit_autorefs)]
use crate::error::TrapContext;
use crate::hl::{self, HL_WSIZE, hl_type, hl_type_obj, vdynamic};
use crate::rt::Finalizer;
use crate::types::hlp_type_size;
use std::cell::{Cell, RefCell};
use std::os::raw::c_void;
use std::ptr::{self, NonNull};
use std::rc::Rc;
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU64, AtomicUsize, Ordering};
use std::sync::{LazyLock, OnceLock};
use std::time::{Duration, Instant};
use std::{
    collections::{HashMap, HashSet},
    mem,
};
#[cfg(windows)]
use windows_sys::Win32::System::Memory::{
    DiscardVirtualMemory, MEM_COMMIT, MEM_RELEASE, MEM_RESERVE, PAGE_READWRITE, VirtualAlloc,
    VirtualFree,
};
#[cfg(windows)]
use windows_sys::Win32::System::Threading::GetCurrentThreadId;

mod alloc_meter;

const BLOCK_SIZE: usize = 32 * 1024; // 32 KB
const RESIDENT_FREE_BLOCKS: usize = 16; // Keep 512 KiB warm between idle bursts.
/// The most free blocks one quiet sweep hands back to the OS (32 MiB). The
/// rest wait for the next idle collection, so a heap that frees most of its
/// memory does not hold the world for the whole madvise.
const HANDBACK_CHUNK_BLOCKS: usize = 1024;
const LINE_SIZE: usize = 128; // 128 bytes
const ALLOC_QUANTUM: usize = 16;
const OBJECT_MARK: u8 = 0x80;
const SPAN_OBJECT: u8 = (LINE_SIZE / ALLOC_QUANTUM + 1) as u8;

/// Callbacks taken from finalizable blocks that a collection found
/// unreachable, waiting for a thread to drop the GC lock.
///
/// A finalizer body is arbitrary C. It may allocate, take the GC lock, or
/// call back into the VM, so it cannot run inside the collector: the
/// collector holds `&mut` on the allocator and is part-way through rewriting
/// the block tables. Upstream calls them from its own sweep and lives with
/// that. Here they are deferred to the first point at which the lock is
/// provably free, which is `GcGuard::drop`.
static PENDING_FINALIZERS: std::sync::Mutex<Vec<(usize, Finalizer)>> =
    std::sync::Mutex::new(Vec::new());

/// How many entries `PENDING_FINALIZERS` holds. Read on every outermost lock
/// release -- a path every allocation takes -- so the check has to be one
/// relaxed load and not a mutex acquisition.
static PENDING_FINALIZER_COUNT: std::sync::atomic::AtomicUsize =
    std::sync::atomic::AtomicUsize::new(0);

/// Allocate a GC block whose word zero holds `finalize`, for the collector to
/// call once nothing can reach the block. ash's `hl_gc_alloc_finalizer`.
///
/// `size` must leave room for the pointer, so a caller's struct puts its own
/// fields after it -- the layout upstream's `hl_fdopen` has. `None` leaves
/// word zero to the caller, which is upstream's `hl_gc_alloc_gen` shape.
pub(crate) unsafe fn alloc_with_finalizer(size: usize, finalize: Option<Finalizer>) -> *mut c_void {
    unsafe {
        debug_assert!(size >= mem::size_of::<usize>());
        let mut gc = gc_locked_init();
        // `None` is an HDLL's `hl_gc_alloc_gen`, which HashLink lets collect,
        // so a collection the trigger deferred runs here. Without it a loop
        // making native handles never reaches a safepoint that would.
        if finalize.is_none() {
            gc.maybe_collect_at_safepoint();
        }
        let Some(ptr) = gc.allocate(size) else {
            return ptr::null_mut();
        };
        let p = ptr.as_ptr();
        // Both under the one lock hold. A collection between the two would find a
        // registered block with a null callback and quietly skip it.
        gc.register_finalizable(p);
        if let Some(finalize) = finalize {
            (p as *mut usize).write(finalize as *const () as usize);
        }
        p as *mut c_void
    }
}

/// Call the finalizers a collection queued. The GC lock must NOT be held.
fn run_pending_finalizers() {
    thread_local! {
        static RUNNING: Cell<bool> = const { Cell::new(false) };
    }
    struct Running;
    impl Drop for Running {
        fn drop(&mut self) {
            RUNNING.with(|r| r.set(false));
        }
    }
    // A body may allocate, which can trigger a collection that queues the
    // next batch and then a release that would re-enter here from inside this
    // loop. Those entries stay queued instead, for the next release to take.
    // A body that longjmps past this guard leaves the flag set and stops the
    // thread finalizing, which upstream would answer by not longjmping out of
    // a finalizer either.
    if RUNNING.with(|r| r.replace(true)) {
        return;
    }
    let _running = Running;

    // Swap the queue out rather than calling under its lock: a body that
    // allocates enough to trigger a collection would otherwise deadlock
    // against the collector queueing the next batch.
    let due = {
        let Ok(mut queue) = PENDING_FINALIZERS.lock() else {
            return;
        };
        PENDING_FINALIZER_COUNT.store(0, Ordering::Relaxed);
        mem::take(&mut *queue)
    };
    let count = due.len() as u64;
    for (block, finalize) in due {
        unsafe { finalize(block as *mut c_void) };
    }
    if gc_stats_enabled() {
        GC_STATS
            .finalizers_completed
            .fetch_add(count, Ordering::Relaxed);
    }
}

/// Release one level of the GC lock, and drain the finalizer queue if that
/// freed it. Every release goes through here so the drain cannot be missed.
fn gc_lock_release() {
    // Finalizers run on a mutator: the idle collector's thread leaves them
    // queued, since an hdll's finalizer may expect the program's own thread.
    if GC_LOCK.release()
        && PENDING_FINALIZER_COUNT.load(Ordering::Relaxed) != 0
        && current_mutator_registered()
    {
        run_pending_finalizers();
    }
}

/// Zeroed atomic bytes are valid. Use calloc-style allocation so an arena's
/// reservation does not eagerly touch a side table proportional to its cap.
fn allocation_table(count: usize) -> Vec<std::sync::atomic::AtomicU8> {
    unsafe {
        let layout = std::alloc::Layout::array::<std::sync::atomic::AtomicU8>(count)
            .expect("allocation table layout");
        let p = std::alloc::alloc_zeroed(layout) as *mut std::sync::atomic::AtomicU8;
        if p.is_null() {
            std::alloc::handle_alloc_error(layout);
        }
        Vec::from_raw_parts(p, count, count)
    }
}
/// How far below a stack's top to scan when nothing says where it ends.
///
/// WebAssembly has no call to ask how big a thread's stack is, and the
/// suspend point a thread recorded cannot be trusted to be below its own live
/// frames (see the id-0 descriptor in `mark_roots`). This is the window taken
/// from the top instead: larger than either stack this runtime makes -- the
/// linker gives the main thread one page, and a spawned thread gets what
/// wasi-libc's pthread default allocates -- and small enough that scanning it
/// is not the heap.
#[cfg(target_family = "wasm")]
const WASM_STACK_WINDOW: usize = 1024 * 1024;
#[cfg(not(target_family = "wasm"))]
const WASM_STACK_WINDOW: usize = 0;

/// The stride of every conservative walk, on the heap and on the stacks.
///
/// A machine word, not eight bytes. Every walker here reads a `usize`, so an
/// eight-byte stride on a 32-bit target reads one slot and skips the next.
/// On the heap that meant half the pointer fields of every object were never
/// traced on wasm32; an object survived only while it shared a 128-byte line
/// with one that WAS reached, which dense fresh blocks usually arranged and a
/// TLAB carved from a recycled span usually did not -- hence a corruption
/// that appeared only with both enabled and looked like anything but this.
const WORD: usize = std::mem::size_of::<usize>();
/// `a` rounded up to a word boundary.
const fn word_align_up(a: usize) -> usize {
    (a + WORD - 1) & !(WORD - 1)
}

/// Normalize after widening: `top` may be a byte-sized AOT stack anchor.
/// Aligning only `saved_sp` lets `top - window` undo the alignment, making
/// every word read miss the real pointer slots on the suspended main stack.
fn stack_scan_start(saved_sp: usize, top: usize, window: usize) -> usize {
    word_align_up(saved_sp.min(top.saturating_sub(window)))
}
const LINES_PER_BLOCK: usize = BLOCK_SIZE / LINE_SIZE;
/// 64 line-claim bits to a word.
const MARK_WORDS: usize = LINES_PER_BLOCK / 64;

/// Floor and ceiling on the machine-derived heap cap.
///
/// The mapping itself is virtual and demand-zeroed, so a large cap costs no
/// resident memory for it. What the cap does size eagerly is the per-block
/// metadata (`blocks`), at 257 bytes per 32KB block — about heap/128. That is
/// the whole price of a bigger ceiling: measured on a trivial program, 512MB
/// costs 31MB RSS and 4GB costs 60MB, with startup time unchanged at both.
/// The ceiling is what bounds that tax on a large machine.
const HEAP_MAX_FLOOR: usize = 512 * 1024 * 1024;
/// Four gigabytes, where the address space has room for it. A 32-bit target
/// cannot even name that number in a `usize`, and wasm's memory is bounded
/// well below it anyway, so the ceiling there is what one linear memory can
/// actually reach.
#[cfg(target_pointer_width = "64")]
const HEAP_MAX_CEILING: usize = 4 * 1024 * 1024 * 1024;
#[cfg(not(target_pointer_width = "64"))]
const HEAP_MAX_CEILING: usize = 1024 * 1024 * 1024;
/// Share of usable RAM the heap cap defaults to.
const HEAP_MAX_SHARE: usize = 4;
/// First collection fires after this many bytes allocated (wren_lift
/// gc_marksweep INITIAL_THRESHOLD pattern).
const INITIAL_TRIGGER_BYTES: usize = 4 * 1024 * 1024;
/// Trigger pressure charged per `MEM_KIND_FINALIZER` block. Such a block is
/// usually a handle to native memory the trigger cannot see, so a run of
/// small handles still reaches a collection and their finalizers run.
const FINALIZER_CHARGE: usize = 4096;
/// The least new allocation a collection waits for however small the live
/// set, so the bound of two live sets does not collect a small program
/// continuously.
const HEADROOM_FLOOR: usize = 128 * 1024 * 1024;
/// Adaptive threshold bounds: live*growth clamped to [floor, ceiling].
const DEFAULT_TRIGGER_FLOOR: usize = 8 * 1024 * 1024;
/// Bounds on the machine-derived ceiling (see `trigger_ceiling_bytes`).
const TRIGGER_CEILING_MIN: usize = 64 * 1024 * 1024;
const TRIGGER_CEILING_MAX: usize = 512 * 1024 * 1024;
/// Share of usable memory the collector will let a program run through
/// between collections. Conservative on purpose: peak RSS is roughly the
/// live set plus this, and a runtime that sizes itself off the machine has
/// to leave the machine to everything else on it.
/// Wall-clock heartbeat: any allocation this long after the last collection
/// forces one, so long-idle processes deflate (wren_lift gc.rs:715-719).
const HEARTBEAT: Duration = Duration::from_secs(30);
/// Throttle for malloc_zone_pressure_relief (avoid per-alloc syscalls in
/// stress mode).
#[cfg_attr(not(target_os = "macos"), allow(dead_code))] // macOS-only mechanism
const PRESSURE_RELIEF_MIN_INTERVAL: Duration = Duration::from_millis(500);

// ── Env-gated config (OnceLock-cached — uncached getenv on the alloc hot
// path cost wren_lift 30x throughput; gc.rs:38-46) ──────────────────────────

/// How many words [`spill_callee_saved`] writes.
const CALLEE_SAVED_WORDS: usize = 10;

/// Write the callee-saved general-purpose registers into `buf`.
///
/// A conservative collector that scans only the machine stack misses anything
/// the compiler chose to keep in a register across a call. On aarch64 that is
/// x19–x28; the float registers (d8–d15) are excluded deliberately, because a
/// GC pointer is never held in one.
///
/// `#[inline(never)]` so the store cannot be sunk past the scan that reads it.
#[cfg(target_arch = "aarch64")]
#[inline(never)]
fn spill_callee_saved(buf: &mut [usize; CALLEE_SAVED_WORDS]) {
    unsafe {
        std::arch::asm!(
            "stp x19, x20, [{p}, #0]",
            "stp x21, x22, [{p}, #16]",
            "stp x23, x24, [{p}, #32]",
            "stp x25, x26, [{p}, #48]",
            "stp x27, x28, [{p}, #64]",
            p = in(reg) buf.as_mut_ptr(),
            options(nostack, preserves_flags),
        );
    }
}

/// x86-64: rbx, rbp, r12–r15.
#[cfg(target_arch = "x86_64")]
#[inline(never)]
fn spill_callee_saved(buf: &mut [usize; CALLEE_SAVED_WORDS]) {
    unsafe {
        std::arch::asm!(
            "mov [{p} + 0], rbx",
            "mov [{p} + 8], rbp",
            "mov [{p} + 16], r12",
            "mov [{p} + 24], r13",
            "mov [{p} + 32], r14",
            "mov [{p} + 40], r15",
            p = in(reg) buf.as_mut_ptr(),
            options(nostack, preserves_flags),
        );
    }
}

#[cfg(not(any(target_arch = "aarch64", target_arch = "x86_64")))]
#[inline(never)]
fn spill_callee_saved(_buf: &mut [usize; CALLEE_SAVED_WORDS]) {}

// ── Mutator bump region (TLAB) ──────────────────────────────────────────────
//
// The mutator (the thread running HL code — HashLink is !HL_THREADS, so
// there is exactly one) allocates through a private bump region carved out
// of an ordinary Immix block. The fast path is a load, a line-straddle
// check, an add, a compare and a store: no lock, no condvar, no per-object
// memset (the region is zeroed once at refill), no trigger bookkeeping
// (accounted per region). Everything else — broker threads, oversized
// objects, stress mode — takes the locked path unchanged.
//
// Soundness notes:
// * the region's block is in `used_blocks` and `sweep` never frees the
//   block named by `tlab_block`, so a collection mid-region is safe: live
//   objects in it are conservatively marked from the mutator stack like any
//   others, and the bump cursor stays valid because the block stays ours;
// * small objects never straddle a 128-byte line (the straddle check), so
//   their start can be found by searching only that line's metadata;
// * `ASH_GC_STRESS` disables the TLAB outright — stress promises a
//   collection every Nth allocation, and a bump path that skips the counter
//   would quietly break that contract.
//
// The cursor and limit are exported statics so a JIT tier can inline the
// bump sequence later; today they are used from these Rust fast paths.

thread_local! {
    /// This thread's bump cursor and the end of its region.
    ///
    /// Per thread, not per process: the M:N fiber pool runs VM code on every
    /// `ash-vm-*` worker, and a shared cursor would either hand two threads
    /// overlapping memory or — as it did — confine the lock-free path to one
    /// owner thread and send every other worker through the global GC lock on
    /// every allocation. That serialization is what made more workers slower.
    ///
    /// `const`-initialized so the access carries no lazy-init branch.
    ///
    /// One struct rather than one `thread_local!` per field, because each
    /// `thread_local!` is its own TLS lookup: on Mach-O that is a `_tlv_get_addr`
    /// call, and the allocation fast path touched four of them (registered,
    /// cursor, limit, cursor again). Profiling binary_trees, that one symbol was
    /// 26% of the entire run -- more than the collector. The fields are read and
    /// written through a single `TLAB.with`, so the fast path pays one lookup.
    /// Same shape as the fix in `gc_thread_token` above, for the same reason.
    static TLAB: Tlab = const {
        Tlab {
            cur: AtomicUsize::new(0),
            limit: Cell::new(0),
            block: Cell::new(usize::MAX),
            noptr_cur: AtomicUsize::new(0),
            noptr_limit: Cell::new(0),
            noptr_block: Cell::new(usize::MAX),
            objects: Cell::new(std::ptr::null()),
            heap_base: Cell::new(0),
            registered: Cell::new(false),
            polls: AtomicU64::new(0),
            site: AtomicU64::new(0),
            start: AtomicUsize::new(0),
            noptr_start: AtomicUsize::new(0),
        }
    };
}

/// This thread's bump region, plus whether it is a registered mutator.
///
/// `repr(C)`: compiled code bumps `cur` in place (see
/// [`hlp_inline_alloc_layout`]), so the field offsets are an ABI.
#[repr(C)]
struct Tlab {
    /// Bump cursor and the end of the region. The cursor is atomic so that
    /// `hl.Gc.stats()` can read another thread's; the owner still bumps it
    /// with a relaxed load and store, which compile to plain moves.
    cur: AtomicUsize,
    limit: Cell<usize>,
    /// Heap offset of the block this thread is bumping through, so a refill
    /// can hand the previous one back to the sweep.
    block: Cell<usize>,
    /// The same three for pointer-free allocations, which bump through their
    /// own blocks. After `cur`/`limit`/`block` so compiled code's offsets to
    /// those hold.
    noptr_cur: AtomicUsize,
    noptr_limit: Cell<usize>,
    noptr_block: Cell<usize>,
    /// Stable side table, shared atomically with the stopped-world marker.
    /// A bump publishes its boundary before returning the new allocation.
    objects: Cell<*const std::sync::atomic::AtomicU8>,
    heap_base: Cell<usize>,
    /// How many times this thread has entered `gc_safepoint` with a stop
    /// pending. Atomic because the collector reads it, by address, to say
    /// whether a straggler is running safepoint code at all.
    polls: AtomicU64,
    /// The last blocking place this thread entered, as a `SITE_*` code. Only
    /// written on paths that can wait, so it costs nothing in a loop that is
    /// merely running -- and a straggler still showing the site it entered
    /// two seconds ago is a straggler stuck there.
    site: AtomicU64,
    /// Whether this thread is registered with `MUTATOR_WORLD`. Lives here only
    /// because the allocation fast path reads it: keeping it in its own
    /// `thread_local!` made every allocation pay a second TLS lookup.
    registered: Cell<bool>,
    /// Where the current region of each kind began, so the bytes bumped out of
    /// it are `cur - start`. Written only under the GC lock, when a region is
    /// adopted or retired; after the fields compiled code addresses.
    start: AtomicUsize,
    noptr_start: AtomicUsize,
}

/// Largest object the bump region serves. At one line, nothing in the
/// region ever needs an `alloc_sizes` span entry.
const TLAB_MAX_OBJ: usize = LINE_SIZE;

/// The current thread's identity, cheap enough for a per-allocation check.
///
/// `libc::pthread_self` was 15.8% of an allocation-bound profile — it is a
/// real function call. On macOS/aarch64 the pthread pointer lives in
/// TPIDRRO_EL0, so reading the register directly is the same value for one
/// instruction. (The low bits carry the CPU number on some OS versions;
/// masking 3 bits matches what libpthread itself does — and both sides of
/// every comparison go through this same function, so even a masking
/// difference could not produce a false positive.)
#[inline(always)]
fn thread_self_fast() -> u64 {
    // A wasm thread is another instance of the module over the same memory,
    // and the one thing that is its own is its thread-local block: `__tls_base`
    // differs per thread, so the address of any thread-local is distinct per
    // thread, stable for the thread's life, and one add to read. That is the
    // identity everything in this file keys on -- which mutator is which,
    // whose TLAB a block is, who asked to stop the world and who must answer.
    //
    // This used to be the constant 1, from before the target had threads.
    // With threads that constant made every worker and main the same
    // mutator: one record in the world, overwritten by whoever registered
    // last; one TLAB entry, bump-allocated into by two threads at once; and a
    // collector that saw no other mutator, so never stopped anyone and marked
    // a heap another thread was still writing. `stop=0.00ms` in the stats was
    // not a fast rendezvous. It was nobody to wait for.
    #[cfg(target_family = "wasm")]
    {
        thread_local! {
            static IDENTITY: u8 = const { 0 };
        }
        IDENTITY.with(|slot| slot as *const u8 as u64)
    }
    // One agent, one identity. A target with no threads still has to answer,
    // and a constant is the honest answer rather than a syscall that lies.
    #[cfg(not(any(unix, windows, target_family = "wasm")))]
    {
        1
    }
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    unsafe {
        let tpidrro: u64;
        std::arch::asm!("mrs {}, TPIDRRO_EL0", out(reg) tpidrro, options(nomem, nostack, preserves_flags));
        tpidrro & !0x7
    }
    // Linux/x86_64: glibc's pthread_self IS a load of the TCB self-pointer
    // at fs:0x10 (offsetof(struct pthread, header.self)), so read it
    // directly and skip the PLT. This is the same trick the macOS/aarch64
    // arm above already uses, on the platform CI and the bench box actually
    // run: an allocation-bound profile there showed 16.4% of samples in
    // libc with pthread_self on top, from ~900MB of allocation going
    // through on_mutator once per object.
    //
    // A wrong value here degrades rather than breaks: on_mutator would
    // answer false and allocation would take the locked path, which is
    // slower and still correct.
    #[cfg(all(target_os = "linux", target_arch = "x86_64"))]
    unsafe {
        let tp: u64;
        std::arch::asm!(
            "mov {}, qword ptr fs:[0x10]",
            out(reg) tp,
            options(nomem, nostack, preserves_flags)
        );
        tp
    }
    // Linux/aarch64 keeps its thread pointer in TPIDR_EL0, same idea.
    #[cfg(all(target_os = "linux", target_arch = "aarch64"))]
    unsafe {
        let tp: u64;
        std::arch::asm!("mrs {}, TPIDR_EL0", out(reg) tp, options(nomem, nostack, preserves_flags));
        tp
    }
    // Windows has no pthreads, and its cheapest identity is the thread id:
    // GetCurrentThreadId is a TEB field read behind a stub, so the same
    // "not a real function call" property holds.
    #[cfg(windows)]
    unsafe {
        GetCurrentThreadId() as u64
    }
    #[cfg(all(
        unix,
        not(all(target_os = "macos", target_arch = "aarch64")),
        not(all(target_os = "linux", target_arch = "x86_64")),
        not(all(target_os = "linux", target_arch = "aarch64"))
    ))]
    unsafe {
        libc::pthread_self() as u64
    }
}

// ── Registered mutators and stop-the-world rendezvous ──────────────────────
//
// The heap lock protects allocator metadata; it cannot also be the rendezvous
// lock. A collector owns that lock while waiting, and another mutator may
// already be asleep trying to acquire it. The registry therefore has its own
// mutex/condition variable and AIR V2 polls publish machine-stack state here.

#[derive(Clone)]
struct MutatorSnapshot {
    thread: u64,
    stack_top: usize,
    stack_sp: usize,
    saved_regs: [usize; CALLEE_SAVED_WORDS],
    scan_ranges: Vec<(usize, usize)>,
}

struct MutatorRecord {
    thread: u64,
    /// The thread's `pthread_t`, to interrupt it and say where it is when a
    /// world stop waits on it (see `crate::stall`).
    #[cfg(unix)]
    pthread: libc::pthread_t,
    /// How this thread came to be a mutator. Only used to explain a slow world
    /// stop: the three kinds reach a safepoint by quite different means, and
    /// which one is late is the whole diagnosis.
    role: &'static str,
    stack_top: usize,
    stopped_sp: usize,
    saved_regs: [usize; CALLEE_SAVED_WORDS],
    blocking_depth: u32,
    parked: bool,
    scan_ranges: Vec<(usize, usize)>,
    staged_scan_ranges: Vec<(usize, usize)>,
    /// A live view of the mutator's range table: `(ranges, len)`, both raw
    /// pointers into memory it owns for as long as it is registered.
    ///
    /// Publishing by copy costs the world lock and an O(depth) copy on every
    /// interpreted call, which is most of what a recursive program does. With
    /// a view, a call writes one entry and bumps a length, and the copy
    /// happens once per collection instead -- at the snapshot below, where the
    /// mutator is already stopped and the table cannot move under us.
    scan_live: Option<(usize, usize)>,
    /// This thread's safepoint counter, and what it read when the stop was
    /// requested. A straggler that has not moved it has not run `gc_safepoint`
    /// at all -- it is stuck in something -- while one that has is running it
    /// and leaving without parking, which is a different fault entirely. The
    /// message could never tell those apart.
    ///
    /// A raw address rather than a shared counter: the target lives in the
    /// thread's own `Tlab`, which outlives the record, and reading it costs
    /// the collector one atomic load.
    polls: usize,
    polls_at_stop: u64,
    /// Where this thread last entered a place it could wait. See `mark_site`.
    site: usize,
    /// This thread's `Tlab`, so `hl.Gc.stats()` can add up the bytes its
    /// current bump regions have handed out. Valid until the record is
    /// removed, which happens before the thread's storage goes.
    tlab: usize,
    /// Since when this thread has been idle: blocking, with only short turns
    /// between waits. What the idle collector waits on; see `world_idle`.
    idle_since: Option<Instant>,
    /// How long it ran between waits since `idle_since`.
    ran: Duration,
    /// How many waits it has entered since `idle_since`.
    waits: u32,
    /// When it last left a blocking wait, while it is running.
    woke_at: Option<Instant>,
}

#[derive(Default)]
struct MutatorWorldState {
    stop_requested: bool,
    collector: u64,
    mutators: Vec<MutatorRecord>,
}

struct MutatorWorld {
    state: std::sync::Mutex<MutatorWorldState>,
    changed: std::sync::Condvar,
}

static MUTATOR_WORLD: LazyLock<MutatorWorld> = LazyLock::new(|| MutatorWorld {
    state: std::sync::Mutex::new(MutatorWorldState::default()),
    changed: std::sync::Condvar::new(),
});
static GC_STOP_REQUESTED: AtomicBool = AtomicBool::new(false);

/// How long the collector waits for every mutator to reach a safepoint before
/// giving up on this collection.
///
/// Stopping the world is normally microseconds. This is not a budget so much
/// as the point past which waiting is worse than not collecting: by then the
/// program has been frozen long enough that a deferred collection is the
/// better of two bad outcomes.
const STOP_THE_WORLD_DEADLINE: std::time::Duration = std::time::Duration::from_millis(2000);
/// When the current stop was asked for, as nanoseconds since the process's
/// first collection. A thread that takes a long time to arrive reports where
/// it was — the collector cannot walk another thread's stack, but the thread
/// itself can, once it gets here.
static GC_STOP_ASKED_NS: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
static GC_EPOCH: LazyLock<Instant> = LazyLock::new(Instant::now);

fn register_current_mutator(stack_top: usize, role: &'static str) {
    if stack_top == 0 {
        return;
    }
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    while world.stop_requested && world.collector != thread {
        world = MUTATOR_WORLD.changed.wait(world).unwrap();
    }
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.stack_top = stack_top;
    } else {
        world.mutators.push(MutatorRecord {
            thread,
            #[cfg(unix)]
            pthread: unsafe { libc::pthread_self() },
            role,
            stack_top,
            stopped_sp: 0,
            saved_regs: [0; CALLEE_SAVED_WORDS],
            blocking_depth: 0,
            parked: false,
            scan_ranges: Vec::new(),
            staged_scan_ranges: Vec::new(),
            scan_live: None,
            polls: TLAB.with(|t| &t.polls as *const AtomicU64 as usize),
            polls_at_stop: 0,
            site: TLAB.with(|t| &t.site as *const AtomicU64 as usize),
            tlab: TLAB.with(|t| t as *const Tlab as usize),
            idle_since: None,
            ran: Duration::ZERO,
            waits: 0,
            woke_at: None,
        });
    }
    TLAB.with(|t| t.registered.set(true));
    publish_tlab_for_inline_alloc();
}

/// Register the current OS worker using the platform's real stack boundary.
/// A guessed `sp + N` can cross an unmapped guard page and make conservative
/// scanning fault, especially with custom thread stack sizes.
#[cfg(any(not(target_family = "wasm"), target_feature = "atomics"))]
pub(crate) fn gc_register_current_os_thread() {
    #[cfg(any(target_os = "macos", target_os = "ios"))]
    let stack_top = unsafe { libc::pthread_get_stackaddr_np(libc::pthread_self()) as usize };

    #[cfg(any(target_os = "linux", target_os = "android"))]
    let stack_top = unsafe {
        let mut attr: libc::pthread_attr_t = mem::zeroed();
        let mut top = 0usize;
        if libc::pthread_getattr_np(libc::pthread_self(), &mut attr) == 0 {
            let mut base: *mut c_void = ptr::null_mut();
            let mut size: libc::size_t = 0;
            if libc::pthread_attr_getstack(&attr, &mut base, &mut size) == 0 && !base.is_null() {
                top = base as usize + size;
            }
            libc::pthread_attr_destroy(&mut attr);
        }
        top
    };

    #[cfg(windows)]
    let stack_top = unsafe {
        let mut low = 0usize;
        let mut high = 0usize;
        windows_sys::Win32::System::Threading::GetCurrentThreadStackLimits(&mut low, &mut high);
        high
    };

    // A thread's stack on WebAssembly is a block its own allocator handed it,
    // anywhere in linear memory, and no libc call says how big. What is known
    // is that this runs in the thread's OUTERMOST frame -- it is the first
    // thing `worker_main` does -- so every root that thread will ever hold is
    // below this local, and the top is here.
    //
    // A megabyte above it is not an over-scan on this target, it is a read
    // past the end of linear memory. Which traps, and traps inside whatever
    // allocation triggered the collection: `hlp_alloc_obj`, out of bounds, on
    // a thread that had done nothing wrong.
    #[cfg(target_family = "wasm")]
    let stack_top = {
        let anchor = 0usize;
        // This frame's own slots, and nothing above them.
        (&anchor as *const usize as usize) + mem::size_of::<usize>() * 8
    };

    #[cfg(not(any(
        target_os = "macos",
        target_os = "ios",
        target_os = "linux",
        target_os = "android",
        windows,
        target_family = "wasm"
    )))]
    let stack_top = {
        let anchor = 0usize;
        (&anchor as *const usize as usize) + 1024 * 1024
    };

    if stack_top != 0 {
        register_current_mutator(stack_top, "os-worker");
    }
}

#[cfg(any(not(target_family = "wasm"), target_feature = "atomics"))]
pub(crate) fn gc_unregister_current_os_thread() {
    unregister_current_mutator();
}

fn unregister_current_mutator() {
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    // The bytes move from this thread's regions to the retired total while a
    // reader of either is excluded, so a read never sees them in both places
    // or in neither.
    TLAB.with(|t| {
        alloc_meter::retire(t, false);
        alloc_meter::retire(t, true);
    });
    world.mutators.retain(|m| m.thread != thread);
    TLAB.with(|t| t.registered.set(false));
    MUTATOR_WORLD.changed.notify_all();
    drop(world);
    withdraw_tlab_for_inline_alloc();

    // The region goes back to the sweep with the thread that owned it.
    release_tlab_region(&mut gc_locked());
}

#[inline]
fn current_mutator_registered() -> bool {
    TLAB.with(|t| t.registered.get())
}

/// Park a registered mutator at an AIR V2 or allocation safepoint.
///
/// The spill buffer remains in this frame for the whole condition-variable
/// wait, so `stopped_sp` describes live memory until the collector releases
/// the world. Its copied words also cover architectures whose compiler keeps
/// the only reference in a callee-saved register.
#[inline(never)]
pub(crate) fn gc_safepoint() {
    if !GC_STOP_REQUESTED.load(Ordering::Acquire) {
        return;
    }
    // Only ever reached with a stop pending, so the steady-state cost of this
    // is the branch above and nothing else.
    TLAB.with(|t| t.polls.fetch_add(1, Ordering::Relaxed));
    if !current_mutator_registered() {
        return;
    }
    mark_site(SITE_SAFEPOINT_WORLD_LOCK);
    let thread = thread_self_fast();
    let mut saved_regs = [0usize; CALLEE_SAVED_WORDS];
    spill_callee_saved(&mut saved_regs);
    let sp = ImmixAllocator::current_stack_addr().min(saved_regs.as_ptr() as usize);

    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if !world.stop_requested || world.collector == thread {
        return;
    }
    let Some(index) = world.mutators.iter().position(|m| m.thread == thread) else {
        return;
    };
    {
        let record = &mut world.mutators[index];
        record.stopped_sp = sp;
        record.saved_regs = saved_regs;
        record.parked = true;
    }
    // Arriving late is the interesting case: the collector can name which
    // thread it waited on but not what that thread was doing, and only the
    // thread itself can answer that.
    //
    // Capture the frames here, but resolve and print them after the world
    // restarts. Symbolication takes tens of milliseconds, and this thread is
    // holding MUTATOR_WORLD -- the lock the collector must retake to notice
    // that we just parked. Reporting from inside it therefore lengthens the
    // very stop being reported, and when two threads arrive late they
    // symbolicate one behind the other. Measured on MBHaxe: two stragglers,
    // 197.9ms and 254.7ms, for a stop whose mark and sweep together were 12ms.
    let late = if gc_stats_enabled() {
        let asked = GC_STOP_ASKED_NS.load(Ordering::Relaxed);
        let waited_ms = (GC_EPOCH.elapsed().as_nanos() as u64).saturating_sub(asked) as f64 / 1e6;
        (waited_ms > 20.0).then(|| (waited_ms, std::backtrace::Backtrace::force_capture()))
    } else {
        None
    };
    MUTATOR_WORLD.changed.notify_all();
    while world.stop_requested {
        world = MUTATOR_WORLD.changed.wait(world).unwrap();
    }
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.parked = false;
        record.stopped_sp = 0;
    }
    mark_site(SITE_RUNNING);
    drop(world);
    if let Some((waited_ms, frames)) = late {
        eprintln!(
            "[gc] thread {:#x} reached a safepoint {:.1}ms after the stop was asked for; it was at:\n{}",
            thread, waited_ms, frames
        );
    }
}

/// Publish or retire the saved context used while an HDLL/native call blocks
/// its OS worker. Execution of HL code while marked blocking violates the
/// HashLink contract: the collector is allowed to scan this saved context
/// without waiting for another AIR V2 poll.
pub(crate) fn gc_set_blocking(blocking: bool) -> bool {
    if !current_mutator_registered() {
        return false;
    }
    if blocking {
        gc_safepoint();
    }
    mark_site(if blocking {
        SITE_ENTER_BLOCKING
    } else {
        SITE_LEAVE_BLOCKING
    });
    let thread = thread_self_fast();
    let mut saved_regs = [0usize; CALLEE_SAVED_WORDS];
    spill_callee_saved(&mut saved_regs);
    let sp = ImmixAllocator::current_stack_addr().min(saved_regs.as_ptr() as usize);
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    let Some(index) = world.mutators.iter().position(|m| m.thread == thread) else {
        return false;
    };

    if blocking {
        let record = &mut world.mutators[index];
        if record.blocking_depth == 0 {
            // A UI loop waits in short slices with a brief turn between
            // them, so idleness spans waits: it ends only when the turns
            // add up to more than `IDLE_DUTY` of the time since it began.
            let now = Instant::now();
            if let Some(woke) = record.woke_at.take() {
                record.ran += now - woke;
            }
            let since = *record.idle_since.get_or_insert(now);
            if record.ran.as_secs_f64() > (now - since).as_secs_f64() * IDLE_DUTY {
                record.idle_since = Some(now);
                record.ran = Duration::ZERO;
                record.waits = 0;
            }
            record.waits = record.waits.saturating_add(1);
        }
        record.blocking_depth = record.blocking_depth.saturating_add(1);
        record.stopped_sp = sp;
        record.saved_regs = saved_regs;
        MUTATOR_WORLD.changed.notify_all();
        drop(world);
        start_idle_collector();
        return true;
    }
    if world.mutators[index].blocking_depth == 0 {
        return false;
    }
    world.mutators[index].blocking_depth -= 1;
    if world.mutators[index].blocking_depth != 0 {
        return true;
    }
    world.mutators[index].woke_at = Some(Instant::now());

    // A thread leaving its native blocking section while collection is in
    // progress joins the parked mutators before it may execute HL again.
    if world.stop_requested && world.collector != thread {
        world.mutators[index].stopped_sp = sp;
        world.mutators[index].saved_regs = saved_regs;
        world.mutators[index].parked = true;
        MUTATOR_WORLD.changed.notify_all();
        while world.stop_requested {
            world = MUTATOR_WORLD.changed.wait(world).unwrap();
        }
        if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
            record.parked = false;
            record.stopped_sp = 0;
        }
    } else {
        world.mutators[index].stopped_sp = 0;
    }
    mark_site(SITE_RUNNING);
    true
}

struct StoppedWorld {
    snapshots: Vec<MutatorSnapshot>,
    requested: bool,
    /// Whether every mutator actually stopped. False means the attempt was
    /// abandoned, and nothing may be scanned.
    stopped: bool,
}

impl Drop for StoppedWorld {
    fn drop(&mut self) {
        if !self.requested {
            return;
        }
        let mut world = MUTATOR_WORLD.state.lock().unwrap();
        world.stop_requested = false;
        world.collector = 0;
        GC_STOP_REQUESTED.store(false, Ordering::Release);
        MUTATOR_WORLD.changed.notify_all();
    }
}

/// A mutator's safepoint counter, by the address it published. Zero for a
/// record that never published one.
/// The blocking places a thread can be, for the straggler report.
pub(crate) const SITE_SAFEPOINT_WORLD_LOCK: u64 = 1;
pub(crate) const SITE_ENTER_BLOCKING: u64 = 2;
pub(crate) const SITE_LEAVE_BLOCKING: u64 = 3;
pub(crate) const SITE_LOCK_INNER: u64 = 4;
pub(crate) const SITE_LOCK_CONDVAR: u64 = 5;
pub(crate) const SITE_TLAB_REFILL: u64 = 6;
/// Written by `fiber::worker_main`, which is compiled only where the pool has
/// OS threads to run on. The name stays in `SITE_NAMES` either way, so the
/// numbering matches on every target.
#[cfg_attr(
    not(any(not(target_family = "wasm"), target_feature = "atomics")),
    allow(dead_code)
)]
pub(crate) const SITE_SCHEDULER_IDLE: u64 = 7;
pub(crate) const SITE_RUNNING: u64 = 0;

const SITE_NAMES: [&str; 8] = [
    "running",
    "safepoint-world-lock",
    "enter-blocking",
    "leave-blocking",
    "gclock-inner",
    "gclock-condvar",
    "tlab-refill",
    "scheduler-idle",
];

/// Record that this thread is entering (or has left) a place it can wait.
#[inline]
pub(crate) fn mark_site(site: u64) {
    TLAB.with(|t| t.site.store(site, Ordering::Relaxed));
}

fn read_site(at: usize) -> u64 {
    if at == 0 {
        return 0;
    }
    unsafe { (*(at as *const AtomicU64)).load(Ordering::Relaxed) }
}

fn read_polls(at: usize) -> u64 {
    if at == 0 {
        return 0;
    }
    unsafe { (*(at as *const AtomicU64)).load(Ordering::Relaxed) }
}

fn stop_mutator_world() -> StoppedWorld {
    let collector = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    let needs_stop = world.mutators.iter().any(|m| m.thread != collector);
    if needs_stop {
        world.stop_requested = true;
        world.collector = collector;
        GC_STOP_ASKED_NS.store(GC_EPOCH.elapsed().as_nanos() as u64, Ordering::Relaxed);
        GC_STOP_REQUESTED.store(true, Ordering::Release);
        for record in world.mutators.iter_mut() {
            record.polls_at_stop = read_polls(record.polls);
        }
        crate::rt::request_fiber_poll();
        // A mutator may already be sleeping in the GC-lock slow path. Wake it
        // so it can observe the stop request and publish its stack.
        GC_LOCK.wake_for_world_stop();
        // Bounded waits rather than one open-ended one, so a slow mutator can
        // be named. Stopping the world is normally microseconds; when it is
        // not, the question is always which thread had not reached a
        // safepoint, and an untimed wait cannot answer it.
        let began = Instant::now();
        let mut reported = false;
        let mut abandoned = false;
        while world
            .mutators
            .iter()
            .any(|m| m.thread != collector && !m.parked && m.blocking_depth == 0)
        {
            // A thread inside a native call that never announced itself as
            // blocking reaches no safepoint until that call returns, and this
            // wait had no end. That is not a slow collection: it is the whole
            // VM stopped for as long as some library takes.
            //
            // Not hypothetical. HashLink's ssl.hdll performs a blocking
            // mbedtls read without calling hl_blocking, so a TLS read in a
            // game froze every other thread until the peer answered -- or
            // permanently, if it never did.
            //
            // A collector cannot scan a thread that is still running, so the
            // only safe answer is to not collect. Giving up costs a deferred
            // collection; waiting costs the program.
            if began.elapsed() >= STOP_THE_WORLD_DEADLINE {
                abandoned = true;
                break;
            }
            let (guard, timed_out) = MUTATOR_WORLD
                .changed
                .wait_timeout(world, std::time::Duration::from_millis(20))
                .unwrap();
            world = guard;
            if timed_out.timed_out() && !reported && gc_stats_enabled() {
                reported = true;
                let stragglers: Vec<String> = world
                    .mutators
                    .iter()
                    .filter(|m| m.thread != collector && !m.parked && m.blocking_depth == 0)
                    .map(|m| format!("{} {:#x}", m.role, m.thread))
                    .collect();
                eprintln!(
                    "[gc] world stop waiting {:.1}ms on {} of {} mutators: {}",
                    began.elapsed().as_secs_f64() * 1e3,
                    stragglers.len(),
                    world.mutators.len(),
                    stragglers.join(", ")
                );
                #[cfg(unix)]
                for m in world
                    .mutators
                    .iter()
                    .filter(|m| m.thread != collector && !m.parked && m.blocking_depth == 0)
                {
                    let frames: Vec<String> = crate::stall::sample(m.pthread, m.stack_top)
                        .into_iter()
                        .map(crate::stall::name)
                        .collect();
                    eprintln!("[gc]   {} {:#x} is at: {}", m.role, m.thread, frames.join(" <- "));
                }
            }
        }
        if reported {
            eprintln!(
                "[gc] world stopped after {:.1}ms",
                began.elapsed().as_secs_f64() * 1e3
            );
        }
        if abandoned {
            let stragglers: Vec<String> = world
                .mutators
                .iter()
                .filter(|m| m.thread != collector && !m.parked && m.blocking_depth == 0)
                .map(|m| format!("{} {:#x}", m.role, m.thread))
                .collect();
            // The whole table, not just who is late. Naming the straggler
            // says nothing about why it is one, and the answers that look
            // alike from outside are told apart here: two records sharing a
            // thread id means one of them can never be the one `gc_safepoint`
            // parks, and a straggler already marked blocking means the count
            // and the filter disagree.
            if gc_stats_enabled() {
                let table: Vec<String> = world
                    .mutators
                    .iter()
                    .map(|m| {
                        format!(
                            "{} {:#x}{}{}{}",
                            m.role,
                            m.thread,
                            if m.thread == collector {
                                " collector"
                            } else {
                                ""
                            },
                            if m.parked { " parked" } else { "" },
                            if m.blocking_depth != 0 {
                                format!(" blocking={}", m.blocking_depth)
                            } else {
                                format!(
                                    " polls={} at={}",
                                    read_polls(m.polls).saturating_sub(m.polls_at_stop),
                                    SITE_NAMES[(read_site(m.site) as usize).min(7)]
                                )
                            },
                        )
                    })
                    .collect();
                eprintln!("[gc] mutators: {}", table.join(" | "));
            }
            GC_STATS.stops_abandoned.fetch_add(1, Ordering::Relaxed);
            // Once by default: a program that does this does it repeatedly,
            // and a line per collection would bury everything else.
            static SAID: std::sync::Once = std::sync::Once::new();
            let mut first = false;
            SAID.call_once(|| first = true);
            if first || gc_stats_enabled() {
                eprintln!(
                    "[gc] gave up stopping the world after {:.0}ms; {} of {} mutators \
                     never reached a safepoint ({}). Collection deferred. A native call \
                     that blocks without calling hl_blocking looks exactly like this.",
                    began.elapsed().as_secs_f64() * 1e3,
                    stragglers.len(),
                    world.mutators.len(),
                    stragglers.join(", ")
                );
            }
            return StoppedWorld {
                snapshots: Vec::new(),
                requested: needs_stop,
                stopped: false,
            };
        }
    }
    let snapshots = world
        .mutators
        .iter()
        .map(|m| MutatorSnapshot {
            thread: m.thread,
            stack_top: m.stack_top,
            stack_sp: m.stopped_sp,
            saved_regs: m.saved_regs,
            scan_ranges: match m.scan_live {
                // SAFETY: the mutator is stopped, and it owns this table for
                // as long as it is registered. A stop only lands at a
                // safepoint, never between an entry's write and the length
                // bump that publishes it.
                Some((ranges, len)) if ranges != 0 && len != 0 => unsafe {
                    let n = *(len as *const usize);
                    std::slice::from_raw_parts(ranges as *const (usize, usize), n)
                        .iter()
                        .copied()
                        .filter(|&(a, sz)| a != 0 && sz != 0)
                        .collect()
                },
                _ => m.scan_ranges.clone(),
            },
        })
        .collect();
    StoppedWorld {
        snapshots,
        requested: needs_stop,
        stopped: true,
    }
}

/// Copy the registered mutator thread handles into `out`, returning how many
/// were written.
///
/// The sampling profiler interrupts one thread, the one that started it, which
/// makes a worker invisible: a fiber worker holding up a world stop for 350ms
/// leaves no trace in a profile that never signals it. On unix the handles are
/// each mutator's `pthread_t`, so they can be signalled directly.
///
/// `try_lock`, deliberately: the sampler must never block on the world lock,
/// least of all while a collection holds it. A tick that finds it contended
/// simply samples nothing.
///
/// # Safety
/// `out` must be valid for `cap` `u64` writes.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_registered_threads(out: *mut u64, cap: usize) -> usize {
    unsafe { crate::rt::gc_registered_threads(out, cap) }
}

pub(crate) unsafe extern "C" fn gc_registered_threads(out: *mut u64, cap: usize) -> usize {
    unsafe {
        if out.is_null() || cap == 0 {
            return 0;
        }
        let Ok(world) = MUTATOR_WORLD.state.try_lock() else {
            return 0;
        };
        let n = world.mutators.len().min(cap);
        for (i, m) in world.mutators.iter().take(n).enumerate() {
            // The thread's `pthread_t`: the GC's own identity is the same
            // word on Linux, but the TSD base on macOS arm64, which no
            // `pthread_*` call accepts.
            #[cfg(unix)]
            {
                // `pthread_t` is `u64` on Linux and a pointer on macOS.
                #[allow(clippy::unnecessary_cast)]
                {
                    *out.add(i) = m.pthread as u64;
                }
            }
            #[cfg(not(unix))]
            {
                *out.add(i) = m.thread;
            }
        }
        n
    }
}

fn mutator_scan_range_count() -> usize {
    MUTATOR_WORLD
        .state
        .lock()
        .unwrap()
        .mutators
        .iter()
        .map(|m| m.scan_ranges.len())
        .sum()
}

fn clear_current_scan_ranges() {
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.staged_scan_ranges.clear();
    }
}

fn add_current_scan_range(start: usize, size: usize) {
    if start == 0 || size == 0 {
        return;
    }
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.staged_scan_ranges.push((start, size));
    }
}

fn publish_current_scan_ranges() {
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.scan_ranges = mem::take(&mut record.staged_scan_ranges);
    }
}

/// Replace this mutator's published scan set in one hold of the world lock.
///
/// Built in place on `scan_ranges` rather than staged and swapped. No observer
/// can read that vector without this mutex — `mark_roots` and `sweep` work
/// from snapshots cloned under it — so the intermediate state is unobservable
/// and publication is atomic either way. Staging would leave the PREVIOUS set
/// sitting in `staged_scan_ranges` afterwards, and those addresses are
/// interpreter frame register buffers that go straight back to the frame pool;
/// keeping "staged is empty after a publish" means a later stray
/// `hlp_gc_scan_roots_done` cannot republish freed memory as roots. Clearing in
/// place also retains the vector's capacity, so publishing a steady root set
/// allocates nothing.
fn set_current_scan_ranges(ranges: &[(usize, usize)]) {
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.scan_ranges.clear();
        record
            .scan_ranges
            .extend(ranges.iter().copied().filter(|&(a, s)| a != 0 && s != 0));
    }
}

/// How compiled code reaches this thread's [`Tlab`] without a call.
///
/// `kind` 1: the struct sits at `thread pointer + offset`, the same offset
/// on every thread (static TLS). `kind` 2: its address is thread-specific
/// data slot `offset` (macOS, `TPIDRRO_EL0 & !7` indexes the slots). `kind`
/// 0: not available, compiled code calls the allocator. The remaining
/// fields are the byte offsets of the words the bump reads and writes, and
/// the allocator's constants.
#[repr(C)]
pub struct InlineAllocLayout {
    pub kind: u32,
    pub cur: u32,
    pub limit: u32,
    pub objects: u32,
    pub heap_base: u32,
    pub line: u32,
    pub quantum: u32,
    pub max_obj: u32,
    pub offset: i64,
}

/// `ASH_INLINE_ALLOC=0` keeps every allocation in the runtime. Safe.
fn inline_alloc_enabled() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| {
        !matches!(
            std::env::var("ASH_INLINE_ALLOC").as_deref(),
            Ok("0") | Ok("off")
        )
    })
}

/// The thread pointer compiled code can read in one instruction.
#[cfg(all(
    target_os = "linux",
    any(target_arch = "x86_64", target_arch = "aarch64")
))]
#[inline(always)]
fn thread_pointer() -> usize {
    let tp: usize;
    #[cfg(target_arch = "x86_64")]
    unsafe {
        std::arch::asm!("mov {}, qword ptr fs:[0]", out(reg) tp, options(nomem, nostack, preserves_flags));
    }
    #[cfg(target_arch = "aarch64")]
    unsafe {
        std::arch::asm!("mrs {}, TPIDR_EL0", out(reg) tp, options(nomem, nostack, preserves_flags));
    }
    tp
}

#[cfg(all(target_os = "macos", target_arch = "aarch64"))]
static TLAB_TSD_KEY: OnceLock<Option<libc::pthread_key_t>> = OnceLock::new();

/// On macOS the struct's address goes into a thread-specific-data slot,
/// which is what compiled code indexes; on the other platforms the static
/// TLS offset needs no publishing.
fn publish_tlab_for_inline_alloc() {
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    {
        let key = TLAB_TSD_KEY.get_or_init(|| {
            let mut key: libc::pthread_key_t = 0;
            (unsafe { libc::pthread_key_create(&mut key, None) } == 0).then_some(key)
        });
        if let Some(key) = key {
            let addr = TLAB.with(|t| t as *const Tlab as *const c_void);
            unsafe {
                libc::pthread_setspecific(*key, addr);
            }
        }
    }
}

fn withdraw_tlab_for_inline_alloc() {
    #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
    if let Some(Some(key)) = TLAB_TSD_KEY.get() {
        unsafe {
            libc::pthread_setspecific(*key, ptr::null());
        }
    }
}

/// The platform half of the layout: `(kind, offset)`, checked once.
fn inline_alloc_locator() -> (u32, i64) {
    static V: OnceLock<(u32, i64)> = OnceLock::new();
    *V.get_or_init(|| {
        if !inline_alloc_enabled() || !tlab_enabled() {
            return (0, 0);
        }
        #[cfg(all(target_os = "linux", any(target_arch = "x86_64", target_arch = "aarch64")))]
        {
            let here = TLAB.with(|t| t as *const Tlab as usize) as i64 - thread_pointer() as i64;
            // Static TLS keeps the same distance from the thread pointer on
            // every thread; a dynamically allocated block does not.
            let there = std::thread::spawn(|| {
                TLAB.with(|t| t as *const Tlab as usize) as i64 - thread_pointer() as i64
            })
            .join()
            .unwrap_or(here + 1);
            return if here == there { (1, here) } else { (0, 0) };
        }
        #[cfg(all(target_os = "macos", target_arch = "aarch64"))]
        {
            let Some(Some(key)) = TLAB_TSD_KEY.get() else {
                return (0, 0);
            };
            // The slot read the way compiled code reads it must agree with
            // the library on a thread that published its struct.
            let ok = std::thread::spawn(move || unsafe {
                let addr = TLAB.with(|t| t as *const Tlab as *const c_void);
                libc::pthread_setspecific(*key, addr);
                let tsd: usize;
                std::arch::asm!("mrs {}, TPIDRRO_EL0", out(reg) tsd, options(nomem, nostack, preserves_flags));
                let slot = *(((tsd & !7) as *const *const c_void).add(*key as usize));
                libc::pthread_setspecific(*key, ptr::null());
                slot == addr
            })
            .join()
            .unwrap_or(false);
            return if ok { (2, *key as i64) } else { (0, 0) };
        }
        #[allow(unreachable_code)]
        (0, 0)
    })
}

/// Fill `out` with how compiled code may bump-allocate into this thread's
/// region. `kind` 0 says it may not.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_inline_alloc_layout(out: *mut InlineAllocLayout) {
    unsafe {
        let (kind, offset) = inline_alloc_locator();
        *out = InlineAllocLayout {
            kind,
            cur: std::mem::offset_of!(Tlab, cur) as u32,
            limit: std::mem::offset_of!(Tlab, limit) as u32,
            objects: std::mem::offset_of!(Tlab, objects) as u32,
            heap_base: std::mem::offset_of!(Tlab, heap_base) as u32,
            line: LINE_SIZE as u32,
            quantum: ALLOC_QUANTUM as u32,
            max_obj: TLAB_MAX_OBJ as u32,
            offset,
        };
    }
}

/// TLAB enabled? Off under stress, and via ASH_GC_TLAB=0.
fn tlab_enabled() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| {
        gc_stress_every() == 0
            && !matches!(std::env::var("ASH_GC_TLAB").as_deref(), Ok("0") | Ok("off"))
    })
}

/// The allocation entry point for runtime helpers.
///
/// Returns zeroed memory (the invariant every caller of the old
/// `gc_locked().allocate(..)` relied on), taking the mutator's bump region
/// when it can and the locked path when it cannot.
pub fn gc_alloc(size: usize) -> Option<NonNull<u8>> {
    gc_alloc_kind(size, false)
}

/// Zeroed memory that will never hold a pointer into the heap. Lives in its
/// own blocks, which the marker keeps but never scans.
pub fn gc_alloc_noptr(size: usize) -> Option<NonNull<u8>> {
    gc_alloc_kind(size, true)
}

#[inline(always)]
fn gc_alloc_kind(size: usize, noptr: bool) -> Option<NonNull<u8>> {
    let aligned = (size.max(8) + 15) & !15;
    if aligned <= TLAB_MAX_OBJ && tlab_enabled() {
        // One TLS lookup for the whole sequence -- see `TLAB`.
        enum Step {
            Bumped(usize),
            Refill,
            Unregistered,
        }
        let step = TLAB.with(|t| {
            if !t.registered.get() {
                return Step::Unregistered;
            }
            let (cur_cell, limit_cell) = if noptr {
                (&t.noptr_cur, &t.noptr_limit)
            } else {
                (&t.cur, &t.limit)
            };
            let cur = cur_cell.load(Ordering::Relaxed);
            if cur != 0 {
                let mut p = cur;
                if (p & (LINE_SIZE - 1)) + aligned > LINE_SIZE {
                    p = (p + LINE_SIZE - 1) & !(LINE_SIZE - 1);
                }
                let np = p + aligned;
                if np <= limit_cell.get() {
                    unsafe {
                        let slot = &*t.objects.get().add((p - t.heap_base.get()) / ALLOC_QUANTUM);
                        if check_fresh() {
                            shadow_claim(p - t.heap_base.get(), aligned, "bump");
                        }
                        slot.store((aligned / ALLOC_QUANTUM) as u8, Ordering::Relaxed);
                    }
                    cur_cell.store(np, Ordering::Relaxed);
                    return Step::Bumped(p);
                }
            }
            Step::Refill
        });
        match step {
            // Pre-zeroed at refill.
            Step::Bumped(p) => return Some(unsafe { NonNull::new_unchecked(p as *mut u8) }),
            Step::Refill => return tlab_refill_then_alloc(aligned, noptr),
            Step::Unregistered => {}
        }
    }
    gc_locked_init().allocate_kind(size, noptr)
}

/// Region exhausted (or never opened): take the lock, run the ordinary
/// trigger logic, carve a fresh block, zero it once, and serve the pending
/// allocation from its head.
/// Install `block` as this thread's bump region, releasing the previous one.
///
/// The set of in-use regions lives on the heap because `sweep` consults it
/// under the same lock this runs under; only the cursor is thread-local.
/// Releasing the old block simply makes it ordinary again — its live objects
/// are marked conservatively like any others; it just stops being exempt
/// from reclamation.
///
/// `start` is where the region begins and `cur` where bumping resumes, which
/// is past the object the refill is about to hand back.
fn adopt_tlab_region(
    gc: &mut ImmixAllocator,
    block: usize,
    start: usize,
    cur: usize,
    limit: usize,
    noptr: bool,
) {
    if noptr {
        gc.heap.noptr_tlab_blocks.insert(thread_self_fast(), block);
    } else {
        gc.heap.tlab_blocks.insert(thread_self_fast(), block);
    }
    TLAB.with(|t| {
        alloc_meter::retire(t, noptr);
        t.objects.set(gc.heap.objects.as_ptr());
        t.heap_base.set(gc.heap.memory.as_ptr() as usize);
        if noptr {
            t.noptr_block.set(block);
            t.noptr_start.store(start, Ordering::Relaxed);
            t.noptr_cur.store(cur, Ordering::Relaxed);
            t.noptr_limit.set(limit);
        } else {
            t.block.set(block);
            t.start.store(start, Ordering::Relaxed);
            t.cur.store(cur, Ordering::Relaxed);
            t.limit.set(limit);
        }
    });
}

/// Give up this thread's bump regions entirely (thread exit).
fn release_tlab_region(gc: &mut ImmixAllocator) {
    gc.heap.tlab_blocks.remove(&thread_self_fast());
    gc.heap.noptr_tlab_blocks.remove(&thread_self_fast());
    TLAB.with(|t| {
        alloc_meter::retire(t, false);
        alloc_meter::retire(t, true);
        t.block.set(usize::MAX);
        t.cur.store(0, Ordering::Relaxed);
        t.start.store(0, Ordering::Relaxed);
        t.limit.set(0);
        t.noptr_block.set(usize::MAX);
        t.noptr_cur.store(0, Ordering::Relaxed);
        t.noptr_start.store(0, Ordering::Relaxed);
        t.noptr_limit.set(0);
    });
}

/// Bump-region refills so far, the index `ASH_GC_COLLECT_AT_REFILLS` and the
/// `ASH_GC_STATS` lines count by.
static REFILLS: AtomicU64 = AtomicU64::new(0);

/// `ASH_GC_CHECK_FRESH=1`: per-quantum owner sequence, cleared only by the
/// sweep for objects it found dead, never by span adoption. A claim over a
/// nonzero owner is memory handed out twice while its first object lives.
static OWNER: LazyLock<std::sync::Mutex<Vec<u32>>> =
    LazyLock::new(|| std::sync::Mutex::new(Vec::new()));
static ALLOC_SEQ: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

#[cold]
fn shadow_claim(offset: usize, size: usize, path: &str) {
    let mut owner = OWNER.lock().expect("owner table poisoned");
    if owner.is_empty() {
        owner.resize(HEAP_LEN_HOOK.load(Ordering::Relaxed) / ALLOC_QUANTUM, 0);
    }
    let seq = ALLOC_SEQ.fetch_add(1, Ordering::Relaxed) + 1;
    let base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    let mut reported = false;
    for q in offset / ALLOC_QUANTUM..(offset + size).div_ceil(ALLOC_QUANTUM) {
        if owner[q] != 0 && !reported {
            reported = true;
            eprintln!(
                "[gc-fresh] {path} allocation #{seq} {:#x}+{size} overlaps live allocation #{} (quantum +{}) at collection {}",
                base + offset,
                owner[q],
                q - offset / ALLOC_QUANTUM,
                GC_STATS.collections.load(Ordering::Relaxed)
            );
        }
        owner[q] = seq;
    }
}

/// Sweep-side half of `shadow_claim`: forget the owners of the objects this
/// block's marks say are dead.
fn shadow_release_dead(
    objects: &[std::sync::atomic::AtomicU8],
    alloc_sizes: &[u32],
    block_addr: usize,
) {
    let mut owner = OWNER.lock().expect("owner table poisoned");
    if owner.is_empty() {
        return;
    }
    let mut q = block_addr / ALLOC_QUANTUM;
    let end = (block_addr + BLOCK_SIZE) / ALLOC_QUANTUM;
    while q < end {
        let code = objects[q].load(Ordering::Relaxed);
        let size_q = match code & !OBJECT_MARK {
            0 => {
                // No allocation starts here: nothing may own it.
                owner[q] = 0;
                q += 1;
                continue;
            }
            SPAN_OBJECT => {
                alloc_sizes[q * ALLOC_QUANTUM / LINE_SIZE] as usize * (LINE_SIZE / ALLOC_QUANTUM)
            }
            c => c as usize,
        }
        .max(1);
        if code & OBJECT_MARK == 0 {
            for qq in q..(q + size_q).min(end) {
                owner[qq] = 0;
            }
        }
        q += size_q;
    }
}

/// `ASH_GC_STALE=1`: the collection that last recycled each line, by line
/// number, so the interpreter's stale-pointer reports can date the memory
/// a register points at.
static LINE_EPOCH: LazyLock<std::sync::Mutex<HashMap<u32, u32>>> =
    LazyLock::new(|| std::sync::Mutex::new(HashMap::new()));

fn stale_check() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| std::env::var("ASH_GC_STALE").is_ok_and(|v| v == "1"))
}

/// Whether `t` is a type some object has been allocated with (see
/// `note_object_type`); `ASH_GC_VERIFY_HEAP` must be set for the set to fill.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_known_object_type(t: usize) -> bool {
    OBJECT_TYPES
        .lock()
        .expect("object types poisoned")
        .contains(&t)
}

/// The class name of an object whose type word is `t`, written into `out`
/// as UTF-8 up to `cap` bytes; 0 when `t` is not an object type.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_object_type_name(t: usize, out: *mut u8, cap: usize) -> usize {
    if !hlp_gc_known_object_type(t) {
        return 0;
    }
    let ty = t as *mut hl_type;
    let obj = unsafe { (*ty).__bindgen_anon_1.obj };
    if obj.is_null() {
        return 0;
    }
    let name = unsafe { crate::strings::uchar_to_string((*obj).name) };
    let bytes = name.as_bytes();
    let n = bytes.len().min(cap);
    unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), out, n) };
    n
}

/// The number of collections so far, for the stale-register check.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_collections() -> u32 {
    GC_STATS.collections.load(Ordering::Relaxed) as u32
}

/// The collection that last recycled the line holding `addr`, or 0.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_line_recycled_at(addr: usize) -> u32 {
    let base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    let len = HEAP_LEN_HOOK.load(Ordering::Relaxed);
    if base == 0 || addr < base || addr >= base + len {
        return 0;
    }
    let line = ((addr - base) / LINE_SIZE) as u32;
    LINE_EPOCH
        .lock()
        .expect("line epochs poisoned")
        .get(&line)
        .copied()
        .unwrap_or(0)
}

/// Start of the allocation holding `addr`: `usize::MAX` outside the heap,
/// 0 when no allocation covers it.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_allocation_start(addr: usize) -> usize {
    let base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    let len = HEAP_LEN_HOOK.load(Ordering::Relaxed);
    if base == 0 || addr < base || addr >= base + len {
        return usize::MAX;
    }
    let gc = gc_locked();
    match containing_allocation(
        &gc.blocks,
        &gc.heap.alloc_sizes,
        &gc.heap.objects,
        addr - base,
    ) {
        Some((begin, _)) => base + begin,
        None => 0,
    }
}

/// The side-table code at `addr`'s quantum (mark bit included), or
/// `u32::MAX` outside the heap.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_allocation_code(addr: usize) -> u32 {
    let base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    let len = HEAP_LEN_HOOK.load(Ordering::Relaxed);
    if base == 0 || addr < base || addr >= base + len {
        return u32::MAX;
    }
    let gc = gc_locked();
    let q = (addr - base) / ALLOC_QUANTUM;
    let code = gc.heap.objects[q].load(Ordering::Relaxed) as u32;
    let line = (addr - base) / LINE_SIZE;
    let marked = marked_line(line / LINES_PER_BLOCK, line % LINES_PER_BLOCK);
    let tlab = gc
        .heap
        .tlab_blocks
        .values()
        .chain(gc.heap.noptr_tlab_blocks.values())
        .any(|&b| b == (addr - base) / BLOCK_SIZE * BLOCK_SIZE);
    code | ((marked as u32) << 8)
        | ((tlab as u32) << 9)
        | ((gc.blocks[line / LINES_PER_BLOCK].noptr as u32) << 10)
}

static HEAP_BASE_HOOK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
static HEAP_LEN_HOOK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// Whether `addr` lies in the collector's heap. Only the address range: it
/// says nothing about whether anything is allocated there, and takes no lock.
pub(crate) fn in_heap_range(addr: usize) -> bool {
    let base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    base != 0 && addr >= base && addr < base + HEAP_LEN_HOOK.load(Ordering::Relaxed)
}

/// Bytes of heap per card of the write barrier's card table.
const CARD_SHIFT: usize = 9;
const CARD_SIZE: usize = 1 << CARD_SHIFT;
const CARDS_PER_BLOCK: usize = BLOCK_SIZE / CARD_SIZE;

/// The card table's address minus `heap base >> CARD_SHIFT`, so the card of a
/// heap address is at `CARD_BIAS_HOOK + (addr >> CARD_SHIFT)`.
static CARD_BIAS_HOOK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// `CARD_BIAS_HOOK`, `HEAP_BASE_HOOK` and `HEAP_LEN_HOOK` in that order, for
/// AOT code linked statically with the runtime to inline the barrier. Written
/// once, when the heap is created; zero before that, which marks nothing.
#[allow(non_upper_case_globals)]
#[unsafe(no_mangle)]
pub static ash_gc_card_table: [std::sync::atomic::AtomicUsize; 3] =
    [const { std::sync::atomic::AtomicUsize::new(0) }; 3];

/// The write barrier: record that the word at `addr` may now hold a pointer
/// to a young object. Every store of a pointer into an existing heap object
/// that ash's own code makes goes through this or its inlined form; an
/// address outside the heap is ignored. See `cards_enabled`.
#[inline(always)]
pub(crate) fn write_barrier(addr: usize) {
    let lo = HEAP_BASE_HOOK.load(Ordering::Relaxed);
    if addr.wrapping_sub(lo) < HEAP_LEN_HOOK.load(Ordering::Relaxed) {
        let card = CARD_BIAS_HOOK
            .load(Ordering::Relaxed)
            .wrapping_add(addr >> CARD_SHIFT);
        unsafe { (*(card as *const std::sync::atomic::AtomicU8)).store(1, Ordering::Relaxed) };
    }
}

/// A word that may be an object's `hl_type*`, described for the card
/// verifier without allocating: its kind, and an object type's name.
fn describe_header(word: usize) -> String {
    if word < 0x10000 || !word.is_multiple_of(std::mem::align_of::<usize>()) {
        return format!("? ({word:#x})");
    }
    unsafe {
        let t = word as *const hl::hl_type;
        let kind = (*t).kind;
        let mut out = format!("kind {kind}");
        if kind == hl::hl_type_kind_HOBJ || kind == hl::hl_type_kind_HSTRUCT {
            let obj = (*t).__bindgen_anon_1.obj;
            if !obj.is_null() && !(*obj).name.is_null() {
                let mut name = String::new();
                let mut p = (*obj).name;
                while *p != 0 && name.len() < 80 {
                    name.push(char::from_u32(*p as u32).unwrap_or('?'));
                    p = p.add(1);
                }
                out.push(' ');
                out.push_str(&name);
            }
        }
        out
    }
}

/// [`write_barrier`] for every word in `addr..addr + len`: a bulk copy of
/// pointers.
pub(crate) fn write_barrier_range(addr: usize, len: usize) {
    if len == 0 {
        return;
    }
    let first = addr & !(CARD_SIZE - 1);
    let mut at = first;
    while at < addr + len {
        write_barrier(at);
        at += CARD_SIZE;
    }
}

/// [`write_barrier`] for code outside this crate that cannot inline it.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_write_barrier(addr: *mut c_void) {
    write_barrier(addr as usize);
}

/// What an inlined barrier needs: the card bias, the heap's base and its
/// length, written through the three pointers. Fixed once the heap exists.
/// A length of 0 means card mode is off and the barrier can be left out: it
/// can only turn off later, never on.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_card_info(bias: *mut usize, base: *mut usize, len: *mut usize) {
    let _ = gc_locked_init();
    unsafe {
        *bias = CARD_BIAS_HOOK.load(Ordering::Relaxed);
        *base = HEAP_BASE_HOOK.load(Ordering::Relaxed);
        *len = if cards_enabled() {
            HEAP_LEN_HOOK.load(Ordering::Relaxed)
        } else {
            0
        };
    }
}

/// `ASH_GC_CHECK_FRESH=1`: report memory handed out twice. Every allocation
/// claims its quanta in a shadow owner table that only the sweep clears,
/// for the objects it found dead, so a claim over a live owner is a block
/// or run adopted under an object that still lives. The sweep also checks
/// the block lists against each other. Safe to run with, slow.
fn check_fresh() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| std::env::var("ASH_GC_CHECK_FRESH").is_ok_and(|v| v == "1"))
}

/// The block table's address and length, so `marked_line` can read a line's
/// mark from a probe.
static LINE_MARKED_HOOK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
static BLOCK_COUNT_HOOK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

fn marked_line(block: usize, line: usize) -> bool {
    let blocks = LINE_MARKED_HOOK.load(Ordering::Relaxed) as *const Block;
    if blocks.is_null() || block >= BLOCK_COUNT_HOOK.load(Ordering::Relaxed) {
        return false;
    }
    unsafe { (*blocks.add(block)).is_marked(line) }
}

/// The refills `ASH_GC_COLLECT_AT_REFILLS` names: `7`, `20-30`, or `every:N`.
struct ForcedRefills {
    points: Vec<u64>,
    ranges: Vec<(u64, u64)>,
    every: u64,
}

impl ForcedRefills {
    fn contains(&self, refill: u64) -> bool {
        (self.every != 0 && refill.is_multiple_of(self.every))
            || self.points.contains(&refill)
            || self.ranges.iter().any(|&(a, b)| (a..=b).contains(&refill))
    }
}

fn forced_refills() -> &'static ForcedRefills {
    static V: OnceLock<ForcedRefills> = OnceLock::new();
    V.get_or_init(|| {
        let mut f = ForcedRefills {
            points: Vec::new(),
            ranges: Vec::new(),
            every: 0,
        };
        for w in std::env::var("ASH_GC_COLLECT_AT_REFILLS")
            .unwrap_or_default()
            .split(',')
            .map(str::trim)
        {
            if let Some(n) = w.strip_prefix("every:") {
                f.every = n.parse().unwrap_or(0);
            } else if let Some((a, b)) = w.split_once('-') {
                if let (Ok(a), Ok(b)) = (a.parse(), b.parse()) {
                    f.ranges.push((a, b));
                }
            } else if let Ok(n) = w.parse() {
                f.points.push(n);
            }
        }
        f
    })
}

#[cold]
fn tlab_refill_then_alloc(aligned: usize, noptr: bool) -> Option<NonNull<u8>> {
    mark_site(SITE_TLAB_REFILL);
    let mut gc = gc_locked();
    // A refill is a true safepoint, so a due trigger COLLECTS here instead
    // of deferring to the interpreter's next snapshot. During an
    // OSR-compiled phase there are no snapshots, and the deferral let the
    // heap run to full reservation before the exhaustion backstop fired:
    // mandelbrot parked at 590MB RSS with a 3.5MB live set, collections
    // arrived 508MB apart, and every allocation marched through cold
    // never-recycled pages — a large share of its memset cost. Collecting
    // on the trigger is exactly as safe as the backstop already was: same
    // thread, conservative stack scan covering the compiled frames, and
    // the registered interpreter ranges are complete as of their last
    // sync (a superset is over-retention, never under-rooting).
    set_collect_origin(2);
    // `ASH_GC_COLLECT_AT_REFILLS=a,b,c` collects at exactly those refills
    // (counted from 1), so a timing-dependent collection can be replayed.
    let refill = REFILLS.fetch_add(1, Ordering::Relaxed) + 1;
    if forced_refills().contains(refill) {
        gc.collect_garbage();
    } else if DEFER_TO_POLLS {
        // Inside an allocation, so not a safepoint here: see DEFER_TO_POLLS.
        gc.maybe_collect();
    } else {
        gc.maybe_collect_at_safepoint();
    }
    // Recycled lines first: a span in a block the sweep kept costs nothing to
    // acquire and leaves the free list for allocations that need a whole
    // block. Spans too small for the pending object are dropped rather than
    // re-queued -- they are 128-byte crumbs and the list is rebuilt each
    // sweep.
    let want_lines = aligned.div_ceil(LINE_SIZE).max(1);
    if recycle_lines() {
        while let Some((rblock, start, len)) = if noptr {
            gc.heap.noptr_recycle_spans.pop()
        } else {
            gc.heap.recycle_spans.pop()
        } {
            if len < want_lines {
                continue;
            }
            let lo = rblock + start * LINE_SIZE;
            let span_bytes = len * LINE_SIZE;
            gc.blocks[rblock / BLOCK_SIZE].allocated = true;
            gc.clear_allocation_metadata(lo, span_bytes);
            let base = unsafe { gc.heap.memory.as_mut_ptr().add(lo) };
            // Zeroed for the same reason a fresh block is: every caller of
            // this path is promised zeroed memory.
            unsafe { std::ptr::write_bytes(base, 0, span_bytes) };
            gc.heap.bytes_since_gc += span_bytes;
            gc.heap.alloc_count += 1;
            GC_STATS
                .bytes_allocated
                .fetch_add(span_bytes as u64, Ordering::Relaxed);
            GC_STATS
                .lines_recycled
                .fetch_add(len as u64, Ordering::Relaxed);
            adopt_tlab_region(
                &mut gc,
                rblock,
                base as usize,
                base as usize + aligned,
                base as usize + span_bytes,
                noptr,
            );
            gc.record_allocation(lo, aligned);
            if check_fresh() {
                shadow_claim(lo, aligned, "refill");
            }
            return Some(unsafe { NonNull::new_unchecked(base) });
        }
    }

    let block = match gc.acquire_free_block(noptr) {
        Some(b) => b,
        None => {
            set_collect_origin(4);
            gc.collect_garbage();
            gc.acquire_free_block(noptr)?
        }
    };
    let base = unsafe { gc.heap.memory.as_mut_ptr().add(block) };
    unsafe { std::ptr::write_bytes(base, 0, BLOCK_SIZE) };
    // Coarse trigger accounting: the whole region counts when it is carved,
    // not per object. Slightly early triggers, never late ones.
    gc.heap.bytes_since_gc += BLOCK_SIZE;
    gc.heap.alloc_count += 1;
    GC_STATS
        .bytes_allocated
        .fetch_add(BLOCK_SIZE as u64, Ordering::Relaxed);
    adopt_tlab_region(
        &mut gc,
        block,
        base as usize,
        base as usize + aligned,
        base as usize + BLOCK_SIZE,
        noptr,
    );
    gc.record_allocation(block, aligned);
    if check_fresh() {
        shadow_claim(block, aligned, "fresh-block");
    }
    Some(unsafe { NonNull::new_unchecked(base) })
}

/// Trace flags, read once. `std::env::var` per allocation took the macOS
/// process-wide getenv lock on the hottest path in the program — the exact
/// mistake the opcode-dispatch env flags already document.
fn trace_alloc() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_TRACE_ALLOC").is_ok())
}
fn trace_map() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_TRACE_MAP").is_ok())
}

/// Reuse the unmarked lines of a block a sweep kept, instead of retaining the
/// whole block because one line in it is live.
///
/// Off by default, and the reason is the marker rather than the allocator.
/// Reusing a line overwrites what sits in it, so it is sound only if the trace
/// marks EVERY live object. Block-level retention has been covering for that:
/// an object whose root the scanner missed survives anyway if it shares a
/// block with a marked one. The cover is already partial -- a wholly-unmarked
/// block is freed today -- but this removes what is left of it, so a missed
/// root becomes a corrupted object rather than a retained one. Prove the
/// corpus clean under `ASH_GC_STRESS` before making it the default.
/// How much new allocation to allow per unit of live data before collecting.
///
/// The collection count is the dominant GC cost on an allocation-heavy
/// program, and it is this factor -- not the ceiling -- that sets it: with a
/// 17MB live set, `live*2` collects every 34MB, so binary_trees pays 36
/// collections for 902MB and never reaches the 64MB ceiling at all.
///
/// Proportional rather than fixed, so a program with a small live set still
/// collects at a small interval -- deltablue's RSS does not move at any of
/// these values, only binary_trees' does.
///
/// 4 rather than higher because the trade is throughput against pause: on
/// binary_trees (NUC, release) 2 gives 452ms execute over 36 collections and
/// 122MB, 4 gives 418ms over 19 and 165MB, 8 gives 400ms over 10 and 189MB.
/// The knee is around 6, but a bigger interval means more garbage per
/// collection, and a frame budget cares about the longest pause rather than
/// their sum. `ASH_GC_GROWTH` overrides it.
fn growth_factor() -> usize {
    static V: OnceLock<usize> = OnceLock::new();
    *V.get_or_init(|| {
        std::env::var("ASH_GC_GROWTH")
            .ok()
            .and_then(|v| v.parse::<usize>().ok())
            .filter(|n| *n >= 1)
            .unwrap_or(4)
    })
}

/// The collector's intended share of run time, as a fraction. The interval
/// between collections widens while pause exceeds it and narrows back while
/// pause is under half of it. `ASH_GC_SHARE_PCT` sets it (default 5); safe.
fn gc_share_target() -> f64 {
    static V: OnceLock<f64> = OnceLock::new();
    *V.get_or_init(|| {
        std::env::var("ASH_GC_SHARE_PCT")
            .ok()
            .and_then(|v| v.parse::<f64>().ok())
            .filter(|n| *n > 0.0 && *n < 100.0)
            .unwrap_or(5.0)
            / 100.0
    })
}

/// New allocation allowed before the next collection: the live set times the
/// growth factor, within [floor, ceiling]. It is also held to about two live
/// sets (never below `HEADROOM_FLOOR`): a live set of 130MB otherwise lets
/// 512MB of garbage pile up between collections and the footprint reaches
/// four times it. Small live sets are unaffected, since four times them is
/// already under the bound.
fn trigger_bytes(live: usize, growth: f64, floor: usize, ceiling: usize) -> usize {
    let headroom = (2 * live).max(HEADROOM_FLOOR);
    ((live as f64 * growth) as usize).clamp(floor, ceiling.min(headroom).max(floor))
}

/// The interval multiplier after a collection: wider while the pause is a
/// large share of the time since the last collection, back toward `base`
/// while it is small, and never past four times `base`.
///
/// An explicit collection leaves it alone. The caller chose when to run it,
/// so the time since the last collection says nothing about the program's
/// allocation rate, and a run of explicit collections measures each pause
/// against almost no mutator time and would widen the interval to its limit.
fn next_growth(growth: f64, base: f64, share: f64, target: f64, explicit: bool) -> f64 {
    if explicit {
        return growth;
    }
    let step = if share > target {
        1.5
    } else if share < target / 2.0 {
        0.75
    } else {
        1.0
    };
    (growth * step).clamp(base, base * 4.0)
}

/// Reuse the unmarked lines inside blocks a sweep kept. `ASH_GC_RECYCLE=0`
/// falls back to retaining those blocks whole.
///
/// On by default because block-granularity reuse fragments without bound in a
/// long-running program: measured on a game, occupancy of the retained blocks
/// fell 54% -> 41% -> 23% -> 17% while the marked set stayed flat near 195MB,
/// so 1132MB was held to store 195MB of live data and marking paid to walk
/// all of it -- pauses reached 362ms and were still growing. Recycling holds
/// occupancy near 42% and retention near 566MB on the same workload, with a
/// worst pause of 195ms.
///
/// The reason it was off: retaining a block whole hides a live object the
/// conservative scanner failed to mark, where reusing its line would zero it.
/// That risk is real, so this is gated on evidence rather than argument --
/// the suite passes under `ASH_GC_STRESS=1`, which collects on every
/// allocation, and a full game session ran clean.
fn recycle_lines() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| !matches!(std::env::var("ASH_GC_RECYCLE").as_deref(), Ok("0")))
}

/// ASH_GC_HANDBACK=0 stops returning free blocks to the OS. The pages stay
/// mapped and dirty, so RSS holds steady instead of falling -- the point is to
/// attribute a growing process footprint, which on macOS is a kernel ledger
/// and not a measurement of how much memory is really held.
fn handback_enabled() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| !matches!(std::env::var("ASH_GC_HANDBACK").as_deref(), Ok("0")))
}

/// ASH_GC_OCCUPANCY=1: per-collection report of how full the RETAINED blocks
/// are. A 32KB block survives on one marked line out of 256; with
/// conservative marking one integer that looks like a pointer is enough. Low
/// mean occupancy means the "live" figure is mostly retained garbage, and
/// marking cost is being paid for memory that is dead. Watch the trend rather
/// than one reading: a decaying series is fragmentation, and it is what
/// `recycle_lines` exists to arrest.
fn occupancy_stats() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_OCCUPANCY").is_ok())
}

/// Diagnostic: ASH_GC_NO_RECLAIM=1 makes sweep retain every block (marks
/// still reset; nothing returns to the free list). Splits "collector
/// reclaims a live block" from every non-reclamation corruption source.
fn no_reclaim() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| matches!(std::env::var("ASH_GC_NO_RECLAIM").as_deref(), Ok("1")))
}

/// ASH_GC_SWEEP_AUDIT=1: snapshot marks before a sweep and check, for every
/// block about to be freed, that no root still points into it.
///
/// Cached like every other flag here because the freed-block branch consults
/// it once per block: a sweep that frees 8,300 blocks took the process-wide
/// getenv lock 8,300 times, inside the stop-the-world.
fn sweep_audit() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_SWEEP_AUDIT").is_ok())
}

fn trace_freed() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_TRACE_FREED").is_ok())
}

/// `ASH_GC_DEBUG_ROOTS`: name every root a collection marks from, how many
/// bytes each kept alive that no earlier root had and how long its trace took,
/// and the word that first reached any object of a megabyte or more. Safe;
/// verbose. Read once.
fn debug_roots() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_DEBUG_ROOTS").is_ok())
}
/// ASH_GC_POISON=1: fill every swept (freed) block with 0xA5 bytes. A
/// mutator that reads a prematurely-freed object then sees an unmistakable
/// pattern (0xA5A5... pointers / lengths) instead of plausible reused data,
/// which converts "mysterious corruption later" into "poison read here".
fn poison_freed() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_POISON").is_ok())
}
/// ASH_GC_QUARANTINE=1: freed blocks are never returned to the free list
/// (and are poisoned), so no reuse can ever paper over a premature free —
/// every read of a freed object hits poison. Diagnosis only: the heap only
/// grows, so pair it with a large ASH_GC_HEAP_MB.
fn quarantine_freed() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_QUARANTINE").is_ok())
}
/// Why the current collection was started — set by every collect_garbage
/// caller immediately before the call, printed by the per-collection trace
/// lines. Single mutator + GC lock make a plain static sound here.
static COLLECT_ORIGIN: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);
const ORIGIN_NAMES: [&str; 9] = [
    "?",
    "snapshot-done",    // scan_roots_done honoring a deferred trigger
    "tlab-safepoint",   // tlab_refill_then_alloc's maybe_collect_at_safepoint
    "hard-pressure",    // maybe_collect past the 4x deferral bound
    "exhaustion",       // allocate's no-free-block backstop
    "large-exhaustion", // allocate_large fallback
    "explicit",         // Gc.major / hlp_gc_major
    "compiled-poll",    // collect_at_compiled_poll honoring a deferred trigger
    "idle",             // idle_collector, every mutator blocked
];
fn set_collect_origin(o: u8) {
    COLLECT_ORIGIN.store(o, Ordering::Relaxed);
}

fn env_usize(name: &str) -> Option<usize> {
    std::env::var(name).ok().and_then(|v| v.trim().parse().ok())
}

/// Maximum heap reservation in bytes.
///
/// `ASH_GC_HEAP_MB` overrides; otherwise a share of usable RAM, so the same
/// binary runs a game on a workstation and a script in a small container.
/// A fixed default cannot do both: a real 3D scene carries a live
/// set near 1GB, and a cap below it does not degrade — allocation fails and
/// the caller has nowhere to go.
/// Report an allocation that could not be satisfied, and stop.
///
/// Every caller is reached through an `extern "C"` boundary, where a panic
/// cannot unwind: it aborts, and the trace names whichever symbol the unwinder
/// found first. rayzor-blade#1 reported that as a wall of `ustrdup` and a
/// second panic about not being able to unwind, which says nothing about the
/// heap. Say what was being allocated and how full the heap was instead.
#[cold]
#[inline(never)]
pub fn out_of_memory(what: &str) -> ! {
    const MB: usize = 1024 * 1024;
    let live = GC_STATS.live_blocks.load(Ordering::Relaxed) as usize * BLOCK_SIZE;
    let external = GC_STATS.external_bytes.load(Ordering::Relaxed) as usize;
    let collections = GC_STATS.collections.load(Ordering::Relaxed);
    eprintln!(
        "[ash] out of memory allocating {what}\n\
         [ash]   heap cap {} MB, live {} MB, external {} MB, after {collections} collection(s)\n\
         [ash]   ASH_GC_HEAP_MB raises the cap. A heap that fills again at a\n\
         [ash]   higher cap is a leak rather than a heap that is too small.",
        heap_max_bytes() / MB,
        live / MB,
        external / MB,
    );
    // Not a panic: see above.
    std::process::exit(1);
}

fn heap_max_bytes() -> usize {
    static V: OnceLock<usize> = OnceLock::new();
    *V.get_or_init(|| {
        let bytes = match env_usize("ASH_GC_HEAP_MB") {
            Some(mb) => mb.max(32) * 1024 * 1024,
            None => (usable_ram_bytes() / HEAP_MAX_SHARE).clamp(HEAP_MAX_FLOOR, HEAP_MAX_CEILING),
        };
        (bytes / BLOCK_SIZE) * BLOCK_SIZE
    })
}

/// Adaptive-trigger floor in bytes (ASH_GC_TRIGGER_MB overrides).
fn trigger_floor_bytes() -> usize {
    static V: OnceLock<usize> = OnceLock::new();
    *V.get_or_init(|| {
        env_usize("ASH_GC_TRIGGER_MB")
            .map(|mb| (mb * 1024 * 1024).max(1024 * 1024))
            .unwrap_or(DEFAULT_TRIGGER_FLOOR)
    })
}

/// ASH_GC_STATS=1: per-collection trace lines + end-of-run summary.
fn gc_stats_enabled() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| {
        std::env::var("ASH_GC_STATS")
            .map(|v| v != "0" && !v.is_empty())
            .unwrap_or(false)
    })
}

/// Keep `value` where the conservative scan finds it while it is in scope.
///
/// On wasm a local lives in the engine's frame, which the collector cannot
/// read: only the shadow stack in linear memory is scanned. Letting the
/// local's address escape keeps it on the shadow stack, as compiled bodies do
/// for their registers. Needed for a GC pointer that runtime code holds
/// across an allocation when nothing in the heap reaches it any more.
/// Natively the frame is scanned anyway.
#[inline(always)]
pub(crate) fn keep_scanned<T>(value: &T) {
    std::hint::black_box(value as *const T);
}

/// On wasm a collection runs only at a compiled poll, never inside an
/// allocation. A runtime function keeps its pointers in wasm locals, which no
/// scan reads, and it is below every allocation it makes; below a poll are
/// compiled frames, whose registers live on the shadow stack. An allocation
/// that finds a collection due marks it pending and asks compiled code to
/// poll; only the hard-pressure backstop still collects in place.
const DEFER_TO_POLLS: bool = cfg!(target_family = "wasm");

thread_local! {
    /// Runtime calls into compiled code in progress on this thread. A poll in
    /// that compiled code has the calling runtime frame below it, so it must
    /// not collect. Signed: a thread body starts at -1 so the call that runs
    /// it leaves it at 0 (see [`Callout::outermost`]).
    static CALLOUT_DEPTH: Cell<i32> = const { Cell::new(0) };
}

/// Held around a runtime call into compiled code. A no-op off wasm.
pub(crate) struct Callout(i32);

impl Callout {
    #[inline(always)]
    pub(crate) fn enter() -> Self {
        Self::shift(1)
    }

    /// For a frame that holds nothing but rooted pointers while the compiled
    /// code it calls runs, so that code counts as outermost: a thread body,
    /// whose closure `thread_create` roots.
    #[inline(always)]
    pub(crate) fn outermost() -> Self {
        Self::shift(-1)
    }

    #[inline(always)]
    fn shift(by: i32) -> Self {
        if DEFER_TO_POLLS {
            CALLOUT_DEPTH.with(|d| d.set(d.get() + by));
        }
        Callout(by)
    }
}

impl Drop for Callout {
    #[inline(always)]
    fn drop(&mut self) {
        if DEFER_TO_POLLS {
            CALLOUT_DEPTH.with(|d| d.set(d.get() - self.0));
        }
    }
}

/// Runtime calls into compiled code in progress on this thread; a host heap
/// that defers collections to polls reads it the way this one does.
#[unsafe(no_mangle)]
pub extern "C" fn hlp_runtime_callout_depth() -> i32 {
    CALLOUT_DEPTH.with(|d| d.get())
}

/// A compiled poll: where a collection an allocation deferred runs, unless
/// runtime code below called into the compiled code polling.
pub(crate) unsafe extern "C" fn collect_at_compiled_poll() {
    if !DEFER_TO_POLLS || CALLOUT_DEPTH.with(|d| d.get()) > 0 {
        return;
    }
    let mut gc = gc_locked();
    if gc.heap.collect_pending {
        set_collect_origin(7);
        gc.maybe_collect_at_safepoint();
    }
}

/// ASH_GC_STRESS: collect at every Nth allocation (1 = every allocation).
/// 0 / unset = disabled. Validation tool for root-coverage bugs.
fn gc_stress_every() -> usize {
    static V: OnceLock<usize> = OnceLock::new();
    *V.get_or_init(|| match std::env::var("ASH_GC_STRESS") {
        Ok(v) if v == "0" || v.is_empty() => 0,
        Ok(v) => v.trim().parse().unwrap_or(1),
        Err(_) => 0,
    })
}

// ── GC statistics (atomics — safe to read from atexit / any thread without
// the GC lock; wren_lift GcStats gc.rs:527-539) ─────────────────────────────

struct GcStatCounters {
    collections: AtomicU64,
    /// Diagnostic only: updates are gated by `ASH_GC_STATS`, outside the
    /// ordinary allocation fast path. Completed counts callbacks that returned.
    finalizers_registered: AtomicU64,
    finalizers_queued: AtomicU64,
    finalizers_completed: AtomicU64,
    blocks_reclaimed: AtomicU64,
    /// Lines served from a kept block's free spans rather than a fresh block.
    lines_recycled: AtomicU64,
    bytes_allocated: AtomicU64,
    external_bytes: AtomicU64,
    live_blocks: AtomicU64,
    pause_ns_total: AtomicU64,
    pause_ns_max: AtomicU64,
    /// Collections given up because a mutator never reached a safepoint.
    stops_abandoned: AtomicU64,
    /// Blocks write-protected after a collection (`ASH_GC_PROTECT=1`).
    blocks_protected: AtomicU64,
    /// Of those, blocks a mutator wrote before the next collection.
    blocks_dirtied: AtomicU64,
    /// Collections that traced only the young blocks and the dirty old ones.
    minors: AtomicU64,
}

static GC_STATS: GcStatCounters = GcStatCounters {
    collections: AtomicU64::new(0),
    finalizers_registered: AtomicU64::new(0),
    finalizers_queued: AtomicU64::new(0),
    finalizers_completed: AtomicU64::new(0),
    blocks_reclaimed: AtomicU64::new(0),
    lines_recycled: AtomicU64::new(0),
    bytes_allocated: AtomicU64::new(0),
    external_bytes: AtomicU64::new(0),
    live_blocks: AtomicU64::new(0),
    pause_ns_total: AtomicU64::new(0),
    pause_ns_max: AtomicU64::new(0),
    stops_abandoned: AtomicU64::new(0),
    blocks_protected: AtomicU64::new(0),
    blocks_dirtied: AtomicU64::new(0),
    minors: AtomicU64::new(0),
};

// ── Collection switch (`Gc.enable`) ─────────────────────────────────────────

/// Upstream's `gc_is_active`: consulted by the automatic trigger only.
/// Explicit collections and the heap-exhaustion backstop ignore it, so
/// disabling never turns an allocation into a hard failure. An atomic rather
/// than a heap field because callers reach `hlp_gc_enable` from anywhere,
/// including from under the GC lock.
static GC_ENABLED: AtomicBool = AtomicBool::new(true);

// ── Collector flags (`Gc.flags`) ────────────────────────────────────────────

/// Bit values of `hl.Gc.GcFlag`, fixed by the Haxe enum's ordinals.
const GC_FLAG_PROFILE: i32 = 1;

/// Upstream's `gc_flags`. Programs read-modify-write it (`flags.set(..)` is a
/// get, an or, and a set), so the whole word round-trips even where a bit
/// names something ash's collector does not have.
static GC_FLAGS: AtomicI32 = AtomicI32::new(0);

/// True when `flag` is currently set. Cheap enough for the allocation path.
#[inline]
fn gc_flag(flag: i32) -> bool {
    GC_FLAGS.load(Ordering::Relaxed) & flag != 0
}

/// Pressure at which a disabled collector collects anyway.
///
/// `Gc.enable(false)` with no matching re-enable is a real pattern — a load
/// screen that throws, a `finally` that never runs — and honouring it to the
/// end of the heap converts a pause the program asked to defer into an
/// out-of-memory abort. Four times the adaptive ceiling is far past any
/// legitimate no-collect window while still leaving most of the default
/// reservation in hand.
const TRIGGER_CEILING_SHARE: usize = 32;

/// Usable memory for this process, in bytes.
///
/// The cgroup limit is the real bound whenever there is one: CI runs in a
/// container with a few GB, not on the host's total, and sizing off the host
/// there is how a runtime gets OOM-killed. Falls back to physical memory, and
/// to a modest guess if neither can be read.
fn usable_ram_bytes() -> usize {
    const FALLBACK: usize = 2 * 1024 * 1024 * 1024;
    #[cfg(target_os = "linux")]
    {
        // The limit that binds is the one on THIS process's cgroup, not the
        // root's -- reading `/sys/fs/cgroup/memory.max` reports the root's
        // "max" and misses every container. `/proc/self/cgroup` names the
        // path; limits are hierarchical, so the smallest along it wins.
        let mut limit = usize::MAX;
        if let Ok(selfcg) = std::fs::read_to_string("/proc/self/cgroup") {
            for line in selfcg.lines() {
                // v2: "0::/path". v1: "N:controllers:/path".
                let rel = match line.splitn(3, ':').nth(2) {
                    Some(r) => r.trim_start_matches('/'),
                    None => continue,
                };
                let mut dir = std::path::PathBuf::from("/sys/fs/cgroup");
                let mut probe = vec![dir.clone()];
                for seg in rel.split('/').filter(|s| !s.is_empty()) {
                    dir = dir.join(seg);
                    probe.push(dir.clone());
                }
                for d in probe {
                    for name in ["memory.max", "memory/memory.limit_in_bytes"] {
                        if let Ok(t) = std::fs::read_to_string(d.join(name))
                            && let Ok(n) = t.trim().parse::<usize>()
                        {
                            // v1 uses a sentinel near usize::MAX for
                            // "no limit"; v2 writes the word "max",
                            // which fails the parse and is skipped.
                            if n > 0 && n < (1 << 60) {
                                limit = limit.min(n);
                            }
                        }
                    }
                }
            }
        }
        if limit != usize::MAX {
            return limit;
        }
        if let Ok(t) = std::fs::read_to_string("/proc/meminfo") {
            for line in t.lines() {
                if let Some(rest) = line.strip_prefix("MemTotal:")
                    && let Some(kb) = rest.split_whitespace().next()
                    && let Ok(kb) = kb.parse::<usize>()
                {
                    return kb * 1024;
                }
            }
        }
        FALLBACK
    }
    #[cfg(target_os = "macos")]
    {
        let mut out: u64 = 0;
        let mut len = std::mem::size_of::<u64>();
        let name = c"hw.memsize";
        let rc = unsafe {
            libc::sysctlbyname(
                name.as_ptr(),
                &mut out as *mut u64 as *mut c_void,
                &mut len,
                std::ptr::null_mut(),
                0,
            )
        };
        if rc == 0 && out > 0 {
            out as usize
        } else {
            FALLBACK
        }
    }
    // Without this branch Windows took FALLBACK, so the cap was
    // 2GB/HEAP_MAX_SHARE -- clamped to HEAP_MAX_FLOOR, 512MB -- on a machine
    // with any amount of RAM. A long-running program then exhausted a heap
    // sized for a machine it was not running on, and the failure surfaced as
    // an allocation panic inside an `extern "C"` frame that cannot unwind.
    #[cfg(target_os = "windows")]
    {
        use windows_sys::Win32::System::SystemInformation::{GlobalMemoryStatusEx, MEMORYSTATUSEX};
        let mut status: MEMORYSTATUSEX = unsafe { std::mem::zeroed() };
        status.dwLength = std::mem::size_of::<MEMORYSTATUSEX>() as u32;
        if unsafe { GlobalMemoryStatusEx(&mut status) } != 0 && status.ullTotalPhys > 0 {
            return status.ullTotalPhys as usize;
        }
        FALLBACK
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
    {
        FALLBACK
    }
}

/// How much new allocation the collector allows between collections, at most.
///
/// Derived from the machine rather than fixed: 64MB is a different proposition
/// on a 6GB CI container than on a 64GB workstation, and the collection COUNT
/// is the dominant GC cost on an allocation-heavy program. `ASH_GC_TRIGGER_MB`
/// still overrides it outright.
///
/// This bounds FIXED headroom only. A ceiling below the live set would make
/// the collector fire at a fraction of what is live, collecting continuously
/// and reclaiming progressively less — a 3D scene load hit that at
/// roughly one collection per second. `collect_garbage` therefore raises the
/// effective ceiling to the live set when the live set is larger, which keeps
/// peak near 2x live. Scaling this constant with the whole heap instead did
/// fix the pauses, but let a ~1GB live set accumulate 2GB of garbage.
fn trigger_ceiling_bytes() -> usize {
    static V: OnceLock<usize> = OnceLock::new();
    *V.get_or_init(|| {
        (usable_ram_bytes() / TRIGGER_CEILING_SHARE).clamp(TRIGGER_CEILING_MIN, TRIGGER_CEILING_MAX)
    })
}

/// Never defer a collection past this much pressure, whatever policy asked to.
///
/// Deferral is only ever an optimisation; running out of heap is not
/// recoverable, because the allocator's callers are `extern "C"` and a failed
/// allocation aborts rather than unwinding. Every "collect later" path is
/// therefore capped below the heap so the collection still happens while it
/// can do some good.
fn max_deferred_pressure() -> usize {
    heap_max_bytes() / 2
}

/// A GC disabled by the embedder still collects under this much pressure.
fn gc_disabled_max_pressure() -> usize {
    trigger_ceiling_bytes()
        .saturating_mul(4)
        .min(max_deferred_pressure())
}

/// Is a *triggered* collection allowed to run right now? `pressure` is the
/// byte total the trigger fired on.
fn triggered_collection_allowed(pressure: usize) -> bool {
    GC_ENABLED.load(Ordering::Relaxed) || pressure >= gc_disabled_max_pressure()
}

fn fmt_mb(bytes: u64) -> String {
    format!("{:.1}MB", bytes as f64 / (1024.0 * 1024.0))
}

fn print_gc_stats_report() {
    let n = GC_STATS.collections.load(Ordering::Relaxed);
    let freed = GC_STATS.blocks_reclaimed.load(Ordering::Relaxed);
    let alloc = GC_STATS.bytes_allocated.load(Ordering::Relaxed);
    let ext = GC_STATS.external_bytes.load(Ordering::Relaxed);
    let live = GC_STATS.live_blocks.load(Ordering::Relaxed);
    let pt = GC_STATS.pause_ns_total.load(Ordering::Relaxed);
    let pm = GC_STATS.pause_ns_max.load(Ordering::Relaxed);
    eprintln!("[gc] ---- GC stats ----");
    eprintln!(
        "[gc] sizing:           ram {} / ceiling {} / growth x{} (base)",
        fmt_mb(usable_ram_bytes() as u64),
        fmt_mb(trigger_ceiling_bytes() as u64),
        growth_factor()
    );
    eprintln!("[gc] collections:      {}", n);
    if gc_stats_enabled() {
        eprintln!(
            "[gc] finalizers:       registered {}, queued {}, completed {}, pending {}",
            GC_STATS.finalizers_registered.load(Ordering::Relaxed),
            GC_STATS.finalizers_queued.load(Ordering::Relaxed),
            GC_STATS.finalizers_completed.load(Ordering::Relaxed),
            PENDING_FINALIZER_COUNT.load(Ordering::Relaxed),
        );
    }
    // Counted since the deadline was added and never reported, so a run whose
    // collections were all thrown away looked like a run that collected. It
    // is the one number here that means something is wrong rather than slow:
    // any value but zero is a collection that did not happen because a
    // mutator would not stop.
    let abandoned = GC_STATS.stops_abandoned.load(Ordering::Relaxed);
    if abandoned > 0 {
        eprintln!("[gc] stops abandoned:  {abandoned}  <-- collections discarded");
    }
    eprintln!(
        "[gc] blocks reclaimed: {} ({})",
        freed,
        fmt_mb(freed * BLOCK_SIZE as u64)
    );
    let recycled = GC_STATS.lines_recycled.load(Ordering::Relaxed);
    if recycled > 0 {
        eprintln!(
            "[gc] lines recycled:   {} ({})",
            recycled,
            fmt_mb(recycled * LINE_SIZE as u64)
        );
    }
    eprintln!(
        "[gc] bytes allocated:  {} (+ external {})",
        fmt_mb(alloc),
        fmt_mb(ext)
    );
    eprintln!(
        "[gc] live at last gc:  {} blocks ({})",
        live,
        fmt_mb(live * BLOCK_SIZE as u64)
    );
    eprintln!(
        "[gc] pause total:      {:.1}ms, max {:.2}ms, total {}ns",
        pt as f64 / 1e6,
        pm as f64 / 1e6,
        pt
    );
    let protected = GC_STATS.blocks_protected.load(Ordering::Relaxed);
    if protected > 0 {
        eprintln!(
            "[gc] blocks protected: {} , written before the next collection: {}",
            protected,
            GC_STATS.blocks_dirtied.load(Ordering::Relaxed)
        );
    }
    let minors = GC_STATS.minors.load(Ordering::Relaxed);
    if minors > 0 {
        eprintln!("[gc] minor collections: {minors} of {n}");
    }
}

extern "C" fn gc_stats_atexit() {
    print_gc_stats_report();
}

/// On-demand GC stats dump (also printed at exit when ASH_GC_STATS=1).
#[unsafe(no_mangle)]
pub extern "C" fn hlp_gc_print_stats() {
    unsafe { crate::rt::gc_print_stats() }
}

pub(crate) unsafe extern "C" fn gc_print_stats() {
    print_gc_stats_report();
}

/// Emit the report the `atexit` handler would have, for a caller that leaves
/// without running them. A no-op unless `ASH_GC_STATS` asked for it, so it is
/// safe to call unconditionally on the way out.
pub fn print_stats_if_enabled() {
    // A copy of the runtime that served no allocation has nothing to report;
    // the program ran on another copy, which the host asks for its own.
    if gc_stats_enabled() && GC_STATS.bytes_allocated.load(Ordering::Relaxed) != 0 {
        print_gc_stats_report();
    }
}

// ── macOS return-to-OS hooks ────────────────────────────────────────────────

#[cfg(target_os = "macos")]
unsafe extern "C" {
    /// Asks all malloc zones to release free pages back to the OS
    /// (forces MADV_FREE_REUSABLE internally — wren_lift gc.rs:1493-1515).
    fn malloc_zone_pressure_relief(zone: *mut c_void, goal: usize) -> usize;
    fn malloc_zone_statistics(zone: *mut c_void, stats: *mut MallocStatistics);
}

#[cfg(target_os = "macos")]
#[repr(C)]
#[derive(Default)]
struct MallocStatistics {
    blocks_in_use: u32,
    size_in_use: usize,
    max_size_in_use: usize,
    size_allocated: usize,
}

/// Bytes malloc holds for the program, across every zone or arena.
#[cfg(target_os = "macos")]
fn malloc_in_use() -> usize {
    let mut stats = MallocStatistics::default();
    unsafe { malloc_zone_statistics(std::ptr::null_mut(), &mut stats) };
    stats.size_in_use
}

/// `mallinfo` rather than `mallinfo2`, which needs glibc 2.33. Its counts are
/// `int`s, so they are only compared with each other, never summed.
#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn malloc_in_use() -> usize {
    #[allow(deprecated)]
    let info = unsafe { libc::mallinfo() };
    (info.uordblks as u32 as usize) + (info.hblkhd as u32 as usize)
}

/// Return the pages of memory malloc holds free to the OS.
#[cfg(target_os = "macos")]
fn release_malloc_pages() {
    unsafe { malloc_zone_pressure_relief(std::ptr::null_mut(), 0) };
}

#[cfg(all(target_os = "linux", target_env = "gnu"))]
fn release_malloc_pages() {
    unsafe { libc::malloc_trim(0) };
}

// ── Write-fault dirty tracking (`ASH_GC_PROTECT=1`) ─────────────────────────
//
// The remembered-set half of a generational collector, measured on its own:
// after a collection every block the sweep kept whole is made read-only, the
// first store into it faults, and the handler records the block as dirty and
// makes it writable again. The collector does not read the dirty bits yet;
// what this measures is the barrier's cost to the mutator -- one fault per
// written old block per cycle plus the protection calls -- with no store
// instrumented in any backend and no runtime helper missed.
//
// Unix only: Windows would need a vectored handler, wasm has no protection.
//
// Known hazard: a syscall that writes into a protected block (`read(2)` into
// a GC-allocated buffer) fails with EFAULT instead of faulting. Segregating
// pointer-free allocations into their own, never-protected blocks removes it.

/// Per-block state read by the fault handler: 0 writable, 1 protected,
/// 2 protected and then written this cycle.
#[cfg_attr(not(unix), allow(dead_code))] // only the unix handler reads the range
struct ProtectTable {
    base: usize,
    len: usize,
    state: Box<[std::sync::atomic::AtomicU8]>,
}

static PROTECT: OnceLock<ProtectTable> = OnceLock::new();

/// Every `hl_type` an object has been allocated with, for the heap verifier.
static OBJECT_TYPES: LazyLock<std::sync::Mutex<HashSet<usize>>> =
    LazyLock::new(|| std::sync::Mutex::new(HashSet::new()));

pub(crate) fn note_object_type(t: *mut hl_type) {
    static ON: OnceLock<bool> = OnceLock::new();
    if *ON.get_or_init(|| std::env::var_os("ASH_GC_VERIFY_HEAP").is_some()) {
        OBJECT_TYPES
            .lock()
            .expect("object types poisoned")
            .insert(t as usize);
    }
}

const PROTECT_CLEAN: u8 = 1;
const PROTECT_DIRTY: u8 = 2;

fn protect_enabled() -> bool {
    static WANTED: OnceLock<bool> = OnceLock::new();
    *WANTED.get_or_init(|| {
        cfg!(unix) && (std::env::var("ASH_GC_PROTECT").is_ok_and(|v| v == "1") || generational())
    }) && !cards_enabled()
}

/// Card mode unless `ASH_GC_CARDS=0`, which keeps page protection. A native
/// library without the barrier still turns it off.
fn cards_requested() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| !std::env::var("ASH_GC_CARDS").is_ok_and(|v| v == "0"))
}

/// `ASH_GC_CARDS=force`: stay in card mode when a library without the
/// barrier loads. Unsafe for real programs, whose libraries may store young
/// pointers unseen; for running the card verifier over programs that load
/// one.
fn cards_forced() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| std::env::var("ASH_GC_CARDS").is_ok_and(|v| v == "force"))
}

/// Set once a native library without the write barrier has loaded.
static UNBARRIERED_NATIVE: AtomicBool = AtomicBool::new(false);

/// Minors find the old objects written since the last collection from the
/// write barrier's cards rather than from page protection, so a minor scans
/// the written cards rather than every written block. On unless a native
/// library that does not declare the barrier is loaded (see
/// `hlp_gc_native_library_loaded`): its stores into Haxe objects bypass the
/// barrier, and only page protection sees them.
fn cards_enabled() -> bool {
    generational() && cards_requested() && !UNBARRIERED_NATIVE.load(Ordering::Relaxed)
}

/// A native library was loaded. One that is not `barrier_aware` -- it does
/// not export `ash_hdll_barrier_aware` -- may store young pointers into old
/// Haxe objects without the write barrier, so the collector leaves card
/// mode: the next collection is a major, and page protection tracks writes
/// after it.
///
/// A host runtime that supplies the heap has no card barrier to protect, and
/// `gc_locked_init` below would reserve ash's own heap beside it, so nothing
/// happens under one.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_native_library_loaded(
    name: *const u8,
    len: usize,
    barrier_aware: bool,
) {
    if barrier_aware
        || cards_forced()
        || crate::rt::hlp_rt_installed()
        || UNBARRIERED_NATIVE.swap(true, Ordering::Relaxed)
    {
        return;
    }
    let mut gc = gc_locked_init();
    gc.heap.since_major = major_every();
    if gc_stats_enabled() && cards_requested() {
        let name = unsafe { std::slice::from_raw_parts(name, len) };
        eprintln!(
            "[gc] {} stores without the write barrier: page protection from the next collection",
            String::from_utf8_lossy(name)
        );
    }
}

/// `ASH_GC_CARD_VERIFY=1`: before each minor in card mode, look for an old
/// object holding a pointer to a young one in a clean card -- a store the
/// barrier missed -- and report each; `=abort` also aborts, so a test run
/// fails on one. Slow; for testing.
fn card_verify() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| std::env::var_os("ASH_GC_CARD_VERIFY").is_some())
}

/// Most collections are minor. Marks stick: a block kept by the last
/// collection keeps its line and object marks, so tracing stops at an old
/// object, and only the old blocks the mutator wrote since (the dirty
/// ones) are scanned as roots. Old garbage waits for the next major, every
/// `ASH_GC_MAJOR_EVERY` collections (default 8), on exhaustion, or on
/// `Gc.major`. Needs the write-fault tracking above, so unix only;
/// `ASH_GC_GEN=0` makes every collection a major, which is the setting for
/// hunting a rooting bug in a long-lived object.
fn generational() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| cfg!(unix) && !std::env::var("ASH_GC_GEN").is_ok_and(|v| v == "0"))
}

fn major_every() -> u32 {
    static N: OnceLock<u32> = OnceLock::new();
    *N.get_or_init(|| {
        std::env::var("ASH_GC_MAJOR_EVERY")
            .ok()
            .and_then(|v| v.parse().ok())
            .filter(|&n| n > 0)
            .unwrap_or(8)
    })
}

#[cfg(unix)]
static PREV_SIGSEGV: OnceLock<libc::sigaction> = OnceLock::new();
#[cfg(unix)]
static PREV_SIGBUS: OnceLock<libc::sigaction> = OnceLock::new();

/// A store into a protected block lands here. Anything else goes to whoever
/// was handling the signal before the table was installed.
#[cfg(unix)]
unsafe extern "C" fn protect_fault_handler(
    sig: libc::c_int,
    info: *mut libc::siginfo_t,
    ctx: *mut c_void,
) {
    unsafe {
        let addr = (*info).si_addr() as usize;
        if let Some(t) = PROTECT.get()
            && addr >= t.base
            && addr < t.base + t.len
        {
            let idx = (addr - t.base) / BLOCK_SIZE;
            // A second thread faulting on the same block sees DIRTY and just
            // retries: the first has already unprotected it.
            if t.state[idx].swap(PROTECT_DIRTY, Ordering::AcqRel) == PROTECT_CLEAN {
                libc::mprotect(
                    (t.base + idx * BLOCK_SIZE) as *mut c_void,
                    BLOCK_SIZE,
                    libc::PROT_READ | libc::PROT_WRITE,
                );
            }
            return;
        }
        let prev = if sig == libc::SIGBUS {
            PREV_SIGBUS.get()
        } else {
            PREV_SIGSEGV.get()
        };
        match prev {
            Some(sa) if sa.sa_sigaction != libc::SIG_DFL && sa.sa_sigaction != libc::SIG_IGN => {
                if sa.sa_flags & libc::SA_SIGINFO != 0 {
                    let f: extern "C" fn(libc::c_int, *mut libc::siginfo_t, *mut c_void) =
                        std::mem::transmute(sa.sa_sigaction);
                    f(sig, info, ctx);
                } else {
                    let f: extern "C" fn(libc::c_int) = std::mem::transmute(sa.sa_sigaction);
                    f(sig);
                }
            }
            _ => {
                // Default disposition: put it back and let the retry kill us.
                let mut sa: libc::sigaction = std::mem::zeroed();
                sa.sa_sigaction = libc::SIG_DFL;
                libc::sigaction(sig, &sa, std::ptr::null_mut());
            }
        }
    }
}

/// Installs the table and the handler once, after every other handler in
/// the process has had its chance to install, so this one runs first.
#[cfg(unix)]
fn protect_install(base: usize, len: usize) -> &'static ProtectTable {
    PROTECT.get_or_init(|| {
        let state = (0..len / BLOCK_SIZE)
            .map(|_| std::sync::atomic::AtomicU8::new(0))
            .collect::<Vec<_>>()
            .into_boxed_slice();
        unsafe {
            for (sig, prev) in [(libc::SIGSEGV, &PREV_SIGSEGV), (libc::SIGBUS, &PREV_SIGBUS)] {
                let mut old: libc::sigaction = std::mem::zeroed();
                let mut sa: libc::sigaction = std::mem::zeroed();
                sa.sa_sigaction = protect_fault_handler as *const () as usize;
                sa.sa_flags = libc::SA_SIGINFO | libc::SA_NODEFER;
                libc::sigemptyset(&mut sa.sa_mask);
                libc::sigaction(sig, &sa, &mut old);
                let _ = prev.set(old);
            }
        }
        ProtectTable { base, len, state }
    })
}

#[cfg(not(unix))]
fn protect_install(base: usize, len: usize) -> &'static ProtectTable {
    PROTECT.get_or_init(|| ProtectTable {
        base,
        len,
        state: Box::new([]),
    })
}

/// Sets the protection of a run of whole blocks.
#[cfg(unix)]
fn protect_range(t: &ProtectTable, first: usize, count: usize, writable: bool) {
    let prot = if writable {
        libc::PROT_READ | libc::PROT_WRITE
    } else {
        libc::PROT_READ
    };
    unsafe {
        libc::mprotect(
            (t.base + first * BLOCK_SIZE) as *mut c_void,
            count * BLOCK_SIZE,
            prot,
        );
    }
}

#[cfg(not(unix))]
fn protect_range(_t: &ProtectTable, _first: usize, _count: usize, _writable: bool) {}

/// Demand-committed heap reservation: anonymous private mmap (Windows: one
/// VirtualAlloc reservation, which is demand-zeroed the same way). Pages
/// become resident only on first touch, and fully-free blocks are returned
/// via madvise — RSS tracks live data, not configured capacity (wren_lift's
/// nursery idiom, gc.rs:386-391, plus wlift_alloc::pressure_release).
struct HeapMemory {
    base: *mut u8,
    len: usize,
}

impl HeapMemory {
    #[cfg(unix)]
    fn new(len: usize) -> Self {
        let ptr = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                len,
                libc::PROT_READ | libc::PROT_WRITE,
                libc::MAP_PRIVATE | libc::MAP_ANON,
                -1,
                0,
            )
        };
        assert!(
            ptr != libc::MAP_FAILED,
            "GC heap reservation failed ({} bytes)",
            len
        );
        HeapMemory {
            base: ptr as *mut u8,
            len,
        }
    }

    /// MEM_RESERVE|MEM_COMMIT is the demand-committed analogue: committed
    /// pages are demand-zeroed, so none is resident until the allocator
    /// touches it. The one behavioural difference from mmap is accounting —
    /// Windows charges the whole reservation against the system commit limit
    /// up front, so the 512 MB default heap needs 512 MB of RAM+pagefile
    /// headroom (not of RAM) to start. Reserving without committing would
    /// avoid that, but every block hand-out would then need its own
    /// MEM_COMMIT call, and the demand-paging this design relies on gives
    /// the same RSS curve without one.
    #[cfg(windows)]
    fn new(len: usize) -> Self {
        let ptr = unsafe {
            VirtualAlloc(
                std::ptr::null(),
                len,
                MEM_RESERVE | MEM_COMMIT,
                PAGE_READWRITE,
            )
        };
        assert!(!ptr.is_null(), "GC heap reservation failed ({} bytes)", len);
        HeapMemory {
            base: ptr as *mut u8,
            len,
        }
    }

    #[inline(always)]
    fn as_ptr(&self) -> *const u8 {
        self.base
    }

    #[inline(always)]
    fn as_mut_ptr(&self) -> *mut u8 {
        self.base
    }
}

impl HeapMemory {
    /// The heap on a target whose memory is one linear address space.
    ///
    /// There is no `mmap` to reserve address space and no way to hand pages
    /// back, so this asks the allocator for the whole region up front and
    /// keeps it. That is the bounded, non-reclaiming heap the wasm plan calls
    /// for: it separates the ABI and startup work from root discovery, and it
    /// is honest about being a first step rather than a collector.
    #[cfg(not(any(unix, windows)))]
    fn new(len: usize) -> Self {
        // Block-aligned, and that alignment is load-bearing rather than
        // tidiness. The bump allocator finds a line boundary from the
        // ABSOLUTE address (`p & (LINE_SIZE - 1)`) while marking and sweeping
        // index lines from the OFFSET into the heap. Those two agree only if
        // the base is a multiple of LINE_SIZE. `mmap` returns page-aligned
        // memory and 4096 is a multiple of 128, so every platform with a real
        // mmap got this by luck; asking the allocator for 16 did not, and the
        // disagreement is `base % LINE_SIZE` bytes.
        //
        // What that costs: an object the bump path believes starts a line
        // actually straddles two by the sweep's reckoning, the sweep reclaims
        // the half nobody marked, and a live object loses its tail. No crash,
        // no diagnostic -- an array that reports the wrong length.
        let layout = std::alloc::Layout::from_size_align(len, BLOCK_SIZE).expect("heap layout");
        // Zeroed, because the collector reads a block's header before
        // anything has written one.
        let ptr = unsafe { std::alloc::alloc_zeroed(layout) };
        assert!(!ptr.is_null(), "could not reserve {len} bytes for the heap");
        Self { base: ptr, len }
    }
}

impl Drop for HeapMemory {
    fn drop(&mut self) {
        #[cfg(unix)]
        unsafe {
            libc::munmap(self.base as *mut c_void, self.len);
        }
        // MEM_RELEASE releases the entire original reservation and therefore
        // demands a zero size and the exact base VirtualAlloc returned;
        // passing self.len fails with ERROR_INVALID_PARAMETER and leaks the
        // whole heap.
        #[cfg(windows)]
        unsafe {
            VirtualFree(self.base as *mut c_void, 0, MEM_RELEASE);
        }
        #[cfg(not(any(unix, windows)))]
        unsafe {
            let layout = std::alloc::Layout::from_size_align_unchecked(self.len, 16);
            std::alloc::dealloc(self.base, layout);
        }
    }
}

pub static mut GC: OnceLock<ImmixAllocator> = OnceLock::new();
pub static HL_GLOBAL_LOCK: OnceLock<std::sync::Mutex<()>> = OnceLock::new();

// ── Reentrant GC lock ───────────────────────────────────────────────────────
//
// The GC singleton (and its Rc<RefCell<..>> cells) is not thread-safe, but it
// is reached concurrently from the main thread and the tiered-JIT worker
// thread. Every extern "C" entry point that touches GC state must hold this
// lock. It is REENTRANT because GC operations nest on the same thread
// (e.g. allocate → collect_garbage, or the JIT worker holding hlp_gc_lock
// across its whole init, which itself calls hlp_alloc_*).
//
// Standard owner+depth pattern: `owner` is a unique per-thread token (0 =
// free). If the current thread already owns the lock, only `depth` is bumped;
// otherwise the thread waits on `inner`/`cond` until `owner` is 0. All
// cross-thread happens-before edges are provided by `inner`, which is always
// held while `owner` transitions between 0 and non-zero.

struct ReentrantGcLock {
    owner: std::sync::atomic::AtomicU64,
    depth: std::sync::atomic::AtomicUsize,
    /// Threads inside the slow acquire path. The uncontended release reads
    /// this to skip the mutex + broadcast entirely — the broadcast alone was
    /// 4.6% of an allocation-bound profile, fired with nobody listening.
    waiters: std::sync::atomic::AtomicUsize,
    inner: std::sync::Mutex<()>,
    cond: std::sync::Condvar,
}

static GC_LOCK: ReentrantGcLock = ReentrantGcLock {
    owner: std::sync::atomic::AtomicU64::new(0),
    depth: std::sync::atomic::AtomicUsize::new(0),
    waiters: std::sync::atomic::AtomicUsize::new(0),
    inner: std::sync::Mutex::new(()),
    cond: std::sync::Condvar::new(),
};

/// Unique, never-zero token for the current thread.
///
/// History worth keeping, because the comment here was wrong twice. A
/// `thread_local!` token cost a `_tlv_get_addr` call with a lazy-init
/// branch on every lock operation — 11.6% of an allocation-bound profile.
/// It was replaced by `libc::pthread_self` and this comment then claimed
/// that was "a register read". It is not: on Mach-O it goes through a
/// lazy-bind stub (adrp + GOT load + indirect branch + the libSystem body),
/// twice per lock hold, and the disassembly of `acquire`/`release` shows
/// the `bl` plainly.
///
/// `thread_self_fast` is the one that really is a register read — TPIDRRO_EL0
/// on macOS/aarch64, TPIDR_EL0 on linux/aarch64, fs:0x10 on linux/x86_64,
/// GetCurrentThreadId on Windows — and it is what this should have been
/// using all along. Its value is never 0 on any of those, so the "0 means
/// free" encoding in `owner` survives.
#[inline(always)]
fn gc_thread_token() -> u64 {
    thread_self_fast()
}

#[allow(dead_code)]
fn gc_thread_token_unused() -> u64 {
    #[cfg(not(any(unix, windows)))]
    {
        1
    }
    #[cfg(unix)]
    unsafe {
        libc::pthread_self() as u64
    }
    #[cfg(windows)]
    unsafe {
        GetCurrentThreadId() as u64
    }
}

impl ReentrantGcLock {
    fn acquire(&self) {
        use std::sync::atomic::Ordering;
        let me = gc_thread_token();
        // Fast path: we already own the lock — only this thread can have
        // stored `me` into owner, so a plain load is sufficient.
        if self.owner.load(Ordering::Relaxed) == me {
            self.depth.fetch_add(1, Ordering::Relaxed);
            return;
        }
        // A collector can own this lock while it waits for our stack. Park
        // before attempting the CAS; otherwise both sides wait forever.
        gc_safepoint();
        // Uncontended path: one CAS, no mutex.
        if self
            .owner
            .compare_exchange(0, me, Ordering::Acquire, Ordering::Relaxed)
            .is_ok()
        {
            self.depth.store(1, Ordering::Relaxed);
            mark_site(SITE_RUNNING);
            return;
        }
        // Contended: register as a waiter (SeqCst pairs with release's
        // owner-store/waiters-load — see the comment there), then sleep.
        self.waiters.fetch_add(1, Ordering::SeqCst);
        mark_site(SITE_LOCK_INNER);
        let mut g = self.inner.lock().unwrap();
        while self
            .owner
            .compare_exchange(0, me, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            if GC_STOP_REQUESTED.load(Ordering::Acquire) {
                drop(g);
                gc_safepoint();
                g = self.inner.lock().unwrap();
            } else {
                mark_site(SITE_LOCK_CONDVAR);
                g = self.cond.wait(g).unwrap();
            }
        }
        self.waiters.fetch_sub(1, Ordering::Relaxed);
        self.depth.store(1, Ordering::Relaxed);
        mark_site(SITE_RUNNING);
        drop(g);
    }

    /// Returns true if this dropped the last hold, leaving the lock free.
    fn release(&self) -> bool {
        use std::sync::atomic::Ordering;
        // The token is needed ONLY by the assert below, and an opaque extern
        // call cannot be dead-code-eliminated in release — the shipped dylib
        // called it and then never read the result. Gate it with the assert
        // it serves.
        #[cfg(debug_assertions)]
        {
            let me = gc_thread_token();
            debug_assert_eq!(
                self.owner.load(Ordering::Relaxed),
                me,
                "GC lock released by non-owner thread"
            );
        }
        if self.depth.load(Ordering::Relaxed) > 1 {
            self.depth.fetch_sub(1, Ordering::Relaxed);
            return false;
        }
        self.depth.store(0, Ordering::Relaxed);
        // SeqCst store then SeqCst load: either the releasing thread sees the
        // waiter's `waiters` increment and notifies under the mutex, or the
        // waiter's CAS loop (entered after its increment) sees owner == 0 and
        // takes the lock without needing the wakeup. Both orders are covered,
        // so the wakeup cannot be lost.
        self.owner.store(0, Ordering::SeqCst);
        if self.waiters.load(Ordering::SeqCst) != 0 {
            let _g = self.inner.lock().unwrap();
            self.cond.notify_all();
        }
        true
    }

    /// Depth held by the CURRENT thread (0 if it is not the owner).
    fn held_depth(&self) -> usize {
        use std::sync::atomic::Ordering;
        if self.owner.load(Ordering::Relaxed) == gc_thread_token() {
            self.depth.load(Ordering::Relaxed)
        } else {
            0
        }
    }

    /// Force the current thread's hold depth down to `target`. Used on the
    /// longjmp throw path: guards held by frames being jumped over never run
    /// their Drop, so the thrower restores the depth recorded at trap setup.
    fn unwind_to(&self, target: usize) {
        use std::sync::atomic::Ordering;
        let me = gc_thread_token();
        if self.owner.load(Ordering::Relaxed) != me {
            return;
        }
        if self.depth.load(Ordering::Relaxed) <= target {
            return;
        }
        if target > 0 {
            self.depth.store(target, Ordering::Relaxed);
        } else {
            let g = self.inner.lock().unwrap();
            self.depth.store(0, Ordering::Relaxed);
            self.owner.store(0, Ordering::Relaxed);
            drop(g);
            self.cond.notify_all();
        }
    }

    fn wake_for_world_stop(&self) {
        let _guard = self.inner.lock().unwrap();
        self.cond.notify_all();
    }
}

/// RAII guard for the reentrant GC lock.
pub(crate) struct GcGuard(());

impl Drop for GcGuard {
    fn drop(&mut self) {
        gc_lock_release();
    }
}

/// Acquire the reentrant GC lock. Every extern "C" entry point that touches
/// GC state must hold one of these (directly or via `gc_locked()`).
pub(crate) fn gc_guard() -> GcGuard {
    GC_LOCK.acquire();
    GcGuard(())
}

/// Lock-holding handle to the GC singleton. Derefs to `ImmixAllocator`;
/// the lock is held until the handle is dropped.
pub(crate) struct GcRef {
    gc: *mut ImmixAllocator,
    _guard: GcGuard,
}

impl std::ops::Deref for GcRef {
    type Target = ImmixAllocator;
    fn deref(&self) -> &ImmixAllocator {
        unsafe { &*self.gc }
    }
}

impl std::ops::DerefMut for GcRef {
    fn deref_mut(&mut self) -> &mut ImmixAllocator {
        unsafe { &mut *self.gc }
    }
}

/// Acquire the GC lock and return a handle to the (initialized) singleton.
pub(crate) fn gc_locked() -> GcRef {
    let guard = gc_guard();
    let gc =
        unsafe { (*(&raw mut GC)).get_mut().expect("GC not initialized") as *mut ImmixAllocator };
    GcRef { gc, _guard: guard }
}

/// Acquire the GC lock, initializing the singleton if needed.
pub(crate) fn gc_locked_init() -> GcRef {
    let guard = gc_guard();
    let gc =
        unsafe { (*(&raw mut GC)).get_mut_or_init(ImmixAllocator::new) as *mut ImmixAllocator };
    GcRef { gc, _guard: guard }
}

/// Depth of the current thread's hold on the GC lock (0 = not held).
pub(crate) fn gc_lock_held_depth() -> usize {
    GC_LOCK.held_depth()
}

/// Restore the current thread's GC-lock depth to `target`, releasing
/// ownership entirely when `target` is 0. Longjmp throw path only.
pub(crate) fn gc_lock_unwind_to(target: usize) {
    GC_LOCK.unwind_to(target);
}

/// Manually acquire the GC lock (reentrant). Used by the tiered-JIT worker
/// to hold the lock across its whole module init.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_lock() {
    unsafe {
        crate::rt::gc_lock();
    }
}

/// Manually release one level of the GC lock.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_unlock() {
    unsafe {
        crate::rt::gc_unlock();
    }
}

pub(crate) unsafe extern "C" fn gc_lock() {
    GC_LOCK.acquire();
}

pub(crate) unsafe extern "C" fn gc_unlock() {
    gc_lock_release();
}

/// Whether ash's heap has been created, lazily or by `hlp_gc_init`.
pub(crate) fn heap_exists() -> bool {
    unsafe { (*(&raw const GC)).get().is_some() }
}

struct ImmixHeap {
    memory: HeapMemory,
    free_blocks: Vec<usize>,
    used_blocks: HashSet<usize>,
    /// Runs of unmarked lines inside blocks a sweep kept, as
    /// `(block_addr, first_line, line_count)`. The recycling half of Immix: a
    /// block with one live line out of 256 hands the other 255 back instead
    /// of being retained whole. Filled only when `ASH_GC_RECYCLE=1`.
    recycle_spans: Vec<(usize, usize, usize)>,
    /// The same, for blocks of pointer-free allocations.
    noptr_recycle_spans: Vec<(usize, usize, usize)>,
    allocation_point: usize,
    current_block_end: usize,
    /// The locked path's bump region for pointer-free allocations.
    noptr_point: usize,
    noptr_block_end: usize,
    /// Minor collections since the last major; see `generational`.
    since_major: u32,
    /// A collection has run, so kept objects are old and a minor can stop
    /// at them.
    old_generation: bool,
    /// The write barrier's cards, one byte per `CARD_SIZE` bytes of heap: 1
    /// when ash stored into that card since the last collection.
    cards: Vec<std::sync::atomic::AtomicU8>,
    /// Blocks kept by the last major. A minor cannot free an old object, so
    /// the kept set grows between majors; once it passes twice this the
    /// next collection is a major, which bounds that growth.
    live_after_major: usize,
    alloc_count: usize,
    /// For each line in the heap, stores the number of lines this allocation
    /// occupies if this is an allocation start, or 0 for continuation lines.
    /// Enables the GC to mark all lines of a multi-line object.
    alloc_sizes: Vec<u32>,
    /// One byte per 16-byte allocation quantum: 0 for no start, 1..8 for a
    /// small allocation's size, SPAN_OBJECT for a line-aligned span. The high
    /// bit is the object's claim bit. Unlike a line mark, it never makes an
    /// unrelated neighbour reachable. Allocated once; TLAB pointers stay valid.
    objects: Vec<std::sync::atomic::AtomicU8>,
    /// GC-heap bytes allocated since the last collection.
    bytes_since_gc: usize,
    /// Off-heap bytes charged via track_external since the last collection
    /// (fiber stacks, JIT-side structures — wren_lift gc.rs:624-626).
    external_since_gc: usize,
    /// Collect when bytes_since_gc + external_since_gc reaches this.
    /// Adaptive: live times `growth` clamped to [floor, ceiling] after each
    /// collection.
    trigger_threshold: usize,
    /// The live-set multiplier behind `trigger_threshold`. Starts at
    /// `growth_factor()` and moves within [that, 4x that] so that pause stays
    /// near `gc_share_target()` of the time between collections.
    growth: f64,
    /// Wall-clock heartbeat anchor.
    last_collect: Instant,
    /// Throttle anchor for malloc_zone_pressure_relief.
    #[cfg_attr(not(target_os = "macos"), allow(dead_code))] // macOS-only mechanism
    last_pressure_relief: Instant,
    /// Blocks currently madvised MADV_FREE_REUSABLE; must be MADV_FREE_REUSE'd
    /// before reuse so live data can't be discarded under memory pressure.
    reusable_blocks: HashSet<usize>,
    /// Previously used blocks that sweep freed during a busy period. Keep
    /// them until reuse or successful idle handback; unlike `free_blocks`,
    /// this set contains no untouched reservation pages.
    pending_handback: HashSet<usize>,
    /// The block the mutator's bump region currently lives in. `sweep` never
    /// frees it: the cursor points into it, and the youngest objects there
    /// may be live with their only references in mutator registers.
    /// Which block each thread is bumping through. `sweep` never reclaims one:
    /// its owner is still allocating inside it.
    ///
    /// Keyed by THREAD rather than held as a set of blocks, because the
    /// recycled-span path can hand two threads separate spans of the SAME
    /// block. With a plain set, whichever refilled first would remove the
    /// block from it and expose the other thread's live region to the sweep.
    tlab_blocks: HashMap<u64, usize>,
    /// The block each thread bumps pointer-free allocations through.
    noptr_tlab_blocks: HashMap<u64, usize>,
    /// Bytes and objects a registered mutator was handed by the locked
    /// allocator and for large objects, which no bump region serves. Under the
    /// GC lock, so no atomic. See `alloc_meter`.
    locked_bytes: u64,
    locked_objects: u64,
    /// True once the interpreter has registered scan ranges. The interpreter
    /// roots its bytecode registers via a SNAPSHOT (sync_gc_scan_roots) that
    /// is complete only at the moment it is published — values written to
    /// registers after a snapshot are invisible until the next one. So in
    /// interp mode byte-driven collections are DEFERRED to the next snapshot
    /// publication (add_scan_range), where the root set is provably complete.
    /// JIT mode never sets this: its roots are the native stack, which the
    /// conservative scanner sees completely at any allocation point.
    safepoint_mode: bool,
    /// A trigger fired while in safepoint mode; collect at the next snapshot.
    collect_pending: bool,
}
#[derive(Debug)]
struct Block {
    /// One claim bit per line, packed 64 to a word. Atomic so the mark phase
    /// can run on several threads: marking is the bulk of the pause and is
    /// pointer-chasing over the whole live set, which is latency-bound rather
    /// than compute-bound. Relaxed ordering throughout — the world is stopped,
    /// so the only thing these order is the marker against itself, and a
    /// line's claim is established by the fetch_or alone.
    ///
    /// A bool per line cost 256 BYTES per block; at the 4GiB reservation's
    /// 131072 blocks that is 33.5MB of side table that the mark phase walks in
    /// random order alongside the live set itself. Packed, the same 256 claims
    /// occupy 32 bytes -- half a cache line -- and the table is 4.2MB. Mark was
    /// measured at 91% of an in-play pause and scaled with the live set while
    /// its per-line WORK stayed flat, which is the signature of a phase bound
    /// by memory rather than by instructions.
    mark_bits: [AtomicU64; MARK_WORDS],
    /// True while any multi-line allocation span is recorded in this block.
    /// The marker's walk-back only exists to find span starts; a block that
    /// never held one (every TLAB churn block) marks in O(1) instead of
    /// walking a sea of zero `alloc_sizes` entries — that walk was 76% of
    /// mandelbrot once NaN-box decoding multiplied candidate hits.
    has_span: bool,
    /// The block lies inside a multi-block span and does not hold its start,
    /// so every `alloc_sizes` entry in it is zero. The walk-back steps over it
    /// whole rather than reading its 256 entries one by one.
    span_tail: bool,
    /// Set by the marker the first time any line in this block is claimed.
    /// Sweep reads it to skip the per-line scan of a block that nothing
    /// reached: its bits are already clear from the previous sweep, so there
    /// is nothing to read and nothing to reset. Most swept blocks are empty --
    /// 16228 of 27000 in one measured collection -- and each cost 256 byte reads
    /// to discover that.
    any_marked: AtomicBool,
    /// The block holds only pointer-free allocations (byte buffers, strings,
    /// value arrays): the marker keeps its objects alive but never scans
    /// their bytes, and dirty tracking never protects it. Fixed while the
    /// block is in use; a freed block takes the kind of its next user.
    noptr: bool,
    /// Objects were allocated in this block since the last collection. In
    /// card mode a minor sweeps only these: nothing else can hold a young
    /// object.
    allocated: bool,
}

/// Claim a line for the marker. Returns true for the thread that set it, so a
/// line is pushed onto exactly one worklist however many threads race for it.
#[inline(always)]
fn claim_line(block: &Block, line_idx: usize) -> bool {
    // Load first. A read-modify-write on every line costs about a third of the
    // mark phase, and by far the commonest case is a line that is already
    // marked — the plain load settles those without one. The swap then decides
    // the race for the few that are genuinely unclaimed.
    let word = &block.mark_bits[line_idx >> 6];
    let bit = 1u64 << (line_idx & 63);
    if word.load(Ordering::Relaxed) & bit != 0 {
        return false;
    }
    if word.fetch_or(bit, Ordering::Relaxed) & bit != 0 {
        return false;
    }
    // Only on a successful claim, and only when not already set, so the store
    // stays off the path for every line after a block's first.
    if !block.any_marked.load(Ordering::Relaxed) {
        block.any_marked.store(true, Ordering::Relaxed);
    }
    true
}

#[inline]
fn clear_marks(block: &Block) {
    for word in &block.mark_bits {
        word.store(0, Ordering::Relaxed);
    }
}

impl Block {
    #[inline(always)]
    fn is_marked(&self, line_idx: usize) -> bool {
        self.mark_bits[line_idx >> 6].load(Ordering::Relaxed) & (1u64 << (line_idx & 63)) != 0
    }

    /// Set a line's bit without reporting who won: for callers that mark a
    /// line they already know is theirs. `claim_line` is the racing form.
    #[inline(always)]
    fn set_mark(&self, line_idx: usize) {
        self.mark_bits[line_idx >> 6].fetch_or(1u64 << (line_idx & 63), Ordering::Relaxed);
    }

    #[inline]
    fn marked_line_count(&self) -> usize {
        self.mark_bits
            .iter()
            .map(|w| w.load(Ordering::Relaxed).count_ones() as usize)
            .sum()
    }
}

struct RootSet {
    globals: Vec<*mut hl::vdynamic>,
    stack_roots: Vec<*mut hl::vdynamic>,
    persistent_roots: HashSet<*mut hl::vdynamic>,
    /// Addresses of POINTER SLOTS a native library asked us to keep live,
    /// via `hl_add_root`. Not objects -- the slot is re-read at every
    /// collection, so a library may overwrite it and the new value is rooted
    /// from that moment without telling us again.
    ///
    /// This is upstream's contract, not an ash invention: HashLink's
    /// `gc_roots` is a `void***` and its mark phase does `void *p =
    /// *gc_roots[i]`. Every hdll is written to it -- `hl_add_root(&h->data)`
    /// in uv, `hl_add_root(&on_dx_error)` in directx -- so a slot address is
    /// what actually arrives here, and it is virtually never inside our heap.
    root_slots: HashSet<usize>,
}

pub struct ImmixAllocator {
    heap: ImmixHeap,
    blocks: Vec<Block>,
    roots: Rc<RefCell<RootSet>>,
    globals_range: Option<(*const *mut c_void, usize)>,
    /// Data outside the heap that may hold heap pointers for the life of the
    /// program -- an AOT program's constants blob. Process-wide and never
    /// replaced, unlike the per-thread snapshot ranges an interpreter
    /// publishes, and registering one does not change when collections run.
    static_ranges: Vec<(usize, usize)>,
    /// Registered fiber stacks for conservative scanning. Each OS-thread
    /// mutator owns one id-0 main-stack descriptor; nonzero fiber ids are
    /// process-unique.
    fiber_stacks: Vec<FiberStackInfo>,
    /// Heap offsets of blocks allocated with `MEM_KIND_FINALIZER`. Nothing
    /// else records an allocation's kind: `hl_gc_alloc_gen` reads the kind
    /// bits, uses them to decide what goes in word zero, and then calls
    /// `allocate`, which takes only a size. So the collector cannot tell a
    /// finalizable block from any other one, and this table is how it does.
    ///
    /// Small by construction. Only hdlls allocate this way, and they do it
    /// per open file, socket or process rather than per object.
    finalizables: HashSet<usize>,
}

#[derive(Clone)]
pub(crate) struct FiberStackInfo {
    pub thread: u64,
    pub id: u32,
    pub base: usize,
    pub size: usize,
    /// SP recorded at the stack's last switch-out; 0 = never suspended.
    /// Shared with the owning thread's `FIBER_SPS`, which stores it at every
    /// switch without the GC lock; the collector reads it with the world
    /// stopped.
    saved_sp: std::sync::Arc<std::sync::atomic::AtomicUsize>,
}

impl FiberStackInfo {
    fn new(thread: u64, id: u32, base: usize, size: usize) -> Self {
        let info = Self {
            thread,
            id,
            base,
            size,
            saved_sp: Default::default(),
        };
        FIBER_SPS.with(|sps| {
            sps.borrow_mut()
                .insert(id, std::sync::Arc::clone(&info.saved_sp))
        });
        info
    }

    pub fn saved_sp(&self) -> usize {
        self.saved_sp.load(Ordering::Acquire)
    }
}

thread_local! {
    /// This thread's fiber stacks' saved SPs, by fiber id; id 0 is the
    /// thread's own stack. Registration, switches and removal of a fiber all
    /// run on the scheduler thread that owns it.
    static FIBER_SPS: RefCell<HashMap<u32, std::sync::Arc<std::sync::atomic::AtomicUsize>>> =
        RefCell::new(HashMap::new());
}

impl Default for ImmixAllocator {
    fn default() -> Self {
        Self::new()
    }
}

/// Resolve a candidate to its actual allocation, including interior pointers.
/// Small starts are at most one line away; only spans can cross a line.
fn containing_allocation(
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    offset: usize,
) -> Option<(usize, usize)> {
    let quantum = offset / ALLOC_QUANTUM;
    let floor = quantum / (LINE_SIZE / ALLOC_QUANTUM) * (LINE_SIZE / ALLOC_QUANTUM);
    for start in (floor..=quantum).rev() {
        let code = objects.get(start)?.load(Ordering::Relaxed) & !OBJECT_MARK;
        if code == 0 {
            continue;
        }
        let begin = start * ALLOC_QUANTUM;
        let size = if code == SPAN_OBJECT {
            alloc_sizes[begin / LINE_SIZE] as usize * LINE_SIZE
        } else {
            code as usize * ALLOC_QUANTUM
        };
        return (offset - begin < size).then_some((begin, size));
    }
    let line = offset / LINE_SIZE;
    let mut start = line;
    loop {
        let b = start / LINES_PER_BLOCK;
        if !blocks.get(b)?.has_span {
            return None;
        }
        let floor = b * LINES_PER_BLOCK;
        if blocks[b].span_tail {
            start = floor.checked_sub(1)?;
            continue;
        }
        while start > floor && alloc_sizes[start] == 0 {
            start -= 1;
        }
        if alloc_sizes[start] != 0 {
            let begin = start * LINE_SIZE;
            let size = alloc_sizes[start] as usize * LINE_SIZE;
            let code = objects[begin / ALLOC_QUANTUM].load(Ordering::Relaxed) & !OBJECT_MARK;
            return (code == SPAN_OBJECT && offset - begin < size).then_some((begin, size));
        }
        start = start.checked_sub(1)?;
    }
}

/// Lines `ASH_GC_DEBUG_ROOTS` has for a collection, held until its marking has
/// been timed: a host console can take milliseconds a line, and a report of a
/// hundred lines would otherwise be most of the pause it describes.
static DEBUG_LINES: std::sync::Mutex<Vec<String>> = std::sync::Mutex::new(Vec::new());

fn debug_say(line: String) {
    if let Ok(mut lines) = DEBUG_LINES.lock() {
        lines.push(line);
    }
}

fn flush_debug_lines() {
    let lines = DEBUG_LINES
        .lock()
        .map(|mut lines| std::mem::take(&mut *lines))
        .unwrap_or_default();
    for line in lines {
        eprintln!("{line}");
    }
}

/// Bytes of objects claimed so far; counted only under `ASH_GC_DEBUG_ROOTS`.
static CLAIMED_BYTES: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// An object this large that a debug collection reaches is reported with the
/// word that reached it.
const BIG_CLAIM: usize = 1 << 20;

/// For every object claimed under `ASH_GC_DEBUG_ROOTS`: the address of the
/// word that reached it and the heap offset of the object that word was in
/// ([`ROOT`] for a word outside the heap) and that object's size. About
/// twenty-eight bytes per claimed object on wasm32, dropped when the
/// collection's marking ends.
static CLAIM_SOURCE: std::sync::Mutex<Option<HashMap<usize, (usize, usize, usize)>>> =
    std::sync::Mutex::new(None);

/// The `parent` of a claim made from a root.
const ROOT: usize = usize::MAX;

/// Remember how `object` was reached, for [`report_big_claim`] to walk back.
#[cold]
fn note_claim((start, _): (usize, usize), word: usize, parent: usize, parent_size: usize) {
    if let Ok(mut map) = CLAIM_SOURCE.lock() {
        map.get_or_insert_with(HashMap::new)
            .insert(start, (word, parent, parent_size));
    }
}

/// Drop what [`note_claim`] recorded.
fn forget_claims() {
    if let Ok(mut map) = CLAIM_SOURCE.lock() {
        *map = None;
    }
}

/// ` [Class]` for the object at `addr` when its first word is a class this
/// program has built, else nothing. The registry is consulted rather than the
/// word followed, since an object's first word is not always a type.
fn object_class(addr: usize) -> String {
    let header = unsafe { *(addr as *const usize) };
    let known = CENSUS_TYPES
        .lock()
        .map(|types| types.contains(&header))
        .unwrap_or(false);
    if known {
        // "kind <n> <name>": the name is what the reader wants.
        let described = describe_header(header);
        let name = described.splitn(3, ' ').nth(2).unwrap_or(&described);
        // A class's runtime object starts with the class's type too.
        let ty = header as *const hl::hl_type;
        let is_runtime = unsafe {
            let obj = (*ty).__bindgen_anon_1.obj;
            !obj.is_null() && (*obj).rt as usize == addr
        };
        if is_runtime {
            format!(" [runtime object of {name}]")
        } else {
            format!(" [{name}]")
        }
    } else {
        String::new()
    }
}

/// Print an object of [`BIG_CLAIM`] bytes or more and the chain of words that
/// kept it reachable, back to a root.
#[cold]
fn report_big_claim(heap_start: usize, (start, size): (usize, usize)) {
    debug_say(format!(
        "[gc-roots]   {} KB object at +{start:#x} is kept by:",
        size / 1024
    ));
    let map = CLAIM_SOURCE.lock().ok();
    let map = map.as_deref().and_then(Option::as_ref);
    let mut at = start;
    while let Some(&(word, parent, parent_size)) = map.and_then(|m| m.get(&at)) {
        let class = object_class(heap_start + at);
        // The world is stopped, so the word still holds what reached the object.
        let value = unsafe { *(word as *const usize) };
        if parent == ROOT {
            debug_say(format!(
                "[gc-roots]     +{at:#x}{class} <- root slot {word:#x}, value {value:#x}"
            ));
            break;
        }
        debug_say(format!(
            "[gc-roots]     +{at:#x}{class} <- heap word +{:#x} (object +{parent:#x}, {parent_size} bytes), value {value:#x}",
            word - heap_start
        ));
        at = parent;
    }
}

/// Claim OBJECTS, not lines. Two reachable objects on a shared line must
/// both be traced; an unreachable neighbour on that line must not be traced.
fn mark_allocation_shared(
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    offset: usize,
    out: &mut Vec<(usize, usize)>,
) {
    let Some((start, size)) = containing_allocation(blocks, alloc_sizes, objects, offset) else {
        return;
    };
    let slot = &objects[start / ALLOC_QUANTUM];
    if slot.load(Ordering::Relaxed) & OBJECT_MARK != 0
        || slot.fetch_or(OBJECT_MARK, Ordering::Relaxed) & OBJECT_MARK != 0
    {
        return;
    }
    if debug_roots() {
        CLAIMED_BYTES.fetch_add(size, Ordering::Relaxed);
    }
    for line in start / LINE_SIZE..=(start + size - 1) / LINE_SIZE {
        claim_line(&blocks[line / LINES_PER_BLOCK], line % LINES_PER_BLOCK);
    }
    out.push((start, size));
}

/// Scan the marked objects in one old range for pointers, as a minor's
/// roots: the range was written since it was traced, so any of them may now
/// point at a young object. Only the part of an object inside the range is
/// scanned; a part outside it is scanned with the range it lies in if that
/// was written, and needs no scan if it was not.
#[allow(clippy::too_many_arguments)]
fn scan_old_range(
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    heap_start: usize,
    heap_end: usize,
    start: usize,
    end: usize,
    out: &mut Vec<(usize, usize)>,
) {
    if let Some((begin, size)) = containing_allocation(blocks, alloc_sizes, objects, start)
        && begin < start
        && objects[begin / ALLOC_QUANTUM].load(Ordering::Relaxed) & OBJECT_MARK != 0
    {
        let stop = (begin + size).min(end);
        if stop > start {
            scan_allocation_shared(
                blocks,
                alloc_sizes,
                objects,
                heap_start,
                heap_end,
                start,
                stop - start,
                out,
            );
        }
    }
    for q in start / ALLOC_QUANTUM..end / ALLOC_QUANTUM {
        let slot = objects[q].load(Ordering::Relaxed);
        if slot & OBJECT_MARK == 0 {
            continue;
        }
        let begin = q * ALLOC_QUANTUM;
        let size = match slot & !OBJECT_MARK {
            0 => continue,
            SPAN_OBJECT => alloc_sizes[begin / LINE_SIZE] as usize * LINE_SIZE,
            code => code as usize * ALLOC_QUANTUM,
        };
        let stop = (begin + size).min(end);
        scan_allocation_shared(
            blocks,
            alloc_sizes,
            objects,
            heap_start,
            heap_end,
            begin,
            stop - begin,
            out,
        );
    }
}

/// Trace only the allocation's bytes, never other objects sharing its lines.
#[inline]
fn scan_allocation_shared(
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    heap_start: usize,
    heap_end: usize,
    start: usize,
    size: usize,
    out: &mut Vec<(usize, usize)>,
) {
    // A pointer-free block's objects are reachable, never sources.
    if blocks[start / BLOCK_SIZE].noptr {
        return;
    }
    let debug = debug_roots();
    for off in (0..size).step_by(WORD) {
        let val = unsafe { *((heap_start + start + off) as *const usize) };
        if val >= heap_start && val < heap_end {
            let before = out.len();
            mark_allocation_shared(blocks, alloc_sizes, objects, val - heap_start, out);
            if debug && out.len() > before {
                note_claim(out[before], heap_start + start + off, start, size);
                if out[before].1 >= BIG_CLAIM {
                    report_big_claim(heap_start, out[before]);
                }
            }
        }
    }
}

// ── Class layouts ───────────────────────────────────────────────────────────
//
// A conservative scan reads every word of an object as a possible pointer. On
// a 32-bit target that is a real cost: the heap lies across the range of small
// integers and of Haxe field hashes, so an Int field -- a packed colour, an
// id, a hash -- pins whatever object sits at that address, and a large dead
// buffer hangs off it. A class instance carries its class in word zero, and a
// class's runtime layout already says which words are pointers (`mark_bits`),
// so an instance of a registered class has only those words read.
//
// Words beyond the class's own size (the room reserved for hot-reloaded
// fields, an instance tail) are still read conservatively, and so is any
// object whose first word is not a registered class.

/// Classes the table can hold. A class that does not fit is scanned
/// conservatively, as it was before.
const LAYOUT_SLOTS: usize = 1 << 14;
const LAYOUT_PROBES: usize = 32;
/// A `bits` value that is not a pointer: the class's layout changed after it
/// was first recorded, so instances made under either layout are scanned
/// conservatively from then on.
const LAYOUT_CONSERVATIVE: usize = 1;
/// A `bits` value that is not a pointer: the class has no pointer fields.
pub(crate) const LAYOUT_NO_POINTERS: usize = 2;

struct LayoutTable {
    classes: [std::sync::atomic::AtomicUsize; LAYOUT_SLOTS],
    bits: [std::sync::atomic::AtomicUsize; LAYOUT_SLOTS],
    words: [std::sync::atomic::AtomicU32; LAYOUT_SLOTS],
}

static LAYOUTS: LayoutTable = LayoutTable {
    classes: [const { std::sync::atomic::AtomicUsize::new(0) }; LAYOUT_SLOTS],
    bits: [const { std::sync::atomic::AtomicUsize::new(0) }; LAYOUT_SLOTS],
    words: [const { std::sync::atomic::AtomicU32::new(0) }; LAYOUT_SLOTS],
};

fn layout_slot(class: usize) -> usize {
    (((class as u64) >> 4).wrapping_mul(0x9E37_79B9_7F4A_7C15) >> (64 - 14)) as usize
}

/// Record the layout of `class` (its `hl_type*`): `bits` is its `mark_bits`
/// (bit n set: word n is a pointer) or [`LAYOUT_NO_POINTERS`], `words` the
/// size of an instance in words. Recording a different layout for a class
/// already recorded -- a hot reload rebuilt it -- turns its scan conservative.
pub(crate) fn register_class_layout(class: usize, bits: usize, words: usize) {
    if class == 0 || bits < LAYOUT_NO_POINTERS {
        return;
    }
    let mut at = layout_slot(class);
    for _ in 0..LAYOUT_PROBES {
        let seen = LAYOUTS.classes[at].load(Ordering::Acquire);
        if seen == 0 {
            // Publish the layout before the class that names it.
            LAYOUTS.bits[at].store(bits, Ordering::Release);
            LAYOUTS.words[at].store(words as u32, Ordering::Release);
            if LAYOUTS.classes[at]
                .compare_exchange(0, class, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                return;
            }
            // Another class took the slot first; try the next.
        } else if seen == class {
            if LAYOUTS.bits[at].load(Ordering::Acquire) != bits
                || LAYOUTS.words[at].load(Ordering::Acquire) != words as u32
            {
                LAYOUTS.bits[at].store(LAYOUT_CONSERVATIVE, Ordering::Release);
            }
            return;
        }
        at = (at + 1) & (LAYOUT_SLOTS - 1);
    }
}

/// `(bits, words)` for the class at `class`, when it is registered and its
/// layout can be trusted.
fn class_layout(class: usize) -> Option<(usize, usize)> {
    let mut at = layout_slot(class);
    for _ in 0..LAYOUT_PROBES {
        match LAYOUTS.classes[at].load(Ordering::Acquire) {
            0 => return None,
            seen if seen == class => {
                let bits = LAYOUTS.bits[at].load(Ordering::Acquire);
                if bits < LAYOUT_NO_POINTERS {
                    return None;
                }
                return Some((bits, LAYOUTS.words[at].load(Ordering::Acquire) as usize));
            }
            _ => at = (at + 1) & (LAYOUT_SLOTS - 1),
        }
    }
    None
}

/// Whether class instances are scanned by layout. On by default where a stray
/// integer can land in the heap -- a 32-bit target. `ASH_GC_PRECISE=1` turns
/// it on elsewhere, which is how the conformance corpus checks the layouts
/// under GC stress; `=0` turns it off. Safe either way: an unregistered class
/// is scanned as before.
fn precise_objects() -> bool {
    static ON: OnceLock<bool> = OnceLock::new();
    *ON.get_or_init(|| match std::env::var("ASH_GC_PRECISE").as_deref() {
        Ok("0") => false,
        Ok(_) => true,
        Err(_) => cfg!(target_pointer_width = "32"),
    })
}

/// A box for an Int, Float or Bool: pointer-free when objects are scanned by
/// layout, since its value word is data. Otherwise as every other object.
pub(crate) fn alloc_scalar_box() -> Option<NonNull<u8>> {
    let size = std::mem::size_of::<hl::vdynamic>();
    if precise_objects() {
        crate::rt::gc_alloc_noptr(size)
    } else {
        crate::rt::gc_alloc(size)
    }
}

/// Trace one whole object: by its class's layout when `precise` and it has
/// one, else every word.
#[allow(clippy::too_many_arguments)]
#[inline]
fn scan_object_shared_with(
    precise: bool,
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    heap_start: usize,
    heap_end: usize,
    start: usize,
    size: usize,
    out: &mut Vec<(usize, usize)>,
) {
    if precise && size >= WORD && !blocks[start / BLOCK_SIZE].noptr {
        let class = unsafe { *((heap_start + start) as *const usize) };
        if let Some((bits, words)) = class_layout(class)
            && words * WORD <= size
        {
            let debug = debug_roots();
            let follow = |off: usize, out: &mut Vec<(usize, usize)>| {
                let val = unsafe { *((heap_start + start + off) as *const usize) };
                if val >= heap_start && val < heap_end {
                    let before = out.len();
                    mark_allocation_shared(blocks, alloc_sizes, objects, val - heap_start, out);
                    if debug && out.len() > before {
                        note_claim(out[before], heap_start + start + off, start, size);
                        if out[before].1 >= BIG_CLAIM {
                            report_big_claim(heap_start, out[before]);
                        }
                    }
                }
            };
            if bits != LAYOUT_NO_POINTERS {
                for chunk in 0..words.div_ceil(32) {
                    let mut mask = unsafe { *(bits as *const u32).add(chunk) };
                    while mask != 0 {
                        let word = chunk * 32 + mask.trailing_zeros() as usize;
                        mask &= mask - 1;
                        if word < words {
                            follow(word * WORD, out);
                        }
                    }
                }
            }
            for off in (words * WORD..size).step_by(WORD) {
                follow(off, out);
            }
            return;
        }
    }
    scan_allocation_shared(
        blocks,
        alloc_sizes,
        objects,
        heap_start,
        heap_end,
        start,
        size,
        out,
    );
}

/// [`scan_object_shared_with`] under the process setting.
#[allow(clippy::too_many_arguments)]
#[inline]
fn scan_object_shared(
    blocks: &[Block],
    alloc_sizes: &[u32],
    objects: &[std::sync::atomic::AtomicU8],
    heap_start: usize,
    heap_end: usize,
    start: usize,
    size: usize,
    out: &mut Vec<(usize, usize)>,
) {
    scan_object_shared_with(
        precise_objects(),
        blocks,
        alloc_sizes,
        objects,
        heap_start,
        heap_end,
        start,
        size,
        out,
    );
}

/// How many threads mark. `ASH_GC_MARK_THREADS` overrides; 1 keeps the phase
/// on the collecting thread.
fn mark_threads() -> usize {
    static N: OnceLock<usize> = OnceLock::new();
    *N.get_or_init(|| {
        if let Ok(v) = std::env::var("ASH_GC_MARK_THREADS")
            && let Ok(n) = v.parse::<usize>()
        {
            return n.max(1);
        }
        // N-1, so the machine keeps a core for everything that is not
        // marking: the promoter thread compiling in the background, the
        // audio and display threads, the OS. `clamp(1, 8)` alone took every
        // core on a 4-core machine and left the collection contending with
        // the very threads it had just stopped the world to get ahead of.
        // On a 10-core box this is unchanged at 8.
        // One thread on wasm, and the parallel marker is not even compiled
        // there (see conservative_trace).
        if cfg!(target_family = "wasm") {
            return 1;
        }
        std::thread::available_parallelism()
            .map(|n| n.get().saturating_sub(1).clamp(1, 8))
            .unwrap_or(1)
    })
}

// Parallel marking, which needs threads to mark with.
#[cfg(any(not(target_family = "wasm"), target_feature = "atomics"))]
struct MarkQueue {
    work: std::sync::Mutex<Vec<(usize, usize)>>,
    ready: std::sync::Condvar,
    idle: std::sync::atomic::AtomicUsize,
    done: AtomicBool,
}

/// The slices one marking worker reads, as raw parts.
///
/// The world is stopped for the whole job and `MarkPool::run` does not return
/// until every worker has left it, so these outlive every read. Passing
/// borrows instead is what forced `std::thread::scope`, and that spawned and
/// joined the entire worker set on EVERY collection: 18 collections of
/// binary_trees cost 147 `clone3` calls, and marking with 8 threads came out
/// 12% slower than marking with one.
#[cfg(not(target_family = "wasm"))]
#[derive(Clone, Copy)]
struct MarkJob {
    blocks: (*const Block, usize),
    alloc_sizes: (*const u32, usize),
    objects: (*const std::sync::atomic::AtomicU8, usize),
    heap_start: usize,
    heap_end: usize,
    queue: *const MarkQueue,
    threads: usize,
    /// A minor's old roots, as heap offset ranges written since the last
    /// collection; each worker claims ranges through `next_root` and scans
    /// the marked objects in them before it takes from the queue.
    root_ranges: (*const (usize, usize), usize),
    next_root: *const std::sync::atomic::AtomicUsize,
}

// Read-only for the duration of a job, which runs entirely inside a stopped
// world. Nothing here is dereferenced outside `MarkPool::run`.
#[cfg(not(target_family = "wasm"))]
unsafe impl Send for MarkJob {}
#[cfg(not(target_family = "wasm"))]
unsafe impl Sync for MarkJob {}

/// Marking threads that outlive a collection.
///
/// A worker parks on `wake` between jobs rather than being created for one.
/// `seq` is what tells a waking worker whether the job it can see is one it
/// has already run, so a spurious wakeup does not re-trace the heap.
#[cfg(not(target_family = "wasm"))]
struct MarkPool {
    state: std::sync::Mutex<(u64, Option<MarkJob>)>,
    wake: std::sync::Condvar,
    left: std::sync::Mutex<usize>,
    finished: std::sync::Condvar,
    size: usize,
}

#[cfg(not(target_family = "wasm"))]
impl MarkPool {
    fn get() -> &'static MarkPool {
        static POOL: OnceLock<MarkPool> = OnceLock::new();
        POOL.get_or_init(|| {
            let size = mark_threads();
            MarkPool {
                state: std::sync::Mutex::new((0, None)),
                wake: std::sync::Condvar::new(),
                left: std::sync::Mutex::new(0),
                finished: std::sync::Condvar::new(),
                size,
            }
        })
    }

    /// Start the workers. Separate from `get` because the threads need the
    /// `&'static` the OnceLock only hands back after initialisation.
    fn start(&'static self) {
        static STARTED: std::sync::Once = std::sync::Once::new();
        STARTED.call_once(|| {
            for _ in 0..self.size {
                // A marking thread must not be scanned as a mutator, and it
                // never runs VM code, so it registers nothing with the GC.
                std::thread::Builder::new()
                    .name("ash-gc-mark".into())
                    .spawn(move || self.worker())
                    .expect("gc marking thread");
            }
        });
    }

    fn worker(&'static self) {
        let mut ran = 0u64;
        loop {
            let job = {
                let mut state = self.state.lock().expect("mark pool poisoned");
                while state.0 == ran || state.1.is_none() {
                    state = self.wake.wait(state).expect("mark pool poisoned");
                }
                ran = state.0;
                state.1.expect("a new sequence always carries a job")
            };
            mark_worker(&job);
            let mut left = self.left.lock().expect("mark pool poisoned");
            *left -= 1;
            if *left == 0 {
                self.finished.notify_all();
            }
        }
    }

    /// Run `job` on every worker and return once all of them have left it.
    fn run(&'static self, job: MarkJob) {
        self.start();
        {
            let mut left = self.left.lock().expect("mark pool poisoned");
            *left = self.size;
        }
        {
            let mut state = self.state.lock().expect("mark pool poisoned");
            state.0 += 1;
            state.1 = Some(job);
        }
        self.wake.notify_all();
        let mut left = self.left.lock().expect("mark pool poisoned");
        while *left > 0 {
            left = self.finished.wait(left).expect("mark pool poisoned");
        }
    }
}

/// One worker's share of a marking job.
#[cfg(not(target_family = "wasm"))]
fn mark_worker(job: &MarkJob) {
    // Safety: see `MarkJob`. The job runs inside a stopped world and the
    // caller outlives it.
    let blocks: &[Block] = unsafe { std::slice::from_raw_parts(job.blocks.0, job.blocks.1) };
    let alloc_sizes: &[u32] =
        unsafe { std::slice::from_raw_parts(job.alloc_sizes.0, job.alloc_sizes.1) };
    let objects: &[std::sync::atomic::AtomicU8] =
        unsafe { std::slice::from_raw_parts(job.objects.0, job.objects.1) };
    let queue: &MarkQueue = unsafe { &*job.queue };
    let threads = job.threads;
    let heap_start = job.heap_start;
    let heap_end = job.heap_end;
    const BATCH: usize = 64;
    const SPILL: usize = 512;
    let mut local: Vec<(usize, usize)> = Vec::with_capacity(SPILL * 2);
    // The old roots first, a few ranges per claim. Done before the queue, so
    // a worker counts itself idle only once no root range is left unclaimed.
    if job.root_ranges.1 > 0 {
        let roots = unsafe { std::slice::from_raw_parts(job.root_ranges.0, job.root_ranges.1) };
        let next = unsafe { &*job.next_root };
        const CLAIM: usize = 8;
        loop {
            let at = next.fetch_add(CLAIM, Ordering::Relaxed);
            if at >= roots.len() {
                break;
            }
            for &(start, end) in &roots[at..(at + CLAIM).min(roots.len())] {
                scan_old_range(
                    blocks,
                    alloc_sizes,
                    objects,
                    heap_start,
                    heap_end,
                    start,
                    end,
                    &mut local,
                );
                if local.len() >= SPILL {
                    let half = local.len() / 2;
                    let mut work = queue.work.lock().expect("mark queue poisoned");
                    work.extend(local.drain(..half));
                    drop(work);
                    queue.ready.notify_all();
                }
            }
        }
    }
    loop {
        if local.is_empty() {
            let mut work = queue.work.lock().expect("mark queue poisoned");
            loop {
                if !work.is_empty() {
                    let take = work.len().min(BATCH);
                    let at = work.len() - take;
                    local.extend(work.drain(at..));
                    break;
                }
                if queue.done.load(Ordering::Relaxed) {
                    return;
                }
                // Everyone idle with an empty queue means the
                // trace is finished: a thread only reaches
                // here having drained its own local list.
                let idle = queue.idle.fetch_add(1, Ordering::Relaxed) + 1;
                if idle == threads {
                    queue.done.store(true, Ordering::Relaxed);
                    queue.ready.notify_all();
                    return;
                }
                // Timed, so a lost wakeup cannot strand anyone.
                let (w, _) = queue
                    .ready
                    .wait_timeout(work, std::time::Duration::from_micros(200))
                    .expect("mark queue poisoned");
                work = w;
                queue.idle.fetch_sub(1, Ordering::Relaxed);
            }
        }
        while let Some((start, size)) = local.pop() {
            scan_object_shared(
                blocks,
                alloc_sizes,
                objects,
                heap_start,
                heap_end,
                start,
                size,
                &mut local,
            );
            if local.len() >= SPILL {
                let half = local.len() / 2;
                let mut work = queue.work.lock().expect("mark queue poisoned");
                work.extend(local.drain(..half));
                drop(work);
                queue.ready.notify_all();
            }
        }
    }
}

impl ImmixAllocator {
    #[inline(always)]
    fn current_stack_addr() -> usize {
        // Portable stack probe: address of a local variable approximates current SP.
        let marker = 0u8;
        (&marker as *const u8) as usize
    }

    pub fn new() -> Self {
        let gc = Self::with_heap_size(heap_max_bytes());
        gc.publish_hooks();
        gc
    }

    /// Points the process-wide barrier, card and line-mark hooks at this heap, which
    /// `check_fresh` and the write barrier read on the allocation and store fast paths
    /// without the lock. Only the process heap publishes: a heap built for a test must
    /// not redirect the barrier of every later store in the process.
    fn publish_hooks(&self) {
        let base = self.heap.memory.as_ptr() as usize;
        LINE_MARKED_HOOK.store(self.blocks.as_ptr() as usize, Ordering::Relaxed);
        BLOCK_COUNT_HOOK.store(self.blocks.len(), Ordering::Relaxed);
        HEAP_BASE_HOOK.store(base, Ordering::Relaxed);
        HEAP_LEN_HOOK.store(self.heap.memory.len, Ordering::Relaxed);
        CARD_BIAS_HOOK.store(
            (self.heap.cards.as_ptr() as usize).wrapping_sub(base >> CARD_SHIFT),
            Ordering::Relaxed,
        );
        ash_gc_card_table[0].store(CARD_BIAS_HOOK.load(Ordering::Relaxed), Ordering::Relaxed);
        ash_gc_card_table[1].store(base, Ordering::Relaxed);
        ash_gc_card_table[2].store(self.heap.memory.len, Ordering::Relaxed);
    }

    fn with_heap_size(heap_size: usize) -> Self {
        let mut heap = ImmixHeap {
            memory: HeapMemory::new(heap_size),
            free_blocks: Vec::new(),
            used_blocks: HashSet::new(),
            recycle_spans: Vec::new(),
            noptr_recycle_spans: Vec::new(),
            allocation_point: 0,
            current_block_end: 0,
            noptr_point: 0,
            noptr_block_end: 0,
            since_major: 0,
            old_generation: false,
            cards: allocation_table(heap_size >> CARD_SHIFT),
            live_after_major: 0,
            alloc_count: 0,
            alloc_sizes: vec![0u32; heap_size / LINE_SIZE],
            objects: allocation_table(heap_size / ALLOC_QUANTUM),
            bytes_since_gc: 0,
            external_since_gc: 0,
            trigger_threshold: INITIAL_TRIGGER_BYTES,
            growth: growth_factor() as f64,
            last_collect: Instant::now(),
            last_pressure_relief: Instant::now(),
            reusable_blocks: HashSet::new(),
            pending_handback: HashSet::new(),
            tlab_blocks: HashMap::new(),
            noptr_tlab_blocks: HashMap::new(),
            locked_bytes: 0,
            locked_objects: 0,
            safepoint_mode: false,
            collect_pending: false,
        };

        if std::env::var("ASH_GC_TRACE_MAP").is_ok() {
            let base = heap.memory.base as usize;
            eprintln!(
                "[gc-map] heap reservation {:#x}..{:#x} ({} MB)",
                base,
                base + heap_size,
                heap_size >> 20
            );
        }

        // Reverse order so pop() hands out low addresses first — touched
        // pages stay contiguous at the heap base.
        for i in (0..heap_size).step_by(BLOCK_SIZE).rev() {
            heap.free_blocks.push(i);
        }

        // Zeroed rather than element-wise cloned, so the pages stay
        // demand-committed like the heap mapping itself. `vec![elem; n]`
        // writes every element, which turned the block table into real
        // startup work proportional to the CAP: at a 4GB cap that is ~33MB of
        // memset on a program that may touch none of it, and it cost a fixed
        // ~5ms — 7% of a 56ms benchmark. Sound because an all-zero Block is a
        // valid Block: `mark_bits` is [AtomicU64; N], whose "no line claimed"
        // is 0, and `has_span` likewise.
        let block_count = heap_size / BLOCK_SIZE;
        let blocks: Vec<Block> = unsafe {
            let layout =
                std::alloc::Layout::array::<Block>(block_count).expect("block table layout");
            let ptr = std::alloc::alloc_zeroed(layout) as *mut Block;
            if ptr.is_null() {
                std::alloc::handle_alloc_error(layout);
            }
            Vec::from_raw_parts(ptr, block_count, block_count)
        };

        if gc_stats_enabled() {
            unsafe {
                libc::atexit(gc_stats_atexit);
            }
        }

        ImmixAllocator {
            heap,
            blocks,
            roots: Rc::new(RefCell::new(RootSet {
                globals: Vec::new(),
                stack_roots: Vec::new(),
                persistent_roots: HashSet::new(),
                root_slots: HashSet::new(),
            })),
            fiber_stacks: Vec::new(),
            globals_range: None,
            static_ranges: Vec::new(),
            finalizables: HashSet::new(),
        }
    }

    /// Whether an automatic collection is owed, given the stress setting and
    /// the bytes accumulated since the last cycle:
    /// 1. ASH_GC_STRESS: collect every Nth allocation (validation mode).
    /// 2. Allocated + external bytes since last collect >= adaptive threshold.
    /// 3. Wall-clock heartbeat so long-idle processes deflate.
    ///
    /// Shared by the safepoint and allocation triggers so the two cannot
    /// drift: they are the same question asked from two places.
    fn collection_due(&self, stress: usize, pressure: usize) -> bool {
        if stress > 0 {
            // alloc_count resets on every collection: collect on the Nth
            // allocation since the last one (N=1 → every allocation).
            return self.heap.alloc_count + 1 >= stress;
        }
        pressure >= self.heap.trigger_threshold
            // Heartbeat: clock read only every 1024 allocations.
            || (self.heap.alloc_count & 1023 == 0
                && self.heap.last_collect.elapsed() >= HEARTBEAT)
    }

    /// [`Self::collection_due`] checked at a point known to be a safepoint: a
    /// due trigger collects immediately instead of deferring to the next
    /// interpreter snapshot.
    pub(crate) fn maybe_collect_at_safepoint(&mut self) {
        if !current_mutator_registered() {
            return;
        }
        let stress = gc_stress_every();
        let pressure = self.heap.bytes_since_gc + self.heap.external_since_gc;
        let due = self.collection_due(stress, pressure);
        if !(due || self.heap.collect_pending) {
            return;
        }
        if !triggered_collection_allowed(pressure) {
            return;
        }
        self.collect_garbage();
    }

    fn maybe_collect(&mut self) {
        // No automatic collections before the host runtime has entered user
        // code (hlp_gc_set_stack_top): during bootstrap (constants/class
        // descriptor init) both engines hold GC pointers in host-side Rust
        // structures the conservative scanner cannot see. Bootstrap
        // allocation is finite; the exhaustion backstop still applies.
        if !current_mutator_registered() {
            return;
        }
        let stress = gc_stress_every();
        let pressure = self.heap.bytes_since_gc + self.heap.external_since_gc;
        let due = self.collection_due(stress, pressure);
        if !due {
            return;
        }
        // A disabled collector still gives ground to runaway pressure; the
        // accumulated counters are not cleared here, so re-enabling collects
        // at the very next allocation.
        if !triggered_collection_allowed(pressure) {
            return;
        }
        if self.heap.safepoint_mode || DEFER_TO_POLLS {
            let hard = self
                .heap
                .trigger_threshold
                .saturating_mul(4)
                .max(trigger_ceiling_bytes())
                .min(max_deferred_pressure());
            if pressure < hard {
                self.heap.collect_pending = true;
                if DEFER_TO_POLLS {
                    // Every time, not once: a function reads the poll epoch
                    // when it starts, so a request made before a loop began
                    // is one that loop never sees.
                    crate::rt::request_fiber_poll();
                }
                return;
            }
        }
        set_collect_origin(3);
        self.collect_garbage();
    }

    /// Take a block off the free list, un-madvising it first if its pages
    /// were marked reusable, and clearing any stale mark bits left by
    /// conservative scans of stale pointers into freed blocks.
    /// Mark the cards of the block at `block_addr` clean.
    fn clear_cards(&self, block_addr: usize) {
        let first = block_addr >> CARD_SHIFT;
        for card in &self.heap.cards[first..first + CARDS_PER_BLOCK] {
            card.store(0, Ordering::Relaxed);
        }
    }

    fn acquire_free_block(&mut self, noptr: bool) -> Option<usize> {
        let addr = self.heap.free_blocks.pop()?;
        self.clear_allocation_metadata(addr, BLOCK_SIZE);
        self.blocks[addr / BLOCK_SIZE].has_span = false;
        self.blocks[addr / BLOCK_SIZE].span_tail = false;
        self.blocks[addr / BLOCK_SIZE].noptr = noptr;
        self.blocks[addr / BLOCK_SIZE].allocated = true;
        self.clear_cards(addr);
        self.heap.used_blocks.insert(addr);
        self.reclaim_block_pages(addr);
        clear_marks(&self.blocks[addr / BLOCK_SIZE]);
        self.blocks[addr / BLOCK_SIZE]
            .any_marked
            .store(false, Ordering::Relaxed);
        if trace_freed() {
            let base = self.heap.memory.as_ptr() as usize;
            eprintln!(
                "[gc-reuse] {:#x}..{:#x}",
                base + addr,
                base + addr + BLOCK_SIZE
            );
        }
        Some(addr)
    }

    /// Only called for free memory, under the allocation lock. In particular,
    /// a recycled span must forget its old large-object starts before a TLAB
    /// publishes new small objects in it.
    fn clear_allocation_metadata(&mut self, offset: usize, size: usize) {
        for slot in &mut self.heap.objects[offset / ALLOC_QUANTUM..(offset + size) / ALLOC_QUANTUM]
        {
            *slot.get_mut() = 0;
        }
        self.heap.alloc_sizes[offset / LINE_SIZE..(offset + size) / LINE_SIZE].fill(0);
    }

    fn record_allocation(&self, offset: usize, size: usize) {
        let code = if size <= LINE_SIZE {
            (size / ALLOC_QUANTUM) as u8
        } else {
            SPAN_OBJECT
        };
        self.heap.objects[offset / ALLOC_QUANTUM].store(code, Ordering::Relaxed);
    }

    /// MADV_FREE_REUSE a block whose pages were previously handed back via
    /// MADV_FREE_REUSABLE — without this, the kernel may discard the pages
    /// under memory pressure AFTER we've written live data into them.
    fn reclaim_block_pages(&mut self, addr: usize) {
        self.heap.pending_handback.remove(&addr);
        if self.heap.reusable_blocks.remove(&addr) {
            if trace_map() {
                let base = self.heap.memory.as_ptr() as usize;
                eprintln!(
                    "[gc-map] REUSE {:#x}..{:#x}",
                    base + addr,
                    base + addr + BLOCK_SIZE
                );
            }
            #[cfg(target_os = "macos")]
            unsafe {
                libc::madvise(
                    self.heap.memory.as_mut_ptr().add(addr) as *mut c_void,
                    BLOCK_SIZE,
                    libc::MADV_FREE_REUSE,
                );
            }
        }
    }

    /// Allocate process-lifetime memory (runtime type structures:
    /// hl_runtime_obj, vobj_proto, virtual lookup/index tables, mark bits).
    /// Pinned as a persistent root: these structures are referenced only from
    /// non-GC type memory the conservative scanner never sees, so an unpinned
    /// allocation would be reclaimed by the first collection that runs while
    /// no stack reference exists (surfaced by ASH_GC_STRESS).
    pub fn allocate_immortal(&mut self, size: usize) -> Option<NonNull<u8>> {
        self.allocate_immortal_kind(size, false)
    }

    /// [`allocate_immortal`](Self::allocate_immortal) for a table that holds no
    /// heap pointer: it stays alive but its words are never read as candidates.
    /// The hash and index tables of a class are the case that matters -- an HL
    /// field hash is 29 bits, so on a 32-bit target it lands inside the heap
    /// and, read as a pointer, keeps whatever happens to lie there alive.
    pub fn allocate_immortal_noptr(&mut self, size: usize) -> Option<NonNull<u8>> {
        self.allocate_immortal_kind(size, true)
    }

    fn allocate_immortal_kind(&mut self, size: usize, noptr: bool) -> Option<NonNull<u8>> {
        let p = self.allocate_kind(size, noptr)?;
        self.roots
            .borrow_mut()
            .persistent_roots
            .insert(p.as_ptr() as *mut hl::vdynamic);
        Some(p)
    }

    pub fn allocate(&mut self, size: usize) -> Option<NonNull<u8>> {
        self.allocate_kind(size, false)
    }

    /// [`allocate`](Self::allocate) into the pointer-free blocks when `noptr`.
    pub fn allocate_kind(&mut self, size: usize, noptr: bool) -> Option<NonNull<u8>> {
        let size = size.max(8);
        // 16-byte bump allocation. This used to round EVERY object up to a
        // full 128-byte line ("each object gets its own line"), which
        // amplified an alloc-heavy workload five-fold: 5x the footprint, 5x
        // the memset, 5x the block churn and collections — mandelbrot spent
        // 72.6% of its run in here. Keep packing, but trace allocations
        // independently: scanning their neighbours' pointers would join
        // otherwise unrelated objects into unbounded retention chains.
        //
        // Two placement rules keep the conservative marker sound:
        // * a small object never straddles a line, so its start can be
        //   found within that line;
        // * a multi-line object starts on a line boundary and its span is
        //   recorded in `alloc_sizes`, so interior pointers can resolve back
        //   across a block boundary to the containing allocation.
        let aligned_size = (size + 15) & !15;

        self.maybe_collect();

        if aligned_size > BLOCK_SIZE {
            return self.allocate_large(size, noptr);
        }

        let (region_point, region_end) = if noptr {
            (self.heap.noptr_point, self.heap.noptr_block_end)
        } else {
            (self.heap.allocation_point, self.heap.current_block_end)
        };
        let multi_line = aligned_size > LINE_SIZE - (region_point & (LINE_SIZE - 1));
        let mut point = region_point;
        let mut block_end = region_end;
        if aligned_size >= LINE_SIZE {
            // Line-aligned start; span recorded below.
            point = (point + LINE_SIZE - 1) & !(LINE_SIZE - 1);
        } else if multi_line {
            // Would straddle a line: skip to the next boundary.
            point = (point + LINE_SIZE - 1) & !(LINE_SIZE - 1);
        }

        if point + aligned_size > block_end {
            let new_block = match self.acquire_free_block(noptr) {
                Some(b) => b,
                None => {
                    // Exhaustion backstop trigger.
                    set_collect_origin(4);
                    self.collect_garbage();
                    self.acquire_free_block(noptr)? // None = out of memory
                }
            };
            point = new_block;
            block_end = new_block + BLOCK_SIZE;
        }

        let start = point;
        let result = unsafe {
            let ptr = self.heap.memory.as_mut_ptr().add(point);
            // Zero the allocation — HashLink semantics require zeroed memory.
            // Reused GC blocks contain stale data that would be misinterpreted
            // as valid pointers by the conservative scanner and HDLL code.
            let reserved = if aligned_size >= LINE_SIZE {
                aligned_size.div_ceil(LINE_SIZE) * LINE_SIZE
            } else {
                aligned_size
            };
            std::ptr::write_bytes(ptr, 0, reserved);
            NonNull::new_unchecked(ptr)
        };

        if trace_alloc() {
            let base = self.heap.memory.as_ptr() as usize;
            eprintln!(
                "[gc-alloc] {:#x} size={size} thread={:#x} registered={} collections={}",
                base + point,
                thread_self_fast(),
                current_mutator_registered(),
                GC_STATS.collections.load(Ordering::Relaxed)
            );
        }
        if aligned_size >= LINE_SIZE {
            // Multi-line span for the marker's walk-back. The span is rounded
            // up so its tail line is not shared: a small object packed after
            // it would make the walk-back ambiguous.
            let start_line = point / LINE_SIZE;
            let num_lines = aligned_size.div_ceil(LINE_SIZE);
            for b in start_line / LINES_PER_BLOCK..=(start_line + num_lines - 1) / LINES_PER_BLOCK {
                if let Some(blk) = self.blocks.get_mut(b) {
                    blk.has_span = true;
                }
            }
            self.heap.alloc_sizes[start_line] = num_lines as u32;
            for i in 1..num_lines {
                self.heap.alloc_sizes[start_line + i] = 0;
            }
            point += num_lines * LINE_SIZE;
        } else {
            point += aligned_size;
        }
        if noptr {
            self.heap.noptr_point = point;
            self.heap.noptr_block_end = block_end;
        } else {
            self.heap.allocation_point = point;
            self.heap.current_block_end = block_end;
        }
        self.record_allocation(start, aligned_size);
        if check_fresh() {
            shadow_claim(start, aligned_size, "locked");
        }
        self.heap.alloc_count += 1;
        self.heap.bytes_since_gc += aligned_size;
        if current_mutator_registered() {
            self.heap.locked_bytes += aligned_size as u64;
            self.heap.locked_objects += 1;
        }
        GC_STATS
            .bytes_allocated
            .fetch_add(aligned_size as u64, Ordering::Relaxed);

        Some(result)
    }

    pub fn allocate_large(&mut self, size: usize, noptr: bool) -> Option<NonNull<u8>> {
        let blocks_needed = size.div_ceil(BLOCK_SIZE);
        // Find contiguous free blocks by sorting the free list and scanning for a run.
        self.heap.free_blocks.sort_unstable();

        let mut run_start = None;
        let mut run_len = 0;
        for i in 0..self.heap.free_blocks.len() {
            let block = self.heap.free_blocks[i];
            if run_len == 0 {
                run_start = Some(i);
                run_len = 1;
            } else {
                let prev = self.heap.free_blocks[i - 1];
                if block == prev + BLOCK_SIZE {
                    run_len += 1;
                } else {
                    run_start = Some(i);
                    run_len = 1;
                }
            }
            if run_len >= blocks_needed {
                // Found a contiguous run — remove these blocks from free list
                let start_idx = run_start.unwrap();
                let start_addr = self.heap.free_blocks[start_idx];
                let removed: Vec<usize> = self
                    .heap
                    .free_blocks
                    .drain(start_idx..start_idx + blocks_needed)
                    .collect();
                for block in removed {
                    self.clear_allocation_metadata(block, BLOCK_SIZE);
                    self.blocks[block / BLOCK_SIZE].has_span = false;
                    self.blocks[block / BLOCK_SIZE].span_tail = false;
                    self.blocks[block / BLOCK_SIZE].noptr = noptr;
                    self.heap.used_blocks.insert(block);
                    self.blocks[block / BLOCK_SIZE].allocated = true;
                    self.clear_cards(block);
                    self.reclaim_block_pages(block);
                    clear_marks(&self.blocks[block / BLOCK_SIZE]);
                }
                self.heap.bytes_since_gc += blocks_needed * BLOCK_SIZE;
                if current_mutator_registered() {
                    self.heap.locked_bytes += size as u64;
                    self.heap.locked_objects += 1;
                }
                GC_STATS
                    .bytes_allocated
                    .fetch_add((blocks_needed * BLOCK_SIZE) as u64, Ordering::Relaxed);
                // Record allocation size for GC multi-line marking
                let num_lines = size.div_ceil(LINE_SIZE);
                let start_line = start_addr / LINE_SIZE;
                let first_block = start_line / LINES_PER_BLOCK;
                for b in first_block..=(start_line + num_lines - 1) / LINES_PER_BLOCK {
                    if let Some(blk) = self.blocks.get_mut(b) {
                        blk.has_span = true;
                        blk.span_tail = b != first_block;
                    }
                }
                self.heap.alloc_sizes[start_line] = num_lines as u32;
                for j in 1..num_lines {
                    self.heap.alloc_sizes[start_line + j] = 0;
                }
                self.record_allocation(start_addr, size);
                return Some(unsafe {
                    let ptr = self.heap.memory.as_mut_ptr().add(start_addr);
                    std::ptr::write_bytes(ptr, 0, blocks_needed * BLOCK_SIZE);
                    NonNull::new_unchecked(ptr)
                });
            }
        }

        // No contiguous run found — trigger GC and retry
        set_collect_origin(5);
        self.collect_garbage();
        if self.heap.free_blocks.len() >= blocks_needed {
            return self.allocate_large(size, noptr);
        }
        None // Out of memory
    }

    pub unsafe fn is_gc_ptr<T>(&self, ptr: *const T) -> bool {
        unsafe {
            // Cast the pointer to a usize for address arithmetic
            let addr = ptr as usize;

            // Check if the address is within the heap
            if addr < self.heap.memory.as_ptr() as usize
                || addr >= (self.heap.memory.as_ptr() as usize + self.heap.memory.len)
            {
                return false;
            }

            // Calculate the block index
            let block_index = (addr - self.heap.memory.as_ptr() as usize) / BLOCK_SIZE;

            // Check if the block is in use
            if !self.heap.used_blocks.contains(&(block_index * BLOCK_SIZE)) {
                return false;
            }

            // Calculate the line index within the block
            let line_index = (addr % BLOCK_SIZE) / LINE_SIZE;

            // Check if the line is marked (i.e., in use)
            if !self.blocks[block_index].is_marked(line_index) {
                return false;
            }

            // If it's a vdynamic pointer, we need to check its internal pointer as well
            if std::mem::size_of::<T>() == std::mem::size_of::<hl::vdynamic>() {
                // Safety: We've already checked that this pointer is within our heap
                let vd = &*(ptr as *const hl::vdynamic);

                // Check the type pointer
                if !vd.t.is_null() && !self.is_gc_ptr(vd.t) {
                    return false;
                }

                // Check the value pointer for certain types
                match (*vd.t).kind {
                    hl::hl_type_kind_HOBJ
                    | hl::hl_type_kind_HFUN
                    | hl::hl_type_kind_HARRAY
                    | hl::hl_type_kind_HVIRTUAL
                    | hl::hl_type_kind_HDYNOBJ
                    | hl::hl_type_kind_HBYTES
                        if !self.is_gc_ptr(vd.v.ptr) =>
                    {
                        return false;
                    }
                    _ => {} // Other types don't have additional pointers to check
                }
            }

            true
        }
    }

    fn mark_allocation(&self, offset: usize, out: &mut Vec<(usize, usize)>) {
        mark_allocation_shared(
            &self.blocks,
            &self.heap.alloc_sizes,
            &self.heap.objects,
            offset,
            out,
        );
    }

    /// Record a block allocated with `MEM_KIND_FINALIZER`. Its word zero holds
    /// a `void (*)(void *)` that the collector calls once the block dies.
    ///
    /// Called from `hl_gc_alloc_gen` while it still has the kind bits. The
    /// caller has not written its callback yet -- a null word zero at
    /// collection time simply means the block never got one, which is how
    /// upstream reads it too.
    pub(crate) fn register_finalizable(&mut self, ptr: *mut u8) {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let addr = ptr as usize;
        if addr >= heap_start && addr < heap_start + self.heap.memory.len {
            let inserted = self.finalizables.insert(addr - heap_start);
            if inserted && gc_stats_enabled() {
                GC_STATS
                    .finalizers_registered
                    .fetch_add(1, Ordering::Relaxed);
            }
            self.track_external(FINALIZER_CHARGE);
        }
    }

    /// Queue the finalizers of blocks the trace did not reach.
    ///
    /// Runs between marking and sweeping, the only window in which the mark
    /// bits stand: `sweep` clears them as it goes.
    ///
    /// A dead block is resurrected for this cycle. It and everything it points
    /// at are marked, so the fields its finalizer reads are still there when
    /// the callback runs after the world restarts -- otherwise `sweep` would
    /// recycle its lines and another thread's TLAB could be handed the memory
    /// first. It leaves the table in the same step, so the next collection
    /// reclaims it as an ordinary unreachable object and the callback runs
    /// at most once.
    fn take_dead_finalizers(&mut self) {
        if self.finalizables.is_empty() {
            return;
        }
        let table = mem::take(&mut self.finalizables);
        let mut dead = Vec::new();
        let mut keep = HashSet::with_capacity(table.len());
        for offset in table {
            match self.heap.objects.get(offset / ALLOC_QUANTUM) {
                Some(slot) if slot.load(Ordering::Relaxed) & OBJECT_MARK != 0 => {
                    keep.insert(offset);
                }
                Some(_) => dead.push(offset),
                // Out of range: the address was never one of ours, so there
                // is nothing to reclaim and nothing to call.
                None => {}
            }
        }
        self.finalizables = keep;
        if dead.is_empty() {
            return;
        }

        let mut newly = Vec::new();
        for &offset in &dead {
            self.mark_allocation(offset, &mut newly);
        }
        if !newly.is_empty() {
            self.conservative_trace(newly);
        }

        // Read word zero only now. It is a code address rather than a heap
        // reference, so the trace above neither followed nor disturbed it.
        //
        // And LEAVE it set. Upstream calls the finalizer without clearing the
        // slot (allocator.c gc_call_finalizers), which is what lets a body
        // guard on its own slot: `hl_mutex_free` is `if( l->free ) { destroy;
        // l->free = NULL; }`, so it doubles as the "not freed yet" flag and
        // an explicit free makes the collector skip the block. Clearing it
        // here made every finalizer written that way do nothing. Removing the
        // block from the table, not clearing the slot, is what stops a second
        // call.
        let heap_start = self.heap.memory.as_ptr() as usize;
        let mut queued = 0usize;
        if let Ok(mut queue) = PENDING_FINALIZERS.lock() {
            for offset in dead {
                let slot = (heap_start + offset) as *mut usize;
                let raw = unsafe { *slot };
                if raw == 0 {
                    continue;
                }
                queue.push((slot as usize, unsafe {
                    mem::transmute::<usize, Finalizer>(raw)
                }));
                queued += 1;
            }
        }
        if queued != 0 {
            PENDING_FINALIZER_COUNT.fetch_add(queued, Ordering::Relaxed);
            if gc_stats_enabled() {
                GC_STATS
                    .finalizers_queued
                    .fetch_add(queued as u64, Ordering::Relaxed);
            }
        }
    }

    /// Conservative mark: scan a memory range for values that look like heap pointers.
    /// For each match, claim the containing allocation and mark its lines.
    /// Returns newly claimed (heap offset, allocation size) pairs.
    #[cfg_attr(ash_asan, sanitize(address = "off"))]
    fn conservative_scan_range(&mut self, start: usize, end: usize) -> Vec<(usize, usize)> {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let mut newly_marked = Vec::new();

        // Step by a machine word, not by eight. The read below is a `usize`,
        // so on a 32-bit target an eight-byte stride reads one slot and skips
        // the next -- half the pointers on the stack are never seen, the
        // objects they hold are collected, and what is left is a wild address.
        // That is what a wasm build was faulting on. Scanning every word
        // over-retains on 64-bit only if the word is not a pointer, which is
        // the conservative contract already.
        let debug = debug_roots();
        let mut addr = start;
        while addr + WORD <= end {
            let raw = unsafe { *(addr as *const usize) };
            // Two candidate interpretations per word: the raw value, and —
            // when the word carries the interpreter's NaN-box pattern — the
            // boxed 48-bit payload. The interpreter's LIVE register buffers
            // hold NaN-boxed words (0x7FF8... | tag | payload), which the
            // raw comparison can never match, and rooting registers through
            // an extracted point-in-time COPY instead left a staleness
            // window: any value written after the last snapshot was
            // invisible, and a collection in that window freed it. The
            // constants bug, the Reflect shadow maps, and this were all the
            // same disease — state the collector could not see where it
            // actually lives. Decoding here lets the buffers be scanned
            // directly. A junk word that happens to decode in-bounds only
            // over-retains, which is the conservative contract already.
            let consider = |val: usize, this: &mut Self, out: &mut Vec<(usize, usize)>| {
                if val >= heap_start && val < heap_end {
                    let before = out.len();
                    this.mark_allocation(val - heap_start, out);
                    if debug && out.len() > before {
                        note_claim(out[before], addr, ROOT, 0);
                        if out[before].1 >= BIG_CLAIM {
                            report_big_claim(heap_start, out[before]);
                        }
                    }
                }
            };
            consider(raw, self, &mut newly_marked);
            // Mirrors ash_interp::values: NAN_TAG 0x7FF8...<<48, 3-bit tag in
            // bits 48-50, payload in bits 0-47.
            // A boxed value is a 64-bit word, so this decoding only means
            // something where a machine word is one. On a 32-bit target the
            // pattern does not fit a `usize` and the scan below would be
            // reading half a value; roots there have to be explicit rather
            // than found by scanning.
            #[cfg(target_pointer_width = "64")]
            {
                const NAN_TAG: usize = 0x7FF8_0000_0000_0000;
                const NAN_MASK: usize = 0xFFF8_0000_0000_0000;
                const PAYLOAD_MASK: usize = 0x0000_FFFF_FFFF_FFFF;
                if raw & NAN_MASK == NAN_TAG {
                    consider(raw & PAYLOAD_MASK, self, &mut newly_marked);
                }
            }
            addr += WORD;
        }
        newly_marked
    }

    /// Transitively scan newly-marked allocations. Line bits only control
    /// recycling; the worklist and duplicate suppression are object-granular.
    fn conservative_trace(&mut self, initial: Vec<(usize, usize)>) {
        self.trace_from(initial, &[]);
    }

    /// `ASH_GC_DEBUG_ROOTS`: trace what `pending` reaches now and say how many
    /// bytes it kept alive that no earlier root had, if that is `min_kb` or
    /// more. Where it prints is only as fine as where it is called.
    fn attribute_roots(&mut self, label: &str, pending: &mut Vec<(usize, usize)>, min_kb: usize) {
        if !debug_roots() {
            return;
        }
        let before = CLAIMED_BYTES.load(Ordering::Relaxed);
        let t0 = Instant::now();
        self.conservative_trace(std::mem::take(pending));
        let kb = (CLAIMED_BYTES.load(Ordering::Relaxed) - before) / 1024;
        if kb >= min_kb {
            let ms = t0.elapsed().as_secs_f64() * 1000.0;
            debug_say(format!(
                "[gc-roots]   {label}: keeps {kb} KB alive, traced in {ms:.2} ms"
            ));
        }
    }

    /// A minor's old roots: scan the marked objects in `root_ranges` (see
    /// [`scan_old_range`]) and trace from what they point at. Spread over
    /// the marking threads by range, since a program that writes all over
    /// its old objects dirties most of them.
    fn trace_old_ranges(&mut self, root_ranges: &[(usize, usize)]) {
        let threads = mark_threads();
        if threads <= 1 || cfg!(target_family = "wasm") {
            let heap_start = self.heap.memory.as_ptr() as usize;
            let heap_end = heap_start + self.heap.memory.len;
            let mut worklist = Vec::new();
            for &(start, end) in root_ranges {
                scan_old_range(
                    &self.blocks,
                    &self.heap.alloc_sizes,
                    &self.heap.objects,
                    heap_start,
                    heap_end,
                    start,
                    end,
                    &mut worklist,
                );
            }
            self.conservative_trace(worklist);
        } else {
            self.trace_from(Vec::new(), root_ranges);
        }
    }

    /// Trace from `initial`, and from `root_ranges` when the marking threads
    /// take it (see [`MarkJob::root_ranges`]).
    #[cfg_attr(target_family = "wasm", allow(unused_variables))]
    fn trace_from(&mut self, initial: Vec<(usize, usize)>, root_ranges: &[(usize, usize)]) {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let threads = mark_threads();
        // The trace starts here, and only work left past a budget goes to
        // the pool: a small heap is traced before waking the workers would
        // have paid off. Marks are claimed atomically, so the pool picks up
        // where this left off.
        const SERIAL_BUDGET: usize = 4096;
        let blocks = &self.blocks;
        let alloc_sizes = &self.heap.alloc_sizes;
        let mut worklist = initial;
        let mut budget = SERIAL_BUDGET;
        while root_ranges.is_empty() && (threads <= 1 || budget > 0 || worklist.len() < 256) {
            let Some((start, size)) = worklist.pop() else {
                return;
            };
            scan_object_shared(
                blocks,
                alloc_sizes,
                &self.heap.objects,
                heap_start,
                heap_end,
                start,
                size,
                &mut worklist,
            );
            budget = budget.saturating_sub(1);
        }

        // Compiled out on wasm rather than merely skipped: the spawn would
        // make the module import `pthread_create`, and mark_threads() is one
        // there, so the serial loop above is the whole collector.
        #[cfg(not(target_family = "wasm"))]
        {
            // Marking is pointer-chasing over the whole live set: latency-bound,
            // so several threads keep more misses outstanding. The world is
            // already stopped, which is why this needs no write barrier -- nothing
            // mutates the heap while the trace runs, and an object is claimed exactly
            // once however many threads reach it.
            let blocks: &[Block] = &self.blocks;
            let alloc_sizes: &[u32] = &self.heap.alloc_sizes;
            let objects = &self.heap.objects;
            let next_root = std::sync::atomic::AtomicUsize::new(0);
            let queue = MarkQueue {
                work: std::sync::Mutex::new(worklist),
                ready: std::sync::Condvar::new(),
                idle: std::sync::atomic::AtomicUsize::new(0),
                done: AtomicBool::new(false),
            };
            MarkPool::get().run(MarkJob {
                blocks: (blocks.as_ptr(), blocks.len()),
                alloc_sizes: (alloc_sizes.as_ptr(), alloc_sizes.len()),
                objects: (objects.as_ptr(), objects.len()),
                heap_start,
                heap_end,
                queue: &queue as *const MarkQueue,
                threads,
                root_ranges: (root_ranges.as_ptr(), root_ranges.len()),
                next_root: &next_root as *const std::sync::atomic::AtomicUsize,
            });
        }
    }

    /// Charge off-heap memory (fiber stacks, JIT structures) as allocation
    /// pressure so it participates in the collection trigger. Reset after
    /// every collection (wren_lift gc.rs:624-626, 1250).
    pub fn track_external(&mut self, bytes: usize) {
        self.heap.external_since_gc = self.heap.external_since_gc.saturating_add(bytes);
        GC_STATS
            .external_bytes
            .fetch_add(bytes as u64, Ordering::Relaxed);
    }

    pub fn collect_garbage(&mut self) {
        let t0 = Instant::now();
        let stopped_world = stop_mutator_world();
        // Nothing may be scanned while a mutator is still running: its stack
        // is being written as it would be read. Dropping `stopped_world`
        // releases whoever did park, and the next allocation asks again.
        if !stopped_world.stopped {
            return;
        }
        // A minor needs an old generation to stop at: at least one earlier
        // collection has protected blocks. Exhaustion, an explicit `Gc.major`
        // and an idle collection want old garbage back, so they are majors.
        let origin = COLLECT_ORIGIN.load(Ordering::Relaxed);
        let t_prep0 = Instant::now();
        let minor = generational()
            && self.heap.old_generation
            && (cards_enabled() || PROTECT.get().is_some())
            && self.heap.since_major < major_every()
            && !matches!(origin, 4..=6 | 8);
        if minor {
            self.heap.since_major += 1;
        } else {
            self.heap.since_major = 0;
            self.unprotect_blocks();
            if generational() {
                self.clear_all_marks();
            }
        }
        let t_prep = t_prep0.elapsed();
        if trace_freed() || debug_roots() {
            let seq = GC_STATS.collections.load(Ordering::Relaxed) + 1;
            let origin = ORIGIN_NAMES[(COLLECT_ORIGIN.load(Ordering::Relaxed) as usize).min(ORIGIN_NAMES.len() - 1)];
            let base = self.heap.memory.as_ptr() as usize;
            debug_say(format!(
                "[gc-collect] #{seq} origin={origin} heap={base:#x}..{:#x} ranges={} pending={}",
                base + self.heap.memory.len,
                stopped_world
                    .snapshots
                    .iter()
                    .map(|m| m.scan_ranges.len())
                    .sum::<usize>(),
                self.heap.collect_pending,
            ));
        }
        // Split the pause. Which half dominates decides the fix: marking can be
        // parallelised inside the stop -- the world is already stopped, so no
        // write barrier is involved -- while sweeping only visits UNMARKED
        // blocks and could run after the world resumes. Optimising the wrong
        // half buys nothing.
        let t_stop = t0.elapsed();
        let t_mark0 = Instant::now();
        if minor {
            if cards_enabled() && card_verify() {
                let missed = self.verify_cards();
                if missed > 0 {
                    eprintln!("[gc-cards] {missed} missed barrier(s) before this minor");
                    if std::env::var("ASH_GC_CARD_VERIFY").is_ok_and(|v| v == "abort") {
                        std::process::abort();
                    }
                }
            }
            let old = self.old_root_ranges();
            if gc_stats_enabled() {
                let clean = PROTECT.get().map_or(0, |t| {
                    t.state
                        .iter()
                        .filter(|s| s.load(Ordering::Relaxed) == PROTECT_CLEAN)
                        .count()
                });
                eprintln!(
                    "[gc-minor] old root ranges={} ({}) clean blocks={clean} used={}",
                    old.len(),
                    fmt_mb(old.iter().map(|(a, b)| (b - a) as u64).sum()),
                    self.heap.used_blocks.len()
                );
            }
            if !old.is_empty() {
                self.trace_old_ranges(&old);
            }
        }
        self.mark_roots(&stopped_world.snapshots);
        // Between the two phases on purpose: this reads the mark bits, and
        // sweep clears them. Counted in the mark half rather than left out of
        // the split, since it marks and traces.
        self.take_dead_finalizers();
        if std::env::var_os("ASH_GC_VERIFY_HEAP").is_some() {
            self.verify_marked_objects();
        }
        if std::env::var_os("ASH_GC_STACK_ONLY").is_some() {
            self.report_stack_only_objects(&stopped_world.snapshots);
        }
        let t_mark = t_mark0.elapsed();
        flush_debug_lines();
        let t_sweep0 = Instant::now();
        // The collector's own frame, so the audit can leave the sweep's
        // locals out of the roots it reports.
        let sp_floor = Self::current_stack_addr();
        let freed_blocks = self.sweep(&stopped_world.snapshots, minor, sp_floor);
        let t_sweep = t_sweep0.elapsed();
        let pause = t0.elapsed();

        if check_fresh() {
            self.check_block_lists();
        }
        let live_blocks = self.heap.used_blocks.len();
        let live_bytes = live_blocks * BLOCK_SIZE;
        if minor {
            // What a minor leaves is promoted and stays until a major, so a
            // live set half again the last major's is garbage that needs one.
            if 2 * live_blocks > 3 * self.heap.live_after_major + 128 {
                self.heap.since_major = major_every();
            }
        } else {
            self.heap.live_after_major = live_blocks;
        }

        // Adaptive threshold: next collection after ~live*2 bytes of new
        // allocation (wren_lift gc_marksweep.rs:464-466), bounded so tiny
        // programs don't collect constantly and big ones don't stall.
        // An explicit `ASH_GC_TRIGGER_MB` outranks the default ceiling: asking
        // for a floor above it is a request to collect less often, not a
        // contradiction. Without the `max` the clamp panics with `min > max`,
        // which is what any value over 64MB used to do.
        let floor = trigger_floor_bytes();
        // The ceiling bounds FIXED headroom, but it must never sit below the
        // live set: triggering at half of what is live collects continuously
        // and reclaims progressively less, which is what made a scene load
        // pause every second. Allowing one live-set's worth of garbage is the
        // ordinary space cost of mark-sweep and keeps peak near 2x live --
        // where scaling the ceiling with the whole heap instead let a ~1GB
        // live set accumulate 2GB of garbage and pushed the process past 5GB.
        let ceiling = trigger_ceiling_bytes().max(live_bytes).max(floor);
        // The multiplier follows the collector's share of time: a pause that
        // is a large fraction of the mutator time since the last collection
        // widens the interval, a small one narrows it back toward the base.
        // Marking costs the live set, not the garbage, so a wider interval
        // adds sweep and memory, not pause.
        let mutator = t0.saturating_duration_since(self.heap.last_collect);
        let share = pause.as_secs_f64() / (pause + mutator).as_secs_f64().max(1e-9);
        let target = gc_share_target();
        let base = growth_factor() as f64;
        self.heap.growth = next_growth(self.heap.growth, base, share, target, origin == 6);
        self.heap.trigger_threshold = trigger_bytes(live_bytes, self.heap.growth, floor, ceiling);

        self.heap.bytes_since_gc = 0;
        self.heap.external_since_gc = 0;
        self.heap.alloc_count = 0;
        self.heap.collect_pending = false;
        // Reset so next allocation picks a fresh free block
        self.heap.allocation_point = 0;
        self.heap.current_block_end = 0;
        self.heap.noptr_point = 0;
        self.heap.noptr_block_end = 0;
        self.heap.last_collect = Instant::now();

        // Everything above mutates heap state a resumed mutator would read:
        // the bump cursor especially, since restarting before it is cleared
        // lets a thread allocate from a block this sweep just reclaimed. From
        // here on nothing touches the heap, so the world can restart -- the
        // zone walk below and the stderr writes are not reasons to keep ten
        // threads stopped, and `pause` above has already been measured.
        let t_protect0 = Instant::now();
        let protected = self.protect_kept_blocks();
        self.reset_cards();
        if generational() {
            self.heap.old_generation = true;
        }
        let t_protect = t_protect0.elapsed();
        drop(stopped_world);
        if gc_stats_enabled() {
            let ms = |d: std::time::Duration| d.as_secs_f64() * 1e3;
            // `prep` is inside `stop`: lifting protection and clearing marks
            // before a major. `protect` comes after `total` but before the
            // world resumes, so the threads wait for it too.
            eprintln!(
                "[gc-split] stop={:.2}ms (prep {:.2}ms) mark={:.2}ms sweep={:.2}ms total={:.2}ms protect={:.2}ms",
                ms(t_stop),
                ms(t_prep),
                ms(t_mark),
                ms(t_sweep),
                ms(pause),
                ms(t_protect)
            );
        }

        // Ask the malloc zones (Rust-side allocations: Vecs, boxes, side
        // tables) to hand free pages back to the OS. Throttled — it is a
        // whole-zone walk (wren_lift gc.rs:1493-1515).
        #[cfg(target_os = "macos")]
        if self.heap.last_pressure_relief.elapsed() >= PRESSURE_RELIEF_MIN_INTERVAL {
            unsafe {
                malloc_zone_pressure_relief(std::ptr::null_mut(), 0);
            }
            self.heap.last_pressure_relief = Instant::now();
        }

        // Stats (atomics — readable without the GC lock).
        let n = GC_STATS.collections.fetch_add(1, Ordering::Relaxed) + 1;
        if minor {
            GC_STATS.minors.fetch_add(1, Ordering::Relaxed);
        }
        GC_STATS
            .blocks_reclaimed
            .fetch_add(freed_blocks as u64, Ordering::Relaxed);
        GC_STATS
            .live_blocks
            .store(live_blocks as u64, Ordering::Relaxed);
        let pause_ns = pause.as_nanos() as u64;
        GC_STATS
            .pause_ns_total
            .fetch_add(pause_ns, Ordering::Relaxed);
        GC_STATS.pause_ns_max.fetch_max(pause_ns, Ordering::Relaxed);

        // `Gc.flags.set(Profile)` asks for the same per-cycle census
        // `ASH_GC_STATS` prints, so it routes here rather than to a second
        // report that could drift from this one.
        if gc_stats_enabled() || gc_flag(GC_FLAG_PROFILE) {
            eprintln!(
                "[gc] #{}{} t={:.2}s refill={} origin={} pause={:.2}ms freed={} blocks live={} blocks ({}) \
                 next-trigger={} (x{:.1}) free={} blocks",
                n,
                if minor { " minor" } else { "" },
                GC_EPOCH.elapsed().as_secs_f64(),
                REFILLS.load(Ordering::Relaxed),
                ORIGIN_NAMES[(COLLECT_ORIGIN.load(Ordering::Relaxed) as usize).min(ORIGIN_NAMES.len() - 1)],
                pause_ns as f64 / 1e6,
                freed_blocks,
                live_blocks,
                fmt_mb(live_bytes as u64),
                fmt_mb(self.heap.trigger_threshold as u64),
                self.heap.growth,
                self.heap.free_blocks.len(),
            );
            if protect_enabled() {
                eprintln!("[gc-protect] protected={protected} blocks");
            }
        }
    }

    /// The old generation's contribution to a minor collection's roots: the
    /// parts of used blocks holding marked objects that were written since
    /// they were traced, since a marked object there may now point at a
    /// young one. In card mode those are runs of dirty cards; otherwise whole
    /// blocks that are not protected-and-clean. Sorted, so the marking
    /// threads walk the heap in order.
    fn old_root_ranges(&self) -> Vec<(usize, usize)> {
        let mut blocks: Vec<usize> = self
            .heap
            .used_blocks
            .iter()
            .copied()
            .filter(|&block_addr| {
                let block = &self.blocks[block_addr / BLOCK_SIZE];
                !block.noptr && block.any_marked.load(Ordering::Relaxed)
            })
            .collect();
        blocks.sort_unstable();
        if cards_enabled() {
            let mut ranges = Vec::new();
            for block_addr in blocks {
                let first = block_addr >> CARD_SHIFT;
                let mut c = 0;
                while c < CARDS_PER_BLOCK {
                    if self.heap.cards[first + c].load(Ordering::Relaxed) == 0 {
                        c += 1;
                        continue;
                    }
                    let run = c;
                    while c < CARDS_PER_BLOCK
                        && self.heap.cards[first + c].load(Ordering::Relaxed) != 0
                    {
                        c += 1;
                    }
                    ranges.push((block_addr + run * CARD_SIZE, block_addr + c * CARD_SIZE));
                }
            }
            return ranges;
        }
        let Some(t) = PROTECT.get() else {
            return Vec::new();
        };
        blocks
            .into_iter()
            .filter(|&block_addr| t.state[block_addr / BLOCK_SIZE].load(Ordering::Acquire) != PROTECT_CLEAN)
            .map(|block_addr| (block_addr, block_addr + BLOCK_SIZE))
            .collect()
    }

    /// After a collection in card mode: every survivor is old, so no card is
    /// dirty and no block has been allocated in.
    fn reset_cards(&mut self) {
        if !cards_enabled() {
            return;
        }
        for &block_addr in &self.heap.used_blocks {
            let first = block_addr >> CARD_SHIFT;
            for card in &self.heap.cards[first..first + CARDS_PER_BLOCK] {
                card.store(0, Ordering::Relaxed);
            }
            self.blocks[block_addr / BLOCK_SIZE].allocated = false;
        }
        // The blocks threads are still bumping through take new objects
        // after the world resumes without passing a refill.
        for &block_addr in self
            .heap
            .tlab_blocks
            .values()
            .chain(self.heap.noptr_tlab_blocks.values())
        {
            self.blocks[block_addr / BLOCK_SIZE].allocated = true;
        }
    }

    /// See `card_verify`: an old object's pointer to a young object in a
    /// clean card is a store the barrier did not see. Reports each and
    /// returns how many there were.
    fn verify_cards(&self) -> usize {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let mut missed = 0usize;
        // Rescanned by every collection (see `mark_roots`), so a store into
        // one needs no card.
        let persistent: HashSet<usize> = self
            .roots
            .borrow()
            .persistent_roots
            .iter()
            .map(|&p| (p as usize).wrapping_sub(heap_start))
            .collect();
        for &block_addr in &self.heap.used_blocks {
            let block = &self.blocks[block_addr / BLOCK_SIZE];
            if block.noptr || !block.any_marked.load(Ordering::Relaxed) {
                continue;
            }
            for q in block_addr / ALLOC_QUANTUM..(block_addr + BLOCK_SIZE) / ALLOC_QUANTUM {
                let slot = self.heap.objects[q].load(Ordering::Relaxed);
                if slot & OBJECT_MARK == 0 {
                    continue;
                }
                let begin = q * ALLOC_QUANTUM;
                if persistent.contains(&begin) {
                    continue;
                }
                let size = match slot & !OBJECT_MARK {
                    0 => continue,
                    SPAN_OBJECT => self.heap.alloc_sizes[begin / LINE_SIZE] as usize * LINE_SIZE,
                    code => code as usize * ALLOC_QUANTUM,
                };
                for off in (0..size).step_by(WORD) {
                    let at = begin + off;
                    if self.heap.cards[at >> CARD_SHIFT].load(Ordering::Relaxed) != 0 {
                        continue;
                    }
                    let val = unsafe { *((heap_start + at) as *const usize) };
                    if val < heap_start || val >= heap_end {
                        continue;
                    }
                    let Some((target, target_size)) = containing_allocation(
                        &self.blocks,
                        &self.heap.alloc_sizes,
                        &self.heap.objects,
                        val - heap_start,
                    ) else {
                        continue;
                    };
                    if self.heap.objects[target / ALLOC_QUANTUM].load(Ordering::Relaxed)
                        & OBJECT_MARK
                        == 0
                    {
                        missed += 1;
                        if missed <= 16 {
                            eprintln!(
                                "[gc-cards] missed barrier: old object {:#x} (+{off}, {size} bytes) of {} -> young {:#x} (+{}, {target_size} bytes) of {}",
                                heap_start + begin,
                                describe_header(unsafe { *((heap_start + begin) as *const usize) }),
                                heap_start + target,
                                val - heap_start - target,
                                describe_header(unsafe { *((heap_start + target) as *const usize) }),
                            );
                            if std::env::var("ASH_GC_CARD_VERIFY").is_ok_and(|v| v == "dump") {
                                self.dump_card_miss(begin, size, off, target, target_size);
                            }
                        }
                    }
                }
            }
        }
        missed
    }

    /// `ASH_GC_CARD_VERIFY=dump`'s detail for one missed barrier: the old
    /// object's first words and the words around the store, the young
    /// allocation's first words, and the allocation the old object's header
    /// word points into when that is in the heap. Every read stays inside
    /// its allocation.
    fn dump_card_miss(&self, old: usize, old_size: usize, off: usize, young: usize, young_size: usize) {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let words = |begin: usize, from: usize, to: usize| -> String {
            (from / WORD..to / WORD)
                .map(|i| format!("{:#x}", unsafe { *((heap_start + begin + i * WORD) as *const usize) }))
                .collect::<Vec<_>>()
                .join(" ")
        };
        eprintln!("[gc-cards]   old words: {}", words(old, 0, old_size.min(64)));
        let near = off.saturating_sub(32);
        eprintln!(
            "[gc-cards]   old words from +{near}: {}",
            words(old, near, (off + 40).min(old_size))
        );
        eprintln!("[gc-cards]   young words: {}", words(young, 0, young_size.min(64)));
        let header = unsafe { *((heap_start + old) as *const usize) };
        if let Some(h) = header.checked_sub(heap_start)
            && h < self.heap.memory.len
            && let Some((at, size)) = containing_allocation(
                &self.blocks,
                &self.heap.alloc_sizes,
                &self.heap.objects,
                h,
            )
        {
            eprintln!(
                "[gc-cards]   old header points into {:#x} (+{}, {size} bytes): {}",
                heap_start + at,
                h - at,
                words(at, 0, size.min(64))
            );
        }
    }

    /// Before a major: forget every sticky mark, which the generational
    /// sweep leaves in place on the blocks it keeps. Memory-bound, over every
    /// used block, so a large heap is split across threads.
    fn clear_all_marks(&mut self) {
        let blocks: Vec<usize> = self
            .heap
            .used_blocks
            .iter()
            .copied()
            .filter(|&b| *self.blocks[b / BLOCK_SIZE].any_marked.get_mut())
            .collect();
        // `&mut self` excludes every other access for the whole call, and
        // each block's table entries and mark words belong to that block
        // alone, so threads given disjoint blocks write disjoint memory.
        let objects = self.heap.objects.as_mut_ptr() as usize;
        let block_meta = self.blocks.as_mut_ptr() as usize;
        let clear = move |part: &[usize]| {
            const MARKS: u64 = u64::from_ne_bytes([OBJECT_MARK; 8]);
            for &block_addr in part {
                let table = unsafe {
                    std::slice::from_raw_parts_mut(
                        (objects as *mut u8).add(block_addr / ALLOC_QUANTUM),
                        BLOCK_SIZE / ALLOC_QUANTUM,
                    )
                };
                for word in table.as_chunks_mut::<8>().0 {
                    *word = (u64::from_ne_bytes(*word) & !MARKS).to_ne_bytes();
                }
                let block = unsafe { &*(block_meta as *const Block).add(block_addr / BLOCK_SIZE) };
                for word in block.mark_bits.iter() {
                    word.store(0, Ordering::Relaxed);
                }
                block.any_marked.store(false, Ordering::Relaxed);
            }
        };
        // Threads are spawned for this, not taken from the marking pool:
        // only a major clears, and it does so once. Compiled out on wasm,
        // where naming a spawn imports `pthread_create` (see
        // conservative_trace).
        #[cfg(not(target_family = "wasm"))]
        {
            let threads = mark_threads();
            const PER_THREAD_MIN: usize = 2048;
            if threads > 1 && blocks.len() >= 2 * PER_THREAD_MIN {
                let chunk = blocks.len().div_ceil(threads.min(blocks.len() / PER_THREAD_MIN));
                std::thread::scope(|scope| {
                    let mut parts = blocks.chunks(chunk);
                    let first = parts.next().unwrap_or(&[]);
                    for part in parts {
                        scope.spawn(move || clear(part));
                    }
                    clear(first);
                });
                return;
            }
        }
        clear(&blocks);
    }

    /// Makes every block this collection kept read-only; see the
    /// dirty-tracking section. Only the blocks threads are bumping through
    /// stay writable. A block with free lines to recycle is protected too:
    /// the refill that takes a span faults once, which is what marks the
    /// block for scanning, where leaving it writable would mean rescanning
    /// every sparse block's old objects at every minor. Runs inside the
    /// stop, before mutators resume. A block still clean from an earlier
    /// collection is left as it is.
    fn protect_kept_blocks(&mut self) -> usize {
        if !protect_enabled() {
            return 0;
        }
        let t = protect_install(self.heap.memory.as_ptr() as usize, self.heap.memory.len);
        let mut blocks: Vec<usize> = self
            .heap
            .used_blocks
            .iter()
            .map(|&off| off / BLOCK_SIZE)
            .collect();
        let writable: HashSet<usize> = self
            .heap
            .tlab_blocks
            .values()
            .chain(self.heap.noptr_tlab_blocks.values())
            .map(|&off| off / BLOCK_SIZE)
            .collect();
        // A pointer-free block can hold no reference to remember.
        blocks.retain(|b| {
            !writable.contains(b)
                && !self.blocks[*b].noptr
                && t.state[*b].load(Ordering::Acquire) != PROTECT_CLEAN
        });
        blocks.sort_unstable();
        let mut protected = 0;
        let mut dirtied = 0u64;
        let mut i = 0;
        while i < blocks.len() {
            let first = blocks[i];
            let mut count = 1;
            while i + count < blocks.len() && blocks[i + count] == first + count {
                count += 1;
            }
            for b in first..first + count {
                if t.state[b].swap(PROTECT_CLEAN, Ordering::AcqRel) == PROTECT_DIRTY {
                    dirtied += 1;
                }
            }
            protect_range(t, first, count, false);
            protected += count;
            i += count;
        }
        GC_STATS
            .blocks_protected
            .fetch_add(protected as u64, Ordering::Relaxed);
        GC_STATS
            .blocks_dirtied
            .fetch_add(dirtied, Ordering::Relaxed);
        if gc_stats_enabled() && dirtied > 0 {
            eprintln!("[gc-protect] dirtied={dirtied} blocks since the last collection");
        }
        protected
    }

    /// Makes the whole heap writable again at the start of a collection and
    /// counts how many protected blocks were written since the last one.
    fn unprotect_blocks(&mut self) {
        let Some(t) = PROTECT.get() else {
            return;
        };
        let mut dirtied = 0u64;
        let mut i = 0;
        while i < t.state.len() {
            if t.state[i].load(Ordering::Acquire) == 0 {
                i += 1;
                continue;
            }
            let first = i;
            while i < t.state.len() && t.state[i].load(Ordering::Acquire) != 0 {
                if t.state[i].swap(0, Ordering::AcqRel) == PROTECT_DIRTY {
                    dirtied += 1;
                }
                i += 1;
            }
            protect_range(t, first, i - first, true);
        }
        GC_STATS
            .blocks_dirtied
            .fetch_add(dirtied, Ordering::Relaxed);
        if gc_stats_enabled() {
            eprintln!("[gc-protect] dirtied={dirtied} blocks since the last collection");
        }
    }

    fn mark_roots(&mut self, mutators: &[MutatorSnapshot]) {
        if debug_roots() {
            forget_claims();
        }
        let roots = self.roots.clone();
        let root_set = roots.borrow();

        // Mark explicit roots using conservative approach:
        // Claim allocations, then conservative_trace follows their pointers.
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let mut all_newly_marked = Vec::new();

        for &global_ptr in &root_set.globals {
            let addr = global_ptr as usize;
            if addr >= heap_start && addr < heap_end {
                self.mark_allocation(addr - heap_start, &mut all_newly_marked);
            }
        }
        self.attribute_roots("globals", &mut all_newly_marked, 0);
        for &stack_ptr in &root_set.stack_roots {
            let addr = stack_ptr as usize;
            if addr >= heap_start && addr < heap_end {
                self.mark_allocation(addr - heap_start, &mut all_newly_marked);
            }
        }
        self.attribute_roots("stack roots", &mut all_newly_marked, 0);
        // A persistent root's contents are scanned even when it is already
        // marked: runtime metadata such as a class's `hl_runtime_obj` is
        // filled in after it is allocated, without the write barrier, so a
        // minor that stopped at it as an old object would miss what it holds.
        for &persistent_ptr in &root_set.persistent_roots {
            let addr = persistent_ptr as usize;
            if addr >= heap_start && addr < heap_end {
                let before = all_newly_marked.len();
                self.mark_allocation(addr - heap_start, &mut all_newly_marked);
                if all_newly_marked.len() == before
                    && let Some(object) = containing_allocation(
                        &self.blocks,
                        &self.heap.alloc_sizes,
                        &self.heap.objects,
                        addr - heap_start,
                    )
                {
                    all_newly_marked.push(object);
                }
                if debug_roots() {
                    let word = |i: usize| unsafe { *((addr + i * WORD) as *const usize) };
                    let label = format!(
                        "persistent root {addr:#x} [{:#x} {:#x} {:#x} {:#x}]",
                        word(0),
                        word(1),
                        word(2),
                        word(3)
                    );
                    self.attribute_roots(&label, &mut all_newly_marked, 1024);
                }
            }
        }
        self.attribute_roots("persistent roots", &mut all_newly_marked, 0);
        // A native root is a SLOT, so read through it rather than marking the
        // address: `&stash->cb` is malloc'd and would fail the bounds check
        // above, which is precisely how these were silently dropped before --
        // the closure went unmarked, line recycling handed its 32 bytes to the
        // next Haxe string, and `hlp_dyn_call` later read the vclosure's type
        // field as UTF-16 text.
        //
        // Reading it HERE, once per collection, is what makes this upstream's
        // semantics rather than a snapshot: a slot the library overwrites
        // between calls is still correct at the next cycle.
        let slots: Vec<usize> = root_set.root_slots.iter().copied().collect();
        drop(root_set);
        for slot in slots {
            // conservative_scan_range does the read, the heap bounds check and
            // the line marking, so a slot holding null or a non-heap value is
            // ignored exactly as upstream ignores it.
            let newly = self.conservative_scan_range(slot, slot + std::mem::size_of::<usize>());
            all_newly_marked.extend(newly);
        }

        self.attribute_roots("root slots", &mut all_newly_marked, 0);
        // Conservative scan of globals_data
        let dbg = debug_roots();
        if let Some((globals_ptr, count)) = self.globals_range {
            let start = globals_ptr as usize;
            let end = start + count * std::mem::size_of::<usize>();
            let newly_marked = self.conservative_scan_range(start, end);
            if dbg {
                debug_say(format!(
                    "[gc-roots]   globals marked {} lines",
                    newly_marked.len()
                ));
            }
            all_newly_marked.extend(newly_marked);
        }
        self.attribute_roots("globals", &mut all_newly_marked, 0);
        for (start, end) in self.static_ranges.clone() {
            all_newly_marked.extend(self.conservative_scan_range(start, end));
        }
        self.attribute_roots("static ranges", &mut all_newly_marked, 0);

        // Conservative scan of interpreter-provided ranges
        for mutator in mutators {
            for &(start, size) in &mutator.scan_ranges {
                if size == 0 {
                    continue;
                }
                let end = start.saturating_add(size);
                if end > start {
                    let newly_marked = self.conservative_scan_range(start, end);
                    if dbg {
                        debug_say(format!(
                            "[gc-roots]   range {start:#x}+{size} marked {} lines",
                            newly_marked.len()
                        ));
                    }
                    all_newly_marked.extend(newly_marked);
                }
            }
        }

        // Conservative scan of execution stacks. Collection always runs on
        // the allocating context's stack, which may be the main thread OR a
        // fiber stack — resolve the live probe SP against the registry.
        // Spill the callee-saved registers into this frame before probing.
        //
        // The scan below covers `[sp, stack_top)` — the machine stack, and
        // nothing else. A value held only in a callee-saved register at the
        // allocation point is therefore invisible, and the object it points
        // at is swept while still live. The interpreter never showed this
        // because its HL registers live in a scanned array; compiled frames
        // are exactly where a GC pointer sits in x19..x28 across a call into
        // an allocating native.
        //
        // `buf` is a local of this frame, so clamping the probe to its
        // address puts the spilled words inside the scanned range.
        let mut buf = [0usize; CALLEE_SAVED_WORDS];
        spill_callee_saved(&mut buf);
        let collector = thread_self_fast();
        let collector_probe = Self::current_stack_addr().min(buf.as_ptr() as usize);
        let fiber_stacks = self.fiber_stacks.clone();
        for mutator in mutators {
            let raw_sp = if mutator.thread == collector {
                collector_probe
            } else {
                mutator.stack_sp
            };
            if raw_sp == 0 {
                continue;
            }
            // Word-align the probe: conservative_scan_range walks words.
            let sp = word_align_up(raw_sp);
            let running_fiber = fiber_stacks
                .iter()
                .find(|f| {
                    f.thread == mutator.thread && f.size > 0 && sp >= f.base && sp < f.base + f.size
                })
                .map(|f| (f.id, f.base + f.size));
            if dbg {
                let top = running_fiber
                    .map(|(_, top)| top)
                    .unwrap_or(mutator.stack_top);
                debug_say(format!(
                    "[gc-roots] thread={:#x} sp={sp:#x} stack_top={top:#x} span={}KB ranges={} globals={:?}",
                    mutator.thread,
                    top.saturating_sub(sp) / 1024,
                    mutator.scan_ranges.len(),
                    self.globals_range.map(|(_, c)| c)
                ));
                // Every stack this mutator owns. Which of them gets scanned
                // is decided below, a descriptor with no saved SP is skipped
                // silently, and the range for one that IS scanned is only as
                // good as the SP it recorded -- none of which is visible
                // without printing it.
                for f in fiber_stacks.iter().filter(|f| f.thread == mutator.thread) {
                    debug_say(format!(
                        "[gc-roots]   stack id={} base={:#x} size={} saved_sp={:#x}{}",
                        f.id,
                        f.base,
                        f.size,
                        f.saved_sp(),
                        if f.saved_sp() == 0 { "  <- SKIPPED" } else { "" }
                    ));
                }
            }
            match running_fiber {
                Some((_, top)) => {
                    all_newly_marked.extend(self.conservative_scan_range(sp, top));
                }
                None => {
                    if mutator.stack_top > 0 && sp < mutator.stack_top {
                        all_newly_marked
                            .extend(self.conservative_scan_range(sp, mutator.stack_top));
                    }
                }
            }

            if dbg {
                let label = format!("thread {:#x} stack", mutator.thread);
                self.attribute_roots(&label, &mut all_newly_marked, 0);
            }
            // All OTHER stacks owned by this mutator scan from their saved
            // switch-out SP. The id-0 descriptor is its suspended main stack.
            for f in fiber_stacks.iter().filter(|f| f.thread == mutator.thread) {
                if Some(f.id) == running_fiber.map(|(id, _)| id) || f.saved_sp() == 0 {
                    continue;
                }
                let top = if f.size > 0 {
                    f.base + f.size
                } else {
                    if running_fiber.is_none() {
                        continue;
                    }
                    mutator.stack_top
                };
                // A stack with no range of its own, on a target where the
                // probe that recorded `saved_sp` is not below the frames it
                // is supposed to cover.
                //
                // Measured: with a fiber running, this scanned `0xffa4` to
                // `0xffff` -- ninety-one bytes -- while the frames holding
                // the program's own locals were at `0xfd10`. Everything the
                // suspended thread held was below the range meant to find it,
                // so a collection triggered inside a fiber freed it.
                //
                // So the range is taken from the top down rather than from
                // the probe up. `WASM_STACK_WINDOW` is a bound and not a
                // size: scanning dead frames below the suspend point
                // over-retains, which is the conservative contract already,
                // while starting above a live frame loses it. Bounded because
                // the main thread's stack is at the bottom of memory and a
                // worker's is a block in the middle of it -- taking every
                // address below a worker's stack top would be the whole heap,
                // per collection.
                // wasm only, as before: a native fiber descriptor with no
                // size is a real main stack whose `saved_sp` is where the
                // scan should start. Widening it there reads up to a
                // megabyte of stale stack below the probe, which retains
                // whatever it happens to look like.
                let window = if f.size == 0 && cfg!(target_family = "wasm") {
                    WASM_STACK_WINDOW
                } else {
                    0
                };
                let start = stack_scan_start(f.saved_sp(), top, window);
                if start < top {
                    all_newly_marked.extend(self.conservative_scan_range(start, top));
                }
            }

            self.attribute_roots("thread's other stacks", &mut all_newly_marked, 0);
            // Parked/blocked mutators copied their callee-saved registers
            // into registry-owned storage. The collector's registers are in
            // `buf`, which its live-stack scan already includes.
            if mutator.thread != collector {
                let start = mutator.saved_regs.as_ptr() as usize;
                let end = start + std::mem::size_of_val(&mutator.saved_regs);
                all_newly_marked.extend(self.conservative_scan_range(start, end));
            }
        }

        // Transitive conservative marking
        if !all_newly_marked.is_empty() {
            self.conservative_trace(all_newly_marked);
        }
        if debug_roots() {
            forget_claims();
        }
    }

    pub fn mark_memory(&mut self, ptr: *mut u8, size: usize) {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let addr = ptr as usize;

        // Only mark memory within the heap range
        if addr < heap_start || addr >= heap_end {
            return;
        }

        let end_addr = (addr + size).min(heap_end);
        let mut current_addr = addr;

        while current_addr < end_addr {
            let offset = current_addr - heap_start;
            let block_index = offset / BLOCK_SIZE;
            let line_index = (offset % BLOCK_SIZE) / LINE_SIZE;

            if block_index < self.blocks.len() {
                self.blocks[block_index].set_mark(line_index);
                self.blocks[block_index]
                    .any_marked
                    .store(true, Ordering::Relaxed);
            }

            current_addr += LINE_SIZE;
        }
    }

    pub fn mark_object(&mut self, ptr: *mut hl::hl_type) {
        if ptr.is_null() {
            return;
        }

        let heap_start = self.heap.memory.as_ptr() as usize;
        let addr = ptr as usize;

        // Only mark objects within the heap
        if addr < heap_start || addr >= heap_start + self.heap.memory.len {
            return;
        }

        let offset = addr - heap_start;
        let block_index = offset / BLOCK_SIZE;
        let line_index = (offset % BLOCK_SIZE) / LINE_SIZE;

        if block_index < self.blocks.len() && !self.blocks[block_index].is_marked(line_index) {
            self.blocks[block_index].set_mark(line_index);

            // Mark children based on the type of object
            unsafe {
                match (*ptr).kind {
                    hl::hl_type_kind_HOBJ => {
                        let obj_ptr = (*ptr).__bindgen_anon_1.obj;
                        if !obj_ptr.is_null() {
                            let obj: &hl_type_obj = &*obj_ptr;
                            for i in 0..obj.nfields as usize {
                                if !obj.fields.is_null() {
                                    let field = &*obj.fields.add(i);
                                    self.mark_object(field.t);
                                }
                            }
                            if !obj.super_.is_null() {
                                self.mark_object(obj.super_);
                            }
                        }
                    }
                    hl::hl_type_kind_HFUN => {
                        let fun_ptr = (*ptr).__bindgen_anon_1.fun;
                        if !fun_ptr.is_null() {
                            let fun = &*fun_ptr;
                            for i in 0..fun.nargs as usize {
                                if !fun.args.is_null() {
                                    let arg = *fun.args.add(i);
                                    self.mark_object(arg);
                                }
                            }
                            if !fun.ret.is_null() {
                                self.mark_object(fun.ret);
                            }
                        }
                    }
                    hl::hl_type_kind_HENUM => {
                        let enum_ptr = (*ptr).__bindgen_anon_1.tenum;
                        if !enum_ptr.is_null() {
                            let enum_ = &*enum_ptr;
                            for i in 0..enum_.nconstructs as usize {
                                if !enum_.constructs.is_null() {
                                    let construct = &*enum_.constructs.add(i);
                                    for j in 0..construct.nparams as usize {
                                        if !construct.params.is_null() {
                                            let param = *construct.params.add(j);
                                            self.mark_object(param);
                                        }
                                    }
                                }
                            }
                        }
                    }
                    hl::hl_type_kind_HNULL => {
                        let inner_type = (*ptr).__bindgen_anon_1.tparam;
                        if !inner_type.is_null() {
                            self.mark_object(inner_type);
                        }
                    }
                    _ => {} // Other types might not have child pointers
                }
            }
        }
    }

    pub fn mark_vdynamic(&mut self, vd_ptr: *mut hl::vdynamic) {
        if vd_ptr.is_null() {
            return;
        }

        // Only dereference pointers within the GC heap
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let addr = vd_ptr as usize;
        if addr < heap_start || addr >= heap_end {
            return; // Not a GC-managed pointer, skip
        }

        unsafe {
            let vd = &*vd_ptr;
            self.mark_memory(vd_ptr as *mut u8, mem::size_of::<hl::vdynamic>());

            // Mark the type
            if !vd.t.is_null() {
                self.mark_object(vd.t);
            }

            // Depending on the type, we might need to mark more data
            // Mark the value based on its type
            if vd.t.is_null() {
                return;
            }
            match (*vd.t).kind {
                hl::hl_type_kind_HOBJ => {
                    let obj_ptr = vd.v.ptr as *mut hl::vobj;
                    if !obj_ptr.is_null() {
                        self.mark_object((*obj_ptr).t);
                    }
                }
                hl::hl_type_kind_HFUN => {
                    let fun_ptr = vd.v.ptr as *mut hl::vclosure;
                    if !fun_ptr.is_null() {
                        self.mark_object((*fun_ptr).t);
                        // Mark the function value and environment if present
                        if !(*fun_ptr).fun.is_null() {
                            self.mark_memory(
                                (*fun_ptr).fun as *mut u8,
                                mem::size_of::<*mut ::std::os::raw::c_void>(),
                            );
                        }
                        if (*fun_ptr).hasValue != 0 && !(*fun_ptr).value.is_null() {
                            self.mark_vdynamic((*fun_ptr).value as *mut hl::vdynamic);
                        }
                    }
                }
                hl::hl_type_kind_HARRAY => {
                    let array_ptr = vd.v.ptr as *mut hl::varray;
                    if !array_ptr.is_null() {
                        self.mark_object((*array_ptr).t);
                        if !(*array_ptr).at.is_null() {
                            self.mark_object((*array_ptr).at);
                        }
                        // Mark the full varray allocation (header + data payload).
                        // Child pointers inside data will be discovered by conservative_trace.
                        let size = (*array_ptr).size.max(0) as usize;
                        let esize = if (*array_ptr).at.is_null() {
                            HL_WSIZE as usize
                        } else {
                            hlp_type_size((*array_ptr).at).max(0) as usize
                        };
                        let total = mem::size_of::<hl::varray>() + size * esize;
                        self.mark_memory(array_ptr as *mut u8, total);
                    }
                }
                // Add more cases for other types as needed
                _ => {}
            }
        }
    }

    /// Block-level collection: only reclaim entirely empty blocks.
    /// Partially-occupied blocks are retained intact — we do NOT zero individual
    /// dead lines, because conservative marking may miss some live objects whose
    /// data would be destroyed by zeroing.
    ///
    /// Freed blocks' pages are returned to the OS via madvise (batched per
    /// contiguous run) so RSS actually falls after a collection instead of
    /// plateauing at high-water. Returns the number of blocks reclaimed.
    /// `ASH_GC_CHECK_FRESH`: the free list and the used set partition the
    /// heap's blocks, with no duplicates, and every bump region and recycle
    /// span lies in a used block.
    fn check_block_lists(&self) {
        let mut seen: HashSet<usize> = HashSet::new();
        for &b in &self.heap.free_blocks {
            if !seen.insert(b) {
                eprintln!("[gc-blocks] block {b:#x} is on the free list twice");
            }
            if self.heap.used_blocks.contains(&b) {
                eprintln!("[gc-blocks] block {b:#x} is both free and used");
            }
        }
        let total = self.heap.memory.len / BLOCK_SIZE;
        if seen.len() + self.heap.used_blocks.len() != total {
            eprintln!(
                "[gc-blocks] {} free + {} used != {total} blocks",
                seen.len(),
                self.heap.used_blocks.len()
            );
        }
        for b in self
            .heap
            .tlab_blocks
            .values()
            .chain(self.heap.noptr_tlab_blocks.values())
        {
            if !self.heap.used_blocks.contains(b) {
                eprintln!("[gc-blocks] bump region block {b:#x} is not used");
            }
        }
        for (b, _, _) in self
            .heap
            .recycle_spans
            .iter()
            .chain(self.heap.noptr_recycle_spans.iter())
        {
            if !self.heap.used_blocks.contains(b) {
                eprintln!("[gc-blocks] span block {b:#x} is not used");
            }
        }
    }

    /// `ASH_GC_STACK_ONLY`: between mark and sweep, trace again from the
    /// precise roots only (globals, root slots, persistent roots, the
    /// published register ranges) and report the marked objects that pass
    /// does not reach: they are alive only through the native stack scan.
    /// An object Haxe code will use later that shows up here has no root
    /// the interpreter published for it.
    fn report_stack_only_objects(&self, mutators: &[MutatorSnapshot]) {
        let heap_start = self.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + self.heap.memory.len;
        let blocks = &self.blocks;
        let alloc_sizes = &self.heap.alloc_sizes;
        let objects = &self.heap.objects;
        let mut reached: HashSet<usize> = HashSet::new();
        let mut work: Vec<(usize, usize)> = Vec::new();
        let mut consider =
            |val: usize, work: &mut Vec<(usize, usize)>, reached: &mut HashSet<usize>| {
                if val >= heap_start
                    && val < heap_end
                    && let Some((start, size)) =
                        containing_allocation(blocks, alloc_sizes, objects, val - heap_start)
                    && reached.insert(start)
                {
                    work.push((start, size));
                }
            };
        let scan_words = |start: usize,
                          end: usize,
                          work: &mut Vec<(usize, usize)>,
                          reached: &mut HashSet<usize>,
                          consider: &mut dyn FnMut(
            usize,
            &mut Vec<(usize, usize)>,
            &mut HashSet<usize>,
        )| {
            let mut p = start & !(WORD - 1);
            while p + WORD <= end {
                let raw = unsafe { *(p as *const usize) };
                consider(raw, work, reached);
                // NaN-boxed words only exist where a machine word is 64 bits.
                #[cfg(target_pointer_width = "64")]
                if raw & 0xFFF8_0000_0000_0000 == 0x7FF8_0000_0000_0000 {
                    consider(raw & 0x0000_FFFF_FFFF_FFFF, work, reached);
                }
                p += WORD;
            }
        };
        {
            let root_set = self.roots.borrow();
            for &g in root_set.globals.iter().chain(root_set.stack_roots.iter()) {
                consider(g as usize, &mut work, &mut reached);
            }
            for &g in root_set.persistent_roots.iter() {
                consider(g as usize, &mut work, &mut reached);
            }
            for &slot in root_set.root_slots.iter() {
                scan_words(slot, slot + WORD, &mut work, &mut reached, &mut consider);
            }
        }
        if let Some((gp, count)) = self.globals_range {
            scan_words(
                gp as usize,
                gp as usize + count * WORD,
                &mut work,
                &mut reached,
                &mut consider,
            );
        }
        for &(start, end) in &self.static_ranges {
            scan_words(start, end, &mut work, &mut reached, &mut consider);
        }
        for m in mutators {
            for &(start, size) in &m.scan_ranges {
                scan_words(start, start + size, &mut work, &mut reached, &mut consider);
            }
        }
        while let Some((start, size)) = work.pop() {
            if blocks[start / BLOCK_SIZE].noptr {
                continue;
            }
            let lo = heap_start + start;
            scan_words(lo, lo + size, &mut work, &mut reached, &mut consider);
        }
        // Compare with the marked set. An object that was stack-only at the
        // previous collection and is precisely reachable now was live all
        // along with no published root for a while.
        static PREV_STACK_ONLY: LazyLock<std::sync::Mutex<HashSet<usize>>> =
            LazyLock::new(|| std::sync::Mutex::new(HashSet::new()));
        let mut prev = PREV_STACK_ONLY.lock().expect("stack-only poisoned");
        let mut now_stack_only: HashSet<usize> = HashSet::new();
        let mut stack_only = 0usize;
        let mut shown = 0usize;
        let n = GC_STATS.collections.load(Ordering::Relaxed) + 1;
        for &begin in reached.iter() {
            if prev.contains(&begin) {
                let t = unsafe { *((heap_start + begin) as *const usize) };
                let name = if OBJECT_TYPES
                    .lock()
                    .expect("object types poisoned")
                    .contains(&t)
                {
                    let ty = t as *mut hl_type;
                    unsafe { crate::strings::uchar_to_string((*(*ty).__bindgen_anon_1.obj).name) }
                } else {
                    format!("word0={t:#x}")
                };
                eprintln!(
                    "[gc-stack-only] #{n} {:#x} ({name}) was stack-only at #{} and is precisely reachable now: ROOT GAP",
                    heap_start + begin,
                    n - 1
                );
            }
        }
        for &block_addr in &self.heap.used_blocks {
            let first = block_addr / ALLOC_QUANTUM;
            for (i, slot) in objects[first..(block_addr + BLOCK_SIZE) / ALLOC_QUANTUM]
                .iter()
                .enumerate()
            {
                let code = slot.load(Ordering::Relaxed);
                if code & OBJECT_MARK == 0 || code & !OBJECT_MARK == 0 {
                    continue;
                }
                let begin = (first + i) * ALLOC_QUANTUM;
                if reached.contains(&begin) {
                    continue;
                }
                now_stack_only.insert(begin);
                stack_only += 1;
                if shown < 12 {
                    shown += 1;
                    let t = unsafe { *((heap_start + begin) as *const usize) };
                    let name = if OBJECT_TYPES
                        .lock()
                        .expect("object types poisoned")
                        .contains(&t)
                    {
                        let ty = t as *mut hl_type;
                        unsafe {
                            crate::strings::uchar_to_string((*(*ty).__bindgen_anon_1.obj).name)
                        }
                    } else {
                        format!("word0={t:#x}")
                    };
                    let size = match code & !OBJECT_MARK {
                        SPAN_OBJECT => alloc_sizes[begin / LINE_SIZE] as usize * LINE_SIZE,
                        c => c as usize * ALLOC_QUANTUM,
                    };
                    eprintln!(
                        "[gc-stack-only] #{n} {:#x} ({size} B, {}{}) reached only through the native stack",
                        heap_start + begin,
                        name,
                        if blocks[begin / BLOCK_SIZE].noptr {
                            ", noptr"
                        } else {
                            ""
                        }
                    );
                }
            }
        }
        eprintln!("[gc-stack-only] #{n} {stack_only} marked objects are stack-only");
        *prev = now_stack_only;
    }

    /// `ASH_GC_VERIFY_HEAP`: between mark and sweep, every marked object of
    /// a class type is checked field by field: a class-typed field must hold
    /// null, an address outside the heap, or the start of a marked object
    /// whose type is a class. Anything else is a dangling or mistyped
    /// reference, reported with its holder.
    fn verify_marked_objects(&self) {
        let base = self.heap.memory.as_ptr() as usize;
        let end = base + self.heap.memory.len;
        let known = OBJECT_TYPES.lock().expect("object types poisoned");
        let mut reported = 0;
        for &block_addr in &self.heap.used_blocks {
            if self.blocks[block_addr / BLOCK_SIZE].noptr {
                continue;
            }
            for q in block_addr / ALLOC_QUANTUM..(block_addr + BLOCK_SIZE) / ALLOC_QUANTUM {
                let code = self.heap.objects[q].load(Ordering::Relaxed);
                if code & OBJECT_MARK == 0 || code & !OBJECT_MARK == 0 {
                    continue;
                }
                let begin = base + q * ALLOC_QUANTUM;
                let t = unsafe { *(begin as *const *mut hl_type) };
                // Only word-zero values that `hlp_alloc_obj` has used as a
                // type: a raw allocation's first word is anything.
                if !known.contains(&(t as usize)) {
                    continue;
                }
                let obj = unsafe { (*t).__bindgen_anon_1.obj };
                if obj.is_null() || unsafe { (*obj).rt.is_null() } {
                    continue;
                }
                let rt = unsafe { (*obj).rt };
                // A class's runtime object also starts with the class's type.
                if rt as usize == begin {
                    continue;
                }
                let nfields = unsafe { (*rt).nfields };
                for fid in 0..nfields {
                    let f = unsafe { crate::obj::hlp_obj_field_fetch(t, fid) };
                    if f.is_null() {
                        continue;
                    }
                    let ft = unsafe { (*f).t };
                    if ft.is_null() || unsafe { (*ft).kind } != hl::hl_type_kind_HOBJ {
                        continue;
                    }
                    let off = unsafe { *(*rt).fields_indexes.add(fid as usize) } as usize;
                    let p = unsafe { *((begin + off) as *const usize) };
                    if p < base || p >= end {
                        continue;
                    }
                    let found = containing_allocation(
                        &self.blocks,
                        &self.heap.alloc_sizes,
                        &self.heap.objects,
                        p - base,
                    );
                    let target_t = unsafe { *(p as *const *mut hl_type) };
                    // None: a type word the runtime never allocated an
                    // object with, which is not evidence either way (class
                    // objects and closures come from other allocators).
                    let target_kind = known
                        .contains(&(target_t as usize))
                        .then(|| unsafe { (*target_t).kind });
                    let target_marked = self.heap.objects[(p - base) / ALLOC_QUANTUM]
                        .load(Ordering::Relaxed)
                        & OBJECT_MARK
                        != 0;
                    let ok = matches!(found, Some((b, _)) if b == p - base)
                        && target_marked
                        && target_kind.is_none_or(|k| {
                            k == hl::hl_type_kind_HOBJ || k == hl::hl_type_kind_HSTRUCT
                        });
                    if !ok && reported < 20 {
                        reported += 1;
                        let name = unsafe { crate::strings::uchar_to_string((*obj).name) };
                        eprintln!(
                            "[gc-verify] {name} @{begin:#x} field {fid} (offset {off}) -> {p:#x}: \
                             start={:?} marked={target_marked} target kind={target_kind:?}",
                            found.map(|(b, sz)| (base + b, sz))
                        );
                    }
                }
            }
        }
    }

    /// Every range the marker read as roots, for `ASH_GC_SWEEP_AUDIT`.
    /// `sp_floor` is the collector's own stack pointer at the sweep's entry,
    /// so the auditor's own locals are not reported as roots.
    fn audit_root_ranges(
        &self,
        mutators: &[MutatorSnapshot],
        sp_floor: usize,
    ) -> Vec<(&'static str, usize, usize)> {
        let mut out = Vec::new();
        if let Some((gp, count)) = self.globals_range {
            out.push((
                "globals",
                gp as usize,
                gp as usize + count * std::mem::size_of::<usize>(),
            ));
        }
        for &(start, end) in &self.static_ranges {
            out.push(("static", start, end));
        }
        for mutator in mutators {
            for &(rs, sz) in &mutator.scan_ranges {
                out.push(("range", rs, rs + sz));
            }
        }
        let collector = thread_self_fast();
        for mutator in mutators {
            let raw_sp = if mutator.thread == collector {
                sp_floor
            } else {
                mutator.stack_sp
            };
            if raw_sp == 0 {
                continue;
            }
            let sp = word_align_up(raw_sp);
            let running = self.fiber_stacks.iter().find(|f| {
                f.thread == mutator.thread && f.size > 0 && sp >= f.base && sp < f.base + f.size
            });
            let top = running
                .map(|f| f.base + f.size)
                .unwrap_or(mutator.stack_top);
            if sp < top {
                out.push(("stack", sp, top));
            }
            for fiber in self
                .fiber_stacks
                .iter()
                .filter(|f| f.thread == mutator.thread && f.saved_sp() != 0)
            {
                if running.is_some_and(|active| active.id == fiber.id) {
                    continue;
                }
                let saved_sp = word_align_up(fiber.saved_sp());
                let saved_top = if fiber.size > 0 {
                    fiber.base + fiber.size
                } else {
                    mutator.stack_top
                };
                if saved_sp < saved_top {
                    out.push(("suspended-stack", saved_sp, saved_top));
                }
            }
        }
        out
    }

    /// Report every root word, raw or NaN-boxed, that points into
    /// `lo..hi`, which the sweep is about to hand back.
    #[cfg_attr(ash_asan, sanitize(address = "off"))]
    fn audit_pointers_into(
        ranges: &[(&'static str, usize, usize)],
        lo: usize,
        hi: usize,
        what: &str,
    ) {
        // The collector's own frames hold `lo` and friends; they sit just
        // above this frame, so a window over them is left out.
        let here = Self::current_stack_addr();
        for &(src, start, end) in ranges {
            let mut p = start & !(WORD - 1);
            while p + WORD <= end {
                if src == "stack" && p >= here && p < here + 16384 {
                    p += WORD;
                    continue;
                }
                let w = unsafe { *(p as *const usize) };
                if (lo..hi).contains(&w) {
                    eprintln!("[gc-audit] {what} {lo:#x}..{hi:#x} but {src} @{p:#x} holds {w:#x}");
                }
                #[cfg(target_pointer_width = "64")]
                {
                    const NAN_TAG: usize = 0x7FF8_0000_0000_0000;
                    const NAN_MASK: usize = 0xFFF8_0000_0000_0000;
                    const PAYLOAD_MASK: usize = 0x0000_FFFF_FFFF_FFFF;
                    if w & NAN_MASK == NAN_TAG {
                        let d = w & PAYLOAD_MASK;
                        if (lo..hi).contains(&d) {
                            eprintln!(
                                "[gc-audit] {what} {lo:#x}..{hi:#x} but {src} @{p:#x} holds boxed {d:#x}"
                            );
                        }
                    }
                }
                p += WORD;
            }
        }
    }

    fn sweep(&mut self, mutators: &[MutatorSnapshot], minor: bool, sp_floor: usize) -> usize {
        // Sticky marks: a kept block's marks survive into the next minor,
        // where they say which objects are old. A major cleared them first.
        let keep_marks = generational();
        // Last cycle's spans die with last cycle's marks. Carrying them over
        // would hand out lines in a block this sweep is about to free, and
        // they are rebuilt below anyway.
        self.heap.recycle_spans.clear();
        self.heap.noptr_recycle_spans.clear();
        let mut used_block_addrs: Vec<usize> = self.heap.used_blocks.iter().copied().collect();
        // Address order, so the spans the sweep hands out are in address
        // order too and a run is the same run every time.
        used_block_addrs.sort_unstable();
        let mut freed: Vec<usize> = Vec::new();
        let (mut occ_blocks, mut occ_marked) = (0usize, 0usize);
        let mut occ_hist = [0usize; 6];
        // Audit exactly the objects the tracer visited. Dead neighbours on
        // a marked line can legitimately point into freed blocks.
        let audit_objects = sweep_audit().then(|| {
            let mut live = Vec::new();
            for &block in &used_block_addrs {
                for q in block / ALLOC_QUANTUM..(block + BLOCK_SIZE) / ALLOC_QUANTUM {
                    if self.heap.objects[q].load(Ordering::Relaxed) & OBJECT_MARK != 0
                        && let Some(object) = containing_allocation(
                            &self.blocks,
                            &self.heap.alloc_sizes,
                            &self.heap.objects,
                            q * ALLOC_QUANTUM,
                        )
                    {
                        live.push(object);
                    }
                }
            }
            live
        });
        // Hoisted: this was a linear scan of every TLAB for every swept block.
        let tlab_set: std::collections::HashSet<usize> = self
            .heap
            .tlab_blocks
            .values()
            .chain(self.heap.noptr_tlab_blocks.values())
            .copied()
            .collect();
        // Hoisted for the same reason: this was a fresh Vec per swept block,
        // so a sweep over ~18,000 retained blocks did ~18,000 malloc/free
        // pairs inside the stop-the-world. Reusing one buffer keeps the
        // capacity across blocks and changes nothing else.
        let mut spans: Vec<(usize, usize)> = Vec::new();
        let audit_ranges = sweep_audit().then(|| self.audit_root_ranges(mutators, sp_floor));
        for block_addr in used_block_addrs {
            let block_index = block_addr / BLOCK_SIZE;
            // A clean old block was neither traced nor written: nothing in
            // it changed, so a minor leaves it exactly as it is. In card mode
            // the test is that nothing was allocated in it: only allocation
            // puts a young object in a block.
            if minor
                && if cards_enabled() {
                    !self.blocks[block_index].allocated
                } else {
                    PROTECT.get().is_some_and(|t| {
                        t.state[block_index].load(Ordering::Acquire) == PROTECT_CLEAN
                    })
                }
            {
                continue;
            }
            // The mutator's live bump region: marks still reset below for
            // the next cycle, but the block is never reclaimed under the
            // cursor.
            let is_tlab = tlab_set.contains(&block_addr);
            let block = &mut self.blocks[block_index];
            // Nothing reached this block, so every bit is already clear and
            // the scan below could only confirm it.
            let touched = *block.any_marked.get_mut();
            if check_fresh() && !keep_marks {
                shadow_release_dead(&self.heap.objects, &self.heap.alloc_sizes, block_addr);
            }
            if touched && !keep_marks {
                for slot in &mut self.heap.objects
                    [block_addr / ALLOC_QUANTUM..(block_addr + BLOCK_SIZE) / ALLOC_QUANTUM]
                {
                    *slot.get_mut() &= !OBJECT_MARK;
                }
            }
            if !keep_marks {
                *block.any_marked.get_mut() = false;
            }
            let mut is_empty = true;
            let mut marked_lines = 0usize;
            // Runs of unmarked lines, harvested in the pass that resets the
            // marks. Only for blocks this sweep KEEPS: an empty block goes
            // back whole, and the TLAB block is still being bumped through.
            spans.clear();
            let mut run_start: Option<usize> = None;
            // Plain reads and writes, not atomics: sweep holds `&mut self`, so
            // no marker is running and `get_mut` reaches the bit directly. The
            // read-modify-write this replaces ran 256 times per block, which at
            // a 680MB live set is millions of atomics for no ordering anyone
            // observes.
            if touched {
                for (word_index, slot) in block.mark_bits.iter_mut().enumerate() {
                    let word = if keep_marks {
                        *slot.get_mut()
                    } else {
                        std::mem::replace(slot.get_mut(), 0)
                    };
                    // A word of 64 unmarked lines is the common case on a
                    // sparsely reached block; skipping it keeps the run that
                    // `run_start` is tracking open across the whole word.
                    if word == 0 {
                        if run_start.is_none() {
                            run_start = Some(word_index << 6);
                        }
                        continue;
                    }
                    for bit_index in 0..64 {
                        let line_index = (word_index << 6) | bit_index;
                        let was_marked = word & (1u64 << bit_index) != 0;
                        if was_marked {
                            is_empty = false;
                            marked_lines += 1;
                            if let Some(start) = run_start.take() {
                                spans.push((start, line_index - start));
                            }
                        } else if run_start.is_none() {
                            run_start = Some(line_index);
                        }
                    }
                }
                if let Some(start) = run_start.take() {
                    spans.push((start, LINES_PER_BLOCK - start));
                }
            }
            // An untouched block stays `is_empty` with no spans, which is what
            // the two branches below already do with a block nothing reached:
            // reclaim it whole, or keep it whole when it is a TLAB or when
            // reclamation is off. Neither reads `spans`.

            if occupancy_stats() && !is_empty {
                occ_blocks += 1;
                occ_marked += marked_lines;
                occ_hist[match marked_lines {
                    1 => 0,
                    2..=4 => 1,
                    5..=16 => 2,
                    17..=64 => 3,
                    65..=192 => 4,
                    _ => 5,
                }] += 1;
            }
            if !is_empty && !is_tlab && recycle_lines() {
                if let Some(ranges) = &audit_ranges {
                    let base = self.heap.memory.as_ptr() as usize;
                    for &(start, len) in &spans {
                        let lo = block_addr + start * LINE_SIZE;
                        let hi = lo + len * LINE_SIZE;
                        // Every allocation still recorded inside the run: a
                        // root into one of those is a live object in a line
                        // the sweep is about to hand out, and a mark bit on
                        // one is a marked object whose line was not claimed.
                        for q in lo / ALLOC_QUANTUM..hi / ALLOC_QUANTUM {
                            let code = self.heap.objects[q].load(Ordering::Relaxed);
                            if code & !OBJECT_MARK == 0 {
                                continue;
                            }
                            let begin = q * ALLOC_QUANTUM;
                            let size = match code & !OBJECT_MARK {
                                SPAN_OBJECT => {
                                    self.heap.alloc_sizes[begin / LINE_SIZE] as usize * LINE_SIZE
                                }
                                c => c as usize * ALLOC_QUANTUM,
                            };
                            if code & OBJECT_MARK != 0 {
                                eprintln!(
                                    "[gc-audit] RECYCLED run {:#x}..{:#x} holds MARKED object {:#x} size {size} (line unmarked)",
                                    base + lo,
                                    base + hi,
                                    base + begin
                                );
                            }
                            Self::audit_pointers_into(
                                ranges,
                                base + begin,
                                base + begin + size,
                                "RECYCLED-OBJECT",
                            );
                        }
                    }
                }
                // A stale reference into a run then reads 0xA5 words and
                // faults at its first use instead of after the run is reused.
                if poison_freed() {
                    for &(start, len) in &spans {
                        unsafe {
                            std::ptr::write_bytes(
                                self.heap
                                    .memory
                                    .as_mut_ptr()
                                    .add(block_addr + start * LINE_SIZE),
                                0xA5,
                                len * LINE_SIZE,
                            );
                        }
                    }
                }
                if stale_check() {
                    let epoch = GC_STATS.collections.load(Ordering::Relaxed) as u32 + 1;
                    let mut ep = LINE_EPOCH.lock().expect("line epochs poisoned");
                    for &(start, len) in &spans {
                        let first = (block_addr + start * LINE_SIZE) / LINE_SIZE;
                        for l in first..first + len {
                            ep.insert(l as u32, epoch);
                        }
                    }
                }
                let spans_of_kind = if self.blocks[block_index].noptr {
                    &mut self.heap.noptr_recycle_spans
                } else {
                    &mut self.heap.recycle_spans
                };
                for (start, len) in spans.drain(..) {
                    spans_of_kind.push((block_addr, start, len));
                }
            }
            if is_empty && !is_tlab && !no_reclaim() {
                self.heap.used_blocks.remove(&block_addr);
                if trace_freed() {
                    let base = self.heap.memory.as_ptr() as usize;
                    let seq = GC_STATS.collections.load(Ordering::Relaxed) + 1;
                    eprintln!(
                        "[gc-freed] #{seq} {:#x}..{:#x}",
                        base + block_addr,
                        base + block_addr + BLOCK_SIZE
                    );
                }
                // Use-after-free detector: a block about to be freed while a
                // ROOT still points into it means the tracer failed; no such
                // root means the snapshot never contained the pointer. This
                // is the question that splits every premature-free bug.
                if sweep_audit() {
                    let base = self.heap.memory.as_ptr() as usize;
                    let lo = base + block_addr;
                    let hi = lo + BLOCK_SIZE;
                    let audit = |src: &str, start: usize, end: usize| {
                        let mut p = start & !(WORD - 1);
                        while p + WORD <= end {
                            let w = unsafe { *(p as *const usize) };
                            if (lo..hi).contains(&w) {
                                eprintln!(
                                    "[gc-audit] FREED {lo:#x}..{hi:#x} but {src} @{p:#x} holds {w:#x}"
                                );
                            }
                            // Interpreter scan ranges hold NaN-BOXED words;
                            // the marker decodes them (conservative_scan_range),
                            // so the auditor must too or it is blind to every
                            // register-held root.
                            // Same 64-bit-word assumption as the marker
                            // above, and the same reason.
                            #[cfg(target_pointer_width = "64")]
                            {
                                const NAN_TAG: usize = 0x7FF8_0000_0000_0000;
                                const NAN_MASK: usize = 0xFFF8_0000_0000_0000;
                                const PAYLOAD_MASK: usize = 0x0000_FFFF_FFFF_FFFF;
                                if w & NAN_MASK == NAN_TAG {
                                    let d = w & PAYLOAD_MASK;
                                    if (lo..hi).contains(&d) {
                                        eprintln!(
                                            "[gc-audit] FREED {lo:#x}..{hi:#x} but {src} @{p:#x} holds boxed {d:#x}"
                                        );
                                    }
                                }
                            }
                            p += WORD;
                        }
                    };
                    if let Some((gp, count)) = self.globals_range {
                        audit(
                            "globals",
                            gp as usize,
                            gp as usize + count * std::mem::size_of::<usize>(),
                        );
                    }
                    for &(start, end) in &self.static_ranges {
                        audit("static", start, end);
                    }
                    for mutator in mutators {
                        for &(rs, sz) in &mutator.scan_ranges {
                            audit("range", rs, rs + sz);
                        }
                    }
                    // Every stopped machine/fiber stack too — the mark phase
                    // scanned the same ownership-qualified ranges.
                    let collector = thread_self_fast();
                    for mutator in mutators {
                        let raw_sp = if mutator.thread == collector {
                            Self::current_stack_addr()
                        } else {
                            mutator.stack_sp
                        };
                        if raw_sp == 0 {
                            continue;
                        }
                        let sp = word_align_up(raw_sp);
                        let running = self.fiber_stacks.iter().find(|f| {
                            f.thread == mutator.thread
                                && f.size > 0
                                && sp >= f.base
                                && sp < f.base + f.size
                        });
                        let top = running
                            .map(|f| f.base + f.size)
                            .unwrap_or(mutator.stack_top);
                        if sp < top {
                            audit("stack", sp, top);
                        }
                        for fiber in self
                            .fiber_stacks
                            .iter()
                            .filter(|f| f.thread == mutator.thread && f.saved_sp() != 0)
                        {
                            if running.is_some_and(|active| active.id == fiber.id) {
                                continue;
                            }
                            let saved_sp = word_align_up(fiber.saved_sp());
                            let saved_top = if fiber.size > 0 {
                                fiber.base + fiber.size
                            } else {
                                mutator.stack_top
                            };
                            if saved_sp < saved_top {
                                audit("suspended-stack", saved_sp, saved_top);
                            }
                        }
                    }
                }
                if poison_freed() || quarantine_freed() {
                    unsafe {
                        std::ptr::write_bytes(
                            self.heap.memory.as_mut_ptr().add(block_addr),
                            0xA5,
                            BLOCK_SIZE,
                        );
                    }
                }
                if !quarantine_freed() {
                    self.heap.free_blocks.push(block_addr);
                    if handback_enabled() {
                        self.heap.pending_handback.insert(block_addr);
                    }
                }
                // Clear alloc_sizes for all lines in this freed block
                let base_line = block_index * LINES_PER_BLOCK;
                self.heap.alloc_sizes[base_line..base_line + LINES_PER_BLOCK].fill(0);
                for slot in &mut self.heap.objects
                    [block_addr / ALLOC_QUANTUM..(block_addr + BLOCK_SIZE) / ALLOC_QUANTUM]
                {
                    *slot.get_mut() = 0;
                }
                self.blocks[block_index].has_span = false;
                self.blocks[block_index].span_tail = false;
                self.blocks[block_index].noptr = false;
                freed.push(block_addr);
            }
        }

        // Second half of the use-after-free detector: pointers INTO a freed
        // block from objects of the RETAINED heap that were marked LIVE this
        // cycle. The per-block audit above covers roots (globals /
        // interpreter ranges / machine stack); a live object whose only
        // referrer is a heap field shows up here instead. Dead objects are
        // skipped — stale pointers in garbage are expected, not evidence.
        // One O(retained heap) pass per collection, diagnosis-only.
        if !freed.is_empty()
            && let Some(objects) = &audit_objects
        {
            let base = self.heap.memory.as_ptr() as usize;
            let seq = GC_STATS.collections.load(Ordering::Relaxed) + 1;
            let in_freed = |w: usize| -> bool {
                if w < base || w >= base + self.heap.memory.len {
                    return false;
                }
                let off = (w - base) & !(BLOCK_SIZE - 1);
                freed.contains(&off)
            };
            for &(offset, size) in objects {
                let lo = base + offset;
                let mut p = lo;
                while p + WORD <= lo + size {
                    let w = unsafe { *(p as *const usize) };
                    if in_freed(w) {
                        eprintln!(
                            "[gc-audit] #{seq} live object word @{p:#x} points into freed block ({w:#x})"
                        );
                    }
                    p += WORD;
                }
            }
        }

        // Return fully-free pages to the OS. macOS: MADV_FREE_REUSABLE drops
        // the pages from the process footprint immediately (the mechanism
        // malloc_zone_pressure_relief uses internally); elsewhere MADV_DONTNEED.
        // Safe: allocate() zeroes on reuse, and acquire_free_block REUSEs the
        // range before live data is written. Batched one madvise per
        // contiguous run to keep sweep cheap.
        // Pages go back to the OS only when the process has been QUIET —
        // specifically, when no collection ran for a heartbeat interval, the
        // signal the heartbeat trigger already computes. A churn workload
        // frees and re-acquires the same blocks every cycle, and any
        // per-sweep hand-back (even thresholded: keying the working set on
        // LIVE blocks fails once a bump region keeps liveness tiny while
        // churn is huge) turns into a REUSABLE+REUSE madvise pair per block
        // per cycle — still 17.3% of mandelbrot after the first attempt at
        // a threshold. Idle processes deflate on their heartbeat
        // collections, which is what the mechanism was for.
        // An idle collection is quiet by construction: it runs only when
        // every mutator has been waiting.
        let quiet = self.heap.last_collect.elapsed() >= HEARTBEAT
            || COLLECT_ORIGIN.load(Ordering::Relaxed) == 8;
        if quiet && handback_enabled() {
            // A quiet sweep may free nothing: the burst's earlier sweeps
            // already did so. Drain their resident free pages too. Reuse
            // removes a candidate on both small and large allocation paths.
            let mut hand_back: Vec<usize> = self.heap.pending_handback.iter().copied().collect();
            hand_back.sort_unstable();
            hand_back.truncate(hand_back.len().saturating_sub(RESIDENT_FREE_BLOCKS));
            // An idle collection runs with every mutator waiting, so it has no
            // pause to protect and returns all of them; a heartbeat one stops
            // at a chunk so the world is not held for the whole madvise.
            if COLLECT_ORIGIN.load(Ordering::Relaxed) != 8 {
                hand_back.truncate(HANDBACK_CHUNK_BLOCKS);
            }
            if !hand_back.is_empty() {
                let base = self.heap.memory.as_mut_ptr();
                let mut run_start = hand_back[0];
                let mut run_len = BLOCK_SIZE;
                // Returns whether the range was actually handed back. On
                // macOS the REUSABLE/REUSE pair is a LEDGER: REUSABLE debits
                // the process footprint, REUSE credits it. Recording a block
                // as reusable when the advice failed means the matching REUSE
                // still runs later and credits memory that was never debited,
                // so the footprint climbs by the whole recycled set every
                // collection while RSS stays flat. Measured on a game: a
                // steady 144MB live set churning 512MB per cycle drove the
                // reported footprint to 1.2GB, 2.4GB, 3.6GB, 4.8GB, 6.0GB in
                // even steps, and the machine paged itself to a stop.
                let advise = |start: usize, len: usize| -> bool {
                    // A target with no such syscall hands the range back in
                    // ash's own bookkeeping and nowhere else, so nothing
                    // below reads any of these.
                    #[cfg(not(any(unix, windows)))]
                    let _ = (base, start, len);
                    #[cfg(unix)]
                    unsafe {
                        #[cfg(target_os = "macos")]
                        let advice = libc::MADV_FREE_REUSABLE;
                        #[cfg(not(target_os = "macos"))]
                        let advice = libc::MADV_DONTNEED;
                        return libc::madvise(base.add(start) as *mut c_void, len, advice) == 0;
                    }
                    // Windows' MADV_DONTNEED: the pages leave the working set
                    // (so RSS falls, which is the whole point here) but stay
                    // committed, so the range stays mapped and only its
                    // contents go undefined — sound for exactly the reason
                    // the unix paths are, since a reacquired block is zeroed
                    // before anything reads it.
                    #[cfg(windows)]
                    unsafe {
                        DiscardVirtualMemory(base.add(start) as *mut c_void, len);
                        return true;
                    }
                    #[allow(unreachable_code)]
                    true
                };
                let mut runs: Vec<(usize, usize)> = Vec::new();
                for &addr in &hand_back[1..] {
                    if addr == run_start + run_len {
                        run_len += BLOCK_SIZE;
                    } else {
                        runs.push((run_start, run_len));
                        run_start = addr;
                        run_len = BLOCK_SIZE;
                    }
                }
                runs.push((run_start, run_len));
                // Only a range the kernel accepted is recorded, so the REUSE
                // that pairs with it is only ever issued against a range that
                // was really handed back.
                for (start, len) in runs {
                    if !advise(start, len) {
                        continue;
                    }
                    let mut addr = start;
                    while addr < start + len {
                        self.heap.reusable_blocks.insert(addr);
                        self.heap.pending_handback.remove(&addr);
                        addr += BLOCK_SIZE;
                    }
                }
                if trace_map() {
                    let base = self.heap.memory.as_ptr() as usize;
                    for &addr in &hand_back {
                        eprintln!(
                            "[gc-map] HANDBACK {:#x}..{:#x}",
                            base + addr,
                            base + addr + BLOCK_SIZE
                        );
                    }
                }
            }
        }

        if occupancy_stats() && occ_blocks > 0 {
            let seq = GC_STATS.collections.load(Ordering::Relaxed) + 1;
            let pct = occ_marked as f64 / (occ_blocks * LINES_PER_BLOCK) as f64 * 100.0;
            eprintln!(
                "[gc-occ] #{seq} retained={occ_blocks} blocks ({:.1}MB) marked_lines={occ_marked} \
                 ({:.1}MB, {pct:.1}% full)  by-marked-lines: 1={} 2-4={} 5-16={} 17-64={} 65-192={} 193+={}",
                (occ_blocks * BLOCK_SIZE) as f64 / 1048576.0,
                (occ_marked * LINE_SIZE) as f64 / 1048576.0,
                occ_hist[0],
                occ_hist[1],
                occ_hist[2],
                occ_hist[3],
                occ_hist[4],
                occ_hist[5],
            );
        }

        freed.len()
    }

    pub fn register_global(&mut self, ptr: *mut hl::vdynamic) {
        self.roots.borrow_mut().globals.push(ptr);
    }

    pub fn push_stack_root(&mut self, ptr: *mut hl::vdynamic) {
        self.roots.borrow_mut().stack_roots.push(ptr);
    }

    pub fn pop_stack_root(&mut self) {
        self.roots.borrow_mut().stack_roots.pop();
    }

    pub fn register_persistent(&mut self, ptr: *mut hl::vdynamic) {
        self.roots.borrow_mut().persistent_roots.insert(ptr);
    }

    /// Root the object a native slot currently points at, and keep doing so as
    /// its contents change. See [`RootSet::root_slots`].
    pub fn add_root_slot(&mut self, slot: usize) {
        if debug_roots() {
            eprintln!(
                "[gc-roots] hl_add_root slot {slot:#x} from {}",
                crate::error::haxe_frames(6).join(" <- ")
            );
        }
        self.roots.borrow_mut().root_slots.insert(slot);
    }

    pub fn remove_root_slot(&mut self, slot: usize) {
        self.roots.borrow_mut().root_slots.remove(&slot);
    }

    /// Which of the two root kinds an address was filed under. The distinction
    /// is the whole of `hl_add_root`'s contract -- a slot is dereferenced on
    /// every mark, a persistent root is marked directly -- and filing an
    /// address under the wrong one is silent until a collection frees a live
    /// object, so it is worth being able to assert on.
    pub fn has_root_slot(&self, slot: usize) -> bool {
        self.roots.borrow().root_slots.contains(&slot)
    }

    pub fn has_persistent(&self, ptr: *mut hl::vdynamic) -> bool {
        self.roots.borrow().persistent_roots.contains(&ptr)
    }

    pub fn unregister_persistent(&mut self, ptr: *mut hl::vdynamic) {
        self.roots.borrow_mut().persistent_roots.remove(&ptr);
    }

    /// Scan `size` bytes at `ptr` conservatively at every collection, for the
    /// rest of the process. For data outside the heap, not for an
    /// interpreter's frames: see [`Self::add_scan_range`].
    pub fn add_static_range(&mut self, ptr: *const c_void, size: usize) {
        let start = ptr as usize;
        if start != 0 && size != 0 {
            self.static_ranges.push((start, start.saturating_add(size)));
        }
    }

    pub fn clear_scan_ranges(&mut self) {
        self.heap.safepoint_mode = true;
        clear_current_scan_ranges();
    }

    /// Register an interpreter root snapshot. This is the interpreter's
    /// safepoint: the snapshot is complete at this instant, so a deferred
    /// collection trigger is honored here.
    pub fn add_scan_range(&mut self, ptr: *const c_void, size: usize) {
        self.heap.safepoint_mode = true;
        if !ptr.is_null() && size != 0 {
            add_current_scan_range(ptr as usize, size);
        }
        // Deliberately no pending-collection consumption here: a snapshot
        // now spans SEVERAL add calls (one per interpreter frame), and a
        // collection between them would run against a half-built root set —
        // wiped by clear, only partially repopulated. The interpreter calls
        // `hlp_gc_scan_roots_done` when the set is complete.
    }

    /// The snapshot is complete: a deferred collection is honored now.
    pub fn scan_roots_done(&mut self) {
        publish_current_scan_ranges();
        if self.heap.collect_pending {
            set_collect_origin(1);
            self.collect_garbage();
        }
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_register_root(ptr: *mut hl::vdynamic) {
    unsafe {
        if ptr.is_null() {
            return;
        }
        crate::rt::gc_add_persistent(ptr);
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_zalloc(size: i32) -> *mut std::os::raw::c_void {
    if size < 0 {
        return ptr::null_mut();
    }

    let size_usize = size as usize;

    // gc_alloc returns zeroed memory, so zeroing again here is redundant
    // and would run outside the allocator's lock.
    match crate::rt::gc_alloc(size_usize) {
        Some(ptr) => ptr.as_ptr() as *mut std::os::raw::c_void,
        None => ptr::null_mut(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn hlp_mark_size(data_size: i32) -> i32 {
    unsafe { crate::rt::mark_size(data_size) }
}

pub(crate) unsafe extern "C" fn mark_size(data_size: i32) -> i32 {
    let data_size = data_size as usize;
    let ptr_count = data_size.div_ceil(HL_WSIZE as usize);
    (((ptr_count + 31) >> 5) * std::mem::size_of::<i32>() as usize)
        .try_into()
        .unwrap()
}

/// Walk all live heap objects, calling `visitor(obj_ptr, type_ptr)` for each.
/// Used by hot-reload to propagate field updates to existing objects.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_walk_heap(
    visitor: unsafe extern "C" fn(*mut hl::vdynamic, *mut hl::hl_type, *mut c_void),
    ctx: *mut c_void,
) {
    unsafe {
        crate::rt::gc_walk_heap(visitor, ctx);
    }
}

pub(crate) unsafe extern "C" fn gc_walk_heap(visitor: crate::rt::HeapVisitor, ctx: *mut c_void) {
    unsafe {
        let _guard = gc_guard();
        let gc = match (*(&raw mut GC)).get_mut() {
            Some(g) => g,
            None => return,
        };
        let heap_base = gc.heap.memory.as_ptr() as usize;

        // `used_blocks` holds byte offsets from the heap base, as every other
        // reader of it takes them.
        for &block_offset in &gc.heap.used_blocks {
            let first_line = block_offset / LINE_SIZE;

            let mut line = first_line;
            let block_end_line = first_line + LINES_PER_BLOCK;

            while line < block_end_line {
                let alloc_lines = gc.heap.alloc_sizes[line] as usize;
                if alloc_lines == 0 {
                    line += 1;
                    continue;
                }

                let obj_addr = heap_base + line * LINE_SIZE;
                let obj = obj_addr as *mut hl::vdynamic;

                // Validate: first field must be a type pointer
                if !(*obj).t.is_null() {
                    visitor(obj, (*obj).t, ctx);
                }

                line += alloc_lines;
            }
        }
    }
}

/// Byte span the collector reserved for the allocation containing `ptr`.
///
/// Answers from the same containing-allocation lookup as the marker, so small
/// allocations report their own reserved bytes, not their neighbours' line.
/// Zero for foreign pointers, free space and padding between allocations.
pub(crate) unsafe fn allocation_size(ptr: *const c_void) -> usize {
    let gc = gc_locked_init();
    let base = gc.heap.memory.as_ptr() as usize;
    let addr = ptr as usize;
    if addr < base || addr >= base + gc.heap.memory.len {
        return 0;
    }
    containing_allocation(
        &gc.blocks,
        &gc.heap.alloc_sizes,
        &gc.heap.objects,
        addr - base,
    )
    .map_or(0, |(_, size)| size)
}

/// Give the collector a chance to stop this thread.
///
/// Upstream's `gc_safepoint` exists so a long native loop that never allocates
/// can still be stopped by a collection. ash's own safepoint is the same
/// rendezvous the mutator registry uses; a thread the collector was never told
/// about passes straight through, exactly as upstream allows.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_safepoint() {
    crate::rt::gc_safepoint();
}

/// Initialize the garbage collector. Must be called before any allocation.
/// Seals the runtime table: `hlp_rt_install` is refused from here on.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_init() {
    unsafe {
        crate::rt::seal();
        crate::rt::gc_init();
    }
}

pub(crate) unsafe extern "C" fn gc_init() {
    gc_locked_init();
}

/// Record the stack top for conservative scanning.
/// Called once at JIT entry before running user code.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_set_stack_top(top: usize) {
    unsafe {
        crate::rt::gc_set_stack_top(top);
    }
}

pub(crate) unsafe extern "C" fn gc_set_stack_top(top: usize) {
    register_current_mutator(top, "runtime");
}

/// HashLink-compatible OS-mutator registration used by HDLL-created worker
/// threads. `hlp_gc_set_stack_top` is the idempotent host-runtime spelling;
/// both feed the same per-thread registry.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hl_register_thread(stack_top: *mut c_void) {
    unsafe {
        crate::rt::register_thread(stack_top);
    }
}

pub(crate) unsafe extern "C" fn register_thread(stack_top: *mut c_void) {
    // A thread a native library started. It runs native code and reaches a
    // safepoint only by calling back into the runtime or by marking itself
    // blocking, so it is the likeliest to be late.
    register_current_mutator(stack_top as usize, "hdll");
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hl_unregister_thread() {
    unsafe {
        crate::rt::unregister_thread();
    }
}

pub(crate) unsafe extern "C" fn unregister_thread() {
    let thread = thread_self_fast();
    unregister_current_mutator();
    let mut gc = gc_locked_init();
    gc.fiber_stacks.retain(|fiber| fiber.thread != thread);
    FIBER_SPS.with(|sps| sps.borrow_mut().clear());
}

/// Register the globals_data array for conservative scanning.
/// Called after init_constants with pointer to globals array and count.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_set_globals(ptr: *const *mut c_void, count: usize) {
    unsafe {
        crate::rt::gc_set_globals(ptr, count);
    }
}

pub(crate) unsafe extern "C" fn gc_set_globals(ptr: *const *mut c_void, count: usize) {
    let mut gc = gc_locked();
    gc.globals_range = Some((ptr, count));
}

/// Clear interpreter-provided conservative scan ranges.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_scan_roots_done() {
    unsafe {
        crate::rt::gc_scan_roots_done();
    }
}

pub(crate) unsafe extern "C" fn gc_scan_roots_done() {
    let mut gc = gc_locked();
    gc.scan_roots_done();
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_clear_scan_roots() {
    unsafe {
        crate::rt::gc_clear_scan_roots();
    }
}

pub(crate) unsafe extern "C" fn gc_clear_scan_roots() {
    let mut gc = gc_locked();
    gc.clear_scan_ranges();
}

/// Scan a data range outside the heap at every collection, for the life of
/// the process: an AOT program's constants blob.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_add_static_range(ptr: *const c_void, size: usize) {
    unsafe {
        crate::rt::gc_add_static_range(ptr, size);
    }
}

pub(crate) unsafe extern "C" fn gc_add_static_range(ptr: *const c_void, size: usize) {
    gc_locked().add_static_range(ptr, size);
}

/// Add an interpreter-provided conservative scan range.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_add_scan_root(ptr: *const c_void, size: usize) {
    unsafe {
        crate::rt::gc_add_scan_root(ptr, size);
    }
}

pub(crate) unsafe extern "C" fn gc_add_scan_root(ptr: *const c_void, size: usize) {
    let mut gc = gc_locked();
    gc.add_scan_range(ptr, size);
}

/// Replace the whole interpreter-provided scan set in ONE lock hold.
///
/// One cross-dylib call and one lock acquisition per publish. Doing it per
/// stack frame instead makes root publication O(depth) in lock holds, and the
/// interpreter publishes twice per call, so the cost is quadratic in depth.
///
/// `ranges` points at `count` (addr, size) pairs. Same semantics as the
/// sequence it replaces, including honouring a deferred collection only
/// once the set is complete — never against a half-built one.
///
/// # Safety
/// `ranges` must point to `count` initialised `(usize, usize)` pairs, and
/// each pair must describe memory that stays valid until the next publish.
/// Hand the collector a live view of this mutator's scan-range table.
///
/// Called once; afterwards the mutator maintains the table itself and the
/// collector reads it when it stops the world. Replaces a per-call copy under
/// two locks -- on a recursive program that copy was most of the run.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_set_scan_roots_live(
    ranges: *const (usize, usize),
    len: *const usize,
) {
    unsafe {
        crate::rt::gc_set_scan_roots_live(ranges, len);
    }
}

pub(crate) unsafe extern "C" fn gc_set_scan_roots_live(
    ranges: *const (usize, usize),
    len: *const usize,
) {
    // Same signal the copying publish gives: a mutator that publishes roots
    // can be asked to defer a collection to its next safepoint. Without it
    // the deferral branch never runs, and collections stop being batched --
    // every origin on a game session became `hard-pressure`, which is the
    // bound deferral exists to stay under, not the path it should take.
    let mut gc = gc_locked();
    gc.heap.safepoint_mode = true;
    let thread = thread_self_fast();
    let mut world = MUTATOR_WORLD.state.lock().unwrap();
    if let Some(record) = world.mutators.iter_mut().find(|m| m.thread == thread) {
        record.scan_live = Some((ranges as usize, len as usize));
    }
}

#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_set_scan_roots(ranges: *const (usize, usize), count: usize) {
    unsafe {
        crate::rt::gc_set_scan_roots(ranges, count);
    }
}

pub(crate) unsafe extern "C" fn gc_set_scan_roots(ranges: *const (usize, usize), count: usize) {
    unsafe {
        let mut gc = gc_locked();
        gc.heap.safepoint_mode = true;
        let ranges: &[(usize, usize)] = if ranges.is_null() || count == 0 {
            &[]
        } else {
            std::slice::from_raw_parts(ranges, count)
        };
        set_current_scan_ranges(ranges);
        // The world lock is released by now, and must be: honouring a deferred
        // collection reaches stop_mutator_world, which takes it again.
        if gc.heap.collect_pending {
            set_collect_origin(1);
            gc.collect_garbage();
        }
    }
}

/// Charge off-heap memory (fiber stacks, native buffers, JIT structures) as
/// GC allocation pressure. The charge participates in the byte-driven
/// collection trigger and resets after every collection.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_track_external(bytes: u64) {
    unsafe {
        crate::rt::gc_track_external(bytes);
    }
}

pub(crate) unsafe extern "C" fn gc_track_external(bytes: u64) {
    let mut gc = gc_locked_init();
    gc.track_external(bytes as usize);
}

/// Upstream hl_gc_enable (gc.c): flip the automatic collector on or off.
///
/// Only the *trigger* is suppressed. `Gc.major`, the heap-exhaustion backstop
/// in [`ImmixAllocator::allocate`], and the runaway-pressure escape hatch
/// ([`gc_disabled_max_pressure`]) all still collect, so a program that
/// disables the GC and never re-enables it loses collections, not the heap.
/// Nothing here takes a lock, so it cannot deadlock against a collection in
/// flight on another thread.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_enable(b: bool) {
    unsafe {
        crate::rt::gc_enable(b);
    }
}

pub(crate) unsafe extern "C" fn gc_enable(b: bool) {
    GC_ENABLED.store(b, Ordering::Relaxed);
}

/// `hl.Gc.flags` getter.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_get_flags() -> i32 {
    unsafe { crate::rt::gc_get_flags() }
}

pub(crate) unsafe extern "C" fn gc_get_flags() -> i32 {
    GC_FLAGS.load(Ordering::Relaxed)
}

/// `hl.Gc.flags` setter.
///
/// The word is stored whole, so a program that reads the flags, flips one bit
/// and writes them back gets its own value back.
///
/// One bit changes behaviour: `Profile` prints the per-cycle census.
///
/// The rest are stored and reported back without acting. `ForceMajor` asks
/// upstream's generational collector to promote the next cycle from minor to
/// major; ash's Immix heap has no such split — every collection is a full
/// conservative mark — so the request is already satisfied by construction.
/// (Wiring it to the allocation trigger instead would mean collecting on
/// every allocation, and since a cycle resets the bump pointer, every object
/// would then claim a fresh 32KB block.) `NoThreads` exists upstream to skip
/// a stop-the-world handshake ash's scan never performs, and skipping the
/// scan itself would lose live objects rather than save time. `DumpMem`
/// would have to write the heap from inside the allocator, which already
/// holds the GC lock the dumper takes; `Gc.dumpMemory()` produces the same
/// file from a caller that can.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_set_flags(f: i32) {
    unsafe {
        crate::rt::gc_set_flags(f);
    }
}

pub(crate) unsafe extern "C" fn gc_set_flags(f: i32) {
    GC_FLAGS.store(f, Ordering::Relaxed);
}

/// Upstream hl_gc_major (gc.c): collect now, whatever the trigger thinks.
///
/// `Gc.enable(false)` is deliberately not consulted, exactly as upstream's
/// `hl_gc_major` calls `gc_major()` directly: a program naming a collection
/// is not asking about the automatic trigger, and [`hlp_gc_enable`] already
/// documents that explicit collections still run.
///
/// Running a full cycle from a native entry point is the same shape as the
/// exhaustion backstop in [`ImmixAllocator::allocate`], which has always
/// collected here: the calling thread becomes the collector, its own
/// callee-saved registers are spilled into the frame its live-stack scan
/// covers, and the other mutators stop through the usual handshake. The GC
/// lock is reentrant, so a caller already holding it gets its collection
/// rather than a deadlock.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_major() {
    unsafe {
        crate::rt::gc_major();
    }
}

pub(crate) unsafe extern "C" fn gc_major() {
    let mut gc = gc_locked_init();
    set_collect_origin(6); // "explicit" — see ORIGIN_NAMES
    gc.collect_garbage();
}

// ── Idle collection ─────────────────────────────────────────────────────────
//
// Every trigger above runs on an allocation, so garbage made in a burst that
// stops short of the threshold stays until something allocates again: a UI
// that animates for a second and then waits for input keeps it for as long
// as it waits. A thread waiting in a native that declared it (`hl_blocking`)
// is already safe to collect around, so a background thread collects once
// every mutator has been waiting a while and there is garbage worth it.

/// How long every mutator must have been idle before an idle collection.
const IDLE_DELAY: Duration = Duration::from_millis(300);
/// The share of that time a mutator may spend running between waits and
/// still be idle: an idle UI waking every 100ms for a millisecond is 1%, a
/// 120Hz animation with millisecond frames 12%.
const IDLE_DUTY: f64 = 0.05;
/// A mutator that enters more waits per second than this is a frame loop, not
/// an idle program, however little it runs between them.
const IDLE_MAX_WAITS_PER_SEC: f64 = 30.0;
/// How often the idle collector looks.
const IDLE_TICK: Duration = Duration::from_millis(250);
/// An idle collection that frees less than this share of the live heap earns
/// the next one a longer wait, doubling from `IDLE_BACKOFF` up to `HEARTBEAT`.
const IDLE_YIELD_DIVISOR: u64 = 8;
const IDLE_BACKOFF: Duration = Duration::from_secs(2);
/// Garbage worth an idle collection. Fixed rather than the trigger's floor,
/// which `ASH_GC_TRIGGER_MB` raises to make the busy program collect less.
const IDLE_MIN_BYTES: usize = 8 * 1024 * 1024;
/// How far malloc's use must fall from its peak before an idle world hands
/// the freed pages back.
#[cfg_attr(not(any(target_os = "macos", all(target_os = "linux", target_env = "gnu"))), allow(dead_code))]
const IDLE_MALLOC_RELEASE_BYTES: usize = 4 * 1024 * 1024;

/// `ASH_GC_IDLE=0` turns idle collection off; safe either way.
fn idle_collection_enabled() -> bool {
    static V: OnceLock<bool> = OnceLock::new();
    *V.get_or_init(|| {
        !cfg!(target_family = "wasm")
            && std::env::var("ASH_GC_IDLE")
                .map(|v| v != "0")
                .unwrap_or(true)
    })
}

/// Start the idle collector once, the first time a mutator blocks.
fn start_idle_collector() {
    static STARTED: std::sync::Once = std::sync::Once::new();
    if !idle_collection_enabled() {
        return;
    }
    STARTED.call_once(|| {
        let _ = std::thread::Builder::new()
            .name("ash-gc-idle".into())
            .spawn(idle_collector);
    });
}

/// Every mutator has been idle for at least `IDLE_DELAY`, counting a turn
/// it is in the middle of.
fn world_idle() -> bool {
    idle_holdouts().is_some_and(|h| h.is_empty())
}

/// The mutators keeping the world from being idle, described; `None` when
/// there are no mutators.
fn idle_holdouts() -> Option<Vec<String>> {
    let world = MUTATOR_WORLD.state.lock().unwrap();
    if world.mutators.is_empty() {
        return None;
    }
    let now = Instant::now();
    Some(
        world
            .mutators
            .iter()
            .filter_map(|m| {
                let who = format!("{} {:#x}", m.role, m.thread);
                let Some(since) = m.idle_since else {
                    return Some(format!("{who}: never blocked"));
                };
                let mut ran = m.ran;
                if m.blocking_depth == 0 {
                    match m.woke_at {
                        Some(woke) => ran += now - woke,
                        None => return Some(format!("{who}: running")),
                    }
                }
                let span = now - since;
                let busy = ran.as_secs_f64() / span.as_secs_f64().max(1e-9);
                let rate = m.waits as f64 / span.as_secs_f64().max(1e-9);
                (span < IDLE_DELAY || busy > IDLE_DUTY || rate > IDLE_MAX_WAITS_PER_SEC).then(
                    || {
                        format!(
                            "{who}: idle {:.0}ms, busy {:.0}%, {:.0} waits/s",
                            span.as_secs_f64() * 1e3,
                            busy * 100.0,
                            rate
                        )
                    },
                )
            })
            .collect(),
    )
}

fn idle_collector() {
    let mut reported = Instant::now();
    let mut unproductive = 0u32;
    let mut not_before = Instant::now();
    #[cfg(any(target_os = "macos", all(target_os = "linux", target_env = "gnu")))]
    let mut malloc_peak = 0usize;
    loop {
        std::thread::sleep(IDLE_TICK);
        // Compile threads and native libraries free their scratch after the
        // last collection, and a program that has gone idle does not collect
        // again, so malloc would keep those pages. Track how far malloc's use
        // has fallen from its peak, and once the world is idle and enough
        // has been freed, hand the free pages back.
        #[cfg(any(target_os = "macos", all(target_os = "linux", target_env = "gnu")))]
        {
            let in_use = malloc_in_use();
            malloc_peak = malloc_peak.max(in_use);
            if malloc_peak - in_use >= IDLE_MALLOC_RELEASE_BYTES && world_idle() {
                release_malloc_pages();
                malloc_peak = malloc_in_use();
            }
        }
        if !world_idle() {
            // Under ASH_GC_STATS, say what an idle collection is waiting on
            // while there is garbage for it, at most every two seconds.
            if gc_stats_enabled() && reported.elapsed() >= Duration::from_secs(2) {
                let pressure = {
                    let gc = gc_locked_init();
                    gc.heap.bytes_since_gc + gc.heap.external_since_gc
                };
                if pressure >= IDLE_MIN_BYTES
                    && let Some(holdouts) = idle_holdouts()
                {
                    reported = Instant::now();
                    eprintln!(
                        "[gc-idle] t={:.2}s {} pending, waiting on: {}",
                        GC_EPOCH.elapsed().as_secs_f64(),
                        fmt_mb(pressure as u64),
                        holdouts.join("; ")
                    );
                }
            }
            continue;
        }
        let mut gc = gc_locked_init();
        let pressure = gc.heap.bytes_since_gc + gc.heap.external_since_gc;
        let resident_free = gc
            .heap
            .pending_handback
            .len()
            .saturating_sub(RESIDENT_FREE_BLOCKS)
            * BLOCK_SIZE;
        let worth = pressure >= IDLE_MIN_BYTES
            || resident_free >= IDLE_MIN_BYTES
            || ((pressure > 0 || resident_free > 0) && gc.heap.last_collect.elapsed() >= HEARTBEAT);
        if !worth
            || !GC_ENABLED.load(Ordering::Relaxed)
            || Instant::now() < not_before
            || !world_idle()
        {
            continue;
        }
        set_collect_origin(8); // "idle" — see ORIGIN_NAMES
        let before = GC_STATS.blocks_reclaimed.load(Ordering::Relaxed);
        let ran = GC_STATS.collections.load(Ordering::Relaxed);
        gc.collect_garbage();
        if GC_STATS.collections.load(Ordering::Relaxed) == ran {
            continue;
        }
        let freed = GC_STATS.blocks_reclaimed.load(Ordering::Relaxed) - before;
        if freed * IDLE_YIELD_DIVISOR >= GC_STATS.live_blocks.load(Ordering::Relaxed) {
            unproductive = 0;
        } else {
            unproductive = (unproductive + 1).min(16);
            not_before = Instant::now() + (IDLE_BACKOFF * (1 << (unproductive - 1))).min(HEARTBEAT);
        }
    }
}

/// Upstream hl_gc_stats (gc.c): three counters through out-params, read by
/// `hl.Gc.stats()` as `totalAllocated` / `allocationCount` / `currentMemory`.
/// Doubles because the byte totals outrun an i32 within seconds of running.
///
/// All three are ash's own accounting, which differs from upstream's.
///
/// * `total_allocated` — bytes handed out to the program: see [`alloc_meter`]
///   for what it adds up and why it starts at the first read, so only the
///   difference between two reads means anything. It is not the figure the
///   `ASH_GC_STATS` report prints. That one is pressure on the collector and
///   charges a whole 32KB region when it is carved, so it moves in blocks;
///   this one moves by what the program allocated, at each object's size
///   rounded up to 16 bytes. Another thread's allocations are counted as that
///   thread bumps them. Memory charged through [`hlp_gc_track_external`] is
///   excluded: it is allocation pressure from off-heap buffers, not GC heap.
/// * `allocation_count` — objects handed out, counted the same way and from
///   the same first read. It is not `heap.alloc_count`, which counts refills
///   and locked allocations only and resets at every collection.
/// * `current_memory` — blocks currently handed out, at block granularity.
///   Upstream reports the total size of the pages it has mapped; ash reserves
///   its entire heap up front and commits on first touch, so the reservation
///   (hundreds of MB, machine-derived) would report the same number for every
///   program. Used blocks is the figure that tracks what the program holds.
///
/// The null checks are for the C side: a `hl.Ref` from Haxe is never null,
/// but an HDLL caller that wants one field can pass NULL for the others, and
/// that must not be a store to address 0.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_stats(
    total_allocated: *mut f64,
    allocation_count: *mut f64,
    current_memory: *mut f64,
) {
    unsafe {
        crate::rt::gc_stats(total_allocated, allocation_count, current_memory);
    }
}

pub(crate) unsafe extern "C" fn gc_stats(
    total_allocated: *mut f64,
    allocation_count: *mut f64,
    current_memory: *mut f64,
) {
    unsafe {
        let gc = gc_locked_init();
        if !total_allocated.is_null() || !allocation_count.is_null() {
            let (bytes, objects) = alloc_meter::total(&gc);
            if !total_allocated.is_null() {
                *total_allocated = bytes as f64;
            }
            if !allocation_count.is_null() {
                *allocation_count = objects as f64;
            }
        }
        if !current_memory.is_null() {
            *current_memory = (gc.heap.used_blocks.len() * BLOCK_SIZE) as f64;
        }
    }
}

/// Upstream hl_gc_profile (gc.c): the `Profile` flag as a function.
///
/// It writes the same `GC_FLAGS` word [`hlp_gc_set_flags`] does, so the two
/// spellings cannot drift: `Gc.profile(true)` then reading `Gc.flags` shows
/// the bit, and `collect_garbage` already keys its per-cycle census on it.
///
/// `false` clears that bit and nothing else. Upstream writes
/// `gc_flags &= GC_PROFILE`, which keeps profiling on and clears every OTHER
/// flag — a missing `~` rather than a semantic, since upstream's own
/// `Gc.flags.unset(Profile)` does what this does.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_profile(b: bool) {
    unsafe {
        crate::rt::gc_profile(b);
    }
}

pub(crate) unsafe extern "C" fn gc_profile(b: bool) {
    if b {
        GC_FLAGS.fetch_or(GC_FLAG_PROFILE, Ordering::Relaxed);
    } else {
        GC_FLAGS.fetch_and(!GC_FLAG_PROFILE, Ordering::Relaxed);
    }
}

/// Upstream hl_gc_get_live_objects (gc.c): count the live objects of a type,
/// filling `arr` with as many as it holds.
///
/// Ash returns -1 — upstream's "cannot answer" value — for every type,
/// including the ones upstream answers for, and leaves `arr` untouched.
///
/// Upstream can enumerate because its heap is typed by construction: every
/// GC block begins an object, each page carries a memory kind, so walking
/// the live blocks of the matching kind and wrapping each address with
/// `hl_make_dyn` yields real objects. Ash's Immix heap has neither half.
/// Marking is per 128-byte LINE while small objects are bump-packed 16 bytes
/// apart inside one, so a marked line is not an object address — only
/// multi-line allocations record a start, in `alloc_sizes`, and only to let
/// the marker walk back — and nothing anywhere records an allocation's type.
/// Handing back line addresses as `t` would give the caller interior
/// pointers and non-objects to read fields from: a crash inside caller code,
/// pointing away from its cause.
///
/// So the honest answers are -1 or 0, and 0 is the wrong one: it asserts
/// "no live objects of this type", which is a claim about a heap ash cannot
/// enumerate. -1 leaves `for i in 0...n` empty for a caller that treats the
/// result as a count, and is a value a caller checking for failure already
/// handles. What either answer buys over the absent symbol is that the call
/// returns: an unresolved native resolves to a call-time trap (the JIT's stub,
/// the interpreter's failed lazy lookup), so a program that reaches this one
/// dies at the call site instead of being told ash cannot enumerate its heap.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_get_live_objects(t: *mut hl_type, arr: *mut hl::varray) -> i32 {
    unsafe { crate::rt::gc_get_live_objects(t, arr) }
}

pub(crate) unsafe extern "C" fn gc_get_live_objects(
    _t: *mut hl_type,
    _arr: *mut hl::varray,
) -> i32 {
    -1
}

/// Read a NUL-terminated UTF-8 C string, bounded so a caller that forgets the
/// terminator walks a page rather than the address space.
///
/// UTF-8, not the usual UTF-16: `hl_gc_dump_memory` takes `const char*` and
/// `hl.Gc.dumpMemory` passes `fileName.toUtf8()`.
unsafe fn c_utf8_path(p: *const hl::vbyte) -> Option<String> {
    unsafe {
        if p.is_null() {
            return None;
        }
        let mut len = 0usize;
        while len < 4096 && *p.add(len) != 0 {
            len += 1;
        }
        if len == 0 {
            return None;
        }
        let bytes = std::slice::from_raw_parts(p, len);
        Some(String::from_utf8_lossy(bytes).into_owned())
    }
}

// ── Heap census ─────────────────────────────────────────────────────────────

/// Class types that have a runtime object: the ones whose instances the census
/// can recognise by the type pointer in their first word. Filled where the
/// runtime object is built, because compiled code bumps the thread's buffer
/// for an instance without calling the allocator.
static CENSUS_TYPES: std::sync::Mutex<Vec<usize>> = std::sync::Mutex::new(Vec::new());

pub(crate) fn census_note_type(t: *mut hl_type) {
    if let Ok(mut types) = CENSUS_TYPES.lock() {
        types.push(t as usize);
    }
}

/// Element types of arrays and value types of boxes, as the bytecode module
/// owns them: the census cannot tell these from the builtin singletons by
/// address, so the allocators name each one the first time they see it.
static CENSUS_LEAF_TYPES: std::sync::Mutex<Vec<usize>> = std::sync::Mutex::new(Vec::new());

pub(crate) fn census_note_leaf_type(t: *mut hl_type) {
    thread_local! {
        // Direct-mapped by address, so a type already seen costs one load.
        static SEEN: [std::cell::Cell<usize>; 32] = const { [const { std::cell::Cell::new(0) }; 32] };
    }
    let key = t as usize;
    let seen = SEEN.try_with(|seen| {
        let slot = &seen[(key >> 4) & 31];
        let hit = slot.get() == key;
        slot.set(key);
        hit
    });
    if seen == Ok(true) {
        return;
    }
    if let Ok(mut types) = CENSUS_LEAF_TYPES.lock()
        && let Err(at) = types.binary_search(&key)
    {
        types.insert(at, key);
    }
}

/// `ASH_GC_CENSUS=1`: print the census to stderr as the process exits. By then
/// the entry point has returned, so what is marked is what the program's
/// statics and runtime roots still reach. The world is not stopped: a mutator
/// record may outlive its thread's stack at exit, and the census only reads.
/// Called from `sys::exit_process`, which skips `atexit` handlers.
pub fn print_census_if_enabled() {
    static ON: OnceLock<bool> = OnceLock::new();
    if !*ON.get_or_init(|| std::env::var("ASH_GC_CENSUS").is_ok_and(|v| !v.is_empty() && v != "0"))
    {
        return;
    }
    unsafe {
        let mut gc = gc_locked_init();
        gc.mark_roots(&[]);
        let heap_base = gc.heap.memory.as_ptr() as usize;
        eprintln!("[gc-census] begin");
        census_write(&gc, heap_base, &mut |line| eprintln!("[gc-census] {line}"));
        eprintln!("[gc-census] end");
    }
}

/// A name for a type: a class by its name, anything else by its kind.
unsafe fn census_label(t: *mut hl_type) -> String {
    unsafe {
        let kind = (*t).kind;
        if kind == hl::hl_type_kind_HOBJ || kind == hl::hl_type_kind_HSTRUCT {
            let obj = (*t).__bindgen_anon_1.obj;
            if !obj.is_null() && !(*obj).name.is_null() {
                let mut units = Vec::new();
                let mut p = (*obj).name;
                while *p != 0 && units.len() < 256 {
                    units.push(*p);
                    p = p.add(1);
                }
                return String::from_utf16_lossy(&units);
            }
        }
        crate::types::TSTR
            .get(kind as usize)
            .copied()
            .unwrap_or("?")
            .to_string()
    }
}

/// What the marked lines hold, by type: an ESTIMATE, because the heap records
/// no allocation's type and small objects are packed 16 bytes apart inside a
/// line with no recorded start. Each marked line of a pointer block is read in
/// 16-byte steps for a first word that is a known type pointer -- a class with
/// a runtime object, or one of the builtin boxed and array types -- and the
/// object is sized from that type. A field that holds a type pointer would
/// count as an object, and an instance of a type with no runtime object is not
/// seen. Pointer-free blocks are reported by live lines, and by size where an
/// allocation spans lines and so recorded its size.
///
/// The heap must have been marked and the world stopped, as `gc_dump_memory`
/// does before calling this.
unsafe fn census_write(gc: &ImmixAllocator, heap_base: usize, w: &mut dyn FnMut(String)) {
    unsafe {
        use std::collections::HashMap;
        // Builtin types are single statics shared by every value of the kind.
        let builtin: Vec<usize> = [
            crate::types::hlt_dynobj(),
            crate::types::hlt_array(),
            crate::types::hlt_bytes(),
            crate::types::hlt_type(),
            crate::types::hlt_dyn(),
            crate::types::hlt_i32(),
            crate::types::hlt_f64(),
            crate::types::hlt_f32(),
            crate::types::hlt_i64(),
            crate::types::hlt_bool(),
        ]
        .iter()
        .map(|&t| t as usize)
        .collect();
        let array_t = crate::types::hlt_array() as usize;
        // try_lock: a mutator stopped inside a registration holds the lock for
        // good; the census then reports what it can classify without it.
        let mut classes: Vec<usize> = CENSUS_TYPES
            .try_lock()
            .map(|t| t.clone())
            .unwrap_or_default();
        classes.sort_unstable();
        classes.dedup();
        let leaves: Vec<usize> = CENSUS_LEAF_TYPES
            .try_lock()
            .map(|t| t.clone())
            .unwrap_or_default();
        let is_class = |word: usize| classes.binary_search(&word).is_ok();
        let known = |word: usize| {
            is_class(word) || builtin.contains(&word) || leaves.binary_search(&word).is_ok()
        };

        let mut rows: HashMap<String, (u64, u64)> = HashMap::new();
        let (mut pointer_live, mut classified, mut noptr_live) = (0u64, 0u64, 0u64);
        // Spans in pointer-free blocks, by size: (count, bytes) per bucket.
        const BUCKETS: [(usize, &str); 8] = [
            (256, "<=256"),
            (1024, "<=1K"),
            (4096, "<=4K"),
            (16384, "<=16K"),
            (65536, "<=64K"),
            (262144, "<=256K"),
            (1 << 20, "<=1M"),
            (usize::MAX, ">1M"),
        ];
        let mut spans = [(0u64, 0u64); 8];
        let mut span_lines = 0u64;
        // Pages holding at least one live line, in used blocks: what a block
        // keeps resident when its free lines cannot be handed back.
        let (mut live_4k, mut live_16k) = (0u64, 0u64);

        let mut used: Vec<usize> = gc.heap.used_blocks.iter().copied().collect();
        used.sort_unstable();
        for block_addr in used {
            let block = &gc.blocks[block_addr / BLOCK_SIZE];
            let first_line = block_addr / LINE_SIZE;
            for (lines_per_page, live) in [
                (4096 / LINE_SIZE, &mut live_4k),
                (16384 / LINE_SIZE, &mut live_16k),
            ] {
                for page in 0..LINES_PER_BLOCK / lines_per_page {
                    let first = page * lines_per_page;
                    if (first..first + lines_per_page).any(|line| block.is_marked(line)) {
                        *live += 1;
                    }
                }
            }
            if block.noptr {
                for line in 0..LINES_PER_BLOCK {
                    if !block.is_marked(line) {
                        continue;
                    }
                    noptr_live += LINE_SIZE as u64;
                    let lines = gc.heap.alloc_sizes[first_line + line] as usize;
                    if lines > 0 {
                        let bytes = lines * LINE_SIZE;
                        let b = BUCKETS
                            .iter()
                            .position(|(max, _)| bytes <= *max)
                            .unwrap_or(7);
                        spans[b].0 += 1;
                        spans[b].1 += bytes as u64;
                        span_lines += lines as u64;
                    }
                }
                continue;
            }
            for line in 0..LINES_PER_BLOCK {
                if !block.is_marked(line) {
                    continue;
                }
                pointer_live += LINE_SIZE as u64;
                let base = heap_base + block_addr + line * LINE_SIZE;
                for slot in 0..LINE_SIZE / 16 {
                    let at = base + slot * 16;
                    let word = *(at as *const usize);
                    if !known(word) {
                        continue;
                    }
                    let t = word as *mut hl_type;
                    let (label, bytes) = if is_class(word) {
                        let obj = (*t).__bindgen_anon_1.obj;
                        let rt = if obj.is_null() {
                            ptr::null_mut()
                        } else {
                            (*obj).rt
                        };
                        if rt.is_null() || (*rt).size <= 0 {
                            continue;
                        }
                        (census_label(t), (*rt).size as u64)
                    } else if word == array_t {
                        let at_t = *((at + 8) as *const usize);
                        let count = *((at + 16) as *const i32);
                        if !known(at_t) || count < 0 {
                            continue;
                        }
                        let elem = crate::types::T_SIZES
                            .get((*(at_t as *mut hl_type)).kind as usize)
                            .copied()
                            .unwrap_or(mem::size_of::<usize>() as isize)
                            .max(0) as u64;
                        (
                            format!("array<{}>", census_label(at_t as *mut hl_type)),
                            24 + elem * count as u64,
                        )
                    } else {
                        // A boxed primitive, bytes handle or dynamic object.
                        (format!("box<{}>", census_label(t)), 16)
                    };
                    let row = rows.entry(label).or_insert((0, 0));
                    row.0 += 1;
                    row.1 += bytes.next_multiple_of(16);
                    classified += bytes.next_multiple_of(16);
                }
            }
        }

        w("# census (estimate): see the note in std/src/gc.rs census_write".into());
        w(format!("census-pointer-live-bytes {pointer_live}"));
        w(format!("census-classified-bytes {classified}"));
        w(format!(
            "census-unclassified-bytes {}",
            pointer_live.saturating_sub(classified)
        ));
        w(format!("census-noptr-live-bytes {noptr_live}"));
        // Pages with a live line, and all pages of the used blocks: the gap is
        // what handing back free page-sized runs inside blocks could return.
        let pages = (gc.heap.used_blocks.len() * BLOCK_SIZE) as u64;
        w(format!(
            "census-pages-4k-live {live_4k} of {}",
            pages / 4096
        ));
        w(format!(
            "census-pages-16k-live {live_16k} of {}",
            pages / 16384
        ));
        w(format!(
            "census-noptr-span-bytes {}",
            span_lines * LINE_SIZE as u64
        ));
        let mut sorted: Vec<(String, (u64, u64))> = rows.into_iter().collect();
        sorted.sort_by(|a, b| b.1.1.cmp(&a.1.1).then(a.0.cmp(&b.0)));
        w("# type <count> <bytes> <name>, largest first".into());
        for (name, (count, bytes)) in sorted.into_iter().take(60) {
            w(format!("type {count} {bytes} {name}"));
        }
        w("# noptr-span <size> <count> <bytes>".into());
        for (i, (_, name)) in BUCKETS.iter().enumerate() {
            if spans[i].0 > 0 {
                w(format!("noptr-span {name} {} {}", spans[i].0, spans[i].1));
            }
        }
    }
}

/// Upstream hl_gc_dump_memory (gc.c): mark, then write the heap out for
/// offline analysis.
///
/// The file is NOT HashLink's `HMD1`. That format is a transcript of
/// HashLink's own allocator — `gc_pheader`, page kinds, per-page block
/// iteration — and ash's Immix heap has none of those structures to
/// transcribe. Writing ash's numbers under HashLink's magic would make
/// `hl memory` mis-parse the file instead of rejecting it, so the magic says
/// what the file actually is and the body is self-describing text.
///
/// The mark is a real one (it is what makes the per-block census mean
/// anything), but nothing is swept: a dump must not change what the program
/// can still reach. Its marks must not outlive it: a later mark phase stops at
/// an object it finds marked, so what that object points to after the dump
/// would go unmarked and be freed. Without generations every mark is dead
/// outside a collection, so they are cleared here; with them marks are sticky,
/// so the next collection is made a major, which clears them first.
#[unsafe(no_mangle)]
pub unsafe extern "C" fn hlp_gc_dump_memory(filename: *mut hl::vbyte) {
    unsafe {
        crate::rt::gc_dump_memory(filename);
    }
}

pub(crate) unsafe extern "C" fn gc_dump_memory(filename: *mut hl::vbyte) {
    unsafe {
        use std::io::Write;

        let path = c_utf8_path(filename).unwrap_or_else(|| "hlmemory.dump".to_string());
        let Ok(file) = std::fs::File::create(&path) else {
            eprintln!("[gc] dump_memory: cannot create {path}");
            return;
        };
        let mut out = std::io::BufWriter::new(file);

        let mut gc = gc_locked_init();
        let stopped_world = stop_mutator_world();

        // Before the mutator has entered user code there is no stack to scan
        // conservatively, and marking from a partial root set would report
        // live data as garbage.
        let marked = !stopped_world.snapshots.is_empty();
        if marked {
            gc.mark_roots(&stopped_world.snapshots);
        }

        let heap_base = gc.heap.memory.as_ptr() as usize;
        let heap_len = gc.heap.memory.len;
        let roots = gc.roots.borrow();

        let mut w = |line: String| {
            let _ = writeln!(out, "{line}");
        };
        w("ASHMEM1 ash-immix".into());
        w(format!("pointer-size {}", mem::size_of::<usize>()));
        w(format!("heap-base {heap_base:#x}"));
        w(format!("heap-size {heap_len}"));
        w(format!("block-size {BLOCK_SIZE}"));
        w(format!("line-size {LINE_SIZE}"));
        w(format!("blocks-total {}", heap_len / BLOCK_SIZE));
        w(format!("blocks-used {}", gc.heap.used_blocks.len()));
        w(format!("blocks-free {}", gc.heap.free_blocks.len()));
        w(format!("blocks-reusable {}", gc.heap.reusable_blocks.len()));
        w(format!("blocks-pending-handback {}", gc.heap.pending_handback.len()));
        if gc.heap.tlab_blocks.is_empty() && gc.heap.noptr_tlab_blocks.is_empty() {
            w("tlab-blocks none".into());
        } else {
            let mut blocks: Vec<usize> = gc
                .heap
                .tlab_blocks
                .values()
                .chain(gc.heap.noptr_tlab_blocks.values())
                .copied()
                .collect();
            blocks.sort_unstable();
            let rendered: Vec<String> = blocks
                .iter()
                .map(|b| format!("{:#x}", heap_base + b))
                .collect();
            w(format!("tlab-blocks {}", rendered.join(" ")));
        }
        w(format!("alloc-count {}", gc.heap.alloc_count));
        w(format!("bytes-since-gc {}", gc.heap.bytes_since_gc));
        w(format!("external-since-gc {}", gc.heap.external_since_gc));
        w(format!("trigger-threshold {}", gc.heap.trigger_threshold));
        w(format!(
            "collector-enabled {}",
            GC_ENABLED.load(Ordering::Relaxed)
        ));
        w(format!("safepoint-mode {}", gc.heap.safepoint_mode));
        w(format!(
            "collections {}",
            GC_STATS.collections.load(Ordering::Relaxed)
        ));
        w(format!(
            "blocks-reclaimed {}",
            GC_STATS.blocks_reclaimed.load(Ordering::Relaxed)
        ));
        w(format!(
            "bytes-allocated {}",
            GC_STATS.bytes_allocated.load(Ordering::Relaxed)
        ));
        w(format!(
            "external-bytes {}",
            GC_STATS.external_bytes.load(Ordering::Relaxed)
        ));
        w(format!(
            "pause-ns-total {}",
            GC_STATS.pause_ns_total.load(Ordering::Relaxed)
        ));
        w(format!(
            "pause-ns-max {}",
            GC_STATS.pause_ns_max.load(Ordering::Relaxed)
        ));
        w(format!("roots-globals {}", roots.globals.len()));
        w(format!("roots-stack {}", roots.stack_roots.len()));
        w(format!("roots-persistent {}", roots.persistent_roots.len()));
        w(format!("scan-ranges {}", mutator_scan_range_count()));
        w(format!("marked {marked}"));

        // One line per retained block: address, live lines, live bytes at line
        // granularity. Line marks are the finest liveness ash records — reclaim
        // is whole-block, so a block's marked-line count is its real occupancy.
        w("# block <addr> <live-lines> <live-bytes>".into());
        let mut used: Vec<usize> = gc.heap.used_blocks.iter().copied().collect();
        used.sort_unstable();
        for block_addr in used {
            let live = gc.blocks[block_addr / BLOCK_SIZE].marked_line_count();
            w(format!(
                "block {:#x} {live} {}",
                heap_base + block_addr,
                live * LINE_SIZE
            ));
        }
        if marked {
            census_write(&gc, heap_base, &mut w);
        }
        w("end".into());

        drop(roots);
        if marked {
            if generational() {
                gc.heap.since_major = major_every();
            } else {
                gc.clear_all_marks();
            }
        }
        let _ = out.flush();
    }
}

// ── Fiber-stack registry (crate-internal, used by fiber.rs) ─────────────────

pub(crate) unsafe fn gc_register_fiber_stack(id: u32, base: usize, size: usize) {
    let thread = thread_self_fast();
    let mut gc = gc_locked();
    // Lazily register the main-stack descriptor the first time a fiber
    // appears, so mark_roots can scan the suspended main stack.
    if !gc
        .fiber_stacks
        .iter()
        .any(|f| f.thread == thread && f.id == 0)
    {
        gc.fiber_stacks.push(FiberStackInfo::new(thread, 0, 0, 0));
    }
    gc.fiber_stacks.push(FiberStackInfo::new(thread, id, base, size));
}

/// Record where `id`'s stack was suspended. Runs at every fiber switch, so
/// it takes no lock: a collection is honoured here first, as the lock's
/// acquire would have, and the store is to this thread's own record.
pub(crate) unsafe fn gc_update_fiber_sp(id: u32, sp: usize) {
    gc_safepoint();
    FIBER_SPS.with(|sps| {
        if let Some(saved) = sps.borrow().get(&id) {
            saved.store(sp, Ordering::Release);
        }
    });
}

/// Must be called BEFORE the fiber's stack memory is freed.
pub(crate) unsafe fn gc_unregister_fiber_stack(id: u32) {
    let thread = thread_self_fast();
    let mut gc = gc_locked();
    gc.fiber_stacks
        .retain(|f| f.id != id || (id == 0 && f.thread != thread));
    FIBER_SPS.with(|sps| sps.borrow_mut().remove(&id));
}

pub(crate) unsafe fn gc_add_persistent(ptr: *mut hl::vdynamic) {
    let gc = gc_locked();
    gc.roots.borrow_mut().persistent_roots.insert(ptr);
}

pub(crate) unsafe fn gc_remove_persistent(ptr: *mut hl::vdynamic) {
    let gc = gc_locked();
    gc.roots.borrow_mut().persistent_roots.remove(&ptr);
}

/// Per-thread exception state: the trap chain, the pending exception value,
/// and retired trap contexts.
///
/// This used to live in the GC singleton, so arming a trap took the global GC
/// lock -- twice per call, since removing one takes it again, and the
/// interpreter arms a trap on every call into compiled code. On nbody that
/// lock traffic was around 15% of the run, for state no other thread may
/// touch: a `longjmp` cannot cross threads, so a trap chain is only ever read
/// by the thread that built it.
///
/// Fibers are why this is per *thread* rather than per fiber: they share an
/// OS thread and each needs its own chain, which the scheduler gets by
/// swapping these cells in and out at a switch (see [`gc_swap_exc_state`]).
/// That still works — the swap happens on the thread whose state it is.
///
/// Neither cell was ever a scanned root; `mark_roots` does not look at them.
pub(crate) struct ExcState {
    pub(crate) current_trap: *mut TrapContext,
    pub(crate) exc_value: *mut vdynamic,
    /// Retired contexts, reused by the next `setup_trap`. Traps nest strictly,
    /// so these come back in the order they were handed out.
    pub(crate) trap_pool: Vec<*mut TrapContext>,
}

thread_local! {
    static EXC_STATE: RefCell<ExcState> = const {
        RefCell::new(ExcState {
            current_trap: std::ptr::null_mut(),
            exc_value: std::ptr::null_mut(),
            trap_pool: Vec::new(),
        })
    };
}

/// Run `f` against this thread's exception state.
pub(crate) fn with_exc<R>(f: impl FnOnce(&mut ExcState) -> R) -> R {
    EXC_STATE.with(|c| f(&mut c.borrow_mut()))
}

/// Swap the live exception-state cells (trap chain head + exception value)
/// with the given values — the fiber scheduler's per-fiber state switch.
pub(crate) unsafe fn gc_swap_exc_state(
    trap: &mut *mut crate::error::TrapContext,
    exc: &mut *mut hl::vdynamic,
) {
    with_exc(|st| {
        std::mem::swap(&mut st.current_trap, trap);
        std::mem::swap(&mut st.exc_value, exc);
    });
}

#[cfg(test)]
mod tests {
    #[test]
    fn a_mid_size_live_set_gets_about_one_more_of_headroom_not_four() {
        const MB: usize = 1024 * 1024;
        let (floor, ceiling) = (8 * MB, 512 * MB);
        // 130MB live: four times it would be capped only by the ceiling.
        assert_eq!(trigger_bytes(130 * MB, 4.0, floor, ceiling), 260 * MB);
        // A small live set keeps its multiple.
        assert_eq!(trigger_bytes(17 * MB, 4.0, floor, ceiling), 68 * MB);
        // The least headroom holds for a tiny one, and the ceiling still binds.
        assert_eq!(trigger_bytes(MB, 4.0, floor, ceiling), 8 * MB);
        assert_eq!(trigger_bytes(300 * MB, 4.0, floor, ceiling), 512 * MB);
        // A live set past the ceiling is still allowed one more of itself.
        assert_eq!(trigger_bytes(700 * MB, 4.0, floor, 700 * MB), 700 * MB);
    }

    #[test]
    fn widened_stack_scan_start_preserves_word_alignment() {
        // The wasm AOT main's i8 anchor and the observed suspended SP.
        assert_eq!(stack_scan_start(0x7fddd4, 0x7fffff, 1024 * 1024), 0x700000);
        // A probe below the window still wins; a zero window is the native
        // and ordinary fiber-stack case. Widening must not underflow.
        assert_eq!(
            stack_scan_start(0x600001, 0x7fffff, 1024 * 1024),
            word_align_up(0x600001)
        );
        assert_eq!(
            stack_scan_start(0x7fddd4, 0x7fffff, 0),
            word_align_up(0x7fddd4)
        );
        assert_eq!(stack_scan_start(128, 255, 1024 * 1024), 0);
    }

    #[test]
    fn widened_main_stack_scan_traces_callback_chain() {
        // Exercise every possible byte alignment of the stack-top anchor,
        // using the actual collector and a root below the saved probe.
        for residue in 0..WORD {
            let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
            let owner = gc.allocate(16).unwrap();
            let callback = gc.allocate(16).unwrap();
            let unrelated = gc.allocate(16).unwrap();
            unsafe {
                owner
                    .cast::<usize>()
                    .as_ptr()
                    .write(callback.as_ptr() as usize)
            };
            let mut stack = [0usize; 16];
            stack[8] = owner.as_ptr() as usize;
            let base = stack.as_ptr() as usize;
            let top = base + 15 * WORD + residue;
            let start = stack_scan_start(base + 14 * WORD, top, 8 * WORD);
            // Assert before scanning: the old calculation produces an
            // unaligned Rust pointer dereference, not a safe negative test.
            assert_eq!(start % WORD, 0, "stack-top remainder {residue}");
            assert!((base + 7 * WORD..=base + 8 * WORD).contains(&start));
            let roots = gc.conservative_scan_range(start, top);
            gc.conservative_trace(roots);
            assert!(object_marked(&gc, offset(&gc, owner)));
            assert!(object_marked(&gc, offset(&gc, callback)));
            assert!(!object_marked(&gc, offset(&gc, unrelated)));
        }
    }

    #[test]
    fn a_static_range_is_a_root_and_leaves_collections_undeferred() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let held = gc.allocate(16).unwrap();
        let unrelated = gc.allocate(16).unwrap();
        // Data outside the heap, like an AOT program's constants blob.
        let data = [0usize, held.as_ptr() as usize, 0];
        gc.add_static_range(data.as_ptr().cast(), data.len() * WORD);
        assert!(
            !gc.heap.safepoint_mode,
            "a static range is not an interpreter snapshot: registering one \
             must not defer collections to safepoints"
        );
        gc.mark_roots(&[]);
        assert!(object_marked(&gc, offset(&gc, held)));
        assert!(!object_marked(&gc, offset(&gc, unrelated)));
    }

    #[test]
    fn a_pointer_free_immortal_table_is_kept_but_not_read() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let scanned = gc.allocate_immortal(16).unwrap();
        let unscanned = gc.allocate_immortal_noptr(16).unwrap();
        let reached = gc.allocate(16).unwrap();
        let missed = gc.allocate(16).unwrap();
        unsafe {
            scanned
                .cast::<usize>()
                .as_ptr()
                .write(reached.as_ptr() as usize);
            unscanned
                .cast::<usize>()
                .as_ptr()
                .write(missed.as_ptr() as usize);
        }
        gc.mark_roots(&[]);
        assert!(object_marked(&gc, offset(&gc, scanned)));
        assert!(object_marked(&gc, offset(&gc, unscanned)));
        assert!(object_marked(&gc, offset(&gc, reached)));
        assert!(
            !object_marked(&gc, offset(&gc, missed)),
            "a word in a pointer-free table is not a reference"
        );
    }

    #[test]
    fn an_address_deep_inside_a_multi_block_span_finds_its_start() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 8);
        let size = BLOCK_SIZE * 3 + 4096;
        let big = gc.allocate_kind(size, true).unwrap();
        let start = offset(&gc, big);
        let first = start / BLOCK_SIZE;
        assert!(
            !gc.blocks[first].span_tail,
            "the first block holds the start"
        );
        for (b, block) in gc.blocks.iter().enumerate().skip(first + 1).take(3) {
            assert!(block.span_tail, "block {b} is inside the span");
        }
        for at in [
            0,
            1,
            BLOCK_SIZE - 1,
            BLOCK_SIZE,
            2 * BLOCK_SIZE + 5 * LINE_SIZE + 3,
            size - 1,
        ] {
            let found = containing_allocation(
                &gc.blocks,
                &gc.heap.alloc_sizes,
                &gc.heap.objects,
                start + at,
            );
            assert_eq!(found.map(|(begin, _)| begin), Some(start), "offset {at}");
        }
        let past = start + size.div_ceil(LINE_SIZE) * LINE_SIZE;
        assert_eq!(
            containing_allocation(&gc.blocks, &gc.heap.alloc_sizes, &gc.heap.objects, past),
            None,
            "the rest of the last block belongs to nothing"
        );
    }

    #[test]
    fn tlab_bumps_publish_object_bounds_and_skip_line_tails() {
        if !tlab_enabled() {
            return; // Stress mode intentionally disables this allocation path.
        }
        // A fresh thread owns the test's TLS; no pointer into this isolated
        // heap survives into another test or the process-wide allocator.
        std::thread::spawn(|| {
            let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
            let block = gc.acquire_free_block(false).unwrap();
            let base = gc.heap.memory.as_ptr() as usize;
            adopt_tlab_region(
                &mut gc,
                block,
                base + block,
                base + block,
                base + block + BLOCK_SIZE,
                false,
            );
            TLAB.with(|t| t.registered.set(true));
            let a = gc_alloc(80).unwrap();
            let b = gc_alloc(64).unwrap();
            let c = gc_alloc(16).unwrap();
            assert_eq!(offset(&gc, a), block);
            assert_eq!(offset(&gc, b), block + LINE_SIZE);
            assert_eq!(offset(&gc, c), block + LINE_SIZE + 64);
            let find =
                |at| containing_allocation(&gc.blocks, &gc.heap.alloc_sizes, &gc.heap.objects, at);
            assert_eq!(find(block + 79), Some((block, 80)));
            assert_eq!(find(block + 80), None, "the skipped tail is not an object");
            assert_eq!(find(block + LINE_SIZE + 63), Some((block + LINE_SIZE, 64)));
            assert_eq!(
                find(block + LINE_SIZE + 64),
                Some((block + LINE_SIZE + 64, 16))
            );
            release_tlab_region(&mut gc);
            TLAB.with(|t| t.registered.set(false));
        })
        .join()
        .unwrap();
    }

    fn offset(gc: &ImmixAllocator, p: NonNull<u8>) -> usize {
        p.as_ptr() as usize - gc.heap.memory.as_ptr() as usize
    }

    fn object_marked(gc: &ImmixAllocator, at: usize) -> bool {
        gc.heap.objects[at / ALLOC_QUANTUM].load(Ordering::Relaxed) & OBJECT_MARK != 0
    }

    /// Two class addresses and bit maps for the layout tests: any address does
    /// to name a class, so long as each test uses its own.
    #[repr(align(16))]
    struct FakeClass(#[allow(dead_code)] [u8; 16]);
    static CLASS_A: FakeClass = FakeClass([0; 16]);
    static CLASS_B: FakeClass = FakeClass([0; 16]);
    static CLASS_C: FakeClass = FakeClass([0; 16]);
    static CLASS_D: FakeClass = FakeClass([0; 16]);
    /// Words 1 and 3 are pointers.
    static BITS_1_3: [u32; 1] = [0b1010];
    static BITS_1: [u32; 1] = [0b0010];

    /// Trace from `root` the way the collector does, under `precise`.
    fn trace_objects(gc: &mut ImmixAllocator, root: NonNull<u8>, precise: bool) {
        let heap_start = gc.heap.memory.as_ptr() as usize;
        let heap_end = heap_start + gc.heap.memory.len;
        let mut work = Vec::new();
        gc.mark_allocation(offset(gc, root), &mut work);
        while let Some((start, size)) = work.pop() {
            scan_object_shared_with(
                precise,
                &gc.blocks,
                &gc.heap.alloc_sizes,
                &gc.heap.objects,
                heap_start,
                heap_end,
                start,
                size,
                &mut work,
            );
        }
    }

    /// An instance of `class` with `words` in its fields (word 0 is the class).
    fn instance(gc: &mut ImmixAllocator, class: &FakeClass, fields: &[NonNull<u8>]) -> NonNull<u8> {
        let object = gc.allocate((fields.len() + 1) * WORD).unwrap();
        let words = object.cast::<usize>().as_ptr();
        unsafe {
            *words = class as *const FakeClass as usize;
            for (i, field) in fields.iter().enumerate() {
                *words.add(i + 1) = field.as_ptr() as usize;
            }
        }
        object
    }

    #[test]
    fn an_instance_is_read_by_its_class_layout() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let (a, looks_like_pointer, c) = (
            gc.allocate(16).unwrap(),
            gc.allocate(16).unwrap(),
            gc.allocate(16).unwrap(),
        );
        // Word 2 is an Int field whose value happens to be b's address.
        let object = instance(&mut gc, &CLASS_A, &[a, looks_like_pointer, c]);
        register_class_layout(
            &CLASS_A as *const FakeClass as usize,
            BITS_1_3.as_ptr() as usize,
            4,
        );

        trace_objects(&mut gc, object, true);
        assert!(object_marked(&gc, offset(&gc, a)), "a pointer field is followed");
        assert!(object_marked(&gc, offset(&gc, c)), "so is the other");
        assert!(
            !object_marked(&gc, offset(&gc, looks_like_pointer)),
            "an Int field is not a reference"
        );

        gc.clear_all_marks();
        trace_objects(&mut gc, object, false);
        assert!(
            object_marked(&gc, offset(&gc, looks_like_pointer)),
            "without layouts every word is a candidate"
        );
    }

    #[test]
    fn words_past_the_class_size_are_still_read() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let (a, tail) = (gc.allocate(16).unwrap(), gc.allocate(16).unwrap());
        // The class says 2 words; the instance has a third, as a reload's room
        // would be.
        let object = instance(&mut gc, &CLASS_B, &[a, tail]);
        register_class_layout(
            &CLASS_B as *const FakeClass as usize,
            BITS_1.as_ptr() as usize,
            2,
        );

        trace_objects(&mut gc, object, true);
        assert!(object_marked(&gc, offset(&gc, a)));
        assert!(
            object_marked(&gc, offset(&gc, tail)),
            "a word the layout does not cover is read as before"
        );
    }

    #[test]
    fn a_class_whose_layout_changed_is_read_conservatively() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let (a, int_like) = (gc.allocate(16).unwrap(), gc.allocate(16).unwrap());
        let object = instance(&mut gc, &CLASS_C, &[a, int_like]);
        let class = &CLASS_C as *const FakeClass as usize;
        register_class_layout(class, BITS_1.as_ptr() as usize, 3);
        register_class_layout(class, BITS_1_3.as_ptr() as usize, 3);

        trace_objects(&mut gc, object, true);
        assert!(
            object_marked(&gc, offset(&gc, int_like)),
            "once a class's layout differs, no layout of it is trusted"
        );
    }

    #[test]
    fn a_class_without_pointer_fields_reads_none() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let (a, b) = (gc.allocate(16).unwrap(), gc.allocate(16).unwrap());
        let object = instance(&mut gc, &CLASS_D, &[a, b]);
        register_class_layout(&CLASS_D as *const FakeClass as usize, LAYOUT_NO_POINTERS, 3);

        trace_objects(&mut gc, object, true);
        assert!(object_marked(&gc, offset(&gc, object)));
        assert!(!object_marked(&gc, offset(&gc, a)));
        assert!(!object_marked(&gc, offset(&gc, b)));
    }

    #[test]
    fn packed_neighbours_do_not_form_a_retention_chain() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let mut buffers = Vec::new();
        let mut neighbours = Vec::new();
        for _ in 0..64 {
            buffers.push(gc.allocate(80).unwrap());
            gc.allocate(16).unwrap(); // empty array
            neighbours.push(gc.allocate(16).unwrap()); // next Haxe Array
            gc.allocate(16).unwrap();
        }
        for i in 0..63 {
            unsafe {
                neighbours[i]
                    .cast::<usize>()
                    .as_ptr()
                    .write(buffers[i + 1].as_ptr() as usize)
            };
        }
        let mut work = Vec::new();
        // An interior conservative pointer, like a numeric word overlapping
        // the wasm heap, may retain ONE buffer, not every neighbour's graph.
        gc.mark_allocation(offset(&gc, buffers[0]) + 7, &mut work);
        gc.conservative_trace(work);
        assert!(object_marked(&gc, offset(&gc, buffers[0])));
        for i in 0..64 {
            assert!(!object_marked(&gc, offset(&gc, neighbours[i])));
            if i > 0 {
                assert!(!object_marked(&gc, offset(&gc, buffers[i])));
            }
        }

        // A second REAL root on that already-marked line must still trace.
        let mut work = Vec::new();
        gc.mark_allocation(offset(&gc, neighbours[0]), &mut work);
        gc.conservative_trace(work);
        assert!(object_marked(&gc, offset(&gc, buffers[1])));
        assert!(!object_marked(&gc, offset(&gc, neighbours[1])));
        assert!(!object_marked(&gc, offset(&gc, buffers[2])));
    }

    #[test]
    fn allocation_lookup_checks_bounds_and_cross_block_spans() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 8);
        let p = gc.allocate(160).unwrap();
        let start = offset(&gc, p);
        let small = gc.allocate(16).unwrap();
        let next = offset(&gc, small);
        let find =
            |at| containing_allocation(&gc.blocks, &gc.heap.alloc_sizes, &gc.heap.objects, at);
        assert_eq!(find(start + 159), Some((start, 256)));
        assert_eq!(find(next + 15), Some((next, 16)));
        assert_eq!(find(next + 16), None, "not an earlier span or a neighbour");
        let large = gc.allocate(BLOCK_SIZE + 144).unwrap();
        let begin = offset(&gc, large);
        let mut work = Vec::new();
        gc.mark_allocation(begin + BLOCK_SIZE + 140, &mut work);
        assert_eq!(work, vec![(begin, BLOCK_SIZE + 256)]);
        assert!(gc.blocks[begin / BLOCK_SIZE + 1].is_marked(1));
        assert!(!gc.blocks[begin / BLOCK_SIZE + 1].is_marked(2));
    }

    #[test]
    fn reused_lines_forget_old_spans_and_object_claims_reset() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let p = gc.allocate(256).unwrap();
        let start = offset(&gc, p);
        gc.clear_allocation_metadata(start, 256);
        // A TLAB refilling this span records small starts, not the old span.
        gc.record_allocation(start + 32, 16);
        let mut work = Vec::new();
        gc.mark_allocation(start + 36, &mut work);
        assert_eq!(work, vec![(start + 32, 16)]);
        assert!(!gc.blocks[start / BLOCK_SIZE].is_marked(1));
        gc.sweep(&[], false, 0);
        if generational() {
            // The claim is sticky across a sweep; a major forgets it first.
            assert!(object_marked(&gc, start + 32));
            gc.clear_all_marks();
        }
        assert!(!object_marked(&gc, start + 32));
        let mut again = Vec::new();
        gc.mark_allocation(start + 36, &mut again);
        assert_eq!(again, work);
        gc.clear_allocation_metadata(start, BLOCK_SIZE);
        assert_eq!(
            containing_allocation(
                &gc.blocks,
                &gc.heap.alloc_sizes,
                &gc.heap.objects,
                start + 36
            ),
            None
        );
    }

    #[test]
    fn parallel_markers_claim_each_object_once_even_on_the_same_line() {
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let a = gc.allocate(16).unwrap();
        let b = gc.allocate(16).unwrap();
        let (a, b) = (offset(&gc, a), offset(&gc, b));
        let blocks = &gc.blocks;
        let sizes = &gc.heap.alloc_sizes;
        let objects = &gc.heap.objects;
        let total = std::thread::scope(|scope| {
            let workers: Vec<_> = (0..4)
                .map(|_| {
                    scope.spawn(move || {
                        let mut work = Vec::new();
                        mark_allocation_shared(blocks, sizes, objects, a, &mut work);
                        mark_allocation_shared(blocks, sizes, objects, b, &mut work);
                        work.len()
                    })
                })
                .collect();
            workers
                .into_iter()
                .map(|w| w.join().unwrap())
                .sum::<usize>()
        });
        assert_eq!(total, 2);
    }

    #[test]
    fn idle_handback_drains_busy_sweep_pages_and_reuse_removes_candidates() {
        if !handback_enabled() || no_reclaim() || quarantine_freed() {
            return; // These diagnostic modes deliberately retain freed pages.
        }
        for large in [false, true] {
            let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 64);
            for _ in 0..32 {
                let b = gc.acquire_free_block(false).unwrap();
                unsafe { ptr::write_bytes(gc.heap.memory.as_mut_ptr().add(b), 0x5a, BLOCK_SIZE) };
            }
            let active = gc.acquire_free_block(false).unwrap();
            gc.heap.tlab_blocks.insert(1234, active);
            unsafe { ptr::write_bytes(gc.heap.memory.as_mut_ptr().add(active), 0xab, BLOCK_SIZE) };
            set_collect_origin(6);
            assert_eq!(gc.sweep(&[], false, 0), 32);
            assert_eq!(gc.heap.pending_handback.len(), 32);
            assert!(
                gc.heap.reusable_blocks.is_empty(),
                "busy sweep must not madvise"
            );
            assert!(!gc.heap.pending_handback.contains(&active));
            // No newly freed blocks or allocation pressure: old free pages
            // must still be returned by a later quiet sweep.
            gc.heap.last_collect = Instant::now() - HEARTBEAT;
            assert_eq!(gc.sweep(&[], false, 0), 0);
            assert_eq!(gc.heap.pending_handback.len(), RESIDENT_FREE_BLOCKS);
            assert_eq!(gc.heap.reusable_blocks.len(), 32 - RESIDENT_FREE_BLOCKS);
            assert!(!gc.heap.reusable_blocks.contains(&active));
            unsafe { assert_eq!(*gc.heap.memory.as_ptr().add(active), 0xab) };
            if large {
                let p = gc.allocate_large(BLOCK_SIZE * 32, true).unwrap();
                unsafe {
                    assert_eq!(*p.as_ptr(), 0);
                    assert_eq!(*p.as_ptr().add(BLOCK_SIZE * 32 - 1), 0);
                    ptr::write_bytes(p.as_ptr(), 0x7c, BLOCK_SIZE * 32);
                }
            } else {
                for _ in 0..32 {
                    let b = gc.acquire_free_block(false).unwrap();
                    assert!(!gc.heap.pending_handback.contains(&b));
                    assert!(!gc.heap.reusable_blocks.contains(&b));
                    unsafe {
                        ptr::write_bytes(gc.heap.memory.as_mut_ptr().add(b), 0x7c, BLOCK_SIZE)
                    };
                }
            }
            assert!(gc.heap.pending_handback.is_empty());
            assert!(gc.heap.reusable_blocks.is_empty());
            assert_eq!(gc.heap.used_blocks.len(), 33);
            unsafe { assert_eq!(*gc.heap.memory.as_ptr().add(active), 0xab) };
        }
    }

    #[test]
    fn explicit_collections_do_not_widen_the_interval() {
        // Back to back: each pause is nearly all of the time since the last.
        let mut growth = 4.0;
        for _ in 0..10 {
            growth = next_growth(growth, 4.0, 0.9, 0.05, true);
        }
        assert_eq!(growth, 4.0);
        // The program's own collections still widen it, to four times base...
        for _ in 0..10 {
            growth = next_growth(growth, 4.0, 0.9, 0.05, false);
        }
        assert_eq!(growth, 16.0);
        // ...and narrow it again when the pauses are small.
        for _ in 0..10 {
            growth = next_growth(growth, 4.0, 0.001, 0.05, false);
        }
        assert_eq!(growth, 4.0);
    }

    #[test]
    fn a_heartbeat_sweep_hands_back_one_chunk_and_an_idle_one_hands_back_all() {
        if !handback_enabled() || no_reclaim() || quarantine_freed() {
            return;
        }
        let blocks = HANDBACK_CHUNK_BLOCKS + RESIDENT_FREE_BLOCKS + 200;
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * (blocks + 8));
        for _ in 0..blocks {
            gc.acquire_free_block(false).unwrap();
        }
        set_collect_origin(6);
        assert_eq!(gc.sweep(&[], false, 0), blocks);
        assert_eq!(gc.heap.pending_handback.len(), blocks);
        // Quiet because nothing collected for a heartbeat: one chunk.
        gc.heap.last_collect = Instant::now() - HEARTBEAT;
        gc.sweep(&[], false, 0);
        assert_eq!(gc.heap.reusable_blocks.len(), HANDBACK_CHUNK_BLOCKS);
        assert_eq!(
            gc.heap.pending_handback.len(),
            blocks - HANDBACK_CHUNK_BLOCKS
        );
        // Idle: everything but the resident blocks.
        set_collect_origin(8);
        gc.sweep(&[], false, 0);
        assert_eq!(gc.heap.pending_handback.len(), RESIDENT_FREE_BLOCKS);
    }

    /// The bump allocator and the sweep must agree where a line begins.
    ///
    /// One finds the boundary from the absolute address (`p & (LINE_SIZE-1)`)
    /// and the other from the offset into the heap, so they agree only while
    /// the base is a multiple of `LINE_SIZE`. Every platform with a real
    /// `mmap` gets that from page alignment; a platform served by the plain
    /// allocator gets whatever it asked for, and asking for too little cost a
    /// wasm build a live array's contents with no crash and no diagnostic.
    #[test]
    fn the_heap_base_is_line_aligned() {
        let heap = HeapMemory::new(BLOCK_SIZE * 4);
        let base = heap.as_ptr() as usize;
        assert_eq!(
            base % LINE_SIZE,
            0,
            "heap base {base:#x} is not a multiple of LINE_SIZE ({LINE_SIZE}); \
             the bump path and the sweep would disagree about line boundaries \
             by {} bytes",
            base % LINE_SIZE
        );
    }

    use super::*;
    use std::sync::Arc;
    use std::sync::atomic::{AtomicBool, Ordering};

    #[test]
    fn collector_rendezvous_with_registered_os_mutator() {
        unsafe { hlp_gc_init() };
        let main_stack_anchor = 0usize;
        unsafe {
            hlp_gc_set_stack_top(
                (&main_stack_anchor as *const usize as usize) + mem::size_of::<usize>(),
            )
        };

        let ready = Arc::new(AtomicBool::new(false));
        let finish = Arc::new(AtomicBool::new(false));
        let worker_ready = Arc::clone(&ready);
        let worker_finish = Arc::clone(&finish);
        let worker = std::thread::spawn(move || {
            let stack_anchor = 0usize;
            unsafe {
                hl_register_thread(
                    ((&stack_anchor as *const usize as usize) + mem::size_of::<usize>())
                        as *mut c_void,
                )
            };
            worker_ready.store(true, Ordering::Release);
            while !worker_finish.load(Ordering::Acquire) {
                gc_safepoint();
                std::hint::spin_loop();
            }
            unsafe { hl_unregister_thread() };
        });

        // Registered mutators, so both waits below have to be visible to a
        // collector or it cannot stop this thread. Without that, a collection
        // asked for by ANOTHER test in this binary stalls three ways until its
        // two-second deadline fires: the worker parks inside its safepoint
        // loop, this thread blocks in `join` without parking, and the
        // collector waits for this thread. Measured: closing it did not move
        // the rate of the abandoned-collection failure below, so that failure
        // has another cause too. This is still the contract a registered
        // thread owes the collector.
        while !ready.load(Ordering::Acquire) {
            gc_safepoint();
            std::thread::yield_now();
        }
        {
            let mut gc = gc_locked();
            set_collect_origin(6);
            gc.collect_garbage();
        }
        finish.store(true, Ordering::Release);
        // `join` cannot poll, so publish this thread as blocked for its
        // duration: the collector then scans it where it stands instead of
        // waiting for a safepoint it will not reach until the worker exits.
        let was_blocking = gc_set_blocking(true);
        worker.join().unwrap();
        gc_set_blocking(was_blocking);
        unsafe { hl_unregister_thread() };
    }

    /// The four `hl.Gc` reporting primitives, held to the contract their doc
    /// comments state. A Windows build reported
    /// `345 natives resolved, 1 missing: std@hlp_gc_stats` on a real program,
    /// so what these return is now something a shipped program reads.
    ///
    /// ONE test rather than four, for the reason `sys::tests` gives above its
    /// own single test: the collector is process-global and the harness runs
    /// separate `#[test]` functions on separate threads. Split up, the
    /// `gc_profile` case would be flipping a process-global flag word while
    /// the `gc_major` case collected, and each would see the other's writes.
    /// Here every assertion runs in sequence on one thread.
    ///
    /// That still leaves the other `#[test]` in this file collecting
    /// concurrently, so the body holds the GC lock for its whole length: no
    /// other thread can collect, or carve a block, between a pair of samples.
    /// The lock is reentrant, so each primitive's own `gc_locked_init` nests
    /// inside that hold rather than deadlocking — the same property
    /// [`hlp_gc_major`] documents — and a thread waiting on it parks at the
    /// safepoint in `ReentrantGcLock::acquire`, so holding it cannot starve
    /// the other test's stop-the-world.
    ///
    /// This thread registers as a mutator because the body keeps GC pointers
    /// in its own frame across a collection: only a registered mutator's
    /// stack is in the snapshot `mark_roots` scans.
    #[test]
    fn gc_reporting_prims_keep_their_documented_contract() {
        unsafe { hlp_gc_init() };
        let stack_anchor = 0usize;
        unsafe {
            hlp_gc_set_stack_top((&stack_anchor as *const usize as usize) + mem::size_of::<usize>())
        };

        // Both of these are process-global and have to be put back even when
        // an assertion below fails: a leaked Profile bit makes every later
        // collection in this binary print a census, and a mutator record left
        // behind by a finished thread makes the next stop-the-world wait for a
        // thread that will never park. The whole flag word is saved, not just
        // the Profile bit, because the body sets a neighbouring bit too, and
        // while it holds the GC lock nothing else in this binary writes them.
        let saved_flags = unsafe { hlp_gc_get_flags() };
        let outcome =
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(gc_reporting_prims_body));
        unsafe { hlp_gc_set_flags(saved_flags) };
        unsafe { hl_unregister_thread() };
        // The registered stack top points just past this local, so it has to
        // outlive every collection the body runs.
        std::hint::black_box(&stack_anchor);
        if let Err(payload) = outcome {
            std::panic::resume_unwind(payload);
        }
    }

    /// Sequenced body of
    /// [`gc_reporting_prims_keep_their_documented_contract`], split out so the
    /// caller restores the globals it touches on the unwind path too.
    ///
    /// `inline(never)` is load-bearing, not tidiness. A conservative scan
    /// covers `[sp, stack_top)`, so the registered anchor only bounds frames
    /// BELOW it — and an anchor is just one local among a frame's others.
    /// Inlined into the caller, this function's root array landed 24 bytes
    /// ABOVE the anchor and the cycle swept 7 of its 8 blocks. Its own frame
    /// is unconditionally below the caller's.
    #[inline(never)]
    fn gc_reporting_prims_body() {
        // 4KB is above `TLAB_MAX_OBJ`, so every chunk takes the locked path
        // and is charged its own bytes instead of 32KB at a time; 64 of them
        // is well under `INITIAL_TRIGGER_BYTES`, so the loop does not collect.
        const CHUNK: usize = 4096;
        const CHUNKS: usize = 64;
        const LIVE_BYTES: usize = CHUNK * CHUNKS;

        let gc = gc_locked_init();

        // ── hlp_gc_stats writes all three out-params ──────────────────────
        // NaN is a poison none of the three can produce, so `is_finite` is
        // proof the store happened rather than that the value looks plausible.
        let (mut total0, mut count0, mut current0) = (f64::NAN, f64::NAN, f64::NAN);
        unsafe { hlp_gc_stats(&mut total0, &mut count0, &mut current0) };
        assert!(
            total0.is_finite() && total0 >= 0.0,
            "total_allocated not written: {total0}"
        );
        assert!(count0.is_finite(), "allocation_count not written: {count0}");
        assert!(
            current0.is_finite() && current0 >= 0.0,
            "current_memory not written: {current0}"
        );

        // A census of objects handed out, counted from the first read, so it
        // is not asserted to be any particular value here: only that it never
        // runs backwards, below.
        assert!(count0 >= 0.0, "allocation_count is negative: {count0}");

        // ── NULL is legal for any out-param ───────────────────────────────
        // An HDLL caller that wants one field passes NULL for the others; that
        // must not be a store to address 0.
        unsafe {
            hlp_gc_stats(ptr::null_mut(), ptr::null_mut(), ptr::null_mut());
            let mut one = f64::NAN;
            hlp_gc_stats(&mut one, ptr::null_mut(), ptr::null_mut());
            assert!(one.is_finite(), "total_allocated alone: {one}");
            let mut one = f64::NAN;
            hlp_gc_stats(ptr::null_mut(), &mut one, ptr::null_mut());
            assert!(one.is_finite() && one >= 0.0, "allocation_count alone: {one}");
            let mut one = f64::NAN;
            hlp_gc_stats(ptr::null_mut(), ptr::null_mut(), &mut one);
            assert!(one.is_finite(), "current_memory alone: {one}");
        }

        // ── total_allocated across real allocation ────────────────────────
        // The pointers live in a stack array, not a Vec: conservative marking
        // scans this frame, and a Vec's buffer is on the malloc heap, which it
        // does not scan.
        let mut live = [ptr::null_mut::<u8>(); CHUNKS];
        for slot in live.iter_mut() {
            let p = gc_alloc(CHUNK).expect("GC heap exhausted allocating a test chunk");
            unsafe { p.as_ptr().write_bytes(0xA5, CHUNK) };
            *slot = p.as_ptr();
        }

        let (mut total1, mut count1, mut current1) = (f64::NAN, f64::NAN, f64::NAN);
        unsafe { hlp_gc_stats(&mut total1, &mut count1, &mut current1) };
        // Every chunk is an object of its own on the locked path.
        assert!(
            count1 - count0 >= (LIVE_BYTES / CHUNK) as f64,
            "{} objects moved allocation_count by only {}",
            LIVE_BYTES / CHUNK,
            count1 - count0
        );
        // The contract is non-decreasing: the counters are cumulative and
        // never reset. Other threads add to the same counters, so no exact
        // total is asserted, only that this much allocation moved them at
        // least this far.
        assert!(
            total1 >= total0,
            "total_allocated went backwards: {total0} -> {total1}"
        );
        assert!(
            total1 - total0 >= LIVE_BYTES as f64,
            "{LIVE_BYTES} bytes of above-TLAB_MAX_OBJ allocation moved total_allocated by only {}",
            total1 - total0
        );

        // ── current_memory: non-zero, block-granular, under the ceiling ───
        // The ceiling is the heap reservation itself; `used_blocks` is a
        // subset of it by construction, so a figure above it would mean the
        // count and the unit had come apart.
        let ceiling = gc.heap.memory.len as f64;
        assert!(
            current1 > 0.0,
            "current_memory is 0 with {LIVE_BYTES} bytes live"
        );
        assert!(
            current1 <= ceiling,
            "current_memory {current1} exceeds the heap reservation {ceiling}"
        );
        assert!(
            current1 >= LIVE_BYTES as f64,
            "current_memory {current1} is under the {LIVE_BYTES} bytes the heap is holding"
        );
        assert_eq!(
            current1 as usize % BLOCK_SIZE,
            0,
            "current_memory is used blocks, so it is a multiple of BLOCK_SIZE: {current1}"
        );

        // ── hlp_gc_major runs a real cycle ────────────────────────────────
        //
        // Retried, because one call is not guaranteed to collect: a cycle whose
        // world stop misses `STOP_THE_WORLD_DEADLINE` is abandoned, and
        // `collect_garbage` returns having done nothing. That is deliberate for
        // an automatic trigger -- "giving up costs a deferred collection,
        // waiting costs the program" -- and this binary runs its tests in
        // parallel, so another test's thread can be the one that fails to park.
        // Asserting on a single call made this test fail about one run in ten
        // with "collections 0 -> 0", on this commit and well before it.
        let collections_before = GC_STATS.collections.load(Ordering::Relaxed);
        let mut collections_after = collections_before;
        for _ in 0..8 {
            unsafe { hlp_gc_major() };
            collections_after = GC_STATS.collections.load(Ordering::Relaxed);
            if collections_after > collections_before {
                break;
            }
            std::thread::yield_now();
        }
        assert!(
            collections_after > collections_before,
            "hlp_gc_major ran no cycle in 8 attempts: \
             collections {collections_before} -> {collections_after}"
        );
        // ...and it ran on its own account rather than riding a trigger that
        // happened to fire: 6 is `ORIGIN_NAMES`' "explicit", and nothing else
        // can have collected while this thread holds the lock.
        assert_eq!(
            COLLECT_ORIGIN.load(Ordering::Relaxed),
            6,
            "hlp_gc_major should collect with the explicit origin"
        );

        let (mut total2, mut count2, mut current2) = (f64::NAN, f64::NAN, f64::NAN);
        unsafe { hlp_gc_stats(&mut total2, &mut count2, &mut current2) };
        assert!(
            count2 >= count1,
            "a collection must not reset allocation_count: {count1} -> {count2}"
        );
        assert!(
            total2 >= total1,
            "a collection must not reset total_allocated: {total1} -> {total2}"
        );
        // Nothing can have carved a block while this thread holds the GC lock,
        // so a cycle can only hand blocks back.
        assert!(
            current2 <= current1,
            "current_memory grew across a collection: {current1} -> {current2}"
        );
        // And the chunks are still referenced from this frame on a registered
        // mutator, so the cycle keeps their blocks.
        assert!(
            current2 >= LIVE_BYTES as f64,
            "a collection dropped below the {LIVE_BYTES} still-reachable bytes: {current2}"
        );
        std::hint::black_box(&live);

        // ── hlp_gc_profile sets and clears exactly one bit ────────────────
        // The neighbouring bit is what makes this a test rather than a
        // tautology. Upstream's `hl_gc_profile(false)` writes
        // `gc_flags &= GC_PROFILE` — a missing `~` — which leaves profiling ON
        // and clears every OTHER flag. Ash clears the one bit instead, per the
        // note on `hlp_gc_profile`, so both halves are asserted: Profile goes
        // away, the neighbour stays.
        const NEIGHBOUR: i32 = 1 << 4; // a bit `hlp_gc_set_flags` stores without acting on
        unsafe { hlp_gc_set_flags(NEIGHBOUR) };
        assert_eq!(
            unsafe { hlp_gc_get_flags() } & GC_FLAG_PROFILE,
            0,
            "test setup left Profile set"
        );

        unsafe { hlp_gc_profile(true) };
        assert_ne!(
            unsafe { hlp_gc_get_flags() } & GC_FLAG_PROFILE,
            0,
            "gc_profile(true) did not set Profile"
        );
        assert_ne!(
            unsafe { hlp_gc_get_flags() } & NEIGHBOUR,
            0,
            "gc_profile(true) disturbed a flag other than Profile"
        );

        unsafe { hlp_gc_profile(false) };
        assert_eq!(
            unsafe { hlp_gc_get_flags() } & GC_FLAG_PROFILE,
            0,
            "gc_profile(false) left Profile set, which is upstream's missing `~`"
        );
        assert_ne!(
            unsafe { hlp_gc_get_flags() } & NEIGHBOUR,
            0,
            "gc_profile(false) cleared a flag other than Profile, which is upstream's `&= GC_PROFILE`"
        );

        // ── hlp_gc_get_live_objects cannot answer, and says so ────────────
        // -1 is upstream's "cannot answer". 0 is the wrong answer: it asserts
        // "none of this type are live", a claim about a heap ash cannot
        // enumerate, because nothing records an allocation's type and a marked
        // line is not an object address.
        let mut ty: hl_type = unsafe { mem::zeroed() };
        let mut arr: hl::varray = unsafe { mem::zeroed() };
        assert_eq!(
            unsafe { hlp_gc_get_live_objects(&mut ty, &mut arr) },
            -1,
            "gc_get_live_objects must report -1 (cannot answer), never 0 (none live)"
        );
        // `arr` is documented as left untouched, so it is never partially
        // filled behind a -1.
        assert_eq!(arr.size, 0, "gc_get_live_objects wrote into arr");
        // The arguments are not dereferenced, so a caller passing NULL for the
        // array it did not bother to allocate gets the same answer.
        assert_eq!(
            unsafe { hlp_gc_get_live_objects(ptr::null_mut(), ptr::null_mut()) },
            -1,
            "gc_get_live_objects must tolerate NULL arguments"
        );

        drop(gc);
    }

    /// `PENDING_FINALIZERS` is process-wide and `run_pending_finalizers`
    /// drains ALL of it, so two of these tests running at once would each run
    /// the other's callbacks -- and the one that asserts its callback did NOT
    /// run would see the other's increment. They take this in turn instead.
    static FINALIZER_TEST: std::sync::Mutex<()> = std::sync::Mutex::new(());

    fn finalizer_test_turn() -> std::sync::MutexGuard<'static, ()> {
        FINALIZER_TEST.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Callback for the finalizer tests. Records the block it was handed
    /// without dereferencing it, so a queue left over from a failed assert
    /// cannot fault a later test.
    static FINALIZED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    static FINALIZED_BLOCK: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    unsafe extern "C" fn record_finalized(block: *mut c_void) {
        FINALIZED_BLOCK.store(block as usize, Ordering::SeqCst);
        FINALIZED.fetch_add(1, Ordering::SeqCst);
    }

    fn unmark(gc: &ImmixAllocator, at: usize) {
        gc.heap.objects[at / ALLOC_QUANTUM].fetch_and(!OBJECT_MARK, Ordering::Relaxed);
    }

    fn word0(p: NonNull<u8>) -> usize {
        unsafe { *(p.as_ptr() as *const usize) }
    }

    #[test]
    fn an_unreachable_finalizable_block_is_resurrected_then_finalized_once() {
        let _turn = finalizer_test_turn();
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let live = gc.allocate(16).unwrap();
        let dead = gc.allocate(16).unwrap();
        for p in [live, dead] {
            unsafe { (p.as_ptr() as *mut usize).write(record_finalized as *const () as usize) };
            gc.register_finalizable(p.as_ptr());
        }
        let (live_at, dead_at) = (offset(&gc, live), offset(&gc, dead));
        let before = FINALIZED.load(Ordering::SeqCst);

        // Only `live` is reachable.
        let mut work = Vec::new();
        gc.mark_allocation(live_at, &mut work);
        gc.conservative_trace(work);
        gc.take_dead_finalizers();

        assert!(
            gc.finalizables.contains(&live_at) && !gc.finalizables.contains(&dead_at),
            "the pass must keep the reachable block and take the unreachable one"
        );
        assert!(
            object_marked(&gc, dead_at),
            "an unreachable finalizable block must be marked, or sweep recycles \
             the lines its finalizer is about to read"
        );
        assert_eq!(
            word0(dead),
            record_finalized as *const () as usize,
            "word zero must still be set when the callback runs: upstream \
             finalizers guard on it"
        );
        assert_eq!(
            word0(live),
            record_finalized as *const () as usize,
            "a reachable block keeps its callback for a later cycle"
        );
        assert_eq!(
            FINALIZED.load(Ordering::SeqCst),
            before,
            "nothing may run inside the collector"
        );

        run_pending_finalizers();
        assert_eq!(FINALIZED.load(Ordering::SeqCst), before + 1);
        assert_eq!(
            FINALIZED_BLOCK.load(Ordering::SeqCst),
            dead.as_ptr() as usize,
            "the callback receives the block, as upstream's finalizers expect"
        );

        // The block is out of the table, so the cycle that actually reclaims
        // it -- when it is no longer marked -- must not call it again.
        unmark(&gc, dead_at);
        gc.take_dead_finalizers();
        run_pending_finalizers();
        assert_eq!(
            FINALIZED.load(Ordering::SeqCst),
            before + 1,
            "a finalizer ran twice for one block"
        );

        // And the block that survived the first pass is finalized when it
        // does die, with the callback the first pass left alone.
        unmark(&gc, live_at);
        gc.take_dead_finalizers();
        run_pending_finalizers();
        assert_eq!(FINALIZED.load(Ordering::SeqCst), before + 2);
        assert_eq!(
            FINALIZED_BLOCK.load(Ordering::SeqCst),
            live.as_ptr() as usize
        );
    }

    /// The `hl_mutex_free` idiom: do the work only if word zero is still set,
    /// then clear it, so an explicit free and a collection cannot both run it.
    static GUARDED_RAN: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
    unsafe extern "C" fn guarded_finalize(block: *mut c_void) {
        unsafe {
            let slot = block as *mut usize;
            if *slot == 0 {
                return;
            }
            *slot = 0;
            GUARDED_RAN.fetch_add(1, Ordering::SeqCst);
        }
    }

    #[test]
    fn a_finalizer_that_guards_on_its_own_slot_still_runs() {
        let _turn = finalizer_test_turn();
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let block = gc.allocate(16).unwrap();
        unsafe { (block.as_ptr() as *mut usize).write(guarded_finalize as *const () as usize) };
        gc.register_finalizable(block.as_ptr());
        let before = GUARDED_RAN.load(Ordering::SeqCst);

        gc.take_dead_finalizers();
        run_pending_finalizers();
        assert_eq!(
            GUARDED_RAN.load(Ordering::SeqCst),
            before + 1,
            "the collector cleared word zero before calling, so the body \
             took itself for already freed"
        );
        assert_eq!(word0(block), 0, "the body clears its own slot");

        // Explicitly freeing first is the other half of the same contract:
        // a null slot means the collector has nothing to call.
        let other = gc.allocate(16).unwrap();
        unsafe { (other.as_ptr() as *mut usize).write(guarded_finalize as *const () as usize) };
        gc.register_finalizable(other.as_ptr());
        unsafe { guarded_finalize(other.as_ptr() as *mut c_void) };
        let after_explicit = GUARDED_RAN.load(Ordering::SeqCst);
        gc.take_dead_finalizers();
        run_pending_finalizers();
        assert_eq!(
            GUARDED_RAN.load(Ordering::SeqCst),
            after_explicit,
            "a block freed explicitly must not be finalized again"
        );
    }

    #[test]
    fn a_finalizable_block_reached_from_another_object_survives() {
        let _turn = finalizer_test_turn();
        let mut gc = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        let holder = gc.allocate(16).unwrap();
        let held = gc.allocate(16).unwrap();
        unsafe { (held.as_ptr() as *mut usize).write(record_finalized as *const () as usize) };
        gc.register_finalizable(held.as_ptr());
        // The only reference to `held` is a field of `holder`.
        unsafe { (holder.as_ptr() as *mut usize).write(held.as_ptr() as usize) };
        let before = FINALIZED.load(Ordering::SeqCst);

        let mut work = Vec::new();
        gc.mark_allocation(offset(&gc, holder), &mut work);
        gc.conservative_trace(work);
        gc.take_dead_finalizers();
        run_pending_finalizers();

        assert_eq!(
            FINALIZED.load(Ordering::SeqCst),
            before,
            "a block the trace reached through a field is not garbage"
        );
        assert!(gc.finalizables.contains(&offset(&gc, held)));
    }

    #[test]
    fn pointer_free_allocations_take_their_own_blocks() {
        const MEM_KIND_NOPTR: i32 = 2;
        let mut ty: hl_type = unsafe { mem::zeroed() };
        let _lock = gc_guard();
        let bytes = unsafe { crate::bytes::hlp_alloc_bytes(64) } as usize;
        let hdll =
            unsafe { crate::hl_compat::hl_gc_alloc_gen(&mut ty, 64, MEM_KIND_NOPTR) } as usize;
        let obj = crate::rt::gc_alloc(64).unwrap().as_ptr() as usize;

        let gc = gc_locked_init();
        let heap_start = gc.heap.memory.as_ptr() as usize;
        let block_of = |p: usize| (p - heap_start) / BLOCK_SIZE;
        assert!(
            gc.blocks[block_of(bytes)].noptr,
            "a byte buffer is pointer-free"
        );
        assert!(
            gc.blocks[block_of(hdll)].noptr,
            "an HDLL's MEM_KIND_NOPTR is honoured"
        );
        assert!(
            !gc.blocks[block_of(obj)].noptr,
            "an object may hold pointers"
        );
        assert_ne!(
            block_of(bytes),
            block_of(obj),
            "the two kinds never share a block"
        );
    }

    #[test]
    fn hl_gc_alloc_gen_records_the_finalizer_kind_and_leaves_word_zero_alone() {
        const MEM_KIND_FINALIZER: i32 = 3;
        const MEM_KIND_NOPTR: i32 = 2;
        let mut ty: hl_type = unsafe { mem::zeroed() };

        // Held across the allocation AND the check. The block's only reference
        // is a Rust local, on a stack the collector does not scan because this
        // thread registered no stack top -- so a collection on any other
        // thread in this binary would finalize it and drop it from the table
        // before the assertion could see it. Every collection runs under this
        // lock, so holding it is what makes the two steps one.
        let _lock = gc_guard();
        let block =
            unsafe { crate::hl_compat::hl_gc_alloc_gen(&mut ty, 32, MEM_KIND_FINALIZER) } as usize;
        let plain =
            unsafe { crate::hl_compat::hl_gc_alloc_gen(&mut ty, 32, MEM_KIND_NOPTR) } as usize;

        let gc = gc_locked_init();
        let heap_start = gc.heap.memory.as_ptr() as usize;
        assert!(
            gc.finalizables.contains(&(block - heap_start)),
            "a MEM_KIND_FINALIZER allocation must be recorded; nothing else \
             carries the kind past this call"
        );
        assert!(
            !gc.finalizables.contains(&(plain - heap_start)),
            "only the finalizer kind is recorded"
        );
        drop(gc);

        assert_eq!(
            unsafe { *(block as *const usize) },
            0,
            "word zero belongs to the caller's finalizer field"
        );
    }

    /// The write barrier and the fresh-memory check read process-wide hooks; a heap built
    /// for a test must leave them pointing at the process heap, or every later store in the
    /// binary records its card against the wrong heap.
    #[test]
    fn a_heap_built_for_a_test_leaves_the_process_hooks_alone() {
        let hooks = || {
            [
                HEAP_BASE_HOOK.load(Ordering::Relaxed),
                HEAP_LEN_HOOK.load(Ordering::Relaxed),
                CARD_BIAS_HOOK.load(Ordering::Relaxed),
                LINE_MARKED_HOOK.load(Ordering::Relaxed),
                BLOCK_COUNT_HOOK.load(Ordering::Relaxed),
            ]
        };
        drop(gc_locked_init());
        let before = hooks();
        let _private = ImmixAllocator::with_heap_size(BLOCK_SIZE * 4);
        assert_eq!(before, hooks());
    }
}

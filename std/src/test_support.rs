//! Helpers the unit tests share.

/// Tells the collector about the current test thread for as long as the guard lives.
///
/// Every `#[test]` runs on its own harness thread, and the allocating prims take the
/// process-wide collector. A thread the collector has not been told about is left out of
/// the conservative stack scan, so a collection forced by another test -- `gc::tests`
/// forces one -- would find no root for what this thread holds in its locals (a map
/// header, its slot array, a boxed value, a mutex, a semaphore), and could finalize it or
/// hand its block back to the free list underneath the test.
///
/// Registration uses the platform's real stack boundary rather than
/// `hlp_gc_set_stack_top`'s `&local + 8`: the latter only covers frames below that local,
/// and which locals the optimiser places above it is not ours to predict. Unregistering
/// from `Drop` is the part that matters on the failure path -- a panicking assertion must
/// not leave a phantom mutator behind for the next `stop_mutator_world` to wait on.
pub(crate) struct Mutator;

impl Mutator {
    pub(crate) fn enter() -> Mutator {
        // Must precede registration: a registered thread allocates through the TLAB, whose
        // refill takes `gc_locked()` and expects the singleton to already exist.
        unsafe { crate::gc::hlp_gc_init() };
        crate::rt::gc_register_current_os_thread();
        Mutator
    }
}

impl Drop for Mutator {
    fn drop(&mut self) {
        crate::rt::gc_unregister_current_os_thread();
    }
}

//! Primitives linked into this image, as an app that carries the VM has them:
//! the libraries it declares are part of the program, so no HDLL is loaded.

use std::collections::HashMap;
use std::ffi::{c_char, c_void};
use std::sync::OnceLock;

/// `hlp_<name>` to that primitive's `DEFINE_PRIM` resolver.
static LINKED: OnceLock<HashMap<String, usize>> = OnceLock::new();

/// Make the primitives linked into this image resolvable, each by the name of
/// its `DEFINE_PRIM` resolver, `hlp_<name>`. Call it before the program's
/// libraries are loaded. After it, no library is required to be a file: a
/// primitive that is not linked raises when it is called.
///
/// # Safety
/// Every address is a `DEFINE_PRIM` resolver.
pub unsafe fn register_linked_natives(natives: impl IntoIterator<Item = (String, usize)>) {
    let _ = LINKED.set(natives.into_iter().collect());
}

/// Whether this image's primitives are linked in.
pub(super) fn active() -> bool {
    LINKED.get().is_some()
}

/// Whether any primitive is linked in.
pub(super) fn any() -> bool {
    LINKED.get().is_some_and(|l| !l.is_empty())
}

/// The primitive behind the linked resolver `function_name`.
pub(super) fn primitive(function_name: &str) -> Option<*mut c_void> {
    type Resolver = unsafe extern "C" fn(*mut *const c_char) -> *mut c_void;
    let address = *LINKED.get()?.get(function_name)?;
    // SAFETY: `register_linked_natives` takes resolver addresses only.
    let resolver: Resolver = unsafe { std::mem::transmute(address) };
    let mut signature: *const c_char = std::ptr::null();
    let primitive = unsafe { resolver(&mut signature) };
    (!primitive.is_null()).then_some(primitive)
}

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
    answer(LINKED.get()?, function_name)
}

fn answer(table: &HashMap<String, usize>, function_name: &str) -> Option<*mut c_void> {
    type Resolver = unsafe extern "C" fn(*mut *const c_char) -> *mut c_void;
    let address = *table.get(function_name)?;
    // A resolver nothing links is a null row: the build references each one
    // weakly. The primitive is then answered elsewhere, or raises when called.
    if address == 0 {
        return None;
    }
    // SAFETY: `register_linked_natives` takes resolver addresses only.
    let resolver: Resolver = unsafe { std::mem::transmute(address) };
    let mut signature: *const c_char = std::ptr::null();
    let primitive = unsafe { resolver(&mut signature) };
    (!primitive.is_null()).then_some(primitive)
}

#[cfg(test)]
mod tests {
    use super::*;

    unsafe extern "C" fn resolver(signature: *mut *const c_char) -> *mut c_void {
        // SAFETY: `answer` passes a place for the signature.
        unsafe { *signature = c"ii_i".as_ptr() };
        0x1000 as *mut c_void
    }

    #[test]
    fn a_resolver_that_is_linked_answers_and_a_null_row_does_not() {
        // The second address is the null that a weak reference to a resolver
        // nothing defines leaves in the table.
        let table = HashMap::from([
            ("hlp_toy_add".to_string(), resolver as usize),
            ("hlp_toy_absent".to_string(), 0),
        ]);
        assert_eq!(answer(&table, "hlp_toy_add"), Some(0x1000 as *mut c_void));
        assert_eq!(answer(&table, "hlp_toy_absent"), None);
        assert_eq!(answer(&table, "hlp_toy_unlisted"), None);
    }
}

//! HashLink standard library reimplemented in Rust, exported as C ABI
//! entry points for the interpreter and both JIT tiers.
// This crate's public surface is `#[no_mangle] extern "C"` shims consumed
// through the HashLink FFI contract, not a Rust API: per-function `# Safety`
// sections would restate the single contract (pointers come from the VM and
// follow HashLink's layout rules), and the FFI signatures are what they are.
// A `--cfg ash_asan` build turns the sanitizer off inside the conservative
// scanner, which reads stack words by design.
#![cfg_attr(ash_asan, feature(sanitize))]
#![allow(clippy::missing_safety_doc)]
#![allow(clippy::type_complexity)]
#![allow(clippy::too_many_arguments)]
#![feature(once_cell_get_mut)]
// c_variadic stabilized in 1.99; the attribute stays so older nightlies
// still build, and stable_features quiets newer ones.
#![allow(stable_features)]
#![feature(c_variadic)]
// The scheduler's idle wait on the threads target; see `fiber::scheduler_idle`.
#![cfg_attr(
    all(target_family = "wasm", target_feature = "atomics"),
    feature(stdarch_wasm_atomic_wait)
)]
#![allow(non_upper_case_globals)]
#![allow(non_camel_case_types)]
#![allow(non_snake_case)]
#![allow(clippy::not_unsafe_ptr_arg_deref)]

#[macro_use]
pub mod macros;

pub mod aot_native;
pub mod array;
pub mod buffer;
pub mod bytes;
pub mod canvas;
pub mod cast;
pub mod date;
pub mod error;
pub mod fiber;
pub mod file;
pub mod fmt;
pub mod fun;
pub mod future;
pub mod gc;
pub mod hl;
pub mod hl_compat;
pub mod maps;
pub mod math;
pub mod obj;
pub mod offload;
#[cfg(not(target_family = "wasm"))]
pub mod process;
// Same nine primitives, asked of the host instead of of fork.
#[cfg(target_family = "wasm")]
#[path = "process_wasm.rs"]
pub mod process;
#[cfg(any(test, target_family = "wasm"))]
pub mod pthread_keys;
pub mod random;
pub mod regexp;
pub mod rt;
pub mod simd;
pub mod socket;
pub mod strings;
pub mod sys;
pub mod thread;
pub mod types;
#[macro_use]
pub mod debugger;
pub(crate) mod sort;
#[cfg(unix)]
pub(crate) mod stall;
#[cfg(test)]
pub(crate) mod test_support;
pub(crate) mod ucs2;
pub(crate) mod unicase;

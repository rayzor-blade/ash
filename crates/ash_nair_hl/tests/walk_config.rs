//! How the walker takes a function that is AIR while it is cold: as lowered, unless a loop or a
//! float multiply that could fuse gives it a reason to have the passes. The functions of a
//! program that is bytecode are not changed by this.

use air::v2::passes::OptLevel;
use ash_core::air_pipeline::{AirConfigKey, CalleeView, fma, interpreter_config_for};
use ash_core::types::{AirBody, BodyShape, HLFunction};

fn function(back_edge: bool, float_mul: bool) -> HLFunction {
    HLFunction::defined_by_air(
        BodyShape {
            back_edge,
            float_mul,
            jit_unsupported: false,
            has_asm: false,
        },
        AirBody {
            size: 10,
            has_trap: false,
        },
    )
}

#[test]
fn a_cold_function_without_a_loop_is_walked_as_lowered() {
    let key = interpreter_config_for(&function(false, false));
    assert_eq!(key, AirConfigKey::unoptimized());
    assert_eq!(key.level, OptLevel::O0);
    assert_eq!(key.callees, CalleeView::None);
}

#[test]
fn a_function_with_a_loop_keeps_the_passes() {
    // OSR can enter it, so its body is the one the compiled tiers lower
    assert_ne!(
        interpreter_config_for(&function(true, false)).level,
        OptLevel::O0
    );
}

#[test]
fn a_float_multiply_that_could_fuse_keeps_the_passes() {
    // the walker and the compiled tiers must round it alike
    let key = interpreter_config_for(&function(false, true));
    assert_eq!(key == AirConfigKey::unoptimized(), !fma());
}

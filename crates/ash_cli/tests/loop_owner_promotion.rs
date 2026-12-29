//! A function whose time is one loop of heavy iterations is compiled while it runs.
#![cfg(feature = "llvm")]
mod common;

use common::{ash_cli_bin, render_output, run_with_timeout, tests_dir};
use std::process::Command;
use std::time::Duration;

/// pidigits' `main` runs a few thousand iterations of a loop whose body calls
/// compiled arithmetic, in a single invocation. Counting only edges that close
/// a loop leaves it below the promotion threshold and it stays interpreted for
/// the whole run.
#[test]
fn a_loop_owner_with_few_heavy_iterations_is_compiled() {
    let mut command = Command::new(ash_cli_bin());
    command
        .args(["--mode", "hybrid"])
        .arg(tests_dir().join("bench_pidigits.hl"))
        .env("ASH_TIER_LOG", "1")
        .env_remove("ASH_NO_PROMOTE")
        .env_remove("ASH_STD_LINKAGE");
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stdout = String::from_utf8_lossy(&result.output.stdout);
    assert!(stdout.contains("checksum 882142"), "{stdout}");

    let stderr = String::from_utf8_lossy(&result.output.stderr);
    assert!(
        stderr
            .lines()
            .any(|l| l.starts_with("[tier] install ") && l.contains("BMPidigitsCode.main ")),
        "main was never compiled\n{stderr}"
    );
}

/// pidigits' arithmetic helpers are called from compiled code, which does not
/// count their calls; their own loops are what gets them to the top tier.
#[test]
fn a_function_called_from_compiled_code_is_promoted_by_its_loops() {
    let mut command = Command::new(ash_cli_bin());
    command
        .args(["--mode", "hybrid"])
        .arg(tests_dir().join("bench_pidigits.hl"))
        .env("ASH_TIER_LOG", "1")
        .env_remove("ASH_NO_PROMOTE")
        .env_remove("ASH_STD_LINKAGE");
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stderr = String::from_utf8_lossy(&result.output.stderr);
    assert!(
        stderr.lines().any(|l| l.starts_with("[tier] loops propose ")),
        "no loop proposed a promotion\n{stderr}"
    );
    assert!(
        stderr.lines().any(|l| l.starts_with("[tier] install ")
            && l.contains("BMPidigitsCode.mulSmall ")
            && l.contains("tier=llvm")),
        "mulSmall never reached the top tier\n{stderr}"
    );
}

/// A function whose loops the interpreter probed has OSR entries attached to
/// its baseline code. Called only from compiled code afterwards, it is still
/// promoted by its loops. `TestLoopsHot.hx` is the source of the fixture.
#[test]
fn a_function_with_probed_loops_called_from_compiled_code_is_promoted_by_its_loops() {
    let mut command = Command::new(ash_cli_bin());
    command
        .arg("--jit-log")
        .arg(tests_dir().join("test_loops_hot.hl"));
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stdout = String::from_utf8_lossy(&result.output.stdout);
    assert!(stdout.contains("done true"), "{stdout}");
    let stderr = String::from_utf8_lossy(&result.output.stderr);
    assert!(
        stderr.lines().any(|l| l.starts_with("[tier] install ")
            && l.contains("TestLoopsHot.kernel ")
            && l.contains("tier=llvm")),
        "the kernel never reached the top tier\n{stderr}"
    );
}

/// `--mode jit` runs nothing in the interpreter, so no call is ever counted
/// and a function's loops are all it has. They take it to the top tier, even
/// a loop with another inside it, which has no re-tier exit to do it.
#[test]
fn a_function_with_nested_loops_is_promoted_in_jit_mode() {
    let mut command = Command::new(ash_cli_bin());
    command
        .args(["--mode", "jit", "--jit-log"])
        .arg(tests_dir().join("test_loop_callee.hl"));
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stdout = String::from_utf8_lossy(&result.output.stdout);
    assert!(stdout.contains("done true"), "{stdout}");
    let stderr = String::from_utf8_lossy(&result.output.stderr);
    assert!(
        stderr.lines().any(|l| l.starts_with("[tier] install ")
            && l.contains("TestLoopCallee.kernel ")
            && l.contains("tier=llvm")),
        "the kernel never reached the top tier\n{stderr}"
    );
}

/// A call inside a promoted loop runs once per iteration at least, and nothing
/// counts it once its caller is compiled. It is proposed for the top tier when
/// the loop's function lands there. `TestLoopCallee.hx` is the source of the
/// fixture.
#[test]
fn a_function_called_in_a_promoted_loop_is_promoted_with_it() {
    let mut command = Command::new(ash_cli_bin());
    command
        .arg("--jit-log")
        .arg(tests_dir().join("test_loop_callee.hl"));
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stdout = String::from_utf8_lossy(&result.output.stdout);
    assert!(stdout.contains("done true"), "{stdout}");
    let stderr = String::from_utf8_lossy(&result.output.stderr);
    for name in ["TestLoopCallee.kernel ", "TestLoopCallee.shape "] {
        assert!(
            stderr.lines().any(|l| l.starts_with("[tier] install ")
                && l.contains(name)
                && l.contains("tier=llvm")),
            "{name}never reached the top tier\n{stderr}"
        );
    }
    assert!(
        stderr
            .lines()
            .any(|l| l.starts_with("[tier] callee proposes ")),
        "the loop proposed none of its calls\n{stderr}"
    );
}

/// A function promoted into a module of its own lowers the calls its loop still makes into that
/// module, where the inliner can use them. `ASH_OWN_MODULE_CALLEES=0` leaves them declarations.
#[test]
fn a_private_module_promotion_lowers_the_calls_of_its_loop() {
    let run = |own_callees: &str| {
        let mut command = Command::new(ash_cli_bin());
        command
            .args(["--jit-log"])
            .arg(tests_dir().join("test_loop_callee.hl"))
            .env("ASH_PROMOTE_MODULE", "1")
            .env("ASH_TIER_LOG", "1")
            .env("ASH_OWN_MODULE_CALLEES", own_callees);
        let result = run_with_timeout(command, Duration::from_secs(120));
        assert!(
            !result.timed_out && result.output.status.success(),
            "{}",
            render_output(&result.output)
        );
        let stdout = String::from_utf8_lossy(&result.output.stdout).into_owned();
        assert!(stdout.contains("done true"), "{stdout}");
        String::from_utf8_lossy(&result.output.stderr).into_owned()
    };
    let lowered = |stderr: &str| {
        stderr
            .lines()
            .any(|l| l.starts_with("[tier] lower ") && l.contains("private module"))
    };
    let with = run("1");
    assert!(
        lowered(&with),
        "no callee was lowered beside the loop\n{with}"
    );
    assert!(
        with.lines().any(|l| l.starts_with("[tier] install ")
            && l.contains("TestLoopCallee.kernel ")
            && l.contains("tier=llvm")),
        "the loop's function never reached the top tier\n{with}"
    );
    let without = run("0");
    assert!(
        !lowered(&without),
        "a callee was lowered with the switch off\n{without}"
    );
}

/// With the ladder pinned to LLVM there is no Cranelift code to fall back on, so a function whose
/// ceiling is low is compiled all the same. Declined, it stayed on the interpreter for the whole run.
#[test]
fn a_reentry_leaves_the_calls_outside_its_loops_as_calls() {
    let run = |own_callees: &str| {
        let mut command = Command::new(ash_cli_bin());
        command
            .args(["--jit-log"])
            .arg(tests_dir().join("test_loop_callee.hl"))
            .env("ASH_PROMOTE_MODULE", "1")
            .env("ASH_TIER_LOG", "1")
            .env("ASH_OWN_MODULE_CALLEES", own_callees);
        let result = run_with_timeout(command, Duration::from_secs(120));
        assert!(
            !result.timed_out && result.output.status.success(),
            "{}",
            render_output(&result.output)
        );
        let stdout = String::from_utf8_lossy(&result.output.stdout).into_owned();
        assert!(stdout.contains("done true"), "{stdout}");
        String::from_utf8_lossy(&result.output.stderr).into_owned()
    };
    let left = |stderr: &str| {
        stderr
            .lines()
            .any(|l| l.starts_with("[tier] entry of ") && l.contains("outside its loops"))
    };
    let with = run("1");
    assert!(left(&with), "no entry left a callee as a call\n{with}");
    let without = run("0");
    assert!(
        !left(&without),
        "an entry left a callee with the switch off\n{without}"
    );
}

#[test]
fn a_function_with_a_low_ceiling_is_compiled_when_llvm_is_the_only_tier() {
    let mut command = Command::new(ash_cli_bin());
    command
        .args(["--jit-tier", "llvm", "--jit-log"])
        .arg(tests_dir().join("test_loop_callee.hl"));
    let result = run_with_timeout(command, Duration::from_secs(120));
    assert!(
        !result.timed_out && result.output.status.success(),
        "{}",
        render_output(&result.output)
    );
    let stdout = String::from_utf8_lossy(&result.output.stdout);
    assert!(stdout.contains("done true"), "{stdout}");
    let stderr = String::from_utf8_lossy(&result.output.stderr);
    assert!(
        !stderr
            .lines()
            .any(|l| l.contains("blacklist") && l.contains("declined")),
        "a function was declined with nothing to fall back to\n{stderr}"
    );
}

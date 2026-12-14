//! The inliner's limits change the code that is generated, never what a
//! program prints, and a value that is not three numbers is refused with a
//! message and the default is used.
mod common;

use common::{ash_cli_bin, tests_dir};
use std::process::Command;

fn run(budget: Option<&str>) -> (String, String) {
    let mut cmd = Command::new(ash_cli_bin());
    cmd.args(["--quiet", "--mode", "hybrid"])
        .arg(tests_dir().join("bench_deltablue.hl"))
        .env_remove("ASH_AIR_INLINE_BUDGET");
    if let Some(budget) = budget {
        cmd.env("ASH_AIR_INLINE_BUDGET", budget);
    }
    let out = cmd.output().expect("run ash");
    assert!(
        out.status.success(),
        "budget {budget:?}: {}",
        String::from_utf8_lossy(&out.stderr)
    );
    (
        String::from_utf8_lossy(&out.stdout).into_owned(),
        String::from_utf8_lossy(&out.stderr).into_owned(),
    )
}

#[test]
fn every_budget_prints_what_the_default_prints() {
    let (expected, _) = run(None);
    assert!(expected.contains("Checksum: 14065400"), "got: {expected}");
    for budget in ["0,2,400", "8,1,100", "40,2,400", "200,4,2000"] {
        let (actual, _) = run(Some(budget));
        assert_eq!(actual, expected, "budget {budget}");
    }
}

#[test]
fn a_budget_that_is_not_three_numbers_is_refused_and_the_run_goes_on() {
    let (expected, _) = run(None);
    let (actual, stderr) = run(Some("12,1"));
    assert_eq!(actual, expected);
    assert!(
        stderr.contains("ignoring ASH_AIR_INLINE_BUDGET='12,1'"),
        "stderr: {stderr}"
    );
}

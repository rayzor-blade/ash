"""Allocation evidence must come from a correct, identified benchmark run."""

import importlib.util
import contextlib
import io
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

ROOT = Path(__file__).resolve().parents[1]
SPEC = importlib.util.spec_from_file_location("ash_bench", ROOT / "scripts/ash_bench.py")
BENCH = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(BENCH)
haxe = BENCH.haxe_frontend


class InstrumentedTest(unittest.TestCase):
    def setUp(self):
        self.args = BENCH.parse_args(["--iterations", "1", "--warmups", "0", "--gc-stats"])
        self.bench = BENCH.Bench({
            "name": "trees", "hl": "trees.hl", "expectation": "checksum",
            "checksums": [{"value": "-104864", "label": "reference"}],
        }, {}, ROOT)
        self.mode = BENCH.Mode({"name": "hybrid", "args": ["--mode", "hybrid"]})
        self.binaries = {"ash": Path("/fake/ash")}

    def result(self, checksum="-104864", rc=0, timeout=False):
        return BENCH.RunResult(
            rc, None, f"Checksum: {checksum}\n",
            "[gc] bytes allocated: 900.1MB (+ external 0.0MB)\n"
            "123456 maximum resident set size\n", 10.0, timeout,
        )

    def run_one(self, results, base=False):
        binaries = self.binaries | ({"ash-base": Path("/fake/base")} if base else {})
        with patch.object(BENCH, "exec_run", side_effect=results) as execute, \
                patch.object(BENCH, "time_wrapper", return_value=["/usr/bin/time", "-l"]):
            record = BENCH.run_one(self.mode, self.bench, binaries, None, self.args, ROOT)
        return record, execute

    def test_wrong_instrumented_checksum_invalidates_correct_timing(self):
        record, _ = self.run_one([self.result(), self.result("0")])
        self.assertEqual(record["status"], BENCH.STATUS_INVALID)
        self.assertEqual(record["samples_ms"], [10.0])
        self.assertIsNone(record["gc"])
        self.assertIsNone(record["peak_rss_bytes"])
        self.assertFalse(record["instrumented"]["checksum"]["accepted"])

    def test_failed_or_incomplete_diagnostics_never_supply_counters(self):
        for failure, status in [
            (self.result(rc=1), BENCH.STATUS_FAIL),
            (self.result(rc=None, timeout=True), BENCH.STATUS_TIMEOUT),
        ]:
            with self.subTest(status=status):
                record, _ = self.run_one([self.result(), failure])
                self.assertEqual(record["status"], status)
                self.assertIsNone(record["gc"])

    def test_base_has_separately_judged_allocation_evidence(self):
        record, execute = self.run_one(
            [self.result(), self.result(), self.result(), self.result("0")], base=True,
        )
        self.assertEqual(record["status"], BENCH.STATUS_OK)
        self.assertEqual(record["gc"]["bytes_allocated_mb"], 900.1)
        self.assertEqual(record["base"]["status"], BENCH.STATUS_INVALID)
        self.assertIsNone(record["base"]["instrumented"]["gc"])
        self.assertIn("/fake/base", execute.call_args_list[-1].args[0])
        # Both instrumented processes run after the interleaved clean timings.
        self.assertEqual(record["samples_ms"], [10.0])
        self.assertEqual(record["base"]["samples_ms"], [10.0])

    def test_exact_output_diagnostics_use_the_same_reference(self):
        self.bench.expectation = "exact"
        ref = BENCH.Reference("oracle", "Checksum: -104864\n", 0)
        with patch.object(BENCH, "exec_run", return_value=self.result()), \
                patch.object(BENCH, "time_wrapper", return_value=None):
            result = BENCH.run_instrumented(
                self.mode, self.bench, self.binaries, self.args, ROOT, ref,
            )
        self.assertEqual(result["status"], BENCH.STATUS_OK)
        self.assertIsNone(result["peak_rss_bytes"])
        self.assertEqual(result["gc"]["bytes_allocated_mb"], 900.1)

    def test_logs_preserve_failed_output_and_keep_head_and_base_separate(self):
        with tempfile.TemporaryDirectory() as temporary:
            self.args.diagnostics_dir = temporary
            record, _ = self.run_one(
                [self.result(), self.result(), self.result(), self.result("0")], base=True,
            )
            head = record["instrumented"]["logs"]
            base = record["base"]["instrumented"]["logs"]
            self.assertNotEqual(head["stdout"], base["stdout"])
            self.assertEqual(Path(head["stdout"]).read_text(), "Checksum: -104864\n")
            self.assertEqual(Path(base["stdout"]).read_text(), "Checksum: 0\n")
            self.assertIn("900.1MB", Path(base["stderr"]).read_text())

    def test_content_identity_changes_when_size_does_not(self):
        with tempfile.TemporaryDirectory() as temporary:
            path = Path(temporary) / "ash"
            path.write_bytes(b"abc")
            before = BENCH.file_identity(path)
            path.write_bytes(b"def")
            after = BENCH.file_identity(path)
            self.assertEqual(before["bytes"], after["bytes"])
            self.assertNotEqual(before["sha256"], after["sha256"])

    def test_install_time_is_separate_from_compile_duration(self):
        rows = BENCH.parse_tier_installs(
            "[tier] install findex=24 name=Fun_24 tier=llvm addr=0x100 in 38.42ms t=57.4ms\n"
            "[tier] install findex=22 tier=cranelift addr=0x200 ops=12 in 0.50ms\n"
        )
        self.assertEqual(rows[0]["compile_ms"], 38.42)
        self.assertEqual(rows[0]["installed_at_run_ms"], 57.4)
        self.assertIsNone(rows[1]["installed_at_run_ms"])

    def test_command_exit_gates_bad_evidence_even_without_a_baseline(self):
        for status in (BENCH.STATUS_OK, BENCH.STATUS_INVALID, BENCH.STATUS_FAIL, BENCH.STATUS_TIMEOUT):
            with self.subTest(status=status):
                record = {"benchmark":"binary_trees", "mode":"hybrid-auto", "status":status,
                          "detail":"test evidence", "wall_ms":None}
                with patch.object(BENCH, "run_one", return_value=record), \
                        patch.object(BENCH, "system_info", return_value={"cpu_count":1}), \
                        patch.object(BENCH, "print_table"), patch.object(BENCH, "print_ab"), \
                        patch.object(BENCH, "print_summary"), \
                        contextlib.redirect_stdout(io.StringIO()), contextlib.redirect_stderr(io.StringIO()):
                    code = BENCH.main(["--ash", sys.executable, "--benchmarks", "binary_trees",
                                       "--modes", "hybrid-auto", "--ignore-load"])
                self.assertEqual(code, 0 if status == BENCH.STATUS_OK else 1)


REPORT = """
─── phases ──────────────────────────────────
wall 428.5ms
phase                                          total ms    self ms    calls  % wall
main
  haxe compile                                   313.33     313.33        1   73.1%
  run                                             97.50      97.50        1   22.8%
  nair lower                                       6.95       6.95        1    1.6%
  haxe locate                                      0.18       0.18        1    0.0%
beadie-broker-1
  cranelift compile                                6.01       0.02        1    1.4%
ash-jit-llvm
  run                                              1.00       1.00        1    0.2%
"""


def phases(locate=0.2, compile_=300.0, lower=7.0, run=40.0):
    return {"haxe locate": locate, "haxe compile": compile_, "nair lower": lower, "run": run}


class FakeFrontend:
    """Stands in for ash_bench_haxe.Frontend: records the cache state of each sample."""

    def __init__(self, sample_phases=None):
        self.states = []
        self.sample_phases = sample_phases or phases()

    def sample(self, execute, cache, cmd, cwd, env, timeout):
        self.states.append(cache)
        res = execute(cmd, cwd, env, timeout)
        if res.returncode == 0:
            res.phases = dict(self.sample_phases)
        return res


class HaxeFrontendTest(unittest.TestCase):
    def setUp(self):
        self.args = BENCH.parse_args(["--iterations", "3", "--warmups", "1"])
        self.bench = BENCH.Bench({
            "name": "fib", "hl": "fib.hl", "main": "BenchFib", "expectation": "checksum",
            "checksums": [{"value": "7", "label": "reference"}],
        }, {}, ROOT)
        self.bench.hxml = Path("/fake/build.hxml")
        self.binaries = {"ash": Path("/fake/ash")}

    def mode(self, cache="warm"):
        return BENCH.Mode({"name": f"hybrid-auto-nair-{cache}", "args": ["--mode", "hybrid"],
                           "frontend": "haxe", "cache": cache, "like": "hybrid-auto"})

    def ok(self):
        return BENCH.RunResult(0, None, "Checksum: 7\n", "", 400.0, False)

    def run_one(self, mode, results, frontend):
        with patch.object(BENCH, "exec_run", side_effect=results) as execute:
            record = BENCH.run_one(mode, self.bench, self.binaries, None, self.args, ROOT, frontend)
        return record, execute

    def test_the_phases_are_read_from_the_main_thread_only(self):
        got = haxe.parse_phases(REPORT)
        self.assertEqual(got["haxe compile"], 313.33)
        self.assertEqual(got["run"], 97.5)
        self.assertEqual(got["process"], 428.5)
        self.assertIsNone(haxe.parse_phases(REPORT.replace("  nair lower", "  nair lowerx")))
        self.assertIsNone(haxe.parse_phases("main\n  run   1.0   1.0   1   1%\n"))

    def test_only_the_lowerers_refusal_is_a_gap(self):
        self.assertEqual(
            haxe.lowering_gap("warning\nError: lowering: Foo.bar: no conversion yet\n"),
            "Foo.bar: no conversion yet",
        )
        self.assertIsNone(haxe.lowering_gap("Error: the Haxe compiler failed: exit status: 1\n"))
        self.assertIsNone(haxe.lowering_gap(""))

    def test_a_cache_state_belongs_to_a_haxe_mode(self):
        with self.assertRaises(SystemExit):
            BENCH.Mode({"name": "x", "cache": "cold"})
        with self.assertRaises(SystemExit):
            BENCH.Mode({"name": "x", "frontend": "haxe", "cache": "tepid"})
        with self.assertRaises(SystemExit):
            BENCH.Mode({"name": "x", "frontend": "elm"})

    def test_a_haxe_row_runs_the_build_file(self):
        cmd = BENCH.command_for(self.mode(), self.bench, self.binaries, jit_log=False)
        self.assertEqual(cmd, ["/fake/ash", "--mode", "hybrid", "--quiet", "run", "/fake/build.hxml"])

    def test_warm_and_cold_rows_are_sampled_in_their_own_state(self):
        for cache, warmups in (("warm", 1), ("cold", 0)):
            with self.subTest(cache=cache):
                frontend = FakeFrontend()
                record, execute = self.run_one(self.mode(cache), [self.ok()] * 10, frontend)
                self.assertEqual(record["status"], BENCH.STATUS_OK, record["detail"])
                self.assertEqual(record["cache"], cache)
                # warmups + timed runs, then one diagnostic run that is always warm
                self.assertEqual(frontend.states[:-1], [cache] * (warmups + 3))
                self.assertEqual(frontend.states[-1], "warm")
                self.assertEqual(execute.call_count, warmups + 3 + 1)
                self.assertEqual(len(record["sample_phases"]), 3)

    def test_a_haxe_row_splits_its_wall_into_compiler_and_engine(self):
        record, _ = self.run_one(self.mode(), [self.ok()] * 10, FakeFrontend())
        p = record["phases_ms"]
        self.assertEqual(p["haxe compile"]["median_ms"], 300.0)
        # 400 ms wall, 347.2 ms in the four phases
        self.assertAlmostEqual(p["other"]["median_ms"], 52.8)
        self.assertAlmostEqual(p["engine"]["median_ms"], 99.8)
        self.assertIsNone(record["peak_rss_bytes"])

    def test_a_program_the_lowerer_refuses_is_a_skip_with_its_reason(self):
        refused = BENCH.RunResult(1, None, "", "Error: lowering: A.b: not lowered yet\n", 250.0, False)
        record, _ = self.run_one(self.mode(), [refused] * 5, FakeFrontend())
        self.assertEqual(record["status"], BENCH.STATUS_SKIP)
        self.assertIn("A.b: not lowered yet", record["detail"])

    def test_any_other_failure_stays_a_failure(self):
        crashed = BENCH.RunResult(1, None, "", "Error: the Haxe compiler failed\n", 250.0, False)
        record, _ = self.run_one(self.mode(), [crashed] * 5, FakeFrontend())
        self.assertEqual(record["status"], BENCH.STATUS_FAIL)

    def test_a_baseline_compares_a_haxe_row_on_its_engine_part(self):
        def row(compile_ms):
            samples = [haxe.phase_summary([phases(compile_=compile_ms)], [400.0], BENCH.summarize)]
            return {
                "benchmark": "fib", "mode": "hybrid-auto-nair", "status": BENCH.STATUS_OK,
                "detail": "", "checksum": None, "phases_ms": samples[0],
                "wall_ms": BENCH.summarize([compile_ms + 100.0]),
            }
        doc = lambda r: {"results": [r]}
        with contextlib.redirect_stdout(io.StringIO()):
            regressions, _ = BENCH.compare_baseline(doc(row(300.0)), doc(row(900.0)), 0.10, 0.05, 5.0)
        self.assertEqual(regressions, [])

    def test_a_cold_sample_runs_from_the_archive_and_leaves_nothing_behind(self):
        with tempfile.TemporaryDirectory() as bundle:
            (Path(bundle) / "haxe").write_text("")
            frontend = haxe.Frontend(Path(bundle), None)
            seen = {}

            def execute(cmd, cwd, env, timeout):
                seen.clear()
                seen.update(env)
                cache = Path(env["XDG_CACHE_HOME"])
                if "ASH_HAXE_URL" in env:
                    (cache / "ash" / "haxe" / "v" / "t").mkdir(parents=True)
                    (cache / "ash" / "haxe" / "v" / "t" / ".complete").write_text("")
                Path(env["ASH_PROFILE_OUT"]).write_text(REPORT)
                return BENCH.RunResult(0, None, "", "", 10.0, False)

            try:
                cold = frontend.sample(execute, "cold", ["ash"], ROOT, {"ASH_HAXE_HOME": "/elsewhere"}, 5)
                self.assertEqual(cold.phases["run"], 97.5)
                self.assertEqual(seen["ASH_HAXE_URL"], frontend.url)
                self.assertNotIn("ASH_HAXE_HOME", seen)
                self.assertNotEqual(seen["XDG_CACHE_HOME"], str(frontend.warm_cache))
                self.assertFalse(Path(seen["XDG_CACHE_HOME"]).exists())
                warm = frontend.sample(execute, "warm", ["ash"], ROOT, {}, 5)
                self.assertEqual(warm.phases["run"], 97.5)
                self.assertEqual(seen["XDG_CACHE_HOME"], str(frontend.warm_cache))
                self.assertNotIn("ASH_HAXE_URL", seen)
                self.assertEqual(list((frontend.root).glob("sample-*")), [])
                self.assertTrue(Path(frontend.archive).is_file())
                self.assertTrue(Path(f"{frontend.archive}.sha256").is_file())
            finally:
                frontend.close()

    def test_a_cold_sample_that_fetched_nothing_is_not_a_cold_sample(self):
        with tempfile.TemporaryDirectory() as bundle:
            (Path(bundle) / "haxe").write_text("")
            frontend = haxe.Frontend(Path(bundle), None)

            def execute(cmd, cwd, env, timeout):
                Path(env["ASH_PROFILE_OUT"]).write_text(REPORT)
                return BENCH.RunResult(0, None, "", "", 10.0, False)

            try:
                res = frontend.sample(execute, "cold", ["ash"], ROOT, {}, 5)
                self.assertEqual(BENCH.status_for(res), BENCH.STATUS_FAIL)
                self.assertIn("not cold", BENCH.failure_detail(res))
            finally:
                frontend.close()


if __name__ == "__main__":
    unittest.main()

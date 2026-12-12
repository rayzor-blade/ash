"""The site's results: the Haxe-source rows sit beside the Ash row and never replace it."""

import importlib.util
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock

ROOT = Path(__file__).resolve().parents[1]
# the merge script imports ash_bench from beside itself
sys.path.insert(0, str(ROOT / "scripts"))
SPEC = importlib.util.spec_from_file_location("merge_bench_site", ROOT / "scripts/merge_bench_site.py")
MERGE = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(MERGE)


def wall(median):
    return {"median_ms": median, "min_ms": median - 1, "max_ms": median + 1, "runs": 7}


def hl_record(bench="deltablue", mode="hybrid-auto", median=60.0, status="OK"):
    return {
        "benchmark": bench, "mode": mode, "group": "call", "frontend": "hl",
        "status": status, "detail": "", "wall_ms": wall(median),
        "samples_ms": [], "tier_installs": [],
    }


def haxe_record(mode="hybrid-auto-nair", cache="warm", median=280.0, status="OK", bench="deltablue"):
    phase = lambda ms: {"median_ms": ms}
    return {
        "benchmark": bench, "mode": mode, "group": "call", "frontend": "haxe", "cache": cache,
        "status": status, "detail": "", "wall_ms": wall(median), "samples_ms": [],
        "tier_installs": [],
        "phases_ms": {
            "haxe locate": phase(0.03), "haxe compile": phase(230.0), "nair lower": phase(4.0),
            "run": phase(30.0), "other": phase(15.0), "engine": phase(50.0),
        },
    }


class NairRowTest(unittest.TestCase):
    def test_a_warm_row_splits_its_median_into_compiler_and_engine(self):
        row = MERGE.nair_row([{"results": [haxe_record()]}], "deltablue", "hybrid-auto-nair", "x")
        self.assertEqual(row["engine"], "ash-nair")
        self.assertEqual(row["cache"], "warm")
        self.assertEqual(row["engine_ms"], 50.0)
        self.assertEqual(row["compiler_ms"], 230.0)
        self.assertAlmostEqual(row["compiler_ms"] + row["engine_ms"], row["median_ms"], places=2)
        self.assertEqual(row["phases_ms"]["nair lower"], 4.0)

    def test_the_cold_mode_has_its_own_row(self):
        docs = [{"results": [haxe_record(), haxe_record("hybrid-auto-nair-cold", "cold", 700.0)]}]
        cold = MERGE.nair_row(docs, "deltablue", "hybrid-auto-nair-cold", "x")
        warm = MERGE.nair_row(docs, "deltablue", "hybrid-auto-nair", "x")
        self.assertEqual((warm["cache"], warm["median_ms"]), ("warm", 280.0))
        self.assertEqual((cold["cache"], cold["median_ms"]), ("cold", 700.0))

    def test_a_skipped_or_failed_program_has_no_row(self):
        for status in ("SKIP", "FAIL", "INVALID", "TIMEOUT"):
            with self.subTest(status=status):
                docs = [{"results": [haxe_record(status=status)]}]
                self.assertIsNone(MERGE.nair_row(docs, "deltablue", "hybrid-auto-nair", "x"))

    def test_the_engine_part_never_exceeds_the_median(self):
        row = MERGE.nair_row(
            [{"results": [haxe_record(median=40.0)]}], "deltablue", "hybrid-auto-nair", "x"
        )
        self.assertEqual(row["engine_ms"], 40.0)
        self.assertEqual(row["compiler_ms"], 0.0)


class AshRowTest(unittest.TestCase):
    def test_a_haxe_row_is_never_the_ash_row(self):
        docs = [{"results": [haxe_record(), hl_record(status="FAIL")]}]
        row = MERGE.ash_row(docs, "deltablue")
        self.assertEqual(row["status"], "FAIL")
        self.assertEqual(row["mode"], "hybrid-auto")

    def test_a_benchmark_with_only_haxe_rows_has_no_ash_row(self):
        self.assertIsNone(MERGE.ash_row([{"results": [haxe_record()]}], "deltablue"))


class MergeTest(unittest.TestCase):
    def merge(self, partials):
        with tempfile.TemporaryDirectory() as tmp:
            parts = Path(tmp) / "parts"
            parts.mkdir()
            for name, doc in partials.items():
                (parts / name).write_text(json.dumps(doc))
            out = Path(tmp) / "results.json"
            with mock.patch("sys.argv", ["m", "--parts", str(parts), "--out", str(out)]):
                code = MERGE.main()
            return code, json.loads(out.read_text())

    def test_the_rows_of_a_benchmark_run_ash_then_the_haxe_source_rows(self):
        code, doc = self.merge({
            "ash-deltablue.json": {"results": [hl_record()]},
            "ash-nair-deltablue.json": {
                "results": [haxe_record(), haxe_record("hybrid-auto-nair-cold", "cold", 700.0)]
            },
        })
        self.assertEqual(code, 0)
        rows = doc["benchmarks"][0]["rows"]
        self.assertEqual([r["engine"] for r in rows], ["ash", "ash-nair", "ash-nair"])
        self.assertEqual([r.get("cache") for r in rows[1:]], ["warm", "cold"])

    def test_a_sweep_without_the_haxe_lane_publishes_as_before(self):
        code, doc = self.merge({"ash-deltablue.json": {"results": [hl_record()]}})
        self.assertEqual(code, 0)
        self.assertEqual([r["engine"] for r in doc["benchmarks"][0]["rows"]], ["ash"])


if __name__ == "__main__":
    unittest.main()

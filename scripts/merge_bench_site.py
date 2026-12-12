#!/usr/bin/env python3
"""Merge benchmark partials into the JSON the website's benchmark section renders.

Inputs are a directory of per-benchmark partials, the same shape zyntax's
aggregate job consumes: `ash-<bench>.json` files are full `ash_bench.py
--out-json` documents (each holding one benchmark's rows), `hl-<bench>.json`
files come from `hl_bench.py` and carry both HashLink lanes (JIT and HL/C).
Output is one compact `results.json`:

  { schema_version, generated_iso, source, commit, base_commit, branch, hl_version,
    java_version, run_id, run_url,
      -- the sweep that measured every row. A republish for fresh conformance
      -- data carries this file forward verbatim, so these, and generated_iso,
      -- stay the sweep's own: the page shows them so the same numbers under a
      -- later deploy read as the same measurement, not a reproduced one.
    system: {os, arch, cpu_model, cpu_count, runners, runner_count},
      -- cpu_model is null unless every leg ran on the same one; `runners`
      -- lists the distinct models the sweep actually used. Per-benchmark
      -- machines live on each entry's own `system`.
    benchmarks: [ { name, title, group, rows: [
        { engine: "hashlink-jit"|"hashlink-hl2"|"hashlink-c"|"hxjvm",
          label, status, median_ms, min_ms, max_ms, runs },
        { engine: "ash", label, mode, status, median_ms, compile_ms,
          modes: {fast: {median_ms, runs}, slow: {median_ms, runs}} when the
            -- sample split in two (ash_bench.py's split_modes); the median
            -- is then a mix of the two and the page marks the row,
          base: {commit, median_ms, min_ms, max_ms, runs, modes, delta_pct} when
            -- the sweep timed a base build interleaved with this one on the
            -- same runner (ash_bench.py --ash-base); delta_pct is head against
            -- base on like modes when both sides have the same mode shape,
          gc: {collections, pause_total_ms, pause_max_ms, bytes_allocated_mb,
               live_blocks} when the sweep ran with --gc-stats,
          min_ms, max_ms, runs, checksum },
        { engine: "ash-nair", label, mode, cache: "warm"|"cold", status, median_ms,
          min_ms, max_ms, runs, checksum,
            -- one `ash run build.hxml` per sample, so the Haxe compiler is in the time;
            -- engine_ms is what an .hl run of the program also pays, compiler_ms the rest, and
            -- they add up to median_ms; phases_ms holds the median of each of the four phases
          } ] } ] }

The page treats the HashLink JIT row as the 1.00 baseline when present and
falls back to absolute milliseconds when it is not — so a runner without a
working `hl` still publishes, just without ratios. `compile_ms` is the sum of
broker-side tier installs; it overlaps the run on background threads, which
the page's footnote says in as many words.

Usage: scripts/merge_bench_site.py --parts DIR --out website/bench/results.json [--source ci]
"""

from __future__ import annotations

import argparse
import json
import os
import sys
import time
from pathlib import Path

# Beside this file; the same split and the same A/B rule the measuring
# script applies.
from ash_bench import ab_delta, split_modes

# Display order and titles for the published set. Anything else found in the
# partials is appended alphabetically — the page renders whatever is present.
KNOWN = [
    ("fib", "fib(40)"),
    ("fib_calls", "fib(40), real calls"),
    ("binary_trees", "binary trees"),
    ("deltablue", "deltablue"),
    ("mandelbrot", "mandelbrot"),
    ("nbody", "n-body"),
    ("fannkuchredux", "fannkuch-redux"),
    ("spectralnorm", "spectral norm"),
    ("pidigits", "pi digits"),
    ("fasta", "fasta"),
    ("knucleotide", "k-nucleotide"),
    ("regexredux", "regex-redux"),
    ("revcomp", "reverse complement"),
    ("inlined_call", "inlined function"),
    ("method_call", "method call"),
    ("free_call", "free function"),
    ("closure_call", "closure call"),
]
TITLES = dict(KNOWN)
ORDER = {name: i for i, (name, _) in enumerate(KNOWN)}

# The mode published as "Ash". Others in the partial are fallbacks only.
PREFERRED_MODE = "hybrid-auto"


def wall_fields(wall: dict | None, samples: list | None = None) -> dict:
    if not wall:
        return {}
    out = {
        "median_ms": round(wall["median_ms"], 2),
        "min_ms": round(wall["min_ms"], 2),
        "max_ms": round(wall["max_ms"], 2),
        "runs": wall.get("runs"),
    }
    # A sample with two modes publishes both, so the page can say the median
    # is a mix of them rather than a number the engine produced. ash_bench
    # records the split itself; the other lanes only keep their samples, and
    # every engine with a JIT can draw two ways, so split those here.
    modes = wall.get("modes")
    if modes is None and samples and all(isinstance(x, (int, float)) for x in samples):
        modes = split_modes(sorted(samples))
    if modes:
        out["modes"] = {
            side: {"median_ms": round(m["median_ms"], 2), "runs": m["runs"]}
            for side, m in modes.items()
        }
    return out


def ash_row(docs: list[dict], bench: str) -> dict | None:
    """Best ash row for `bench` across every partial: a stale or failed
    partial must never shadow an OK row in another one."""
    rows = [
        r
        for doc in docs
        for r in doc.get("results", [])
        if r.get("benchmark") == bench and r.get("frontend") != "haxe"
    ]
    if not rows:
        return None
    pick = next(
        (r for r in rows if r.get("mode") == PREFERRED_MODE and r.get("status") == "OK"),
        None,
    )
    if pick is None:
        pick = next((r for r in rows if r.get("status") == "OK"), rows[0])
    # `or 0.0`, not a `.get` default: `parse_tier_installs` stores an explicit
    # None for an install line that carried no timing, so the key is present
    # and the default never fires.
    compile_ms = round(
        sum((t.get("compile_ms") or 0.0) for t in pick.get("tier_installs") or []), 2
    )
    checksum = (pick.get("checksum") or {}).get("value")
    row = {
        "engine": "ash",
        "kind": "jit",
        "label": "Ash",
        "mode": pick.get("mode"),
        "status": pick.get("status"),
        "detail": pick.get("detail", ""),
        "compile_ms": compile_ms,
    }
    if checksum:
        row["checksum"] = checksum
    # Collector behaviour, when the sweep asked for it (`--gc-stats`).
    #
    # These come from `run_instrumented`'s separate extra run, never from the
    # timed ones -- the whole point of that run existing is to keep stderr
    # writes out of the number being compared. The consequence is that the
    # pause here is NOT a clean run's pause: that run also carries --jit-log,
    # whose writes shift allocation timing (measured on bench_binary_trees,
    # 75ms instrumented against 49ms clean, 18 collections against 19). Every
    # commit's run carries the same instrumentation, so these are comparable
    # to EACH OTHER across sweeps, which is what makes a collector change
    # visible; they are not comparable to a clean run's numbers.
    #
    # Without this, a GC change is invisible in CI: a 21% local win on
    # bench_binary_trees landed as 7% there with no way to see whether the
    # pause had moved at all.
    gc = pick.get("gc") or {}
    if gc:
        row["gc"] = {
            "collections": gc.get("collections"),
            "pause_total_ms": gc.get("pause_total_ms"),
            "pause_max_ms": gc.get("pause_max_ms"),
            "bytes_allocated_mb": gc.get("bytes_allocated_mb"),
            "live_blocks": gc.get("live_blocks"),
        }
    row.update(wall_fields(pick.get("wall_ms"), pick.get("samples_ms")))
    # The base binary's numbers from the same leg, when the sweep timed one
    # interleaved with the head. This is the one number on the page that is
    # comparable across commits, because both sides ran on one machine at one
    # moment; the delta is on like modes, so a bimodal draw does not move it.
    base = pick.get("base")
    if base and base.get("status") == "OK":
        ab = ab_delta(pick)
        row["base"] = {
            "commit": (base.get("commit") or "")[:12] or None,
            **wall_fields(base.get("wall_ms"), base.get("samples_ms")),
            "delta_pct": round(ab["delta_pct"], 2) if ab else None,
        }
    return row


# The Haxe-source lane: each sample is one `ash run build.hxml`, so the compiler is in the
# time. Warm and cold are separate modes with separate samples, and so separate rows.
NAIR_MODES = [
    ("hybrid-auto-nair", "Ash Haxe, warm"),
    ("hybrid-auto-nair-cold", "Ash Haxe, cold"),
]

# The phases of a Haxe-source sample that the page names, in the order they run.
NAIR_PHASES = ("haxe locate", "haxe compile", "nair lower", "run")


def nair_row(docs: list[dict], bench: str, mode: str, label: str) -> dict | None:
    """The Haxe-source row of `bench` in `mode`, or None when no sweep produced an OK one.

    `engine_ms` is the median of the part of each sample that is not the Haxe compiler: the
    part an .hl run of the same program also pays. `compiler_ms` is the rest of the median.
    The two add up to `median_ms`, so the page can draw them as one bar.
    """
    pick = next(
        (
            r
            for doc in docs
            for r in doc.get("results", [])
            if r.get("benchmark") == bench
            and r.get("mode") == mode
            and r.get("frontend") == "haxe"
            and r.get("status") == "OK"
            and r.get("wall_ms")
        ),
        None,
    )
    if pick is None:
        return None
    row = {
        "engine": "ash-nair",
        "kind": "jit",
        "label": label,
        "mode": mode,
        "cache": pick.get("cache"),
        "status": "OK",
        "detail": pick.get("detail", ""),
    }
    checksum = (pick.get("checksum") or {}).get("value")
    if checksum:
        row["checksum"] = checksum
    row.update(wall_fields(pick.get("wall_ms"), pick.get("samples_ms")))
    phases = pick.get("phases_ms") or {}
    named = {
        p: round(phases[p]["median_ms"], 2)
        for p in NAIR_PHASES
        if isinstance(phases.get(p), dict) and phases[p].get("median_ms") is not None
    }
    engine = phases.get("engine") or {}
    if len(named) == len(NAIR_PHASES) and engine.get("median_ms") is not None:
        row["phases_ms"] = named
        part = min(engine["median_ms"], row["median_ms"])
        row["engine_ms"] = round(part, 2)
        row["compiler_ms"] = round(row["median_ms"] - part, 2)
    return row


HL_LABELS = {
    "hashlink-jit": "HashLink JIT",
    "hashlink-hl2": "HashLink hl2-ir",
    "hashlink-c": "HashLink/C",
    "hxjvm": "Haxe JVM",
    "ash-aot": "Ash AOT",
}

# How each engine got to machine code. The page groups on this, because the
# two are not measured on comparable terms: an ahead-of-time binary has its
# compile behind it before the clock starts, while a JIT is still compiling
# inside the window being timed. Putting `Ash AOT` and `HashLink/C` together,
# and apart from the rest, is what makes the row honest to read.
AOT_ENGINES = {"hashlink-c", "ash-aot"}


def engine_kind(engine: str) -> str:
    return "aot" if engine in AOT_ENGINES else "jit"


def hl_row(doc: dict, bench: str, engine: str) -> dict | None:
    rec = next(
        (
            r
            for r in doc.get("results", [])
            # Early partials had no per-record engine; those were JIT-only.
            if r.get("benchmark") == bench
            and r.get("engine", "hashlink-jit") == engine
        ),
        None,
    )
    if rec is None or rec.get("status") in ("UNAVAILABLE", "SKIP"):
        return None
    row = {
        "engine": engine,
        "label": HL_LABELS[engine],
        "kind": engine_kind(engine),
        "status": rec.get("status"),
        "detail": rec.get("detail", ""),
    }
    if rec.get("aot_build_ms") is not None:
        row["aot_build_ms"] = rec["aot_build_ms"]
    row.update(wall_fields(rec.get("wall_ms"), rec.get("samples_ms")))
    return row


def github_run_url() -> str | None:
    """The Actions page of the run this is executing in, or None outside one."""
    run_id = os.environ.get("GITHUB_RUN_ID")
    repo = os.environ.get("GITHUB_REPOSITORY")
    if not run_id or not repo:
        return None
    server = os.environ.get("GITHUB_SERVER_URL", "https://github.com")
    return f"{server}/{repo}/actions/runs/{run_id}"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--parts", type=Path, required=True)
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--source", default="ci")
    # Defaults come from the GitHub Actions environment of the sweep itself;
    # a local merge has no run to name and leaves both null.
    ap.add_argument("--run-id", default=os.environ.get("GITHUB_RUN_ID"))
    ap.add_argument("--run-url", default=github_run_url())
    args = ap.parse_args()

    ash_docs: list[dict] = []
    hl_docs: list[dict] = []
    for p in sorted(args.parts.glob("*.json")):
        try:
            doc = json.loads(p.read_text())
        except json.JSONDecodeError as e:
            print(f"::warning::skipping unparseable partial {p}: {e}")
            continue
        if doc.get("tool") in ("hl_bench", "aot_bench") or doc.get("engine") == "hashlink-jit":
            hl_docs.append(doc)
        elif "results" in doc:
            ash_docs.append(doc)
        else:
            print(f"::warning::skipping unrecognized partial {p}")

    if not ash_docs:
        print("::error::no ash partials found; nothing to publish")
        return 1

    names: list[str] = []
    for doc in ash_docs:
        for r in doc.get("results", []):
            b = r.get("benchmark")
            if b and b not in names:
                names.append(b)
    names.sort(key=lambda n: (ORDER.get(n, len(ORDER)), n))

    benchmarks = []
    for name in names:
        # Page row order matches the mock: baseline, Ash, then the AOT floor.
        rows = []
        for doc in hl_docs:
            row = hl_row(doc, name, "hashlink-jit")
            if row:
                rows.append(row)
                break
        row = ash_row(ash_docs, name)
        if row:
            rows.append(row)
        for mode, label in NAIR_MODES:
            row = nair_row(ash_docs, name, mode, label)
            if row:
                rows.append(row)
        for doc in hl_docs:
            row = hl_row(doc, name, "hashlink-hl2")
            if row:
                rows.append(row)
                break
        # Not a HashLink engine at all, so it reads as the outside reference
        # rather than part of the family.
        for doc in hl_docs:
            row = hl_row(doc, name, "hxjvm")
            if row:
                rows.append(row)
                break
        # The ahead-of-time pair last and adjacent: both had their compile
        # done before the clock started, so they belong beside each other and
        # not interleaved with engines that are still compiling as they run.
        for engine in ("hashlink-c", "ash-aot"):
            for doc in hl_docs:
                row = hl_row(doc, name, engine)
                if row:
                    rows.append(row)
                    break
        group = next(
            (
                r.get("group")
                for doc in ash_docs
                for r in doc.get("results", [])
                if r.get("benchmark") == name and r.get("group")
            ),
            "misc",
        )
        # The machine THIS benchmark ran on. Every benchmark is its own
        # matrix job on its own runner, so there is no such thing as "the
        # machine of a sweep": measured over the run history, a sweep spans
        # 3.4 distinct CPU models on average. Carrying the identity onto the
        # row it belongs to is what makes a number traceable to the hardware
        # that produced it.
        leg = next(
            (
                d
                for d in ash_docs
                if any(r.get("benchmark") == name for r in d.get("results", []))
            ),
            None,
        )
        leg_sys = (leg or {}).get("system") or {}
        benchmarks.append(
            {
                "name": name,
                "title": TITLES.get(name, name),
                "group": group,
                "rows": rows,
                "system": {
                    "cpu_model": leg_sys.get("cpu_model"),
                    "cpu_count": leg_sys.get("cpu_count"),
                },
            }
        )

    first = ash_docs[0]
    git = first.get("git") or {}
    system = first.get("system") or {}
    # A sweep-wide CPU is only publishable when every leg agrees on one.
    # Before this, the field was `ash_docs[0]`'s -- the alphabetically first
    # partial, i.e. always binary_trees' runner -- and it was stamped on all
    # nine rows: measured over 63 sweeps, the benchmark actually ran on the
    # advertised CPU in 26-41% of cases depending on the row. A reader
    # comparing two sweeps' numbers was being told a machine that produced
    # neither.
    runners = sorted(
        {
            (d.get("system") or {}).get("cpu_model")
            for d in ash_docs
            if (d.get("system") or {}).get("cpu_model")
        }
    )
    homogeneous = len(runners) <= 1
    base_commit = next(
        (((d.get("base") or {}).get("commit") or "")[:12] for d in ash_docs if d.get("base")),
        None,
    )
    hl_version = next((d.get("hl_version") for d in hl_docs if d.get("hl_version")), None)
    hl2_version = next((d.get("hl2_version") for d in hl_docs if d.get("hl2_version")), None)
    java_version = next((d.get("java_version") for d in hl_docs if d.get("java_version")), None)

    out = {
        "schema_version": 1,
        "generated_iso": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "source": args.source,
        "run_id": args.run_id,
        "run_url": args.run_url,
        "commit": (git.get("commit") or "")[:12],
        "base_commit": base_commit or None,
        "branch": git.get("branch"),
        "hl_version": hl_version,
        "hl2_version": hl2_version,
        "java_version": java_version,
        "system": {
            "os": system.get("os"),
            "arch": system.get("arch"),
            "cpu_model": system.get("cpu_model") if homogeneous else None,
            "cpu_count": system.get("cpu_count"),
            "runners": runners,
            "runner_count": len(ash_docs),
        },
        "benchmarks": benchmarks,
    }
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(out, indent=2) + "\n")
    ok_ash = sum(
        1
        for b in benchmarks
        for r in b["rows"]
        if r.get("engine") == "ash" and r.get("status") == "OK"
    )
    ok = sum(1 for b in benchmarks for r in b["rows"] if r.get("status") == "OK")
    print(f"[merge] wrote {args.out}: {len(benchmarks)} benchmarks, {ok} OK rows")
    if ok_ash == 0:
        # Publishing a run where every ash row failed would wipe the previous
        # good page for nothing; fail the aggregate and keep what is deployed.
        print("::error::no OK ash rows; refusing to publish an empty table")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

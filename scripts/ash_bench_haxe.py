"""The `haxe` frontend of ash_bench.py: programs built from Haxe source.

A row in a `frontend = "haxe"` mode times one process, `ash [flags] run build.hxml`.
That process locates the Haxe compiler bundle, compiles the program, lowers the result
to nAIR and runs it. The runner reads the four phases back from `ASH_PROFILE=phases`
so that each sample splits into compiler time and execute time.

Cold and warm are separate modes with separate samples, never one pooled median:

  warm  the compiler bundle is already in the cache, as on every run after the first.
        A private cache holds it for the whole sweep; the sweep fills it once, untimed.
  cold  the cache is empty and every sample starts from the bundle archive, so
        `haxe locate` covers the checksum and the unpack and the compiler runs from files
        it has not run before. The archive is read from disk, not the network.

Neither state controls the operating system's file cache: dropping it takes root.
"""

from __future__ import annotations

import atexit
import hashlib
import os
import pathlib
import re
import shutil
import subprocess
import tempfile

PHASES = ("haxe locate", "haxe compile", "nair lower", "run")

# Child phases of the `main` thread in the profiler's report: two spaces, the label, then
# the total in milliseconds.
PHASE_RE = re.compile(r"^  (" + "|".join(PHASES) + r")\s+(\d+(?:\.\d+)?)\s")
WALL_RE = re.compile(r"^wall (\d+(?:\.\d+)?)ms", re.M)

# What the sample must not inherit from the shell that launched the sweep.
STRIPPED = (
    "ASH_HAXE_HOME",
    "ASH_HAXE_URL",
    "ASH_PROFILE",
    "ASH_PROFILE_OUT",
    "ASH_PROFILE_HZ",
    "ASH_PROFILE_THREADS",
)

PRIME_SOURCE = "class Main {\n\tstatic function main() {}\n}\n"


def parse_phases(report: str) -> dict | None:
    """`{phase: ms, ..., "process": ms}` from a profiler report, or None unless all four
    phases are there."""
    found: dict[str, float] = {}
    in_main = False
    for line in report.splitlines():
        if not line.startswith(" "):
            in_main = line.strip() == "main"
            continue
        m = PHASE_RE.match(line) if in_main else None
        if m:
            found[m.group(1)] = float(m.group(2))
    if any(p not in found for p in PHASES):
        return None
    wall = WALL_RE.search(report)
    if wall:
        found["process"] = float(wall.group(1))
    return found


def lowering_gap(stderr: str) -> str | None:
    """The lowerer's message when it refused the program, else None.

    The lowerer names the construct it has no lowering for instead of guessing, so that
    refusal says the program is outside what nAIR covers today. It is not a crash and not
    a wrong answer, and the runner reports it as a skip with this text.
    """
    for line in stderr.splitlines():
        if line.startswith("Error: lowering:"):
            return line[len("Error: lowering:") :].strip()[:200]
    return None


def phase_summary(sample_phases: list[dict], walls: list[float], summarize) -> dict:
    """Per-phase summaries over the timed samples, plus `other` (process start and exit,
    argument parsing: what the phases do not cover) and `engine`, the whole process minus
    the compiler's two phases. `engine` is what an .hl run of the same program also pays,
    so it is the part that compares against one."""
    series: dict[str, list[float]] = {p: [s[p] for s in sample_phases] for p in PHASES}
    series["other"] = [
        max(0.0, w - sum(s[p] for p in PHASES)) for s, w in zip(sample_phases, walls)
    ]
    series["engine"] = [
        w - s["haxe locate"] - s["haxe compile"] for s, w in zip(sample_phases, walls)
    ]
    return {name: summarize(values) for name, values in series.items()}


class Frontend:
    """The compiler bundle and the scratch space the haxe modes share for one sweep."""

    def __init__(self, bundle: pathlib.Path | None, archive: pathlib.Path | None):
        self.root = pathlib.Path(tempfile.mkdtemp(prefix="ash-bench-haxe-"))
        atexit.register(self.close)
        self.bundle = bundle
        if archive is not None:
            if not archive.is_file() or not pathlib.Path(f"{archive}.sha256").is_file():
                raise SystemExit(
                    f"--haxe-archive {archive}: needs the archive and {archive.name}.sha256 beside it"
                )
            self.archive = archive
        elif bundle is not None:
            if not (bundle / "haxe").exists():
                raise SystemExit(f"--haxe-bundle {bundle}: no `haxe` in it")
            self.archive = self._pack(bundle)
        else:
            raise SystemExit(
                "a haxe mode needs the compiler bundle: pass --haxe-bundle DIR (an unpacked "
                "bundle), --haxe-archive FILE, or set ASH_HAXE_HOME"
            )
        self.url = f"file://{self.archive}"
        self.warm_cache = self.root / "warm-cache"
        self.warm_cache.mkdir()

    def _pack(self, bundle: pathlib.Path) -> pathlib.Path:
        """The bundle as the release asset the CLI downloads, with its checksum file."""
        archive = self.root / "ash-haxe.tar.gz"
        env = {**os.environ, "COPYFILE_DISABLE": "1"}
        done = subprocess.run(
            ["tar", "-czf", str(archive), "-C", str(bundle), "."], env=env, capture_output=True
        )
        if done.returncode != 0:
            raise SystemExit(f"could not pack {bundle}: {done.stderr.decode(errors='replace')}")
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        pathlib.Path(f"{archive}.sha256").write_text(f"{digest}  {archive.name}\n")
        return archive

    def identity(self) -> dict:
        """What the compiler was, for the result file."""
        digest = hashlib.sha256()
        with open(self.archive, "rb") as f:
            for chunk in iter(lambda: f.read(1 << 20), b""):
                digest.update(chunk)
        return {
            "archive": str(self.archive),
            "archive_sha256": digest.hexdigest(),
            "archive_bytes": self.archive.stat().st_size,
        }

    def prepare(self, bench, tests_dir: pathlib.Path) -> None:
        """Write the build file for `bench`, once. Sets `bench.hxml`."""
        classpath = [tests_dir] + [(tests_dir / c).resolve() for c in bench.haxe_classpath]
        lines = [f"-cp {c}" for c in classpath]
        lines += [f"-main {bench.haxe_main}", "-hl out.hl"]
        directory = self.root / "projects" / bench.name
        directory.mkdir(parents=True, exist_ok=True)
        bench.hxml = directory / "build.hxml"
        bench.hxml.write_text("\n".join(lines) + "\n")

    def prime(self, ash: pathlib.Path) -> None:
        """Fill the warm cache for this binary, untimed. The cache path carries the binary's
        version, so each binary the sweep times needs its own."""
        directory = self.root / "prime"
        directory.mkdir(exist_ok=True)
        (directory / "Main.hx").write_text(PRIME_SOURCE)
        hxml = directory / "build.hxml"
        hxml.write_text("-cp .\n-main Main\n-hl out.hl\n")
        env = self._env("warm", dict(os.environ))
        env["ASH_HAXE_URL"] = self.url
        done = subprocess.run(
            [str(ash), "--quiet", "run", str(hxml)], env=env, capture_output=True, timeout=300
        )
        if done.returncode != 0:
            raise SystemExit(
                f"could not fill the compiler cache with {ash}: "
                f"{done.stderr.decode(errors='replace').strip()[-300:]}"
            )

    def _env(self, cache: str, env: dict, scratch: pathlib.Path | None = None) -> dict:
        env = {k: v for k, v in env.items() if k not in STRIPPED}
        if cache == "cold":
            env["XDG_CACHE_HOME"] = str(scratch / "cache")
            env["ASH_HAXE_URL"] = self.url
        else:
            env["XDG_CACHE_HOME"] = str(self.warm_cache)
        return env

    def sample(self, execute, cache: str, cmd, cwd, env: dict, timeout: float):
        """One run through `execute` (the runner's process runner) in the given cache state,
        with the phase report attached as `.phases`."""
        scratch = pathlib.Path(tempfile.mkdtemp(prefix="sample-", dir=self.root))
        report = scratch / "phases.txt"
        env = self._env(cache, env, scratch)
        env["ASH_PROFILE"] = "phases"
        env["ASH_PROFILE_OUT"] = str(report)
        try:
            res = execute(cmd, cwd, env, timeout)
            if res.timed_out or res.returncode != 0 or res.signal is not None:
                return res
            fetched = any((scratch / "cache").rglob(".complete")) if cache == "cold" else None
            if fetched is False:
                res.returncode = None
                res.stderr = "a cold run did not fetch the compiler, so it was not cold"
                return res
            res.phases = parse_phases(report.read_text(errors="replace")) if report.exists() else None
            if res.phases is None:
                res.returncode = None
                res.stderr = "an exit-0 run left no phase report"
            return res
        finally:
            shutil.rmtree(scratch, ignore_errors=True)

    def close(self) -> None:
        shutil.rmtree(self.root, ignore_errors=True)


def print_phases(results: list[dict], fmt_ms) -> None:
    """Where the time of each haxe row goes, in milliseconds."""
    rows = [r for r in results if r.get("phases_ms") and r["status"] == "OK"]
    if not rows:
        return
    by_key = {(r["benchmark"], r["mode"]): r for r in results}
    w_bench = max(9, max(len(r["benchmark"]) for r in rows))
    w_mode = max(4, max(len(r["mode"]) for r in rows))
    header = (
        f"{'BENCHMARK':<{w_bench}}  {'MODE':<{w_mode}}  {'CACHE':<5}  {'LOCATE':>8}  "
        f"{'COMPILE':>8}  {'LOWER':>8}  {'RUN':>9}  {'OTHER':>8}  {'WALL':>9}  "
        f"{'ENGINE':>9}  {'HL':>9}  {'ENG/HL':>7}"
    )
    print()
    print(
        "Haxe rows, medians in ms. LOCATE finds or unpacks the compiler, COMPILE is the "
        "Haxe compiler, LOWER is typed AST to AIR, RUN is the program, OTHER is the rest"
    )
    print(
        "of the process. ENGINE is WALL minus LOCATE and COMPILE. HL is the whole-process "
        "median of the same engine on the .hl file, and ENG/HL divides ENGINE by it."
    )
    print(header)
    print("-" * len(header))
    for r in rows:
        p = r["phases_ms"]
        med = lambda name: p[name]["median_ms"]
        like = by_key.get((r["benchmark"], r.get("like") or ""))
        hl = None
        if like and like["status"] == "OK" and like.get("wall_ms"):
            hl = like["wall_ms"]["median_ms"]
        ratio = f"{med('engine') / hl:.2f}x" if hl else "-"
        print(
            f"{r['benchmark']:<{w_bench}}  {r['mode']:<{w_mode}}  {r['cache']:<5}  "
            f"{fmt_ms(med('haxe locate')):>8}  {fmt_ms(med('haxe compile')):>8}  "
            f"{fmt_ms(med('nair lower')):>8}  {fmt_ms(med('run')):>9}  "
            f"{fmt_ms(med('other')):>8}  {fmt_ms(r['wall_ms']['median_ms']):>9}  "
            f"{fmt_ms(med('engine')):>9}  {fmt_ms(hl):>9}  {ratio:>7}"
        )

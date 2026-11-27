"""Measure the dependency fixture from the release smoke test."""

import hashlib
import json
import os
import re
import statistics
import subprocess
import sys
import time
from pathlib import Path


def main() -> None:
    stock, release_arg, version, *flags = sys.argv[1:]
    release = Path(release_arg)
    candidate = str(release / "ghc")
    deps = Path("deps")
    expected = Path("initial-dependencies").read_bytes()
    check_hit = os.environ.get("GHC_WORKER_TRACE_DEPS") == "1"

    def scan(compiler: str, require_hit: bool) -> int:
        deps.unlink(missing_ok=True)
        started = time.perf_counter_ns()
        proc = subprocess.run([compiler, *flags], stdout=subprocess.DEVNULL, stderr=subprocess.PIPE)
        elapsed = time.perf_counter_ns() - started
        if proc.returncode:
            sys.stderr.buffer.write(proc.stderr)
            raise SystemExit(f"Dependency timing failed for {compiler}")
        if deps.read_bytes() != expected:
            raise SystemExit(f"Dependency timing changed output for {compiler}")
        if require_hit and not re.search(rb"^ghc-worker-deps: hit(?:\s|$)", proc.stderr, re.M):
            sys.stderr.buffer.write(proc.stderr)
            raise SystemExit(f"Expected a warm dependency cache hit for {compiler}")
        return elapsed

    # Warm each invocation path once. The smoke test has populated the worker.
    scan(stock, False)
    scan(candidate, check_hit)
    pairs = []
    for index in range(5):
        order = ["stock", "candidate"] if index % 2 == 0 else ["candidate", "stock"]
        times = {}
        for label in order:
            times[label] = scan(stock if label == "stock" else candidate, check_hit and label == "candidate")
        pairs.append({"order": order, "elapsed_ns": times})

    stock_ns = statistics.median(pair["elapsed_ns"]["stock"] for pair in pairs)
    candidate_ns = statistics.median(pair["elapsed_ns"]["candidate"] for pair in pairs)
    output_hash = hashlib.sha256(expected).hexdigest()
    details = {
        "baseline": stock,
        "version": version,
        "candidate": candidate,
        "argv": flags,
        "warmups_per_path": 1,
        "candidate_cache_hit_verified": check_hit,
        "output_sha256": output_hash,
        "pairs": pairs,
    }
    (release / "performance.json").write_text(json.dumps(details, indent=2) + "\n", encoding="utf-8")

    explanation = (
        "The worker reported a dependency cache hit in each timed candidate invocation. "
        "The candidate reused module summaries and Makefile rows."
        if check_hit
        else "The test repeated candidate invocations on a toolchain that can pass through to stock GHC."
    )
    (release / "PERFORMANCE.md").write_text(
        "# CLI worker release performance\n\n"
        f"Baseline compiler `{stock}` (GHC {version}).\n"
        f"Candidate `{candidate}` uses that compiler.\n\n"
        "The workload runs `ghc -M` on `Smoke` importing `SmokeDep`. "
        "One warm-up per path preceded five alternating pairs. Each sample measures wall time for the complete invocation. "
        "Every dependency file matched stock byte for byte.\n\n"
        f"Median stock time was {stock_ns / 1e6:.3f} ms. "
        f"Median candidate time was {candidate_ns / 1e6:.3f} ms. "
        f"The stock-to-candidate time ratio was {stock_ns / candidate_ns:.2f}×.\n\n"
        f"{explanation} This two-module smoke fixture measures dependency-scan latency. "
        "Its scope excludes compilation, package-level performance and peak memory. "
        "See `performance.json` for individual samples.\n",
        encoding="utf-8",
    )


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""Benchmark idle CPU wakeups, P/E-core time, and direct CPU energy for `fresh`.

Uses macOS `proc_pid_rusage(pid, RUSAGE_INFO_V6)` (no sudo required) to measure
interrupt wakeups, package idle wakeups, P-core vs. E-core CPU time, and
per-process CPU energy (`ri_energy_nj` / `ri_penergy_nj`) while `fresh` sits
completely idle in a pseudo-terminal.

Examples:
    # Measure a single binary (1 workspace isolated):
    python3 scripts/idle_power_bench.py --bin target/release/fresh --isolate-home

    # Compare before/after binaries across 2 concurrent tabs:
    python3 scripts/idle_power_bench.py \\
        --before /path/to/fresh-before \\
        --after target/release/fresh \\
        --tabs 2 --repeats 3 --duration 10
"""

from __future__ import annotations

import argparse
import ctypes
import os
import pty
import select
import statistics
import subprocess
import sys
import tempfile
import time


class _MachTimebaseInfo(ctypes.Structure):
    _fields_ = [("numer", ctypes.c_uint32), ("denom", ctypes.c_uint32)]


def _load_macos_rusage():
    if sys.platform != "darwin":
        sys.exit("idle_power_bench.py requires macOS (proc_pid_rusage RUSAGE_INFO_V6)")
    lib = ctypes.CDLL("/usr/lib/libSystem.B.dylib")
    tb = _MachTimebaseInfo()
    lib.mach_timebase_info(ctypes.byref(tb))
    ns_per_tick = tb.numer / tb.denom

    def read_v6(pid: int) -> dict[str, float]:
        buf = (ctypes.c_uint64 * 60)()
        rc = lib.proc_pid_rusage(pid, 6, ctypes.byref(buf))
        if rc != 0:
            raise OSError(f"proc_pid_rusage(pid={pid}, RUSAGE_INFO_V6) failed with {rc}")
        return {
            "tot_ns": (buf[2] + buf[3]) * ns_per_tick,
            "p_ns": (buf[38] + buf[39]) * ns_per_tick,
            "pkg": float(buf[4]),
            "intr": float(buf[5]),
            "tot_nj": float(buf[42]),
            "p_nj": float(buf[43]),
        }

    return read_v6


def _drain_masters(masters: list[int], until: float, poll_s: float = 0.05) -> None:
    while True:
        rem = until - time.monotonic()
        if rem <= 0:
            return
        rlist, _, _ = select.select(masters, [], [], min(poll_s, rem))
        for fd in rlist:
            try:
                os.read(fd, 65536)
            except OSError:
                pass


def run_benchmark(
    bin_path: str,
    *,
    tabs: int,
    isolate_home: bool,
    duration: float,
    settle: float,
    repeats: int,
    read_v6,
) -> dict[str, float]:
    resolved_bin = os.path.abspath(bin_path)
    runs: list[dict[str, float]] = []
    for _ in range(repeats):
        with tempfile.TemporaryDirectory(prefix="fresh-idle-bench-") as td:
            procs: list[subprocess.Popen] = []
            masters: list[int] = []
            try:
                for i in range(tabs):
                    work = os.path.join(td, f"work{i}")
                    os.makedirs(work)
                    sample_file = os.path.join(work, "hello.rs")
                    with open(sample_file, "w", encoding="utf-8") as fh:
                        fh.write('fn main() { println!("hello"); }\n')

                    env = os.environ.copy()
                    env.pop("FRESH_SESSION", None)
                    if isolate_home:
                        home = os.path.join(td, f"home{i}")
                        os.makedirs(home)
                        env["HOME"] = home
                    env["XDG_CONFIG_HOME"] = os.path.join(td, f"cfg{i}")
                    env["XDG_DATA_HOME"] = os.path.join(td, f"data{i}")
                    env["XDG_STATE_HOME"] = os.path.join(td, f"state{i}")
                    env["TERM"] = "xterm-256color"

                    master, slave = pty.openpty()
                    masters.append(master)
                    try:
                        proc = subprocess.Popen(
                            [resolved_bin, sample_file],
                            stdin=slave,
                            stdout=slave,
                            stderr=slave,
                            cwd=work,
                            env=env,
                            close_fds=True,
                        )
                    finally:
                        os.close(slave)
                    procs.append(proc)

                _drain_masters(masters, time.monotonic() + settle, poll_s=0.05)
                for proc in procs:
                    if proc.poll() is not None:
                        raise RuntimeError(f"fresh (pid={proc.pid}) exited during settle with code {proc.returncode}")
                before = [read_v6(p.pid) for p in procs]
                t0 = time.monotonic()
                _drain_masters(masters, t0 + duration, poll_s=0.1)
                dt = time.monotonic() - t0
                for proc in procs:
                    if proc.poll() is not None:
                        raise RuntimeError(f"fresh (pid={proc.pid}) exited during sampling with code {proc.returncode}")
                after = [read_v6(p.pid) for p in procs]

                intr = sum(after[i]["intr"] - before[i]["intr"] for i in range(tabs))
                pkg = sum(after[i]["pkg"] - before[i]["pkg"] for i in range(tabs))
                tot_ms = sum(after[i]["tot_ns"] - before[i]["tot_ns"] for i in range(tabs)) / 1e6
                p_ms = sum(after[i]["p_ns"] - before[i]["p_ns"] for i in range(tabs)) / 1e6
                e_ms = max(0.0, tot_ms - p_ms)
                tot_mj = sum(after[i]["tot_nj"] - before[i]["tot_nj"] for i in range(tabs)) / 1e6
                p_mj = sum(after[i]["p_nj"] - before[i]["p_nj"] for i in range(tabs)) / 1e6
                e_mj = max(0.0, tot_mj - p_mj)

                runs.append(
                    {
                        "intr": intr,
                        "rate": intr / dt,
                        "pkg": pkg,
                        "tot_ms": tot_ms,
                        "p_ms": p_ms,
                        "e_ms": e_ms,
                        "tot_mw": tot_mj / dt,
                        "p_mw": p_mj / dt,
                        "e_mw": e_mj / dt,
                    }
                )
            finally:
                for proc in procs:
                    proc.terminate()
                    try:
                        proc.wait(timeout=3)
                    except subprocess.TimeoutExpired:
                        proc.kill()
                        proc.wait()
                for fd in masters:
                    os.close(fd)

    return {k: statistics.mean(r[k] for r in runs) for k in runs[0]}


def print_summary(label: str, m: dict[str, float], *, hours: float, battery_wh: float) -> None:
    j = lambda mw: mw / 1000.0 * 3600.0 * hours
    pct = (m["tot_mw"] / 1000.0 * hours) / battery_wh * 100.0
    print(f"=== {label} ===")
    print(f"  Wakeups     : {m['intr']:.0f} ({m['rate']:.0f}/s) | pkg idle: {m['pkg']:.0f}")
    print(f"  CPU time    : {m['tot_ms']:.0f} ms (P-core: {m['p_ms']:.0f} ms, E-core: {m['e_ms']:.0f} ms)")
    print(
        f"  Energy ({hours:g}h) : {j(m['tot_mw']):.0f} J ({m['tot_mw']:.1f} mW, {pct:.2f}% of {battery_wh:g} Wh) "
        f"| P-core: {j(m['p_mw']):.0f} J, E-core: {j(m['e_mw']):.0f} J"
    )


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--bin", help="Single fresh binary to benchmark")
    ap.add_argument("--before", help="Baseline fresh binary for A/B comparison")
    ap.add_argument("--after", help="Patched fresh binary for A/B comparison")
    ap.add_argument("--tabs", type=int, default=1, help="Number of concurrent fresh tabs (default: 1)")
    ap.add_argument("--isolate-home", action="store_true", help="Isolate HOME so saved workspaces are not restored")
    ap.add_argument("--duration", type=float, default=10.0, help="Idle measurement window in seconds (default: 10)")
    ap.add_argument("--settle", type=float, default=3.0, help="Startup settle time in seconds (default: 3)")
    ap.add_argument("--repeats", type=int, default=3, help="Number of runs to average (default: 3)")
    ap.add_argument("--hours", type=float, default=6.0, help="Projection window in hours (default: 6)")
    ap.add_argument("--battery-wh", type=float, default=72.4, help="Laptop battery size in Wh (default: 72.4)")
    args = ap.parse_args()

    read_v6 = _load_macos_rusage()
    kw = dict(
        tabs=args.tabs,
        isolate_home=args.isolate_home,
        duration=args.duration,
        settle=args.settle,
        repeats=args.repeats,
        read_v6=read_v6,
    )

    if args.before and args.after:
        b = run_benchmark(args.before, **kw)
        a = run_benchmark(args.after, **kw)
        print_summary("BEFORE", b, hours=args.hours, battery_wh=args.battery_wh)
        print_summary("AFTER", a, hours=args.hours, battery_wh=args.battery_wh)
        pct_drop = lambda bv, av: (1.0 - av / bv) * 100.0 if bv > 0 else 0.0
        print("=== DELTA ===")
        print(
            f"  Wakeups: -{pct_drop(b['rate'], a['rate']):.0f}% "
            f"| P-core time: -{pct_drop(b['p_ms'], a['p_ms']):.0f}% "
            f"| Direct energy: -{pct_drop(b['tot_mw'], a['tot_mw']):.0f}%"
        )
    elif args.bin:
        m = run_benchmark(args.bin, **kw)
        print_summary(args.bin, m, hours=args.hours, battery_wh=args.battery_wh)
    else:
        ap.error("provide either --bin or both --before and --after")


if __name__ == "__main__":
    main()

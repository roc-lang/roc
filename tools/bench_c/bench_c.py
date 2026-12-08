#!/usr/bin/env python3
"""
Head-to-head benchmark harness comparing Roc (`ReleaseFast` compiler) against
idiomatic C and hand-tuned C across 16 workloads.

What is measured, and how (harness revision 2):

  - Every timed number is the wall time of a whole process. A no-op process
    costs a few milliseconds on its own, so each workload's rounds also time a
    no-op C binary and a no-op Roc binary, and the primary numbers are NET
    times: median(wall) - median(no-op of the same toolchain, same rounds).
    Ratios and geomeans are computed on net times. Raw wall time is kept as a
    secondary table; raw ratios are compressed toward 1.0 by the start cost.
  - Variants are interleaved: each round runs every variant once, and the order
    rotates between rounds. Each cell reports its spread.
  - A ratio whose C net time is below `--min-net-ms` is flagged "too short" and
    excluded from the "measurable only" geomean.
  - Every child runs with a fixed, minimal environment that is recorded in the
    log header, so allocator switches such as `MallocNanoZone` cannot differ
    between runs.
  - The roc binary must report a `release-fast` build of the commit at HEAD,
    with no uncommitted changes under `src/`; otherwise the harness refuses to
    run unless `--allow-stale-compiler` is passed, and the log says so.
  - Outputs are compared for the default input and for a perturbed input (extra
    argv entries change the problem size or seed on both sides). The Agree
    column separates exact agreement from agreement within a float tolerance.

Logs are plain Markdown tables with US Eastern timestamps (no JSON).
"""

from __future__ import annotations

import argparse
import concurrent.futures
import math
import os
import platform
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from datetime import datetime
from zoneinfo import ZoneInfo


HARNESS_REVISION = 2

SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.abspath(os.path.join(SCRIPT_DIR, "..", ".."))
DEFAULT_ROC = os.path.join(REPO_ROOT, "zig-out", "bin", "roc")
LOG_PATH = os.path.join(REPO_ROOT, "docs", "superpowers", "plans", "bench_c_log.md")
ET = ZoneInfo("America/New_York")

FLOAT_WORKLOADS = {"nbody_f64", "matmul_f64"}
FLOAT_REL_TOL = 1e-6

DEFAULT_RUNS = 15
# A net time is median(wall) - median(no-op). The no-op's median moves by a few
# tenths of a millisecond between samples on a quiet machine, so a 5 ms net C
# time keeps that error under roughly 5-10% of the denominator. Ratios with a
# smaller denominator are reported but flagged.
DEFAULT_MIN_NET_MS = 5.0
# Extra argv entries for the perturbed-input agreement run. Each C program adds
# `argc - 1` to its size or seed; the Roc host passes a string of that length.
PERTURB_ARGS = ["x", "x", "x"]

# The complete environment of every timed or verified child process.
TIMED_ENV_BASE = {"LC_ALL": "C", "PATH": "/usr/bin:/bin"}
# Variables the compilers are allowed to inherit (toolchain location and caches only).
BUILD_ENV_ALLOW = ("PATH", "HOME", "TMPDIR", "DEVELOPER_DIR", "SDKROOT", "XDG_CACHE_HOME")

C_FLAGS = {
    "c_idiomatic": ["-O3"],
    "c_tuned": ["-O3", "-march=native", "-flto"],
}

TOO_SHORT_MARK = "†"


def is_allocator_var(name: str) -> bool:
    """Environment variables that can change allocator or loader behaviour."""
    return (
        name.startswith(("Malloc", "DYLD_", "LD_"))
        or "MALLOC" in name.upper()
        or name == "GLIBC_TUNABLES"
    )


def build_env() -> dict[str, str]:
    env = {k: os.environ[k] for k in BUILD_ENV_ALLOW if k in os.environ}
    env["LC_ALL"] = "C"
    return env


def git(repo_root: str, *args: str) -> str | None:
    """Read-only git query. `--no-optional-locks` keeps it from touching the index."""
    try:
        res = subprocess.run(
            ["git", "--no-optional-locks", "-C", repo_root, *args],
            capture_output=True,
            text=True,
        )
    except OSError:
        return None
    if res.returncode != 0:
        return None
    return res.stdout


def inspect_roc(roc_bin: str, repo_root: str) -> dict:
    """Identify the roc binary and list every reason it may not match the source tree."""
    if not os.path.exists(roc_bin):
        print(f"ERROR: Roc binary not found at {roc_bin}", file=sys.stderr)
        sys.exit(2)
    path = os.path.realpath(roc_bin)
    mtime = datetime.fromtimestamp(os.path.getmtime(path), ET).strftime("%Y-%m-%d %H:%M:%S ET")
    version = subprocess.check_output([path, "version"], text=True, env=build_env()).strip()
    if "release-fast" not in version:
        print(
            f"ERROR: Refusing to benchmark non-ReleaseFast compiler: {version}\n"
            f"Build with: zig build roc -Doptimize=ReleaseFast",
            file=sys.stderr,
        )
        sys.exit(2)

    problems: list[str] = []
    m = re.search(r"release-fast-([0-9a-f]{8})$", version)
    commit = m.group(1) if m else None
    head_out = git(repo_root, "rev-parse", "HEAD")
    head = head_out.strip() if head_out else None
    if commit is None:
        problems.append(f"its version string {version!r} does not end in a commit hash, so the commit that built it is unknown")
    if head is None:
        problems.append(f"HEAD of {repo_root} could not be read with git, so the binary cannot be matched to the source tree")
    if commit is not None and head is not None and not head.startswith(commit):
        problems.append(f"it was built from commit {commit}, but HEAD is {head[:8]}")
    if head is not None:
        status = git(repo_root, "status", "--porcelain", "--", "src", "build.zig", "build.zig.zon")
        if status is None:
            problems.append("`git status` failed, so uncommitted compiler changes cannot be ruled out")
        else:
            dirty = [line[3:] for line in status.splitlines() if line.strip()]
            if dirty:
                shown = ", ".join(dirty[:3]) + (f", and {len(dirty) - 3} more" if len(dirty) > 3 else "")
                problems.append(
                    f"the source tree has {len(dirty)} uncommitted path(s) under src/ or build.zig ({shown}), "
                    f"which the binary's commit hash does not reflect"
                )
    return {"path": path, "mtime": mtime, "version": version, "commit": commit, "head": head, "problems": problems}


def detect_supported_opts(roc_bin: str, workdir: str) -> list[str]:
    probe = subprocess.run(
        [roc_bin, "build", "--opt=native", os.path.join(workdir, "__probe_nonexistent__.roc")],
        capture_output=True,
        text=True,
        env=build_env(),
    )
    text = probe.stdout + "\n" + probe.stderr
    if "is not a valid value for the --opt flag" in text:
        # `dev` is not timed by default: it is 10-100x slower than C on these sizes and says
        # nothing about the comparison. Ask for it with `--opts speed,dev`.
        return ["speed"]
    return ["native", "speed"]


def detect_roc_target_name() -> str:
    sys_name = platform.system().lower()
    machine = platform.machine().lower()
    arch = "arm64" if machine in ("arm64", "aarch64") else "x64"
    if sys_name == "darwin":
        return f"{arch}mac"
    if sys_name == "linux":
        return f"{arch}glibc"
    raise RuntimeError(f"Unsupported host platform for bench_c: {sys_name}/{machine}")


def prepare_roc_platform(cc: str, workdir: str) -> str:
    """Build the libc malloc/free Roc platform host into `workdir/roc_platform/`."""
    plat_dir = os.path.join(workdir, "roc_platform")
    target_name = detect_roc_target_name()
    target_dir = os.path.join(plat_dir, "targets", target_name)
    os.makedirs(target_dir, exist_ok=True)
    src_main = os.path.join(SCRIPT_DIR, "roc_platform", "main.roc")
    src_host = os.path.join(SCRIPT_DIR, "roc_platform", "host.c")
    dst_main = os.path.join(plat_dir, "main.roc")
    shutil.copyfile(src_main, dst_main)

    host_obj = os.path.join(target_dir, "host.o")
    host_lib = os.path.join(target_dir, "libhost.a")
    subprocess.run(
        [cc, "-O3", "-std=c11", "-Wall", "-Wextra", "-c", src_host, "-o", host_obj],
        check=True,
        env=build_env(),
    )
    subprocess.run(["ar", "rcs", host_lib, host_obj], check=True, env=build_env())
    os.remove(host_obj)
    return dst_main


def write_roc_noop(workdir: str, plat_main: str) -> str:
    """A Roc app that does nothing: its wall time is the Roc-side process start cost."""
    plat = os.path.relpath(plat_main, workdir)
    path = os.path.join(workdir, "bench_noop.roc")
    with open(path, "w") as f:
        f.write(f'app [run!] {{ pf: platform "{plat}" }}\nrun! : Str => Str\nrun! = |_input| "noop"\n')
    return path


def write_roc_workloads(workdir: str, plat_main: str) -> list[tuple[str, str, str]]:
    """Write the 16 Roc workloads. Every `run!` adds `Str.count_utf8_bytes(input)` (the host
    passes a string of length `argc - 1`) to the same quantity the C sources add `argc - 1` to,
    so no problem size or seed is a compile-time constant on either side."""
    plat = os.path.relpath(plat_main, workdir)

    def emit(filename: str, content: str) -> str:
        path = os.path.join(workdir, filename)
        with open(path, "w") as f:
            f.write(content)
        return path

    workloads: list[tuple[str, str, str]] = []

    workloads.append((
        "collatz_400k",
        "int/branch",
        emit(
            "bench_collatz.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
collatz_steps : U64 -> U64
collatz_steps = |start| {{
\tvar $n = start
\tvar $steps = 0.U64
\twhile $n > 1 {{
\t\tif $n % 2 == 0 {{ $n = $n // 2 }} else {{ $n = 3 * $n + 1 }}
\t\t$steps = $steps + 1
\t}}
\t$steps
}}
run! : Str => Str
run! = |input| {{
\tlimit = 400000.U64 + Str.count_utf8_bytes(input)
\tvar $total = 0.U64
\tvar $i = 1.U64
\twhile $i <= limit {{
\t\t$total = $total + collatz_steps($i)
\t\t$i = $i + 1
\t}}
\t"collatz=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "list_sum_200m",
        "list/loop",
        emit(
            "bench_list_sum.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |input| {{
\tn = 200000.U64 + Str.count_utf8_bytes(input)
\tvar $xs = List.with_capacity(n)
\tvar $i = 0.U64
\twhile $i < n {{
\t\t$xs = List.append($xs, ($i * 7 + 3) % 1024)
\t\t$i = $i + 1
\t}}
\tvar $total = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 1000 {{
\t\tvar $j = 0.U64
\t\tlen = List.len($xs)
\t\twhile $j < len {{
\t\t\tv = match List.get($xs, $j) {{ Ok(x) => x, Err(_) => 0 }}
\t\t\t$total = $total + v
\t\t\t$j = $j + 1
\t\t}}
\t\t$rep = $rep + 1
\t}}
\t"list_sum=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "aoc_parse_960k",
        "str/parse",
        emit(
            "bench_parse.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
is_safe : List(I64) -> Bool
is_safe = |nums| {{
\tlen = List.len(nums)
\tif len < 2 {{ return True }}
\tvar $inc = True
\tvar $dec = True
\tvar $i = 1.U64
\twhile $i < len {{
\t\ta = match List.get(nums, $i - 1) {{ Ok(v) => v, Err(_) => 0 }}
\t\tb = match List.get(nums, $i) {{ Ok(v) => v, Err(_) => 0 }}
\t\tdiff = b - a
\t\tif diff < 1 or diff > 3 {{ $inc = False }}
\t\tif diff > -1 or diff < -3 {{ $dec = False }}
\t\t$i = $i + 1
\t}}
\t$inc or $dec
}}
parse_line : Str -> List(I64)
parse_line = |line| {{
\tparts = Str.split_on(line, " ")
\tvar $out = List.with_capacity(List.len(parts))
\tfor p in parts {{
\t\tmatch I64.from_str(p) {{
\t\t\tOk(n) => {{ $out = List.append($out, n) }}
\t\t\tErr(_) => {{}}
\t\t}}
\t}}
\t$out
}}
sample_input = "7 6 4 2 1\\n1 2 7 8 9\\n9 7 6 2 1\\n1 3 2 4 5\\n8 6 4 4 1\\n1 3 6 7 9\\n10 12 15 17 20\\n50 48 45 44 41"
run! : Str => Str
run! = |input| {{
\treps = 120000.U64 + Str.count_utf8_bytes(input)
\tvar $safe_count = 0.U64
\tvar $rep = 0.U64
\twhile $rep < reps {{
\t\tfor line in Str.split_on(sample_input, "\\n") {{
\t\t\tif is_safe(parse_line(line)) {{ $safe_count = $safe_count + 1 }}
\t\t}}
\t\t$rep = $rep + 1
\t}}
\t"safe=${{$safe_count.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "dict_800k",
        "hash/dict",
        emit(
            "bench_dict.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |input| {{
\tn = 800000.U64 + Str.count_utf8_bytes(input)
\tvar $d = Dict.with_capacity(n)
\tvar $i = 0.U64
\twhile $i < n {{
\t\t$d = Dict.insert($d, $i, $i * 3 + 7)
\t\t$i = $i + 1
\t}}
\tvar $sum = 0.U64
\tvar $j = 0.U64
\twhile $j < n {{
\t\tval = match Dict.get($d, $j) {{ Ok(v) => v, Err(_) => 0 }}
\t\t$sum = $sum + val
\t\t$j = $j + 1
\t}}
\t"dict=${{$sum.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "json_to_str_2m",
        "str/build",
        emit(
            "bench_json.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
Item : {{ id : U64, name : Str, active : Bool, score : U64 }}
run! : Str => Str
run! = |input| {{
\tcount = 500.U64 + Str.count_utf8_bytes(input)
\tvar $items = List.with_capacity(count)
\tvar $i = 0.U64
\twhile $i < count {{
\t\titem : Item
\t\titem = {{ id: $i, name: "item_${{$i.to_str()}}", active: $i % 2 == 0, score: $i * 17 }}
\t\t$items = List.append($items, item)
\t\t$i = $i + 1
\t}}
\tvar $total_bytes = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 4000 {{
\t\tencoded = Json.to_str($items)
\t\t$total_bytes = $total_bytes + Str.count_utf8_bytes(encoded)
\t\t$rep = $rep + 1
\t}}
\t"json=${{$total_bytes.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "sort_2m",
        "sort/cmp",
        emit(
            "bench_sort.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
build_list : U64 -> List(U64)
build_list = |n| {{
\tvar $xs = List.with_capacity(n)
\tvar $state = 123456789.U64
\tvar $i = 0.U64
\twhile $i < n {{
\t\t$state = ($state * 1103515245 + 12345) % 2147483648
\t\t$xs = List.append($xs, $state)
\t\t$i = $i + 1
\t}}
\t$xs
}}
run! : Str => Str
run! = |input| {{
\tn = 2000000.U64 + Str.count_utf8_bytes(input)
\txs = build_list(n)
\tsorted = List.sort_with(xs, |a, b| a.order_relative_to(b))
\tfirst = match List.first(sorted) {{ Ok(v) => v, Err(_) => 0 }}
\tlast = match List.last(sorted) {{ Ok(v) => v, Err(_) => 0 }}
\tlen = List.len(sorted)
\tvar $chk = 0.U64
\tvar $i = 0.U64
\twhile $i < len {{
\t\tv = match List.get(sorted, $i) {{ Ok(x) => x, Err(_) => 0 }}
\t\t$chk = $chk.plus_wrap(v.times_wrap($i + 1))
\t\t$i = $i + 1
\t}}
\t"sort=${{len.to_str()}}:${{first.to_str()}}:${{last.to_str()}}:${{$chk.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "nbody_f64",
        "fp/physics",
        emit(
            "bench_nbody_f64.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
set_f64 : List(F64), U64, F64 -> List(F64)
set_f64 = |xs, i, v| match List.set(xs, i, v) {{ Ok(n) => n, Err(_) => xs }}
get_f64 : List(F64), U64 -> F64
get_f64 = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => 0.0 }}
run! : Str => Str
run! = |input| {{
\tn_extra = Str.count_utf8_bytes(input)
\tpi = 3.141592653589793
\tsolar_mass = 4.0 * pi * pi
\tdays_per_year = 365.24
\tvar $x = [0.0, 4.84143144246472090, 8.34336671824457987, 12.8943695621391310, 15.3796971148509165]
\tvar $y = [0.0, -1.16032004402742839, 4.12479856412430479, -15.1111514016986312, -25.9193146099879641]
\tvar $z = [0.0, -0.103622044471123109, -0.403523417114321381, -0.223307578892655734, 0.179258772950371181]
\tvar $vx = [0.0, 1.66007664274403694e-3 * days_per_year, -2.76742510726862411e-3 * days_per_year, 2.96460137564761618e-3 * days_per_year, 2.68067772490389322e-3 * days_per_year]
\tvar $vy = [0.0, 7.69901118419740425e-3 * days_per_year, 4.99852801234917238e-3 * days_per_year, 2.37847173959480950e-3 * days_per_year, 1.62824170038242295e-3 * days_per_year]
\tvar $vz = [0.0, -6.90460016972063023e-5 * days_per_year, 2.30417297573763929e-5 * days_per_year, -2.96589568540237556e-5 * days_per_year, -9.51592254519715870e-5 * days_per_year]
\tmass = [solar_mass, 9.54791938424326609e-4 * solar_mass, 2.85885980666130812e-4 * solar_mass, 4.36624404335156298e-5 * solar_mass, 5.15138902046611451e-5 * solar_mass]
\tvar $px = 0.0
\tvar $py = 0.0
\tvar $pz = 0.0
\tvar $k = 0.U64
\twhile $k < 5 {{
\t\tm = get_f64(mass, $k)
\t\t$px = $px + get_f64($vx, $k) * m
\t\t$py = $py + get_f64($vy, $k) * m
\t\t$pz = $pz + get_f64($vz, $k) * m
\t\t$k = $k + 1
\t}}
\t$vx = set_f64($vx, 0, -$px / solar_mass)
\t$vy = set_f64($vy, 0, -$py / solar_mass)
\t$vz = set_f64($vz, 0, -$pz / solar_mass)
\tdt = 0.01
\tsteps = 1000000.U64 + n_extra
\tvar $step = 0.U64
\twhile $step < steps {{
\t\tvar $i = 0.U64
\t\twhile $i < 5 {{
\t\t\txi = get_f64($x, $i)
\t\t\tyi = get_f64($y, $i)
\t\t\tzi = get_f64($z, $i)
\t\t\tmi = get_f64(mass, $i)
\t\t\tvar $vxi = get_f64($vx, $i)
\t\t\tvar $vyi = get_f64($vy, $i)
\t\t\tvar $vzi = get_f64($vz, $i)
\t\t\tvar $j = $i + 1
\t\t\twhile $j < 5 {{
\t\t\t\tdx = xi - get_f64($x, $j)
\t\t\t\tdy = yi - get_f64($y, $j)
\t\t\t\tdz = zi - get_f64($z, $j)
\t\t\t\td2 = dx * dx + dy * dy + dz * dz
\t\t\t\tdist = F64.sqrt(d2)
\t\t\t\tmag = dt / (d2 * dist)
\t\t\t\tmj = get_f64(mass, $j)
\t\t\t\t$vxi = $vxi - dx * mj * mag
\t\t\t\t$vyi = $vyi - dy * mj * mag
\t\t\t\t$vzi = $vzi - dz * mj * mag
\t\t\t\t$vx = set_f64($vx, $j, get_f64($vx, $j) + dx * mi * mag)
\t\t\t\t$vy = set_f64($vy, $j, get_f64($vy, $j) + dy * mi * mag)
\t\t\t\t$vz = set_f64($vz, $j, get_f64($vz, $j) + dz * mi * mag)
\t\t\t\t$j = $j + 1
\t\t\t}}
\t\t\t$vx = set_f64($vx, $i, $vxi)
\t\t\t$vy = set_f64($vy, $i, $vyi)
\t\t\t$vz = set_f64($vz, $i, $vzi)
\t\t\t$i = $i + 1
\t\t}}
\t\tvar $u = 0.U64
\t\twhile $u < 5 {{
\t\t\t$x = set_f64($x, $u, get_f64($x, $u) + dt * get_f64($vx, $u))
\t\t\t$y = set_f64($y, $u, get_f64($y, $u) + dt * get_f64($vy, $u))
\t\t\t$z = set_f64($z, $u, get_f64($z, $u) + dt * get_f64($vz, $u))
\t\t\t$u = $u + 1
\t\t}}
\t\t$step = $step + 1
\t}}
\tvar $e = 0.0
\tvar $a = 0.U64
\twhile $a < 5 {{
\t\tvxa = get_f64($vx, $a)
\t\tvya = get_f64($vy, $a)
\t\tvza = get_f64($vz, $a)
\t\tma = get_f64(mass, $a)
\t\t$e = $e + 0.5 * ma * (vxa * vxa + vya * vya + vza * vza)
\t\tvar $b = $a + 1
\t\twhile $b < 5 {{
\t\t\tdx = get_f64($x, $a) - get_f64($x, $b)
\t\t\tdy = get_f64($y, $a) - get_f64($y, $b)
\t\t\tdz = get_f64($z, $a) - get_f64($z, $b)
\t\t\t$e = $e - (ma * get_f64(mass, $b)) / F64.sqrt(dx * dx + dy * dy + dz * dz)
\t\t\t$b = $b + 1
\t\t}}
\t\t$a = $a + 1
\t}}
\tscaled = ($e * 1000000.0)
\t"nbody=${{scaled.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "matmul_f64",
        "fp/linalg",
        emit(
            "bench_matmul_f64.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
get_f64 : List(F64), U64 -> F64
get_f64 = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => 0.0 }}
run! : Str => Str
run! = |input| {{
\tn = 256.U64 + Str.count_utf8_bytes(input)
\tnn = n * n
\tvar $a = List.with_capacity(nn)
\tvar $b = List.with_capacity(nn)
\tvar $idx = 0.U64
\twhile $idx < nn {{
\t\ta_val = (($idx * 3 + 1) % 97).to_f64() * 0.01
\t\tb_val = (($idx * 5 + 7) % 89).to_f64() * 0.01
\t\t$a = List.append($a, a_val)
\t\t$b = List.append($b, b_val)
\t\t$idx = $idx + 1
\t}}
\tvar $bt = List.repeat(0.0, nn)
\tvar $r = 0.U64
\twhile $r < n {{
\t\tvar $c = 0.U64
\t\twhile $c < n {{
\t\t\tv = get_f64($b, $r * n + $c)
\t\t\t$bt = match List.set($bt, $c * n + $r, v) {{ Ok(nx) => nx, Err(_) => $bt }}
\t\t\t$c = $c + 1
\t\t}}
\t\t$r = $r + 1
\t}}
\tvar $checksum = 0.0
\tvar $rep = 0.U64
\twhile $rep < 8 {{
\t\tvar $i = 0.U64
\t\twhile $i < n {{
\t\t\trow_a = $i * n
\t\t\tvar $j = 0.U64
\t\t\twhile $j < n {{
\t\t\t\trow_b = $j * n
\t\t\t\tvar $acc = 0.0
\t\t\t\tvar $k = 0.U64
\t\t\t\twhile $k < n {{
\t\t\t\t\t$acc = $acc + get_f64($a, row_a + $k) * get_f64($bt, row_b + $k)
\t\t\t\t\t$k = $k + 1
\t\t\t\t}}
\t\t\t\t$checksum = $checksum + $acc
\t\t\t\t$j = $j + 1
\t\t\t}}
\t\t\t$i = $i + 1
\t\t}}
\t\t$rep = $rep + 1
\t}}
\t"matmul=${{$checksum.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "dec_finance",
        "dec/i128",
        emit(
            "bench_dec_finance.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |input| {{
\titers = 400000.U64 + Str.count_utf8_bytes(input)
\tvar $balance = 10000.00.Dec
\tvar $fees = 0.00.Dec
\tvar $tax = 0.00.Dec
\trate = 1.000125.Dec
\tfee_rate = 0.00025.Dec
\ttax_rate = 0.15.Dec
\tthreshold = 50000.00.Dec
\tdeposit = 12.345.Dec
\tvar $i = 0.U64
\twhile $i < iters {{
\t\tgrown = $balance * rate + deposit
\t\tfee = grown * fee_rate
\t\tnet = grown - fee
\t\t$fees = $fees + fee
\t\tif net > threshold {{
\t\t\texcess = net - threshold
\t\t\tt = excess * tax_rate
\t\t\t$tax = $tax + t
\t\t\t$balance = threshold + (excess - t) / 2.0.Dec
\t\t}} else {{
\t\t\t$balance = net
\t\t}}
\t\t$i = $i + 1
\t}}
\ttotal = $balance + $fees + $tax
\t"dec=${{total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "binary_trees",
        "adt/arc",
        emit(
            "bench_binary_trees.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
Tree := [Leaf, Node(Tree, U64, Tree)]
make_tree : U64, U64 -> Tree
make_tree = |depth, item| {{
\tif depth == 0 {{
\t\tTree.Leaf
\t}} else {{
\t\tTree.Node(make_tree(depth - 1, item * 2), item, make_tree(depth - 1, item * 2 + 1))
\t}}
}}
check_tree : Tree -> U64
check_tree = |t| {{
\tmatch t {{
\t\tTree.Leaf => 1
\t\tTree.Node(l, v, r) => 1 + (v % 7) + check_tree(l) + check_tree(r)
\t}}
}}
run! : Str => Str
run! = |input| {{
\textra = Str.count_utf8_bytes(input)
\tlong_lived = make_tree(15, 1 + extra)
\tvar $total = 0.U64
\tvar $depth = 4.U64
\twhile $depth <= 14 {{
\t\titers = 1.U64.shl_wrap((18 - $depth).to_u8_wrap())
\t\tvar $k = 0.U64
\t\twhile $k < iters {{
\t\t\tt = make_tree($depth, $k + 1)
\t\t\t$total = $total + check_tree(t)
\t\t\t$k = $k + 1
\t\t}}
\t\t$depth = $depth + 1
\t}}
\t$total = $total + check_tree(long_lived)
\t"trees=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "bytecode_vm",
        "vm/switch",
        emit(
            "bench_bytecode_vm.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
get_i64 : List(I64), U64 -> I64
get_i64 = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => 0 }}
set_i64 : List(I64), U64, I64 -> List(I64)
set_i64 = |xs, i, v| match List.set(xs, i, v) {{ Ok(n) => n, Err(_) => xs }}
run_vm : List(I64), I64 -> I64
run_vm = |code, n_arg| {{
\tvar $stack = List.repeat(0.I64, 64)
\tvar $locals = List.repeat(0.I64, 8)
\t$locals = set_i64($locals, 0, n_arg)
\tvar $sp = 0.U64
\tvar $pc = 0.U64
\tvar $running = True
\twhile $running {{
\t\top = get_i64(code, $pc)
\t\t$pc = $pc + 1
\t\tmatch op {{
\t\t\t0 => {{ $running = False }}
\t\t\t1 => {{
\t\t\t\timm = get_i64(code, $pc)
\t\t\t\t$pc = $pc + 1
\t\t\t\t$stack = set_i64($stack, $sp, imm)
\t\t\t\t$sp = $sp + 1
\t\t\t}}
\t\t\t2 => {{
\t\t\t\tslot = get_i64(code, $pc).to_u64_wrap()
\t\t\t\t$pc = $pc + 1
\t\t\t\t$stack = set_i64($stack, $sp, get_i64($locals, slot))
\t\t\t\t$sp = $sp + 1
\t\t\t}}
\t\t\t3 => {{
\t\t\t\tslot = get_i64(code, $pc).to_u64_wrap()
\t\t\t\t$pc = $pc + 1
\t\t\t\t$sp = $sp - 1
\t\t\t\t$locals = set_i64($locals, slot, get_i64($stack, $sp))
\t\t\t}}
\t\t\t4 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, a + b)
\t\t\t}}
\t\t\t5 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, a - b)
\t\t\t}}
\t\t\t6 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, a * b)
\t\t\t}}
\t\t\t7 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, a % b)
\t\t\t}}
\t\t\t8 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, if a < b {{ 1 }} else {{ 0 }})
\t\t\t}}
\t\t\t9 => {{
\t\t\t\tb = get_i64($stack, $sp - 1)
\t\t\t\ta = get_i64($stack, $sp - 2)
\t\t\t\t$sp = $sp - 1
\t\t\t\t$stack = set_i64($stack, $sp - 1, if a == b {{ 1 }} else {{ 0 }})
\t\t\t}}
\t\t\t10 => {{ $pc = get_i64(code, $pc).to_u64_wrap() }}
\t\t\t11 => {{
\t\t\t\ttarget = get_i64(code, $pc).to_u64_wrap()
\t\t\t\t$pc = $pc + 1
\t\t\t\t$sp = $sp - 1
\t\t\t\tif get_i64($stack, $sp) == 0 {{ $pc = target }}
\t\t\t}}
\t\t\t12 => {{
\t\t\t\tv = get_i64($stack, $sp - 1)
\t\t\t\t$stack = set_i64($stack, $sp, v)
\t\t\t\t$sp = $sp + 1
\t\t\t}}
\t\t\t13 => {{ $sp = $sp - 1 }}
\t\t\t_ => {{ $running = False }}
\t\t}}
\t}}
\tif $sp > 0 {{ get_i64($stack, $sp - 1) }} else {{ 0 }}
}}
run! : Str => Str
run! = |input| {{
\tprog = [
\t\t1, 1, 3, 1,
\t\t1, 0, 3, 2,
\t\t2, 0, 2, 1, 8,
\t\t11, 17,
\t\t10, 44,
\t\t2, 1, 12, 6,
\t\t2, 1, 1, 3, 6, 4,
\t\t1, 997, 7,
\t\t2, 2, 4, 3, 2,
\t\t2, 1, 1, 1, 4, 3, 1,
\t\t10, 8,
\t\t2, 2, 0,
\t]
\tn_iters = 2000000.I64 + Str.count_utf8_bytes(input).to_i64_wrap()
\tres = run_vm(prog, n_iters)
\t"vm=${{res.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "sha256_4mb",
        "crypto/u32",
        emit(
            "bench_sha256_4mb.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
rotr : U32, U8 -> U32
rotr = |x, n| x.shr_zf_wrap(n).bitwise_or(x.shl_wrap(32 - n))
get_u32 : List(U32), U64 -> U32
get_u32 = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => 0 }}
set_u32 : List(U32), U64, U32 -> List(U32)
set_u32 = |xs, i, v| match List.set(xs, i, v) {{ Ok(n) => n, Err(_) => xs }}
run! : Str => Str
run! = |input| {{
\tk_tbl : List(U32)
\tk_tbl = [
\t\t0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
\t\t0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
\t\t0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
\t\t0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
\t\t0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
\t\t0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
\t\t0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
\t\t0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
\t]
\tvar $h0 = 0x6a09e667.U32
\tvar $h1 = 0xbb67ae85.U32
\tvar $h2 = 0x3c6ef372.U32
\tvar $h3 = 0xa54ff53a.U32
\tvar $h4 = 0x510e527f.U32
\tvar $h5 = 0x9b05688c.U32
\tvar $h6 = 0x1f83d9ab.U32
\tvar $h7 = 0x5be0cd19.U32
\tvar $w = List.repeat(0.U32, 64)
\tblocks = 65536.U64 + Str.count_utf8_bytes(input)
\tvar $blk = 0.U64
\twhile $blk < blocks {{
\t\tvar $i = 0.U64
\t\twhile $i < 16 {{
\t\t\tword = ($blk.to_u32_wrap().times_wrap(2654435761)).plus_wrap($i.to_u32_wrap().times_wrap(40503))
\t\t\t$w = set_u32($w, $i, word)
\t\t\t$i = $i + 1
\t\t}}
\t\twhile $i < 64 {{
\t\t\tw15 = get_u32($w, $i - 15)
\t\t\ts0 = rotr(w15, 7).bitwise_xor(rotr(w15, 18)).bitwise_xor(w15.shr_zf_wrap(3))
\t\t\tw2 = get_u32($w, $i - 2)
\t\t\ts1 = rotr(w2, 17).bitwise_xor(rotr(w2, 19)).bitwise_xor(w2.shr_zf_wrap(10))
\t\t\tval = get_u32($w, $i - 16).plus_wrap(s0).plus_wrap(get_u32($w, $i - 7)).plus_wrap(s1)
\t\t\t$w = set_u32($w, $i, val)
\t\t\t$i = $i + 1
\t\t}}
\t\tvar $a = $h0
\t\tvar $b = $h1
\t\tvar $c = $h2
\t\tvar $d = $h3
\t\tvar $e = $h4
\t\tvar $f = $h5
\t\tvar $g = $h6
\t\tvar $h = $h7
\t\tvar $r = 0.U64
\t\twhile $r < 64 {{
\t\t\ts1 = rotr($e, 6).bitwise_xor(rotr($e, 11)).bitwise_xor(rotr($e, 25))
\t\t\tnot_e = $e.bitwise_xor(0xffffffff)
\t\t\tch = $e.bitwise_and($f).bitwise_xor(not_e.bitwise_and($g))
\t\t\ttemp1 = $h.plus_wrap(s1).plus_wrap(ch).plus_wrap(get_u32(k_tbl, $r)).plus_wrap(get_u32($w, $r))
\t\t\ts0 = rotr($a, 2).bitwise_xor(rotr($a, 13)).bitwise_xor(rotr($a, 22))
\t\t\tmaj = $a.bitwise_and($b).bitwise_xor($a.bitwise_and($c)).bitwise_xor($b.bitwise_and($c))
\t\t\ttemp2 = s0.plus_wrap(maj)
\t\t\t$h = $g
\t\t\t$g = $f
\t\t\t$f = $e
\t\t\t$e = $d.plus_wrap(temp1)
\t\t\t$d = $c
\t\t\t$c = $b
\t\t\t$b = $a
\t\t\t$a = temp1.plus_wrap(temp2)
\t\t\t$r = $r + 1
\t\t}}
\t\t$h0 = $h0.plus_wrap($a)
\t\t$h1 = $h1.plus_wrap($b)
\t\t$h2 = $h2.plus_wrap($c)
\t\t$h3 = $h3.plus_wrap($d)
\t\t$h4 = $h4.plus_wrap($e)
\t\t$h5 = $h5.plus_wrap($f)
\t\t$h6 = $h6.plus_wrap($g)
\t\t$h7 = $h7.plus_wrap($h)
\t\t$blk = $blk + 1
\t}}
\t"sha256=${{$h0.to_str()}}:${{$h7.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "json_parse_100k",
        "parse/fsm",
        emit(
            "bench_json_parse.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
get_u8 : List(U8), U64 -> U8
get_u8 = |bs, i| match List.get(bs, i) {{ Ok(v) => v, Err(_) => 0 }}
skip_ws : List(U8), U64, U64 -> U64
skip_ws = |bs, pos0, len| {{
\tvar $p = pos0
\twhile $p < len {{
\t\tc = get_u8(bs, $p)
\t\tif c == 32 or c == 9 or c == 10 or c == 13 {{
\t\t\t$p = $p + 1
\t\t}} else {{
\t\t\tbreak
\t\t}}
\t}}
\t$p
}}
scan_string : List(U8), U64, U64 -> {{ next : U64, hash : U64 }}
scan_string = |bs, pos0, len| {{
\tvar $p = pos0 + 1
\tvar $h = 1469598103934665603.U64
\twhile $p < len {{
\t\tc = get_u8(bs, $p)
\t\tif c == 34 {{
\t\t\t$p = $p + 1
\t\t\tbreak
\t\t}} else if c == 92 {{
\t\t\t$p = $p + 2
\t\t\t$h = $h.bitwise_xor(92).times_wrap(1099511628211)
\t\t}} else {{
\t\t\t$h = $h.bitwise_xor(c.to_u64()).times_wrap(1099511628211)
\t\t\t$p = $p + 1
\t\t}}
\t}}
\t{{ next: $p, hash: $h }}
}}
scan_int : List(U8), U64, U64 -> {{ next : U64, val : I64 }}
scan_int = |bs, pos0, len| {{
\tvar $p = pos0
\tvar $neg = False
\tif $p < len and get_u8(bs, $p) == 45 {{
\t\t$neg = True
\t\t$p = $p + 1
\t}}
\tvar $acc = 0.I64
\twhile $p < len {{
\t\tc = get_u8(bs, $p)
\t\tif c >= 48 and c <= 57 {{
\t\t\t$acc = $acc * 10 + (c - 48).to_i64()
\t\t\t$p = $p + 1
\t\t}} else {{
\t\t\tbreak
\t\t}}
\t}}
\t{{ next: $p, val: if $neg {{ -$acc }} else {{ $acc }} }}
}}
parse_stream : List(U8) -> U64
parse_stream = |bs| {{
\tlen = List.len(bs)
\tvar $p = 0.U64
\tvar $acc = 0.U64
\tvar $tokens = 0.U64
\twhile $p < len {{
\t\t$p = skip_ws(bs, $p, len)
\t\tif $p >= len {{ break }}
\t\tc = get_u8(bs, $p)
\t\tif c == 34 {{
\t\t\tr = scan_string(bs, $p, len)
\t\t\t$p = r.next
\t\t\t$acc = $acc.plus_wrap(r.hash)
\t\t\t$tokens = $tokens + 1
\t\t}} else if c == 45 or (c >= 48 and c <= 57) {{
\t\t\tr = scan_int(bs, $p, len)
\t\t\t$p = r.next
\t\t\t$acc = $acc.plus_wrap(r.val.to_u64_wrap())
\t\t\t$tokens = $tokens + 1
\t\t}} else if c == 116 {{
\t\t\t$p = $p + 4
\t\t\t$acc = $acc.plus_wrap(1)
\t\t\t$tokens = $tokens + 1
\t\t}} else if c == 102 {{
\t\t\t$p = $p + 5
\t\t\t$tokens = $tokens + 1
\t\t}} else if c == 110 {{
\t\t\t$p = $p + 4
\t\t\t$tokens = $tokens + 1
\t\t}} else {{
\t\t\t$p = $p + 1
\t\t}}
\t}}
\t$acc.plus_wrap($tokens)
}}
run! : Str => Str
run! = |input| {{
\tbase = Str.to_utf8("[{{\\"id\\":1042,\\"name\\":\\"alpha\\\\\\"beta\\",\\"score\\":-98765,\\"active\\":true,\\"tags\\":[1,2,300,-42,null]}},{{\\"id\\":2084,\\"name\\":\\"gamma_delta\\",\\"score\\":123456,\\"active\\":false,\\"tags\\":[10,20,30,40,50]}}]")
\tn_extra = Str.count_utf8_bytes(input)
\tvar $buf = List.with_capacity(List.len(base) * 160 + 8)
\tvar $c = 0.U64
\twhile $c < 160 + n_extra {{
\t\tvar $k = 0.U64
\t\twhile $k < List.len(base) {{
\t\t\t$buf = List.append($buf, get_u8(base, $k))
\t\t\t$k = $k + 1
\t\t}}
\t\t$c = $c + 1
\t}}
\tvar $total = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 625 {{
\t\t$total = $total.plus_wrap(parse_stream($buf))
\t\t$rep = $rep + 1
\t}}
\t"jparse=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "closure_pipe",
        "hof/closure",
        emit(
            "bench_closure_pipe.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
Rec : {{ key : U64, val : I64, tag : U8 }}
apply_pipeline : List(Rec), U64, I64, (Rec -> I64) -> I64
apply_pipeline = |xs, stride, bias, weight_fn| {{
\tfiltered = List.keep_if(xs, |r| (r.key % stride) != 0 and r.val > bias)
\tmapped = List.map(filtered, |r| weight_fn(r) + bias)
\tList.fold(mapped, 0.I64, |acc, v| acc + v)
}}
run! : Str => Str
run! = |input| {{
\tn = 800000.U64 + Str.count_utf8_bytes(input)
\tvar $xs = List.with_capacity(n)
\tvar $i = 0.U64
\twhile $i < n {{
\t\trec : Rec
\t\trec = {{ key: $i, val: (($i * 37 + 11) % 1000).to_i64_wrap() - 400, tag: ($i % 5).to_u8_wrap() }}
\t\t$xs = List.append($xs, rec)
\t\t$i = $i + 1
\t}}
\tvar $total = 0.I64
\tvar $round = 1.U64
\twhile $round <= 25 {{
\t\tscale = ($round * 3 + 1).to_i64_wrap()
\t\toff = ($round * 17).to_i64_wrap() - 100
\t\t$total = $total + apply_pipeline($xs, ($round % 5) + 2, off, |r| r.val * scale + r.tag.to_i64() * 7)
\t\t$round = $round + 1
\t}}
\t"pipe=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "sieve_2m",
        "arr/strided",
        emit(
            "bench_sieve_2m.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |input| {{
\tlimit = 2000000.U64 + Str.count_utf8_bytes(input)
\tvar $grand = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 8 {{
\t\tvar $is_prime = List.repeat(1.U8, limit + 1)
\t\tvar $p = 2.U64
\t\twhile $p * $p <= limit {{
\t\t\tflag = match List.get($is_prime, $p) {{ Ok(v) => v, Err(_) => 0 }}
\t\t\tif flag == 1 {{
\t\t\t\tvar $m = $p * $p
\t\t\t\twhile $m <= limit {{
\t\t\t\t\t$is_prime = match List.set($is_prime, $m, 0.U8) {{ Ok(nx) => nx, Err(_) => $is_prime }}
\t\t\t\t\t$m = $m + $p
\t\t\t\t}}
\t\t\t}}
\t\t\t$p = $p + 1
\t\t}}
\t\tvar $count = 0.U64
\t\tvar $i = 2.U64
\t\twhile $i <= limit {{
\t\t\tv = match List.get($is_prime, $i) {{ Ok(b) => b, Err(_) => 0 }}
\t\t\tif v == 1 {{ $count = $count + 1 }}
\t\t\t$i = $i + 1
\t\t}}
\t\t$grand = $grand + $count
\t\t$rep = $rep + 1
\t}}
\t"sieve=${{$grand.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "dijkstra_512",
        "graph/heap",
        emit(
            "bench_dijkstra_512.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
HeapEntry : {{ dist : U64, node : U64 }}
get_u64 : List(U64), U64 -> U64
get_u64 = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => 0 }}
set_u64 : List(U64), U64, U64 -> List(U64)
set_u64 = |xs, i, v| match List.set(xs, i, v) {{ Ok(n) => n, Err(_) => xs }}
get_entry : List(HeapEntry), U64 -> HeapEntry
get_entry = |xs, i| match List.get(xs, i) {{ Ok(v) => v, Err(_) => {{ dist: 0, node: 0 }} }}
set_entry : List(HeapEntry), U64, HeapEntry -> List(HeapEntry)
set_entry = |xs, i, v| match List.set(xs, i, v) {{ Ok(n) => n, Err(_) => xs }}
dijkstra : U64, U64, List(U64), List(U64), U64 -> U64
dijkstra = |n, deg, adj_to, adj_w, src| {{
\tinf = 1000000000000.U64
\tvar $dist = List.repeat(inf, n)
\t$dist = set_u64($dist, src, 0)
\tvar $heap = List.repeat({{ dist: 0.U64, node: 0.U64 }}, n * deg + 4)
\t$heap = set_entry($heap, 0, {{ dist: 0, node: src }})
\tvar $hsize = 1.U64
\twhile $hsize > 0 {{
\t\ttop = get_entry($heap, 0)
\t\t$hsize = $hsize - 1
\t\tif $hsize > 0 {{
\t\t\tlast = get_entry($heap, $hsize)
\t\t\t$heap = set_entry($heap, 0, last)
\t\t\tvar $pos = 0.U64
\t\t\twhile True {{
\t\t\t\tl = $pos * 2 + 1
\t\t\t\tif l >= $hsize {{ break }}
\t\t\t\tr = l + 1
\t\t\t\tsmallest = if r < $hsize and get_entry($heap, r).dist < get_entry($heap, l).dist {{ r }} else {{ l }}
\t\t\t\tcur = get_entry($heap, $pos)
\t\t\t\tchild = get_entry($heap, smallest)
\t\t\t\tif child.dist < cur.dist {{
\t\t\t\t\t$heap = set_entry($heap, $pos, child)
\t\t\t\t\t$heap = set_entry($heap, smallest, cur)
\t\t\t\t\t$pos = smallest
\t\t\t\t}} else {{
\t\t\t\t\tbreak
\t\t\t\t}}
\t\t\t}}
\t\t}}
\t\tu = top.node
\t\tdu = top.dist
\t\tif du <= get_u64($dist, u) {{
\t\t\tbase = u * deg
\t\t\tvar $e = 0.U64
\t\t\twhile $e < deg {{
\t\t\t\tv = get_u64(adj_to, base + $e)
\t\t\t\tnd = du + get_u64(adj_w, base + $e)
\t\t\t\tif nd < get_u64($dist, v) {{
\t\t\t\t\t$dist = set_u64($dist, v, nd)
\t\t\t\t\tvar $p = $hsize
\t\t\t\t\t$heap = set_entry($heap, $p, {{ dist: nd, node: v }})
\t\t\t\t\t$hsize = $hsize + 1
\t\t\t\t\twhile $p > 0 {{
\t\t\t\t\t\tpar = ($p - 1) // 2
\t\t\t\t\t\tpe = get_entry($heap, par)
\t\t\t\t\t\tce = get_entry($heap, $p)
\t\t\t\t\t\tif ce.dist < pe.dist {{
\t\t\t\t\t\t\t$heap = set_entry($heap, par, ce)
\t\t\t\t\t\t\t$heap = set_entry($heap, $p, pe)
\t\t\t\t\t\t\t$p = par
\t\t\t\t\t\t}} else {{
\t\t\t\t\t\t\tbreak
\t\t\t\t\t\t}}
\t\t\t\t\t}}
\t\t\t\t}}
\t\t\t\t$e = $e + 1
\t\t\t}}
\t\t}}
\t}}
\tvar $sum = 0.U64
\tvar $i = 0.U64
\twhile $i < n {{
\t\td = get_u64($dist, $i)
\t\tif d < inf {{ $sum = $sum + d }}
\t\t$i = $i + 1
\t}}
\t$sum
}}
run! : Str => Str
run! = |input| {{
\tn = 512.U64
\tdeg = 8.U64
\tvar $adj_to = List.with_capacity(n * deg)
\tvar $adj_w = List.with_capacity(n * deg)
\tvar $state = 987654321.U64 + Str.count_utf8_bytes(input)
\tvar $i = 0.U64
\twhile $i < n * deg {{
\t\t$state = ($state * 1103515245 + 12345) % 2147483648
\t\tto = $state % n
\t\t$state = ($state * 1103515245 + 12345) % 2147483648
\t\tw = ($state % 100) + 1
\t\t$adj_to = List.append($adj_to, to)
\t\t$adj_w = List.append($adj_w, w)
\t\t$i = $i + 1
\t}}
\tvar $total = 0.U64
\tvar $s = 0.U64
\twhile $s < 3000 {{
\t\t$total = $total + dijkstra(n, deg, $adj_to, $adj_w, ($s * 13) % n)
\t\t$s = $s + 1
\t}}
\t"dijkstra=${{$total.to_str()}}"
}}
''',
        ),
    ))

    return workloads


def compare_outputs(name: str, a: str, b: str) -> tuple[str, float]:
    """Return ("exact" | "tol" | "diff", relative difference)."""
    sa = a.strip()
    sb = b.strip()
    if sa == sb:
        return "exact", 0.0
    if name in FLOAT_WORKLOADS and "=" in sa and "=" in sb:
        ka, va = sa.split("=", 1)
        kb, vb = sb.split("=", 1)
        if ka == kb:
            try:
                fa = float(va)
                fb = float(vb)
            except ValueError:
                return "diff", math.inf
            denom = max(abs(fa), abs(fb), 1.0)
            rel = abs(fa - fb) / denom
            if rel < FLOAT_REL_TOL:
                return "tol", rel
    return "diff", math.inf


def geomean(vals: list[float]) -> float | None:
    pos = [v for v in vals if v > 0.0]
    if not pos:
        return None
    return math.exp(sum(math.log(v) for v in pos) / len(pos))


def build_c(cc: str, workdir: str, name: str, variant: str) -> tuple[str, str, float, int, str, str]:
    src = os.path.join(SCRIPT_DIR, variant, f"{name}.c")
    out_bin = os.path.join(workdir, f"{name}_{variant}")
    cmd = [cc, "-std=c11", "-Wall", "-Wextra", *C_FLAGS[variant], src, "-o", out_bin, "-lm"]
    t0 = time.perf_counter()
    res = subprocess.run(cmd, capture_output=True, text=True, env=build_env())
    ms = (time.perf_counter() - t0) * 1000.0
    return name, variant, ms, res.returncode, res.stderr, out_bin


def build_roc(roc_bin: str, workdir: str, name: str, opt: str, path: str) -> tuple[str, str, float, int, str, str]:
    tag = f"roc_{opt}"
    out_bin = os.path.join(workdir, f"{name}_{tag}")
    t0 = time.perf_counter()
    res = subprocess.run(
        [roc_bin, "build", "--no-cache", f"--opt={opt}", f"--output={out_bin}", path],
        capture_output=True,
        text=True,
        env=build_env(),
    )
    ms = (time.perf_counter() - t0) * 1000.0
    return name, tag, ms, res.returncode, res.stderr, out_bin


def build_c_noop(cc: str, workdir: str) -> str:
    src = os.path.join(workdir, "__noop__.c")
    out = os.path.join(workdir, "__noop__")
    with open(src, "w") as f:
        f.write("int main(void) { return 0; }\n")
    subprocess.run([cc, "-O3", src, "-o", out], check=True, env=build_env())
    return out


def clang_target_cpu(cc: str, flags: list[str], workdir: str) -> str | None:
    """The -target-cpu the driver passes to the compiler for these flags, if it says."""
    src = os.path.join(workdir, "__noop__.c")
    try:
        res = subprocess.run([cc, *flags, "-###", "-c", src], capture_output=True, text=True, env=build_env())
    except OSError:
        return None
    m = re.search(r'"-target-cpu" "([^"]+)"', res.stdout + res.stderr)
    return m.group(1) if m else None


def run_captured(bin_path: str, extra_args: list[str], env: dict[str, str]) -> subprocess.CompletedProcess:
    return subprocess.run([bin_path, *extra_args], capture_output=True, text=True, env=env)


def spawn_timed(bin_path: str, env: dict[str, str]) -> float:
    """Wall milliseconds for one run of `bin_path` with stdout/stderr discarded."""
    actions = [
        (os.POSIX_SPAWN_OPEN, 1, os.devnull, os.O_WRONLY, 0),
        (os.POSIX_SPAWN_OPEN, 2, os.devnull, os.O_WRONLY, 0),
    ]
    t0 = time.perf_counter()
    pid = os.posix_spawn(bin_path, [bin_path], env, file_actions=actions)
    _, status = os.waitpid(pid, 0)
    ms = (time.perf_counter() - t0) * 1000.0
    rc = os.waitstatus_to_exitcode(status)
    if rc != 0:
        raise RuntimeError(f"{bin_path} exited with status {rc} during a timed run")
    return ms


def measure_interleaved(bins: dict[str, str], runs: int, env: dict[str, str]) -> dict[str, list[float]]:
    """Time every binary once per round; rotate the order each round so no variant
    always runs first or always follows the same neighbour."""
    labels = list(bins)
    samples: dict[str, list[float]] = {label: [] for label in labels}
    for r in range(runs):
        k = r % len(labels)
        for label in labels[k:] + labels[:k]:
            samples[label].append(spawn_timed(bins[label], env))
    return samples


class Stat:
    def __init__(self, samples: list[float]):
        self.n = len(samples)
        self.min = min(samples)
        self.max = max(samples)
        self.med = statistics.median(samples)
        self.mad = statistics.median([abs(s - self.med) for s in samples])

    def wall(self) -> str:
        return f"{self.min:.2f} / {self.med:.2f} / {self.max:.2f}"


class Net:
    """median(wall) - median(floor), with the two MADs added as the spread."""

    def __init__(self, wall: Stat, floor: Stat):
        self.ms = wall.med - floor.med
        self.err = wall.mad + floor.mad

    def cell(self, too_short: bool = False) -> str:
        mark = f" {TOO_SHORT_MARK}" if too_short else ""
        if self.ms <= 0.0:
            return f"{self.ms:.2f}{mark}"
        return f"{self.ms:.2f} ±{100.0 * self.err / self.ms:.0f}%{mark}"


def ratio_cell(num: float, den: float, too_short: bool) -> tuple[str, float | None]:
    mark = f" {TOO_SHORT_MARK}" if too_short else ""
    if num <= 0.0 or den <= 0.0:
        return f"n/a{mark}", None
    r = num / den
    return f"{r:.2f}x{mark}", r


def fmt_gm(v: float | None) -> str:
    return "n/a" if v is None else f"{v:.2f}x"


def md_row(cells: list[str]) -> str:
    return "| " + " | ".join(cells) + " |\n"


def md_sep(n_left: int, n_total: int) -> str:
    return "|" + "|".join(["---"] * n_left + ["---:"] * (n_total - n_left)) + "|\n"


def main() -> int:
    default_jobs = min(8, os.cpu_count() or 4)
    ap = argparse.ArgumentParser(description="Head-to-head Roc vs idiomatic C vs hand-tuned C benchmark harness")
    ap.add_argument("--roc", default=DEFAULT_ROC, help="Path to ReleaseFast roc compiler binary")
    ap.add_argument("--cc", default="clang", help="C compiler to use (default: clang)")
    ap.add_argument("--c-only", action="store_true", help="Benchmark C targets only (skip Roc)")
    ap.add_argument(
        "--opts",
        default="auto",
        help="Comma-separated Roc --opt levels; the first is the primary (default: auto = native,speed if --opt=native exists, else speed)",
    )
    ap.add_argument("--runs", type=int, default=DEFAULT_RUNS, help=f"Interleaved timed rounds per workload (default: {DEFAULT_RUNS})")
    ap.add_argument(
        "--min-net-ms",
        type=float,
        default=DEFAULT_MIN_NET_MS,
        help=f"A ratio whose C net time is below this is flagged too short (default: {DEFAULT_MIN_NET_MS})",
    )
    ap.add_argument("--filter", default="", help="Only run workloads matching this substring")
    ap.add_argument("--phase", default="baseline", help="Phase label for the log entry")
    ap.add_argument("-j", "--jobs", type=int, default=default_jobs, help="Parallel build workers")
    ap.add_argument("--no-log", action="store_true", help="Do not append to the log file")
    ap.add_argument("--log-path", default=LOG_PATH, help="Markdown log to append to")
    ap.add_argument("--repo-root", default=REPO_ROOT, help="Source tree the roc binary must match (default: this checkout)")
    ap.add_argument(
        "--allow-stale-compiler",
        action="store_true",
        help="Benchmark even if the roc binary's commit differs from HEAD or src/ has uncommitted changes (recorded in the log)",
    )
    ap.add_argument(
        "--child-env",
        action="append",
        default=[],
        metavar="KEY=VALUE",
        help="Add a variable to the fixed environment of every timed child (recorded in the log); repeatable",
    )
    args = ap.parse_args()
    if args.runs < 3:
        print("ERROR: --runs must be at least 3", file=sys.stderr)
        return 2

    timed_env = dict(TIMED_ENV_BASE)
    for item in args.child_env:
        if "=" not in item:
            print(f"ERROR: --child-env expects KEY=VALUE, got {item!r}", file=sys.stderr)
            return 2
        k, v = item.split("=", 1)
        timed_env[k] = v
    dropped_alloc = sorted(f"{k}={v}" for k, v in os.environ.items() if is_allocator_var(k) and k not in timed_env)
    child_alloc = sorted(f"{k}={v}" for k, v in timed_env.items() if is_allocator_var(k))

    cc_ver = subprocess.check_output([args.cc, "--version"], text=True, env=build_env()).splitlines()[0].strip()
    roc_info: dict | None = None
    roc_opts: list[str] = []

    if not args.c_only:
        roc_info = inspect_roc(args.roc, args.repo_root)
        if roc_info["problems"] and not args.allow_stale_compiler:
            print("ERROR: refusing to benchmark: the roc binary may not correspond to the current source tree.", file=sys.stderr)
            print(f"  roc binary: {roc_info['path']} (modified {roc_info['mtime']}, reports {roc_info['version']!r})", file=sys.stderr)
            for p in roc_info["problems"]:
                print(f"  - {p}", file=sys.stderr)
            print(
                "Rebuild it (zig build roc -Doptimize=ReleaseFast) from a clean tree, or pass "
                "--allow-stale-compiler to benchmark it anyway; the mismatch is then written into the log header.",
                file=sys.stderr,
            )
            return 2

    with tempfile.TemporaryDirectory(prefix="roc_bench_c_") as workdir:
        plat_main = os.path.join(SCRIPT_DIR, "roc_platform", "main.roc")
        roc_noop_src = None
        if roc_info is not None:
            plat_main = prepare_roc_platform(args.cc, workdir)
            roc_noop_src = write_roc_noop(workdir, plat_main)
            if args.opts == "auto":
                roc_opts = detect_supported_opts(roc_info["path"], workdir)
            else:
                roc_opts = [o.strip() for o in args.opts.split(",") if o.strip()]
            if not roc_opts:
                print("ERROR: --opts selected no Roc optimization level", file=sys.stderr)
                return 2

        workloads = write_roc_workloads(workdir, plat_main)
        if args.filter:
            workloads = [w for w in workloads if args.filter in w[0] or args.filter in w[1]]
        if not workloads:
            print(f"ERROR: no workloads match filter {args.filter!r}", file=sys.stderr)
            return 2

        ts_et = datetime.now(ET).strftime("%Y-%m-%d %H:%M:%S ET")
        try:
            load = "%.2f %.2f %.2f" % os.getloadavg()
        except OSError:
            load = "unknown"
        c_noop = build_c_noop(args.cc, workdir)
        cpu_default = clang_target_cpu(args.cc, C_FLAGS["c_idiomatic"], workdir)
        cpu_tuned = clang_target_cpu(args.cc, C_FLAGS["c_tuned"], workdir)

        primary_roc = f"roc_{roc_opts[0]}" if roc_opts else None
        secondary_roc = [f"roc_{o}" for o in roc_opts[1:]]
        c_targets = ["c_idiomatic", "c_tuned"]
        all_targets = c_targets + ([primary_roc] if primary_roc else []) + secondary_roc

        # ---- build everything (in parallel; build times are indicative only) ----
        built: dict[tuple[str, str], tuple[float, int, str, str]] = {}
        with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            futs = []
            for name, _, roc_path in workloads:
                for variant in c_targets:
                    futs.append(pool.submit(build_c, args.cc, workdir, name, variant))
                for opt in roc_opts:
                    futs.append(pool.submit(build_roc, roc_info["path"], workdir, name, opt, roc_path))
            if roc_noop_src is not None:
                futs.append(pool.submit(build_roc, roc_info["path"], workdir, "__noop__", roc_opts[0], roc_noop_src))
            for fut in concurrent.futures.as_completed(futs):
                n, tag, ms, rc, err, out_bin = fut.result()
                built[(n, tag)] = (ms, rc, err, out_bin)

        roc_noop = None
        if primary_roc:
            ms, rc, err, out_bin = built[("__noop__", primary_roc)]
            if rc != 0:
                print(f"ERROR: could not build the Roc no-op app: {err[:400]}", file=sys.stderr)
                return 2
            roc_noop = out_bin

        # ---- header ----
        hdr: list[str] = []
        hdr.append(f"\n## {args.phase} ({ts_et}) (harness rev {HARNESS_REVISION})\n")
        hdr.append(
            f"- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); "
            f"{args.runs} interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. "
            f"A ratio is too short ({TOO_SHORT_MARK}) when its C net time is under {args.min_net_ms:g} ms. "
            f"Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).\n"
        )
        hdr.append(f"- Host: {platform.system()} {platform.machine()}, {os.cpu_count()} CPUs, load average at start {load}\n")
        flag_note = ""
        if cpu_default and cpu_tuned:
            same = "the same CPU, so `-march=native` changes nothing here" if cpu_default == cpu_tuned else "a different CPU"
            flag_note = f"; target-cpu `{cpu_default}` by default and `{cpu_tuned}` with `-march=native` ({same})"
        hdr.append(
            f"- C compiler: `{cc_ver}` (`c_idiomatic`: `{' '.join(C_FLAGS['c_idiomatic'])}`, "
            f"`c_tuned`: `{' '.join(C_FLAGS['c_tuned'])}`{flag_note})\n"
        )
        if roc_info is not None:
            hdr.append(
                f"- Roc compiler: `{roc_info['path']}` (modified {roc_info['mtime']}, reports `{roc_info['version']}`; "
                f"opts: `{', '.join(roc_opts)}`, primary `{roc_opts[0]}`; host: libc `malloc`/`free`)\n"
            )
            if roc_info["problems"]:
                hdr.append(
                    "- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** "
                    + "Reasons: "
                    + "; ".join(roc_info["problems"])
                    + ".\n"
                )
            else:
                hdr.append(f"- Compiler check: binary commit `{roc_info['commit']}` matches HEAD and `src/` is clean.\n")
        else:
            hdr.append("- Roc compiler: not measured (`--c-only`)\n")
        hdr.append(
            f"- Environment of every timed child (complete): `{' '.join(f'{k}={v}' for k, v in sorted(timed_env.items()))}`. "
            f"Allocator-relevant variables set in it: {('`' + ' '.join(child_alloc) + '`') if child_alloc else 'none (system default allocator settings)'}. "
            f"Allocator-relevant variables present in the harness's own environment and withheld from children: "
            f"{('`' + ' '.join(dropped_alloc) + '`') if dropped_alloc else 'none'}.\n"
        )
        for line in hdr:
            sys.stdout.write(line)
        sys.stdout.flush()

        # ---- measure ----
        ratio_names = ["Roc/C-idio", "Roc/C-tuned"] if primary_roc else ["C-idio/C-tuned"]
        net_ratios: dict[str, list[float]] = {r: [] for r in ratio_names}
        net_ratios_measurable: dict[str, list[float]] = {r: [] for r in ratio_names}
        raw_ratios: dict[str, list[float]] = {r: [] for r in ratio_names}
        floor_c_meds: list[float] = []
        floor_roc_meds: list[float] = []
        agree_counts = {"exact": 0, "tol": 0, "diff": 0}
        input_sensitive = 0
        failed: list[str] = []
        net_rows: list[str] = []
        raw_rows: list[str] = []

        for name, category, _ in workloads:
            sys.stdout.write(f"  measuring {name} ...\n")
            sys.stdout.flush()
            bad = [(tag, built[(name, tag)][2]) for tag in all_targets if built[(name, tag)][1] != 0]
            if bad:
                for tag, err in bad:
                    print(f"[BUILD FAIL] {name} ({tag}): {err[:300]}", file=sys.stderr)
                failed.append(name)
                continue
            bins = {tag: built[(name, tag)][3] for tag in all_targets}

            # Verification runs (also the warm-up): default input, then perturbed input.
            outs: dict[str, tuple[str, str]] = {}
            run_failed = False
            for tag in all_targets:
                r1 = run_captured(bins[tag], [], timed_env)
                r2 = run_captured(bins[tag], PERTURB_ARGS, timed_env)
                if r1.returncode != 0 or r2.returncode != 0:
                    bad_run = r1 if r1.returncode != 0 else r2
                    print(f"[RUN FAIL] {name} ({tag}): rc={bad_run.returncode} err={bad_run.stderr[:200]}", file=sys.stderr)
                    run_failed = True
                    break
                outs[tag] = (r1.stdout, r2.stdout)
            if run_failed:
                failed.append(name)
                continue

            worst = "exact"
            worst_rel = 0.0
            tol_tags: list[str] = []
            diff_tags: list[str] = []
            for tag in all_targets[1:]:
                for which in (0, 1):
                    kind, rel = compare_outputs(name, outs["c_idiomatic"][which], outs[tag][which])
                    if kind == "diff":
                        label = "default input" if which == 0 else "perturbed input"
                        print(
                            f"  [DIFF] {name} ({label}): c_idiomatic={outs['c_idiomatic'][which].strip()!r} "
                            f"vs {tag}={outs[tag][which].strip()!r}",
                            file=sys.stderr,
                        )
                        if tag not in diff_tags:
                            diff_tags.append(tag)
                    elif kind == "tol":
                        worst_rel = max(worst_rel, rel)
                        if tag not in tol_tags:
                            tol_tags.append(tag)
            if diff_tags:
                worst = "diff"
                agree_label = f"**DIFF** ({', '.join(diff_tags)})"
            elif tol_tags:
                worst = "tol"
                agree_label = f"tol {worst_rel:.1e} ({', '.join(tol_tags)})"
            else:
                agree_label = "exact"
            agree_counts[worst] += 1
            if outs["c_idiomatic"][0].strip() != outs["c_idiomatic"][1].strip():
                input_sensitive += 1

            # Timed rounds: both no-op floors and the primary variants, interleaved.
            group = {"floor_c": c_noop, "c_idiomatic": bins["c_idiomatic"], "c_tuned": bins["c_tuned"]}
            if primary_roc:
                group["floor_roc"] = roc_noop
                group[primary_roc] = bins[primary_roc]
            try:
                samples = measure_interleaved(group, args.runs, timed_env)
                # Secondary Roc opt levels can be orders of magnitude slower, so they get their
                # own short interleaved pass instead of perturbing the primary comparison.
                sec_stats: dict[str, Stat] = {}
                for tag in secondary_roc:
                    s2 = measure_interleaved({"floor_roc": roc_noop, tag: bins[tag]}, min(args.runs, 5), timed_env)
                    sec_stats[tag] = Stat(s2[tag])
            except RuntimeError as e:
                print(f"[RUN FAIL] {name}: {e}", file=sys.stderr)
                failed.append(name)
                continue

            st = {label: Stat(v) for label, v in samples.items()}
            floor_c_meds.append(st["floor_c"].med)
            net = {tag: Net(st[tag], st["floor_c"]) for tag in c_targets}
            if primary_roc:
                floor_roc_meds.append(st["floor_roc"].med)
                net[primary_roc] = Net(st[primary_roc], st["floor_roc"])
            short = {tag: net[tag].ms < args.min_net_ms for tag in c_targets}

            if primary_roc:
                pairs = [("Roc/C-idio", primary_roc, "c_idiomatic"), ("Roc/C-tuned", primary_roc, "c_tuned")]
            else:
                pairs = [("C-idio/C-tuned", "c_idiomatic", "c_tuned")]
            net_cells: list[str] = []
            raw_cells: list[str] = []
            measurable_names: list[str] = []
            for rname, num, den in pairs:
                # A C-vs-C ratio needs both sides above the threshold; a Roc/C ratio needs the C side.
                too_short = short[den] or (num in short and short[num])
                cell, r = ratio_cell(net[num].ms, net[den].ms, too_short)
                net_cells.append(f"**{cell}**")
                if r is not None:
                    net_ratios[rname].append(r)
                    if not too_short:
                        net_ratios_measurable[rname].append(r)
                if not too_short:
                    measurable_names.append(rname)
                raw = st[num].med / st[den].med
                raw_ratios[rname].append(raw)
                raw_cells.append(f"{raw:.2f}x")
            if len(measurable_names) == len(pairs):
                measurable = "yes"
            elif measurable_names:
                measurable = f"{measurable_names[0]} only"
            else:
                measurable = f"too short {TOO_SHORT_MARK}"

            row = [f"`{name}`", category] + [net[tag].cell(short[tag]) for tag in c_targets]
            if primary_roc:
                row.append(f"**{net[primary_roc].cell()}**")
            row += net_cells + [measurable, agree_label]
            net_rows.append(md_row(row))

            rrow = [f"`{name}`", st["floor_c"].wall()]
            if primary_roc:
                rrow.append(st["floor_roc"].wall())
            rrow += [st[tag].wall() for tag in c_targets]
            if primary_roc:
                rrow.append(st[primary_roc].wall())
            rrow += [sec_stats[tag].wall() for tag in secondary_roc]
            rrow += raw_cells
            rrow.append("/".join(f"{built[(name, tag)][0]:.0f}" for tag in c_targets + ([primary_roc] if primary_roc else [])))
            raw_rows.append(md_row(rrow))

        # ---- tables ----
        body: list[str] = []
        prim = roc_opts[0] if roc_opts else None
        net_hdr = ["Workload", "Category", "C-idio net ms", "C-tuned net ms"]
        if prim:
            net_hdr.append(f"Roc({prim}) net ms")
        net_hdr += [f"net {r}" for r in ratio_names] + ["Measurable", "Agree"]
        body.append("\nNet of process start (primary):\n\n")
        body.append(md_row(net_hdr))
        body.append(md_sep(2, len(net_hdr)))
        body.extend(net_rows)

        raw_hdr = ["Workload", "no-op C"]
        if prim:
            raw_hdr.append("no-op Roc")
        raw_hdr += ["C-idio", "C-tuned"]
        if prim:
            raw_hdr.append(f"Roc({prim})")
        raw_hdr += [f"Roc({o})" for o in roc_opts[1:]]
        raw_hdr += [f"raw {r}" for r in ratio_names]
        raw_hdr.append("Build ms (idio/tuned" + (f"/{prim}" if prim else "") + ")")
        body.append(
            "\nRaw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; "
            f"builds ran {max(1, args.jobs)} at a time, so build ms is indicative only):\n\n"
        )
        body.append(md_row(raw_hdr))
        body.append(md_sep(1, len(raw_hdr)))
        body.extend(raw_rows)

        # ---- summary ----
        n_done = len(net_rows)
        body.append("\n")
        body.append(
            "- **Net geomean, all workloads:** "
            + " | ".join(f"{r} = **{fmt_gm(geomean(net_ratios[r]))}** (n={len(net_ratios[r])})" for r in ratio_names)
            + "\n"
        )
        body.append(
            f"- **Net geomean, measurable only (C net >= {args.min_net_ms:g} ms):** "
            + " | ".join(
                f"{r} = **{fmt_gm(geomean(net_ratios_measurable[r]))}** (n={len(net_ratios_measurable[r])} of {n_done})"
                for r in ratio_names
            )
            + "\n"
        )
        body.append(
            "- Raw wall geomean (secondary): "
            + " | ".join(f"{r} = {fmt_gm(geomean(raw_ratios[r]))}" for r in ratio_names)
            + "\n"
        )
        if floor_c_meds:
            floors = f"C {min(floor_c_meds):.2f}-{max(floor_c_meds):.2f} ms"
            if floor_roc_meds:
                floors += f", Roc {min(floor_roc_meds):.2f}-{max(floor_roc_meds):.2f} ms"
            body.append(f"- No-op process medians across workloads: {floors}\n")
        all_ok = agree_counts["diff"] == 0 and not failed
        body.append(
            f"- Agreement (default and perturbed input, against `c_idiomatic`): {agree_counts['exact']} exact, "
            f"{agree_counts['tol']} within {FLOAT_REL_TOL:g} relative tolerance, {agree_counts['diff']} DIFF"
            + (f"; **FAILED to build or run: {', '.join(failed)}**" if failed else "")
            + f". The perturbed input changed the C output on {input_sensitive} of {n_done} workloads.\n"
        )
        for line in body:
            sys.stdout.write(line)
        sys.stdout.flush()

        if not args.no_log:
            log_dir = os.path.dirname(os.path.abspath(args.log_path))
            os.makedirs(log_dir, exist_ok=True)
            if not os.path.exists(args.log_path):
                with open(args.log_path, "w") as f:
                    f.write("# Head-to-Head C vs. Roc ReleaseFast Benchmark Log\n")
            with open(args.log_path, "a") as f:
                f.writelines(hdr + body)
            print(f"Appended results to {args.log_path}")

    return 0 if all_ok else 1


if __name__ == "__main__":
    sys.exit(main())

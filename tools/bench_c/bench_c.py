#!/usr/bin/env python3
"""
Fair, reproducible head-to-head benchmark harness comparing Roc (`ReleaseFast`)
against equivalent Idiomatic C (`clang -O3`) and Hand-Tuned C
(`clang -O3 -march=native -flto`) across 16 diverse workloads.

Enforces AGENTS.md rules:
  - Refuses to benchmark non-ReleaseFast Roc builds (`roc version` must contain `release-fast`).
  - Zero JSON output (writes plain Markdown tables to `docs/superpowers/plans/bench_c_log.md`).
  - All timestamps explicitly reported in US Eastern Time (`ET`).
  - Verifies exact stdout agreement across all C and Roc binaries (with `1e-6`
    relative tolerance only for floating-point FMA contraction on `nbody_f64`
    and `matmul_f64`).
"""

from __future__ import annotations

import argparse
import concurrent.futures
import math
import os
import platform
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from datetime import datetime
from zoneinfo import ZoneInfo


SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
REPO_ROOT = os.path.abspath(os.path.join(SCRIPT_DIR, "..", ".."))
DEFAULT_ROC = os.path.join(REPO_ROOT, "zig-out", "bin", "roc")
LOG_PATH = os.path.join(REPO_ROOT, "docs", "superpowers", "plans", "bench_c_log.md")

FLOAT_WORKLOADS = {"nbody_f64", "matmul_f64"}


def verify_release_fast(roc_bin: str) -> str:
    if not os.path.exists(roc_bin):
        print(f"ERROR: Roc binary not found at {roc_bin}", file=sys.stderr)
        sys.exit(2)
    ver = subprocess.check_output([roc_bin, "version"], text=True).strip()
    if "release-fast" not in ver:
        print(
            f"ERROR: Refusing to benchmark non-ReleaseFast compiler: {ver}\n"
            f"Build with: zig build roc -Doptimize=ReleaseFast",
            file=sys.stderr,
        )
        sys.exit(2)
    return ver


def detect_supported_opts(roc_bin: str, workdir: str) -> list[str]:
    probe = subprocess.run(
        [roc_bin, "build", "--opt=native", os.path.join(workdir, "__probe_nonexistent__.roc")],
        capture_output=True,
        text=True,
    )
    text = probe.stdout + "\n" + probe.stderr
    if "is not a valid value for the --opt flag" in text:
        return ["speed", "dev"]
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
    )
    subprocess.run(["ar", "rcs", host_lib, host_obj], check=True)
    os.remove(host_obj)
    return dst_main


def write_roc_workloads(workdir: str, plat_main: str) -> list[tuple[str, str, str]]:
    """Write all 16 Roc workloads matching `tools/bench_native/bench_native.py`."""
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
run! = |_input| {{
\tvar $total = 0.U64
\tvar $i = 1.U64
\twhile $i <= 400000 {{
\t\t$total = $total + collatz_steps($i)
\t\t$i = $i + 1
\t}}
\t"collatz=${{$total.to_str()}}"
}}
''',
        ),
    ))

    workloads.append((
        "list_sum_6m",
        "list/loop",
        emit(
            "bench_list_sum.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |_input| {{
\tvar $xs = List.with_capacity(200000)
\tvar $i = 0.U64
\twhile $i < 200000 {{
\t\t$xs = List.append($xs, ($i * 7 + 3) % 1024)
\t\t$i = $i + 1
\t}}
\tvar $total = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 30 {{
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
        "aoc_parse_160k",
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
run! = |_input| {{
\tvar $safe_count = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 20000 {{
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
        "dict_100k",
        "hash/dict",
        emit(
            "bench_dict.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
run! : Str => Str
run! = |_input| {{
\tvar $d = Dict.with_capacity(100000)
\tvar $i = 0.U64
\twhile $i < 100000 {{
\t\t$d = Dict.insert($d, $i, $i * 3 + 7)
\t\t$i = $i + 1
\t}}
\tvar $sum = 0.U64
\tvar $j = 0.U64
\twhile $j < 100000 {{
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
        "json_to_str_50k",
        "str/build",
        emit(
            "bench_json.roc",
            f'''app [run!] {{ pf: platform "{plat}" }}
Item : {{ id : U64, name : Str, active : Bool, score : U64 }}
run! : Str => Str
run! = |_input| {{
\tvar $items = List.with_capacity(500)
\tvar $i = 0.U64
\twhile $i < 500 {{
\t\titem : Item
\t\titem = {{ id: $i, name: "item_${{$i.to_str()}}", active: $i % 2 == 0, score: $i * 17 }}
\t\t$items = List.append($items, item)
\t\t$i = $i + 1
\t}}
\tvar $total_bytes = 0.U64
\tvar $rep = 0.U64
\twhile $rep < 100 {{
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
        "sort_100k",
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
run! = |_input| {{
\txs = build_list(100000)
\tsorted = List.sort_with(xs, |a, b| a.order_relative_to(b))
\tfirst = match List.first(sorted) {{ Ok(v) => v, Err(_) => 0 }}
\tlast = match List.last(sorted) {{ Ok(v) => v, Err(_) => 0 }}
\t"sort=${{List.len(sorted).to_str()}}:${{first.to_str()}}:${{last.to_str()}}"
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
\tsteps = 300000.U64 + n_extra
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
run! = |_input| {{
\tn = 128.U64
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
\twhile $rep < 4 {{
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
run! = |_input| {{
\tvar $balance = 10000.00.Dec
\tvar $fees = 0.00.Dec
\tvar $tax = 0.00.Dec
\trate = 1.000125.Dec
\tfee_rate = 0.00025.Dec
\ttax_rate = 0.15.Dec
\tthreshold = 50000.00.Dec
\tdeposit = 12.345.Dec
\tvar $i = 0.U64
\twhile $i < 400000 {{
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
\t\titers = 1.U64.shl_wrap((15 - $depth).to_u8_wrap())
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
\tn_iters = 500000.I64 + Str.count_utf8_bytes(input).to_i64_wrap()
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
run! = |_input| {{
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
\tvar $blk = 0.U64
\twhile $blk < 65536 {{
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
        "json_parse_20k",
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
\twhile $rep < 120 {{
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
\tn = 200000.U64 + Str.count_utf8_bytes(input)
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
\twhile $rep < 3 {{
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
\twhile $s < 300 {{
\t\t$total = $total + dijkstra(n, deg, $adj_to, $adj_w, ($s * 13) % n)
\t\t$s = $s + 1
\t}}
\t"dijkstra=${{$total.to_str()}}"
}}
''',
        ),
    ))

    return workloads


def outputs_agree(name: str, a: str, b: str) -> tuple[bool, str]:
    sa = a.strip()
    sb = b.strip()
    if sa == sb:
        return True, "YES"
    if name in FLOAT_WORKLOADS and "=" in sa and "=" in sb:
        ka, va = sa.split("=", 1)
        kb, vb = sb.split("=", 1)
        if ka == kb:
            try:
                fa = float(va)
                fb = float(vb)
                denom = max(abs(fa), abs(fb), 1.0)
                rel = abs(fa - fb) / denom
                if rel < 1e-6:
                    return True, f"YES ({rel:.1e})"
            except ValueError:
                pass
    return False, "DIFF"


def geomean(vals: list[float]) -> float:
    pos = [v for v in vals if v > 0.0]
    if not pos:
        return 0.0
    return math.exp(sum(math.log(v) for v in pos) / len(pos))


def build_c(cc: str, workdir: str, name: str, variant: str) -> tuple[str, str, float, int, str, str, float]:
    src = os.path.join(SCRIPT_DIR, variant, f"{name}.c")
    out_bin = os.path.join(workdir, f"{name}_{variant}")
    cmd = [cc, "-std=c11", "-Wall", "-Wextra"]
    if variant == "c_idiomatic":
        cmd.append("-O3")
    else:
        cmd.extend(["-O3", "-march=native", "-flto"])
    cmd.extend([src, "-o", out_bin, "-lm"])
    t0 = time.perf_counter()
    res = subprocess.run(cmd, capture_output=True, text=True)
    ms = (time.perf_counter() - t0) * 1000.0
    size_kb = os.path.getsize(out_bin) / 1024.0 if res.returncode == 0 and os.path.exists(out_bin) else 0.0
    return name, variant, ms, res.returncode, res.stderr, out_bin, size_kb


def build_roc(roc_bin: str, workdir: str, name: str, opt: str, path: str) -> tuple[str, str, float, int, str, str, float]:
    tag = f"roc_{opt}"
    out_bin = os.path.join(workdir, f"{name}_{tag}")
    t0 = time.perf_counter()
    res = subprocess.run(
        [roc_bin, "build", "--no-cache", f"--opt={opt}", f"--output={out_bin}", path],
        capture_output=True,
        text=True,
    )
    ms = (time.perf_counter() - t0) * 1000.0
    size_kb = os.path.getsize(out_bin) / 1024.0 if res.returncode == 0 and os.path.exists(out_bin) else 0.0
    return name, tag, ms, res.returncode, res.stderr, out_bin, size_kb


def time_binary(bin_path: str, runs: int) -> tuple[int, str, str, float]:
    r0 = subprocess.run([bin_path], capture_output=True, text=True)
    if r0.returncode != 0:
        return r0.returncode, r0.stdout, r0.stderr, 0.0
    samples: list[float] = []
    for _ in range(runs):
        t0 = time.perf_counter()
        subprocess.run([bin_path], check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        samples.append((time.perf_counter() - t0) * 1000.0)
    return 0, r0.stdout, r0.stderr, statistics.median(samples)


def measure_process_floor(cc: str, workdir: str, runs: int) -> float:
    src = os.path.join(workdir, "__noop__.c")
    out = os.path.join(workdir, "__noop__")
    with open(src, "w") as f:
        f.write("int main(void) { return 0; }\n")
    subprocess.run([cc, "-O3", src, "-o", out], check=True)
    _, _, _, med_ms = time_binary(out, max(runs, 5))
    return med_ms


def main() -> int:
    default_jobs = min(8, os.cpu_count() or 4)
    ap = argparse.ArgumentParser(description="Head-to-head Roc vs Idiomatic C vs Hand-Tuned C benchmark harness")
    ap.add_argument("--roc", default=DEFAULT_ROC, help="Path to ReleaseFast roc compiler binary")
    ap.add_argument("--cc", default="clang", help="C compiler to use (default: clang)")
    ap.add_argument("--c-only", action="store_true", help="Benchmark C targets only (skip Roc)")
    ap.add_argument(
        "--opts",
        default="auto",
        help="Comma-separated Roc --opt levels (default: auto = native,speed if supported else speed)",
    )
    ap.add_argument("--runs", type=int, default=5, help="Timed runs per binary (median reported)")
    ap.add_argument("--filter", default="", help="Only run workloads matching this substring")
    ap.add_argument("--phase", default="baseline", help="Phase label for bench_c_log.md")
    ap.add_argument("-j", "--jobs", type=int, default=default_jobs, help="Parallel build workers")
    ap.add_argument("--no-log", action="store_true", help="Do not append to docs/superpowers/plans/bench_c_log.md")
    args = ap.parse_args()

    cc_ver = subprocess.check_output([args.cc, "--version"], text=True).splitlines()[0].strip()
    roc_ver = "not measured (--c-only)"
    roc_opts: list[str] = []

    with tempfile.TemporaryDirectory(prefix="roc_bench_c_") as workdir:
        plat_main = os.path.join(SCRIPT_DIR, "roc_platform", "main.roc")
        if not args.c_only:
            roc_ver = verify_release_fast(args.roc)
            plat_main = prepare_roc_platform(args.cc, workdir)
            if args.opts == "auto":
                roc_opts = detect_supported_opts(args.roc, workdir)
            else:
                roc_opts = [o.strip() for o in args.opts.split(",") if o.strip()]

        workloads = write_roc_workloads(workdir, plat_main)
        if args.filter:
            workloads = [w for w in workloads if args.filter in w[0] or args.filter in w[1]]
        if not workloads:
            print(f"ERROR: no workloads match filter {args.filter!r}", file=sys.stderr)
            return 2

        ts_et = datetime.now(ZoneInfo("America/New_York")).strftime("%Y-%m-%d %H:%M:%S ET")
        floor_ms = measure_process_floor(args.cc, workdir, args.runs)
        print(f"Time: {ts_et}")
        print(f"C compiler: {cc_ver} | Process spawn floor: ~{floor_ms:.2f} ms")
        print(f"Roc compiler: {roc_ver} | Roc opts: {roc_opts if roc_opts else 'none'} | Runs: {args.runs}")

        targets = ["c_idiomatic", "c_tuned"] + [f"roc_{o}" for o in roc_opts]
        built: dict[tuple[str, str], tuple[float, int, str, str, float]] = {}

        with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            futs = []
            for name, _, roc_path in workloads:
                futs.append(pool.submit(build_c, args.cc, workdir, name, "c_idiomatic"))
                futs.append(pool.submit(build_c, args.cc, workdir, name, "c_tuned"))
                for opt in roc_opts:
                    futs.append(pool.submit(build_roc, args.roc, workdir, name, opt, roc_path))
            for fut in concurrent.futures.as_completed(futs):
                n, tag, ms, rc, err, out_bin, size_kb = fut.result()
                built[(n, tag)] = (ms, rc, err, out_bin, size_kb)

        primary_roc = f"roc_{roc_opts[0]}" if roc_opts else None

        col_headers = ["Workload", "Category", "C-idio ms", "C-tuned ms"]
        for opt in roc_opts:
            col_headers.append(f"Roc({opt}) ms")
        if primary_roc:
            col_headers.extend(["Roc/C-idio", "Roc/C-tuned"])
        else:
            col_headers.append("C-idio/C-tuned")
        col_headers.extend(["Build ms (idio/tuned" + (f"/{roc_opts[0]}" if roc_opts else "") + ")", "Agree"])

        md_lines: list[str] = []
        md_lines.append(f"\n## {args.phase} ({ts_et})\n")
        md_lines.append(f"- C compiler: `{cc_ver}` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`)\n")
        md_lines.append(f"- Roc compiler: `{roc_ver}` (opts: `{', '.join(roc_opts) if roc_opts else 'none'}`, host: libc `malloc`/`free`, process spawn floor: `~{floor_ms:.2f} ms`)\n")
        md_lines.append("| " + " | ".join(col_headers) + " |\n")
        md_lines.append("|" + "|".join(["---", "---"] + ["---:"] * (len(col_headers) - 3) + [":---:"]) + "|\n")

        print()
        print(" | ".join(f"{h:<14}" for h in col_headers))
        print("-" * (17 * len(col_headers)))

        all_ok = True
        ratios_vs_idio: list[float] = []
        ratios_vs_tuned: list[float] = []
        ratios_idio_vs_tuned: list[float] = []

        for name, category, _ in workloads:
            rtimes: dict[str, float] = {}
            ctimes: dict[str, float] = {}
            outs: dict[str, str] = {}
            ok = True
            for tag in targets:
                ms, rc, err, out_bin, _ = built[(name, tag)]
                ctimes[tag] = ms
                if rc != 0:
                    print(f"[BUILD FAIL] {name} ({tag}): {err[:300]}", file=sys.stderr)
                    ok = False
                    all_ok = False
                    break
                rrc, stdout, stderr, med_ms = time_binary(out_bin, args.runs)
                if rrc != 0:
                    print(f"[RUN FAIL] {name} ({tag}): rc={rrc} err={stderr[:200]}", file=sys.stderr)
                    ok = False
                    all_ok = False
                    break
                rtimes[tag] = med_ms
                outs[tag] = stdout
            if not ok:
                continue

            ref_out = outs["c_idiomatic"]
            agree_label = "YES"
            for tag in targets[1:]:
                eq, lbl = outputs_agree(name, ref_out, outs[tag])
                if not eq:
                    agree_label = "DIFF"
                    all_ok = False
                    print(
                        f"  [DIFF] {name}: c_idiomatic={ref_out.strip()!r} vs {tag}={outs[tag].strip()!r}",
                        file=sys.stderr,
                    )
                elif lbl != "YES" and agree_label == "YES":
                    agree_label = lbl

            row_vals = [
                f"{name:<14}",
                f"{category:<14}",
                f"{rtimes['c_idiomatic']:14.2f}",
                f"{rtimes['c_tuned']:14.2f}",
            ]
            md_vals = [f"`{name}`", category, f"{rtimes['c_idiomatic']:.2f}", f"{rtimes['c_tuned']:.2f}"]
            for opt in roc_opts:
                t = f"roc_{opt}"
                row_vals.append(f"{rtimes[t]:14.2f}")
                md_vals.append(f"**{rtimes[t]:.2f}**" if t == primary_roc else f"{rtimes[t]:.2f}")

            ratios_idio_vs_tuned.append(rtimes["c_idiomatic"] / rtimes["c_tuned"])
            if primary_roc:
                r_idio = rtimes[primary_roc] / rtimes["c_idiomatic"]
                r_tuned = rtimes[primary_roc] / rtimes["c_tuned"]
                ratios_vs_idio.append(r_idio)
                ratios_vs_tuned.append(r_tuned)
                row_vals.append(f"{r_idio:13.2f}x")
                row_vals.append(f"{r_tuned:13.2f}x")
                md_vals.append(f"**{r_idio:.2f}x**")
                md_vals.append(f"**{r_tuned:.2f}x**")
                build_str = f"{ctimes['c_idiomatic']:.0f}/{ctimes['c_tuned']:.0f}/{ctimes[primary_roc]:.0f}"
            else:
                r_it = rtimes["c_idiomatic"] / rtimes["c_tuned"]
                row_vals.append(f"{r_it:13.2f}x")
                md_vals.append(f"{r_it:.2f}x")
                build_str = f"{ctimes['c_idiomatic']:.0f}/{ctimes['c_tuned']:.0f}"

            row_vals.append(f"{build_str:>14}")
            row_vals.append(f"{agree_label:<14}")
            md_vals.extend([build_str, agree_label])

            print(" | ".join(row_vals))
            md_lines.append("| " + " | ".join(md_vals) + " |\n")

        print("-" * (17 * len(col_headers)))
        n_ok = len(ratios_idio_vs_tuned)
        if primary_roc and ratios_vs_idio:
            gm_idio = geomean(ratios_vs_idio)
            gm_tuned = geomean(ratios_vs_tuned)
            print(
                f"GEOMEAN ({n_ok} apps): {primary_roc} / C-idiomatic = {gm_idio:.2f}x | "
                f"{primary_roc} / C-tuned = {gm_tuned:.2f}x | Agree: {'ALL' if all_ok else 'FAIL'}"
            )
            pad_opts = ["-"] * len(roc_opts)
            md_lines.append(
                "| "
                + " | ".join(
                    [f"**GEOMEAN ({n_ok})**", "all", "-", "-"]
                    + pad_opts
                    + [f"**{gm_idio:.2f}x**", f"**{gm_tuned:.2f}x**", "-", "**YES**" if all_ok else "**FAIL**"]
                )
                + " |\n"
            )
        elif ratios_idio_vs_tuned:
            gm_it = geomean(ratios_idio_vs_tuned)
            print(f"GEOMEAN ({n_ok} apps): C-idiomatic / C-tuned = {gm_it:.2f}x | Agree: {'ALL' if all_ok else 'FAIL'}")
            md_lines.append(
                f"| **GEOMEAN ({n_ok})** | all | - | - | **{gm_it:.2f}x** | - | **{'YES' if all_ok else 'FAIL'}** |\n"
            )

        if not args.no_log:
            os.makedirs(os.path.dirname(LOG_PATH), exist_ok=True)
            if not os.path.exists(LOG_PATH):
                with open(LOG_PATH, "w") as f:
                    f.write("# Head-to-Head C vs. Roc ReleaseFast Benchmark Log\n")
            with open(LOG_PATH, "a") as f:
                f.writelines(md_lines)
            print(f"Appended results to {os.path.relpath(LOG_PATH, REPO_ROOT)}")

    return 0 if all_ok else 1


if __name__ == "__main__":
    sys.exit(main())

#!/usr/bin/env bash
#
# Runs every program in test/heap-safety/corpus under each --opt mode and
# requires byte-identical stdout. Each program builds and changes collections
# from a fixed seed, prints a checksum of their contents, and crashes if one of
# its own checks fails.
#
# The modes are compared with each other, so no expected output is stored. A bug
# that gives every mode the same wrong answer is seen only if it breaks one of a
# program's own checks: the compiled modes share the builtins in src/builtins
# and differ in how they call and optimize them.
#
# To run the corpus on the auditing allocator
# (src/default_platform/audit_allocator.zig), pass a roc built on macOS with
# -Daudit-allocator=true. It audits the dev, size and speed runs; the
# interpreter runs inside the compiler and is unchanged.
#
# Usage:
#   ci/run_heap_safety_differential.sh <roc-binary> [mode mode...]
#
# With no modes, interpreter, dev, size and speed are compared.
set -euo pipefail

if [[ $# -lt 1 || $# -eq 2 ]]; then
    echo "usage: $0 <roc-binary> [mode mode...]" >&2
    exit 2
fi

roc_bin="$(cd "$(dirname "$1")" && pwd)/$(basename "$1")"
shift
modes=("$@")
if [[ ${#modes[@]} -eq 0 ]]; then
    modes=(interpreter dev size speed)
fi

# Long enough for a Debug compiler on a loaded CI host to build and run one
# program; a sort that never returns is the hang this bounds.
run_limit_seconds=600

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$repo_root"
corpus_dir="test/heap-safety/corpus"

tmp_dir="$(mktemp -d)"
run_pid=""
watchdog_pid=""

# Stops a run that is still going, and the program roc started, however the
# script ends.
stop_run() {
    if [[ -n "$run_pid" ]]; then
        kill -9 -- "-$run_pid" 2>/dev/null || kill -9 "$run_pid" 2>/dev/null || true
    fi
    if [[ -n "$watchdog_pid" ]]; then
        kill "$watchdog_pid" 2>/dev/null || true
    fi
}
trap 'stop_run; rm -rf -- "$tmp_dir"' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

shopt -s nullglob
programs=("$corpus_dir"/*.roc)
if [[ ${#programs[@]} -eq 0 ]]; then
    echo "no corpus programs found in $corpus_dir" >&2
    exit 1
fi

# Runs roc on one program in one mode. Returns roc's status, or 124 after
# stopping a run that outlived the limit.
run_one() {
    local mode="$1" prog="$2" out_file="$3" err_file="$4"
    # Job control gives the run a process group of its own, so that stopping it
    # also stops the program roc started.
    set -m
    "$roc_bin" run "--opt=$mode" --no-cache "$prog" </dev/null >"$out_file" 2>"$err_file" &
    run_pid=$!
    set +m
    (
        trap 'kill "$sleep_pid" 2>/dev/null; exit 0' TERM
        sleep "$run_limit_seconds" &
        sleep_pid=$!
        wait "$sleep_pid"
        touch "$err_file.timed_out"
        kill -9 -- "-$run_pid" 2>/dev/null || kill -9 "$run_pid" 2>/dev/null
    ) >/dev/null 2>&1 &
    watchdog_pid=$!

    local status=0
    wait "$run_pid" 2>/dev/null || status=$?
    run_pid=""
    kill "$watchdog_pid" 2>/dev/null || true
    wait "$watchdog_pid" 2>/dev/null || true
    watchdog_pid=""
    if [[ -e "$err_file.timed_out" ]]; then
        return 124
    fi
    return "$status"
}

overall_fail=0

for prog in "${programs[@]}"; do
    name="$(basename "$prog" .roc)"
    reference=""
    reference_mode=""
    prog_fail=0

    for mode in "${modes[@]}"; do
        out_file="$tmp_dir/$name.$mode.out"
        err_file="$tmp_dir/$name.$mode.err"
        status=0
        run_one "$mode" "$prog" "$out_file" "$err_file" || status=$?
        if [[ $status -eq 124 ]]; then
            echo "FAIL: $name under --opt=$mode did not finish in $run_limit_seconds seconds" >&2
            prog_fail=1
            continue
        fi
        if [[ $status -ne 0 ]]; then
            echo "FAIL: $name under --opt=$mode exited $status" >&2
            sed 's/^/    /' "$err_file" >&2 || true
            prog_fail=1
            continue
        fi
        if [[ ! -s "$out_file" ]]; then
            echo "FAIL: $name under --opt=$mode printed nothing" >&2
            prog_fail=1
            continue
        fi
        if [[ -z "$reference_mode" ]]; then
            reference="$out_file"
            reference_mode="$mode"
        elif ! cmp -s "$reference" "$out_file"; then
            echo "DIVERGENCE: $name differs between --opt=$reference_mode and --opt=$mode" >&2
            diff "$reference" "$out_file" | sed 's/^/    /' >&2 || true
            prog_fail=1
        fi
    done

    if [[ $prog_fail -eq 0 ]]; then
        echo "ok: $name agrees across ${modes[*]}"
    else
        overall_fail=1
    fi
done

if [[ $overall_fail -ne 0 ]]; then
    echo "heap-safety differential: a program failed or the modes disagreed" >&2
    exit 1
fi

echo "heap-safety differential: ${#programs[@]} programs agree across ${modes[*]}"

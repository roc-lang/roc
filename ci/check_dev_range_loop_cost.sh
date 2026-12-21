#!/usr/bin/env bash
# Bound what a `for` loop over a range costs per iteration in a dev build.
#
# A dev build runs `for i in 0..<n` through the ordinary iterator machinery:
# each iteration calls the range's step function, which builds and takes apart
# records and tags. Nothing in the compiler treats iterators specially there,
# so this loop measures how cheaply dev code calls closures, copies aggregates,
# lays out a generic procedure's frame, and builds values in the Boxy runtime.
#
# test/cli/dev_range_loop.roc sums the numbers below a count taken from the
# command line. This builds it under each specialization strategy, runs it
# under Valgrind at two counts, and divides the growth in executed instructions
# by the extra iterations. Instruction counts are exact and repeatable, so this
# measures the generated code rather than the machine it runs on.
#
# Each budget leaves about a tenth of the loop's cost as room for unrelated
# code generation changes.
set -euo pipefail

if [ "$(uname -s)" != "Linux" ]; then
    echo "dev range loop cost check needs Valgrind, which is Linux-only here"
    exit 0
fi

if [ "$(uname -m)" != "x86_64" ]; then
    echo "dev range loop cost budgets are x86-64 instruction counts"
    exit 0
fi

if ! command -v valgrind >/dev/null 2>&1; then
    echo "valgrind is required for the dev range loop cost check" >&2
    exit 1
fi

roc_bin="$1"
repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture="test/cli/dev_range_loop.roc"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT

cd "$repo_root"

# Every byte of the count argument stands for 1,000 iterations.
short_count="x"
long_count="xxxxxxxxxxx"
extra_iterations=$(((${#long_count} - ${#short_count}) * 1000))

# strategy:largest instruction count per iteration
budgets=(
    "no:4150"
    "yes:850"
)

count_instructions() {
    local exe="$1"
    local count="$2"
    local log="$tmp_dir/callgrind.log"

    if ! valgrind --tool=callgrind --callgrind-out-file=/dev/null "$exe" for "$count" >/dev/null 2>"$log"; then
        echo "the fixture failed with a ${#count}-byte count argument" >&2
        cat "$log" >&2
        return 1
    fi

    local collected
    collected="$(sed -n 's/^==[0-9]*== Collected *: *\([0-9][0-9]*\).*$/\1/p' "$log" | head -n 1)"
    if [ -z "$collected" ]; then
        echo "no instruction count in Valgrind's output for a ${#count}-byte count argument" >&2
        cat "$log" >&2
        return 1
    fi

    echo "$collected"
}

failed=0
for entry in "${budgets[@]}"; do
    strategy="${entry%%:*}"
    budget="${entry##*:}"
    exe="$tmp_dir/dev-range-loop-$strategy"

    "$roc_bin" build --opt=dev --specialize="$strategy" --no-cache --output="$exe" "$fixture" >/dev/null
    short_instructions="$(count_instructions "$exe" "$short_count")" || exit 1
    long_instructions="$(count_instructions "$exe" "$long_count")" || exit 1
    per_iteration=$(((long_instructions - short_instructions) / extra_iterations))

    if [ "$per_iteration" -le "$budget" ]; then
        echo "dev range loop with --specialize=$strategy: $per_iteration instructions per iteration (budget $budget)"
    else
        echo "dev range loop with --specialize=$strategy: $per_iteration instructions per iteration, over its budget of $budget" >&2
        failed=1
    fi
done

if [ "$failed" -eq 0 ]; then exit 0; fi

cat >&2 <<EOF

A \`for\` loop over a range has become more expensive in dev builds. To see
where its instructions go, profile the fixture:

    roc build --opt=dev --no-cache --output=/tmp/dev-range-loop $fixture
    valgrind --tool=callgrind --dump-instr=yes /tmp/dev-range-loop for $long_count
    callgrind_annotate callgrind.out.*
EOF
exit 1

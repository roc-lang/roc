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
# Only instructions in the program's own procedures (`roc__*`) and the Boxy
# runtime (`roc_desc_*`) count. The Boxy runtime is always optimized, but the
# builtins linked into the program are built in the compiler's own mode, so
# their cost says more about how the compiler was built than about its output.
#
# Each budget leaves a little room for unrelated code generation changes.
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
    "no:3600"
    "yes:850"
)

count_instructions() {
    local exe="$1"
    local count="$2"
    local log="$tmp_dir/callgrind.log"
    local profile="$tmp_dir/callgrind.out"

    if ! valgrind --tool=callgrind --callgrind-out-file="$profile" "$exe" for "$count" >/dev/null 2>"$log"; then
        echo "the fixture failed with a ${#count}-byte count argument" >&2
        cat "$log" >&2
        return 1
    fi

    nm "$exe" >"$tmp_dir/symbols"
    python3 - "$profile" "$tmp_dir/symbols" <<'PY'
import bisect
import re
import sys

# Valgrind loads a position-independent executable here. It does not read the
# symbols of an executable Roc links, so the profile names each function by its
# address, which the symbol table resolves.
LOAD_ADDRESS = 0x4000000

profile_path, symbols_path = sys.argv[1:]
symbols = []
with open(symbols_path) as symbol_lines:
    for line in symbol_lines:
        parts = line.split()
        if len(parts) == 3 and parts[1] in "tTwW":
            symbols.append((int(parts[0], 16), parts[2]))
symbols.sort()
addresses = [address for address, _ in symbols]


def symbol_of(function):
    # A recursive call level is written after the name as 'N.
    address = int(function.split("'")[0], 16) - LOAD_ADDRESS
    index = bisect.bisect_right(addresses, address) - 1
    return symbols[index][1] if index >= 0 else ""


names = {}
current = None
after_call = False
cost = {"roc__": 0, "roc_desc_": 0}
started = False
with open(profile_path) as profile_lines:
    for line in profile_lines:
        function = re.match(r"(c?)fn=\((\d+)\)(?: (.*))?", line)
        if function:
            if function[3]:
                names[function[2]] = symbol_of(function[3])
            if not function[1]:
                current = names[function[2]]
                started = started or current == "_start"
        elif line.startswith("calls="):
            # The next line is the callee's cost, which its own record has.
            after_call = True
        elif re.match(r"[+\-*0-9]\S* \d+$", line):
            if not after_call:
                for prefix in cost:
                    if current.startswith(prefix):
                        cost[prefix] += int(line.split()[1])
            after_call = False

if not started:
    sys.exit("the profile's addresses do not match the executable's symbols")
if cost["roc__"] == 0:
    sys.exit("the profile holds no instructions in the program's own procedures")
print(sum(cost.values()))
PY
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

Callgrind prints addresses in place of names; subtract 0x4000000 from one and
look it up in the output of \`nm -n /tmp/dev-range-loop\`.
EOF
exit 1

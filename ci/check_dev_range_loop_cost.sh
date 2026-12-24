#!/usr/bin/env bash
# Bound what a `for` loop over a range costs per iteration in a dev build.
#
# Under --specialize=no a `for` loop over an iterator it builds itself runs as
# a counter or index loop, so these loops cost about what a `while` loop does;
# one over budget there means the loop went back to calling step functions.
# Under --specialize=yes each iteration calls the range's step function, which
# builds and takes apart records and tags, so the loops there measure how
# cheaply dev code calls closures and copies aggregates.
#
# test/cli/dev_range_loop.roc sums a run of numbers whose length comes from
# the command line, with a `for` loop over a range, over a chain of adapters
# on a range, or over a list. This builds it under each specialization
# strategy, runs each loop under Valgrind at two counts, and divides the
# growth in executed instructions by the extra iterations. Instruction counts are exact and repeatable, so this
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

# loop:strategy:largest instruction count per iteration
budgets=(
    "for:no:NO_FOR"
    "chain:no:NO_CHAIN"
    "list:no:NO_LIST"
    "for:yes:YES_FOR"
    "chain:yes:YES_CHAIN"
    "list:yes:YES_LIST"
)

count_instructions() {
    local exe="$1"
    local loop="$2"
    local count="$3"
    local log="$tmp_dir/callgrind.log"
    local profile="$tmp_dir/callgrind.out"

    if ! valgrind --tool=callgrind --callgrind-out-file="$profile" "$exe" "$loop" "$count" >/dev/null 2>"$log"; then
        echo "the fixture's $loop loop failed with a ${#count}-byte count argument" >&2
        cat "$log" >&2
        return 1
    fi

    nm "$exe" >"$tmp_dir/symbols"
    python3 - "$profile" "$tmp_dir/symbols" <<'PY'
import bisect
import re
import sys

profile_path, symbols_path = sys.argv[1:]
symbols = []
with open(symbols_path) as symbol_lines:
    for line in symbol_lines:
        parts = line.split()
        if len(parts) == 3 and parts[1] in "tTwW":
            symbols.append((int(parts[0], 16), parts[2]))
symbols.sort()
symbol_addresses = [address for address, _ in symbols]

# Valgrind does not read the symbols of an executable Roc links, so the profile
# names each function by the address it was loaded at.
function_addresses = {}
own_cost = {}
called = set()
current = None
after_call = False
with open(profile_path) as profile_lines:
    for line in profile_lines:
        function = re.match(r"(c?)fn=\((\d+)\)(?: (.*))?", line)
        if function:
            if function[3]:
                # A recursive call level is written after the name as 'N.
                function_addresses[function[2]] = int(function[3].split("'")[0], 16)
            address = function_addresses[function[2]]
            if function[1]:
                called.add(address)
            else:
                current = address
                own_cost.setdefault(current, 0)
        elif line.startswith("calls="):
            # The next line is the callee's cost, which its own record has.
            after_call = True
        elif re.match(r"[+\-*0-9]\S* \d+$", line):
            if not after_call:
                own_cost[current] += int(line.split()[1])
            after_call = False

# The entry point is the one function nothing calls. Where it was loaded gives
# the executable's load address, which depends on the Valgrind version.
entries = [address for address in own_cost if address not in called]
starts = [address for address, name in symbols if name == "_start"]
if len(entries) != 1 or len(starts) != 1:
    sys.exit(f"expected one entry point, found {len(entries)} in the profile and {len(starts)} in the symbols")
load_address = entries[0] - starts[0]
if load_address % 4096 != 0:
    sys.exit("the profile's entry point is not the executable's _start")

cost = {"roc__": 0, "roc_desc_": 0}
for address, instructions in own_cost.items():
    index = bisect.bisect_right(symbol_addresses, address - load_address) - 1
    for prefix in cost:
        if index >= 0 and symbols[index][1].startswith(prefix):
            cost[prefix] += instructions
if cost["roc__"] == 0:
    sys.exit("the profile holds no instructions in the program's own procedures")
print(sum(cost.values()))
PY
}

failed=0
for entry in "${budgets[@]}"; do
    loop="${entry%%:*}"
    rest="${entry#*:}"
    strategy="${rest%%:*}"
    budget="${rest#*:}"
    exe="$tmp_dir/dev-range-loop-$strategy"

    if [ ! -e "$exe" ]; then
        "$roc_bin" build --opt=dev --specialize="$strategy" --no-cache --output="$exe" "$fixture" >/dev/null
    fi
    short_instructions="$(count_instructions "$exe" "$loop" "$short_count")" || exit 1
    long_instructions="$(count_instructions "$exe" "$loop" "$long_count")" || exit 1
    per_iteration=$(((long_instructions - short_instructions) / extra_iterations))

    if [ "$per_iteration" -le "$budget" ]; then
        echo "dev $loop loop with --specialize=$strategy: $per_iteration instructions per iteration (budget $budget)"
    else
        echo "dev $loop loop with --specialize=$strategy: $per_iteration instructions per iteration, over its budget of $budget" >&2
        failed=1
    fi
done

if [ "$failed" -eq 0 ]; then exit 0; fi

cat >&2 <<EOF

A \`for\` loop has become more expensive in dev builds. To see where its
instructions go, profile the fixture, naming the loop that went over:

    roc build --opt=dev --no-cache --output=/tmp/dev-range-loop $fixture
    valgrind --tool=callgrind --dump-instr=yes /tmp/dev-range-loop <loop> $long_count
    callgrind_annotate callgrind.out.*

Callgrind prints load addresses in place of names. Subtract the load address,
which is where it shows the entry point minus the address of _start in the
output of \`nm -n /tmp/dev-range-loop\`, then look the rest up in that output.
EOF
exit 1

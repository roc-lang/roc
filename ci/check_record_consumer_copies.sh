#!/usr/bin/env bash
# repro for https://github.com/roc-lang/roc/issues/13318
#
# Pin that handing a record to its consumer costs the same whether the consumer
# is applied to the record a recursive function returns, or passed into that
# function and called there.
#
# test/cli/record_consumer_applied.roc and test/cli/record_consumer_passed.roc
# are one program written both ways: each iteration of `run` advances a
# 288-byte record and gives it to `use`. The two forms are equivalent, so an
# optimized build of either one copies the record equally often per iteration.
#
# This builds both at --opt=speed and counts, under gdb, the calls to memcpy
# each makes that copy at least a record's worth of bytes (smaller copies are
# the printing of the result, whose length varies with the numbers printed). It
# counts at two iteration counts taken from the command line; the growth
# between them is the copying done per iteration. The check fails unless both
# forms grow by the same number of copies.
set -euo pipefail

if [ "$(uname -s)" != "Linux" ]; then
    echo "record consumer copy check counts memcpy calls under gdb on a Linux host"
    exit 0
fi

if ! command -v gdb >/dev/null 2>&1; then
    echo "gdb is required for the record consumer copy check" >&2
    exit 1
fi

# The register holding memcpy's length argument.
case "$(uname -m)" in
    x86_64) length_register='$rdx' ;;
    aarch64) length_register='$x2' ;;
    *)
        echo "record consumer copy check does not know this architecture's calling convention: $(uname -m)" >&2
        exit 1
        ;;
esac

# The fixtures' record is 288 bytes; nothing else they copy comes close.
min_copy_bytes=256

roc_bin="$1"
repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT

cd "$repo_root"

# Arguments are the seed, the step and the iteration count (the default
# platform passes only the arguments, not the program path). A step of 1 never
# takes `advance`'s recursive branch, so each iteration is one call of `use`.
seed=13
step=1
short_iterations=8
long_iterations=16

count_memcpy() {
    local exe="$1"
    local iterations="$2"
    local log="$tmp_dir/$(basename "$exe")-$iterations.log"

    gdb -q -batch \
        -ex 'set pagination off' \
        -ex 'break memcpy' \
        -ex "condition 1 $length_register >= $min_copy_bytes" \
        -ex 'ignore 1 1000000000' \
        -ex "run $seed $step $iterations > /dev/null" \
        -ex 'info breakpoints' \
        "$exe" >"$log" 2>&1

    if ! grep -q 'exited normally' "$log"; then
        echo "$(basename "$exe") did not exit normally with $iterations iterations" >&2
        cat "$log" >&2
        return 1
    fi

    local hits
    hits="$(sed -n 's/^.*breakpoint already hit \([0-9][0-9]*\) time.*$/\1/p' "$log" | head -n 1)"
    echo "${hits:-0}"
}

growth() {
    local name="$1"
    local exe="$tmp_dir/$name"
    "$roc_bin" build --opt=speed --no-cache --output="$exe" "test/cli/$name.roc" >/dev/null

    local short_count long_count
    short_count="$(count_memcpy "$exe" "$short_iterations")" || return 1
    long_count="$(count_memcpy "$exe" "$long_iterations")" || return 1
    echo "$name: $short_count record-sized memcpy calls at $short_iterations iterations, $long_count at $long_iterations" >&2
    echo $((long_count - short_count))
}

applied_growth="$(growth record_consumer_applied)" || exit 1
passed_growth="$(growth record_consumer_passed)" || exit 1

extra_iterations=$((long_iterations - short_iterations))
if [ "$applied_growth" -eq "$passed_growth" ]; then
    echo "record consumer copies: both forms make $applied_growth record-sized memcpy calls over $extra_iterations iterations"
    exit 0
fi

cat >&2 <<EOF
handing a record to its consumer copies it a different number of times
depending on how the consumer is reached.

Over $extra_iterations iterations, applying \`use\` to the record \`advance\`
returns made $applied_growth more record-sized memcpy calls, and passing \`use\`
into \`advance\` made $passed_growth more. The two forms are the same program, so an
optimized build of each copies the record equally often.

To see the copies, build the fixtures and break on memcpy:

    roc build --opt=speed --no-cache --output=/tmp/applied test/cli/record_consumer_applied.roc
    roc build --opt=speed --no-cache --output=/tmp/passed test/cli/record_consumer_passed.roc
    gdb -batch -ex 'break memcpy if \$rdx >= 256' -ex 'ignore 1 1000000' -ex 'run 13 1 16' -ex 'info breakpoints' /tmp/passed
EOF
exit 1

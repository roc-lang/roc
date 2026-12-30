#!/usr/bin/env bash
# Pin the code generated for an LZ77-style match-extension loop.
#
# test/cli/match_extension_codegen.roc is the inner loop compressors spend most
# of their time in: compare two positions in a byte list eight bytes at a time.
# Getting it from ~25 instructions per iteration down to ~11 took a specific
# combination of a bounds check the optimizer can hoist, a loop whose only exit
# is that check, and wrapping index arithmetic. Each of those is easy to undo by
# accident while changing something that looks unrelated, and nothing else in
# the test suite would notice.
#
# So this counts the instructions in the generated Roc entrypoint and fails if
# the number moves in either direction. A drop is as interesting as a rise: it
# usually means the fixture stopped measuring what it was written to measure.
#
# Counts are per target, because they legitimately differ, and every target is
# pinned so a regression on one cannot hide behind another. Targets are named
# explicitly rather than built natively, so the numbers do not depend on which
# machine runs the check.
set -euo pipefail

if ! command -v objdump >/dev/null 2>&1; then
    echo "objdump is required for the match extension codegen check" >&2
    exit 1
fi

roc_bin="$1"
repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
fixture="$repo_root/test/cli/match_extension_codegen.roc"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT

cd "$repo_root"

# target:expected-instruction-count
# arm64musl dropped from 91 to 82 when the aarch64 CPU model moved from
# cortex_a76 to generic plus the named AES and DotProd features, so that
# arm64musl binaries run on Armv8.0-A hardware. The whole count is one
# procedure, and the loop it pins is unchanged; what went away is scheduling
# driven by the cortex_a76 model, which unrolled this loop one step further.
# Fewer instructions here means less unrolling, not less work per byte.
# x64musl rose from 95 to 99 when the x86-64-v3 model was constrained to the
# instruction features declared by Roc's CPU contract. This prevents LLVM's
# named model from silently raising the runtime instruction floor.
# Both counts rose (x64musl 99 to 124, arm64musl 82 to 92) when generated
# procs and linked builtins gained inline hints: the surrounding list setup
# inlines into the procedure instead of staying behind calls. The pinned
# eight-byte compare loop is unchanged - load, load, compare, advance, with
# the from_le_bytes bounds test still doubling as the loop's termination.
# Evaluating the later position first makes its bounds check govern both reads.
# This keeps the fast loop to one bound branch per eight bytes when proven
# no-wrap arithmetic gives LLVM stronger induction-variable facts.
# Exact single-use inlining before ARC adds the release of the owned root
# argument list after its length is read. Restoring internal linkage to
# procedures not named by static-data relocations then lets LLVM optimize that
# body together with its exported roc_main wrapper. These transformations
# interact rather than adding their separate instruction-count changes: the
# resulting entrypoint totals are 106 on x64musl and 92 on arm64musl. The
# pinned compare loop itself is unchanged.
# A vectorization attempt after the main optimization pipeline reaches the
# fixture's `List.repeat` setup, which fills the buffer 32 bytes at a time
# through vector registers instead of a scalar store per element. That is why
# the two targets move in opposite directions: x64musl drops from 106 to 102
# and arm64musl rises from 92 to 94, where the rise is the splat and the wider
# store pair replacing a longer scalar sequence. The pinned compare loop is
# untouched, still load, load, compare, advance with the `from_le_bytes` bounds
# test doubling as the loop's termination.
# Separating saved list metadata from allocation lifetime releases the root
# argument list before the length arithmetic. ARM64 can then pair the length
# and capacity loads into one ldp, reducing 94 to 93 instructions. The pinned
# compare loop and vectorized List.repeat setup are unchanged.
# Always inlining procs that are a few straight-line statements changes the
# shape LLVM sees around the loop: on arm64musl the index the byte-by-byte tail
# resumes from is now materialized after the fast loop instead of before it,
# and the tail's two-instruction merge branch goes away, for a net 93 to 94.
# The pinned compare loop is unchanged, and x64musl stays at 102.
# Always inlining leaf procs of moderate size covers the fixture's extension
# function itself, so it now inlines ahead of the optimization pipeline instead
# of at LLVM's own later decision. On x64musl the compare loop is identical and
# the `List.repeat` fill loop takes a shorter induction form, 102 to 98. On
# arm64musl the compare loop carries one extra register move for its induction
# variable, ten instructions per eight bytes instead of nine, and the setup and
# tail are laid out differently, 94 to 100. The loop is still load, load,
# compare, advance with the `from_le_bytes` bounds test as its termination.
# The allocation size overflow guards leave both counts unchanged: they are
# comparisons, which fold away here because the sizes are known.
# x64musl dropped from 98 to 97 when this check stopped counting the int3
# padding after the entrypoint, which tracks alignment rather than code.
# List.repeat allocation setup calls the runtime allocator symbol directly, so
# no adapter address is materialized and no allocator callback is loaded. The
# compare, byte-tail, and fill loops keep their load, load, compare, advance
# shape.
# Emitting unchecked list append directly in LLVM exposes the List.repeat
# stores without the builtin call boundary. With bool_likely on List.get's
# successful bounds checks, the combined pipeline emits 94 instructions on
# each target. Both retain the guarded eight-byte load/compare loop, the
# guarded byte tail, and the first-difference bit count. The byte tail's
# out-of-bounds branches leave the hot loop.
# A crash exit now ends in a trap after the call to the host's crash handler,
# because a host must never return from `roc_crashed`. On x64musl that is one
# `ud2`, 94 to 95. On arm64musl the crash exit used to return a zeroed result
# to the caller, which needed its own epilogue; it is now the call and a `brk`,
# 94 to 90. The compare, byte-tail, and fill loops are unchanged.
# Runtime unrolling moved after the late vectorization attempt, which now sees
# the `List.repeat` fill loop before it is unrolled. On x64musl the fill goes
# from eight bytes per iteration to four 32-byte vector stores per iteration
# plus a byte-at-a-time remainder loop, 95 to 109. arm64musl is unchanged at
# 90. The compare loop keeps its load, load, compare, advance shape.
# The byte reads bound their index against a saturating limit, one
# comparison instead of a length test and a bound test. The compare loop is
# unchanged on both targets; the limit's setup ahead of the loop and the
# loop's exit branch take one more instruction on x64musl, 109 to 110, and
# three more on arm64musl, 90 to 93.
# A list's byte count is bounded by the largest signed pointer-sized integer,
# since its capacity word keeps a bit for the seamless-slice tag. The fixture's
# `List.repeat` length is only known at run time, so its allocation tests that
# bound: on x64musl a sign test on the length and a cold call to the crash,
# 110 to 113, with the compare loop unchanged. arm64musl goes from 93 to 91.
# Releasing an ordinary join parameter right after the join body's last read
# places the `bytes` decref right after `match_extension`, before comparing its
# result against `n`, instead of deferring the release to that branch. Both
# targets keep the pinned eight-byte compare loop and byte tail unchanged:
# x64musl goes from 113 to 114 and arm64musl goes from 91 to 90.
# On 64-bit ARM Linux every function a host can call through a pointer starts
# with a Branch Target Identification landing pad, and roc_main is one: its
# first instruction is `bti c`, 90 to 91. The loops are unchanged.
# Matching the `Try` that `from_le_bytes` returns folds into the bounds check
# that built it, so one comparison both admits the two reads and ends the loop:
# nine instructions per eight bytes on x64musl and ten on arm64musl. The byte
# tail tests its bound against one precomputed end. The totals are 108 on
# x64musl and 85 on arm64musl.
expectations=(
    "x64musl:108"
    "arm64musl:85"
)

failed=0

# Prints the entrypoint symbol's start address and size, both hexadecimal.
roc_main_extent() {
    objdump -t "$1" | awk '
        $NF ~ /^_?roc_main$/ {
            matches++
            start = $1
            size = $(NF - 1)
        }
        END {
            if (matches != 1) exit 1
            print start, size
        }
    '
}

count_objdump_instructions() {
    local extent
    local start_hex
    local size_hex
    local start_bytes
    local stop_bytes

    extent="$(roc_main_extent "$1")" || return 1
    start_hex="${extent%% *}"
    size_hex="${extent##* }"
    start_hex="${start_hex#0x}"
    size_hex="${size_hex#0x}"
    if [[ ! "$start_hex" =~ ^[0-9a-fA-F]+$ ]] || [[ ! "$size_hex" =~ ^[0-9a-fA-F]+$ ]]; then
        return 1
    fi

    start_bytes=$((16#$start_hex))
    stop_bytes=$((start_bytes + 16#$size_hex))

    # Stop at the symbol's end so int3 alignment padding is not counted.
    objdump -d --no-show-raw-insn \
        --start-address="$start_bytes" --stop-address="$stop_bytes" "$1" | awk '
        /^[[:space:]]+[0-9a-f]+:/ { count++ }
        END {
            if (count == 0) exit 1
            print count
        }
    '
}

count_aarch64_instructions() {
    local extent
    local size_hex
    local size_bytes

    extent="$(roc_main_extent "$1")" || return 1
    size_hex="${extent##* }"
    size_hex="${size_hex#0x}"
    if [[ ! "$size_hex" =~ ^[0-9a-fA-F]+$ ]]; then
        return 1
    fi

    size_bytes=$((16#$size_hex))
    if ((size_bytes % 4 != 0)); then
        return 1
    fi

    printf '%d\n' "$((size_bytes / 4))"
}

for entry in "${expectations[@]}"; do
    target="${entry%%:*}"
    expected="${entry##*:}"

    "$roc_bin" build --opt=speed --no-cache --target="$target" \
        --output="$tmp_dir/match-$target" "$fixture" >/dev/null

    case "$target" in
        arm64musl)
            # Every AArch64 instruction is four bytes. Counting the exact
            # entrypoint symbol size keeps this measurement independent of
            # host-specific disassembly formatting.
            actual="$(count_aarch64_instructions "$tmp_dir/match-$target")"
            ;;
        x64musl)
            actual="$(count_objdump_instructions "$tmp_dir/match-$target")"
            ;;
        *)
            echo "match extension codegen has no instruction counter for $target" >&2
            exit 1
            ;;
    esac

    if [ "$actual" = "$expected" ]; then
        echo "match extension codegen: $target has $actual instructions"
    else
        failed=1
        echo "match extension codegen changed on $target: expected $expected instructions, got $actual" >&2
    fi
done

if [ "$failed" -ne 0 ]; then
    cat >&2 <<'EOF'

Code generation for the match-extension loop changed. This is not automatically
a bug, but it is worth understanding before updating the numbers above.

To see what changed, build the fixture and disassemble the roc_main symbol:

    roc build --opt=speed --no-cache --target=<target> \
        --output=/tmp/match test/cli/match_extension_codegen.roc
    objdump -d --no-show-raw-insn /tmp/match

For arm64musl, `objdump -t /tmp/match` reports the entrypoint byte size;
AArch64 instructions are four bytes each.

For why a given instruction is there, set `dump_llvm_artifacts` to true in
src/cli/builder.zig to also get the optimized LLVM IR: that distinguishes a
decision made in the middle end from one made during instruction selection,
which the final disassembly alone cannot.
EOF
    exit 1
fi

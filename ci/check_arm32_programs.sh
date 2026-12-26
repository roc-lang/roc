#!/usr/bin/env bash
# Build Roc programs for arm32musl with the dev backend and run them under
# qemu-arm-static on the arm32 CPU floor. Cortex-A9 is ARMv7-A with VFPv3-D32
# and NEON and no integer divide, so an instruction above the floor raises
# SIGILL.
#
# Runs in a prepared fixture tree that holds the int and fx platforms' hosts.
set -euo pipefail

# The int app's reference output comes from its x64musl build, run natively.
if [ "$(uname -s)" != "Linux" ] || [ "$(uname -m)" != "x86_64" ]; then
    echo "the arm32 programs check needs a Linux x86-64 host: it runs arm32 executables under qemu-arm-static and an x64musl one natively" >&2
    exit 1
fi

if ! command -v qemu-arm-static >/dev/null 2>&1; then
    echo "qemu-arm-static is required for the arm32 programs check (Debian and Ubuntu: apt install qemu-user-static)" >&2
    exit 1
fi

roc_bin="$1"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT

run_arm32() {
    qemu-arm-static -cpu cortex-a9 "$@"
}

build_arm32() {
    local output="$1" source="$2"
    "$roc_bin" build --opt=dev --target=arm32musl --no-cache --output="$tmp_dir/$output" "$source" >/dev/null
}

# Heap addresses differ between runs and between targets.
mask_addresses() {
    sed -E 's/0x[0-9a-f]+/0xADDRESS/g'
}

# The int platform's test app must print what its x64musl build prints.
"$roc_bin" build --target=x64musl --no-cache --output="$tmp_dir/int-x64musl" test/int/app.roc >/dev/null
build_arm32 int-arm32 test/int/app.roc
"$tmp_dir/int-x64musl" | mask_addresses >"$tmp_dir/int-expected.txt"
run_arm32 "$tmp_dir/int-arm32" | mask_addresses >"$tmp_dir/int-actual.txt"
diff -u "$tmp_dir/int-expected.txt" "$tmp_dir/int-actual.txt"

# The self-checking SIMD corpus prints its PASS line only when every SIMD
# operation matches its scalar reference.
build_arm32 simd-differential test/simd/differential.roc
echo | run_arm32 "$tmp_dir/simd-differential" | grep -Fx "PASS simd differential"

# Every arm32 frame is 16-aligned: the host reports whether the result slot of
# a 16-aligned record is, at several call depths.
build_arm32 stack-alignment test/fx/stack_alignment.roc
run_arm32 "$tmp_dir/stack-alignment" >"$tmp_dir/stack-alignment.txt"
printf '%s\n' "1.0 True" "2.0 True." "3.0 True.." "4.0 True..." "5.0 True 1!" "6.0 True 2!!" >"$tmp_dir/stack-alignment-expected.txt"
diff -u "$tmp_dir/stack-alignment-expected.txt" "$tmp_dir/stack-alignment.txt"

# Hosted calls whose arguments and results the backend must place exactly:
# register pairs, stack spill, split records, float back-fill and a hidden
# result pointer. A value read from the wrong place prints another number.
build_arm32 abi-call-shapes test/fx/abi_call_shapes.roc
run_arm32 "$tmp_dir/abi-call-shapes" >"$tmp_dir/abi-call-shapes.txt"
printf '%s\n' \
    "i32_i64: 35000000003 -35000000003" \
    "three_i32_i64: 4000000000321" \
    "two_i32_triple: 54321" \
    "f64_f32_f64: 336.5" \
    "f32_f64_f32: 335.5" \
    "nine_f64: 285" \
    "triple_from: 7 14 21" \
    "quad_from: 1.5 3 4.5 6" \
    "f64 round trip: -4613937818241073152 -1.5" \
    >"$tmp_dir/abi-call-shapes-expected.txt"
diff -u "$tmp_dir/abi-call-shapes-expected.txt" "$tmp_dir/abi-call-shapes.txt"

# Host.get_greeting!'s argument is a struct holding a struct, which the fx host
# receives through C.
build_arm32 greeting test/fx/hosted_effect_opaque_with_data.roc
run_arm32 "$tmp_dir/greeting" | grep -Fx "Hello, World!"

# A file without a platform header, built against the default platform, whose
# startup code passes the arguments.
build_arm32 default-args test/echo/issue_10492_build_args.roc
run_arm32 "$tmp_dir/default-args" aaa bbb ccc | grep -Fx "[aaa][bbb][ccc]"

# Its startup code checks the CPU floor first: on a CPU below it, the program
# prints why to stderr and exits with status 1.
expect_refused() {
    local cpu="$1" reason="$2" status=0
    qemu-arm-static -cpu "$cpu" "$tmp_dir/default-args" aaa >"$tmp_dir/refused-stdout.txt" 2>"$tmp_dir/refused-stderr.txt" || status=$?
    if [ "$status" != 1 ]; then
        echo "default-args under -cpu $cpu: expected exit status 1, got $status" >&2
        exit 1
    fi
    diff -u /dev/null "$tmp_dir/refused-stdout.txt"
    printf '%s\n' \
        "Error: this CPU can't run this program." \
        "It was built for an ARMv7-A CPU with VFPv3 and NEON." \
        "$reason" \
        "Every Raspberry Pi has such a CPU, except the Pi 1, Zero and Zero W." |
        diff -u - "$tmp_dir/refused-stderr.txt"
}
# ARMv7-A without NEON.
expect_refused cortex-a9,neon=off,vfp-d32=off "This CPU has no NEON."
# ARMv7-R, VFPv3-D16 without NEON.
expect_refused cortex-r5f "This CPU has no NEON."
# ARMv6 with VFPv2 (Raspberry Pi 1): nothing above ARMv6 may run first.
expect_refused arm1176 "This CPU has neither VFPv3 nor NEON."
# NEON without VFP, which only qemu offers.
expect_refused cortex-a9,vfp=off "This CPU has no VFPv3."

echo "arm32 programs check passed"

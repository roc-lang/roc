#!/usr/bin/env bash
# Run roc's arm32 entry, in a program that starts at the same symbol, under
# qemu-arm-static on the CPU floor and on CPUs below it. Below the floor it
# must print the message to stderr and exit with status 1 before anything
# built for the floor runs; on the floor it must start the program with its
# arguments.
set -euo pipefail

if ! command -v qemu-arm-static >/dev/null 2>&1; then
    echo "qemu-arm-static is required for the arm32 CPU floor check (Debian and Ubuntu: apt install qemu-user-static)" >&2
    exit 1
fi

program="$1"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT

# The floor: ARMv7-A with VFPv3-D32 and NEON.
qemu-arm-static -cpu cortex-a9 "$program" aaa bbb >"$tmp_dir/stdout" 2>"$tmp_dir/stderr"
echo "[aaa][bbb]" | diff -u - "$tmp_dir/stdout"
diff -u /dev/null "$tmp_dir/stderr"

# A CPU below the floor and the line that names what it lacks.
expect_refused() {
    local cpu="$1" reason="$2" status=0
    qemu-arm-static -cpu "$cpu" "$program" aaa >"$tmp_dir/stdout" 2>"$tmp_dir/stderr" || status=$?
    if [ "$status" != 1 ]; then
        echo "-cpu $cpu: expected exit status 1, got $status" >&2
        exit 1
    fi
    diff -u /dev/null "$tmp_dir/stdout"
    printf '%s\n' \
        "Error: this CPU can't run roc." \
        "This build of roc needs an ARMv7-A CPU with VFPv3 and NEON." \
        "$reason" \
        "Every Raspberry Pi has such a CPU, except the Pi 1, Zero and Zero W." |
        diff -u - "$tmp_dir/stderr"
}

# ARMv7-A without NEON.
expect_refused cortex-a9,neon=off,vfp-d32=off "This CPU has no NEON."
# ARMv7-R, VFPv3-D16 without NEON.
expect_refused cortex-r5f "This CPU has no NEON."
# ARMv6 with VFPv2 (Raspberry Pi 1): nothing above ARMv6 may run first.
expect_refused arm1176 "This CPU has neither VFPv3 nor NEON."
# NEON without VFP, which only qemu offers.
expect_refused cortex-a9,vfp=off "This CPU has no VFPv3."

echo "arm32 CPU floor check passed"

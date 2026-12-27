#!/usr/bin/env bash
#
# Verify that an optimized default-platform program's crash and stack-overflow
# backtraces name exactly the Roc functions on the call stack, on the Linux
# machine this runs on. The runtime walks the stack with each architecture's
# own registers and unwind rules, so this has to run on each architecture.
set -euo pipefail

roc_bin="$(realpath "$1")"
tmp_dir="$(mktemp -d)"
trap 'rm -rf -- "$tmp_dir"' EXIT
cd "$tmp_dir"

# Each function calls itself for a large argument, so that none is inlined.
# With no argument `inner` crashes, and with one it overflows the stack.
cat > app.roc <<'ROC'
main! = |args| {
    echo!("before")
    echo!("${outer(args.len()).to_str()}")
    Ok({})
}

outer : U64 -> U64
outer = |n| if n > 9 { outer(n - 1) + 1 } else { middle(n) + 2 }

middle : U64 -> U64
middle = |n| if n > 9 { middle(n - 1) + 1 } else { inner(n) + 3 }

inner : U64 -> U64
inner = |n| if n > 0 { inner(n + 1) + 1 } else { crash "boom" }
ROC

# The names in the backtrace on stdin, one per line, with repeats collapsed.
names() {
    sed -e 's/\x1b\[[0-9;]*m//g' | sed -n '/^Backtrace:$/,$p' | awk 'NR > 1 && NF { print $1 }' | uniq
}

expect() { # what expected actual
    if [[ "$3" != "$2" ]]; then
        printf '%s: expected the backtrace to name\n%s\nbut it named\n%s\n' "$1" "$2" "$3" >&2
        exit 1
    fi
}

for opt in speed size; do
    "$roc_bin" build "--opt=$opt" --debug --no-cache --output=app app.roc >/dev/null

    ./app >crash.out 2>crash.err && { echo "--opt=$opt: the crash exited successfully" >&2; exit 1; }
    expect "--opt=$opt crash" "$(printf '%s\n' inner middle outer)" "$(names <crash.err | head -n 3)"
    if names <crash.err | grep -qx 'Echo.line!'; then
        echo "--opt=$opt crash: the backtrace names Echo.line!, which had returned" >&2
        exit 1
    fi

    ./app overflow >overflow.out 2>overflow.err && { echo "--opt=$opt: the overflow exited successfully" >&2; exit 1; }
    grep -q 'overflowed its stack memory' overflow.err
    expect "--opt=$opt overflow" inner "$(names <overflow.err)"
done
echo "crash backtrace check passed on $(uname -m)"

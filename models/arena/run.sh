#!/usr/bin/env bash
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
REPO="$(cd "$ROOT/../.." && pwd)"
LEAN_DIR="$ROOT/lean"

cmd_optable() {
  local tmp
  tmp="$(mktemp)"
  trap 'rm -f "$tmp"' RETURN
  zig run --cache-dir "${TMPDIR:-/tmp}/rocarena-zig-cache" \
    --dep lowlevel \
    -Mroot="$ROOT/tools/optable.zig" \
    -Mlowlevel="$REPO/src/base/LowLevel.zig" \
    2> "$tmp"
  mv "$tmp" "$LEAN_DIR/RocArena/OpTable.lean"
  echo "wrote $LEAN_DIR/RocArena/OpTable.lean"
}

cmd_check_axioms() {
  local out
  out="$(lake -d "$LEAN_DIR" env lean --stdin <<'EOF'
import RocArena
#print axioms RocArena.escape_join_lub
#print axioms RocArena.alignUp_minimal
#print axioms RocArena.slow_path_max_pad_sufficient
#print axioms RocArena.slow_path_slab_capacity_sufficient
#print axioms RocArena.step_preserves_invariant
#print axioms RocArena.multistep_preserves_invariant
#print axioms RocArena.no_uaf_on_live_deref
#print axioms RocArena.no_dangling_interior_ptr
#print axioms RocArena.no_interior_heap_leak_on_teardown
#print axioms RocArena.no_rc_op_on_non_heap
#print axioms RocArena.caller_arena_return_survives_teardown
#print axioms RocArena.stack_slot_unique_occupancy
#print axioms RocArena.step_simulates_heap
#print axioms RocArena.multistep_simulates_heap
#print axioms RocArena.promoted_observable_equiv
#print axioms RocArena.optable_populated
#print axioms RocArena.arena_compat_never_observes_refcount
#print axioms RocArena.arena_compat_never_mutates_memory
#print axioms RocArena.arena_compat_never_checks_uniqueness
#print axioms RocArena.arena_compat_never_consumes_args
#print axioms RocArena.arena_compat_never_shares_args
#print axioms RocArena.arena_compat_retain_result_requires_non_ptr
#print axioms RocArena.arena_compat_may_allocate_only_fresh_alloc
#print axioms RocArena.arena_compat_retain_args_only_fresh_alloc
#print axioms RocArena.arena_compat_may_rc_strictly_bounded
#print axioms RocArena.arena_compat_rejects_critical_unsafe_ops
#print axioms RocArena.arena_compat_borrowed_projections_exact
#print axioms RocArena.arena_compat_fresh_allocs_present
EOF
)"
  if printf '%s\n' "$out" | grep -qE 'sorryAx|Lean\.ofReduceBool|Lean\.trustCompiler'; then
    echo "ERROR: non-standard axiom detected in RocArena theorems:" >&2
    printf '%s\n' "$out" >&2
    exit 1
  fi
  echo "axiom audit: PASS (zero sorryAx, zero native_decide, zero custom axioms)"
}

cmd_check() {
  # 1. Verify OpTable.lean is up to date with src/base/LowLevel.zig.
  local tmp
  tmp="$(mktemp)"
  trap 'rm -f "$tmp"' RETURN
  zig run --cache-dir "${TMPDIR:-/tmp}/rocarena-zig-cache" \
    --dep lowlevel \
    -Mroot="$ROOT/tools/optable.zig" \
    -Mlowlevel="$REPO/src/base/LowLevel.zig" \
    2> "$tmp"
  if ! diff -u "$LEAN_DIR/RocArena/OpTable.lean" "$tmp"; then
    echo "ERROR: RocArena/OpTable.lean is out of sync with src/base/LowLevel.zig. Run: models/arena/run.sh optable" >&2
    exit 1
  fi

  # 2. Forbid sorry, custom axioms, and native_decide in non-comment Lean code
  #    (backed up unconditionally by the kernel `#print axioms` audit below).
  if python3 - "$LEAN_DIR" <<'PY'
import pathlib, re, sys
root = pathlib.Path(sys.argv[1])
bad = []
for p in sorted(list((root / "RocArena").glob("*.lean")) + [root / "RocArena.lean", root / "Main.lean"]):
    text = p.read_text()
    # Strip block comments /- ... -/ and line comments -- ...
    text = re.sub(r'/-.*?-/', '', text, flags=re.S)
    for idx, line in enumerate(text.splitlines(), 1):
        code = re.sub(r'--.*$', '', line)
        if re.search(r'\bsorry\b|\baxiom\b|\bnative_decide\b', code):
            bad.append(f"{p}:{idx}: {line.strip()}")
if bad:
    print("\n".join(bad), file=sys.stderr)
    sys.exit(1)
PY
  then
    :
  else
    echo "ERROR: forbidden sorry, axiom, or native_decide found in Lean sources." >&2
    exit 1
  fi

  # 3. Build all modules and executable in Lean 4 kernel.
  lake -d "$LEAN_DIR" build

  # 4. Run kernel axiom audit and verification summary binary.
  cmd_check_axioms
  "$LEAN_DIR/.lake/build/bin/rocarena"
}

case "${1:-check}" in
  optable) cmd_optable ;;
  check) cmd_check ;;
  *)
    echo "usage: $0 {optable|check}" >&2
    exit 2
    ;;
esac

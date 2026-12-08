#!/usr/bin/env bash
# models/arena/run.sh
#
#   optable   regenerate lean/RocArena/OpTable.lean and lean/RocArena/OpVerdict.lean
#   check     fail unless both generated files are current, the sources contain no
#             sorry/axiom/native_decide, `lake build` succeeds, and every audited
#             theorem depends only on Lean's three standard axioms
set -euo pipefail

ROOT="$(cd "$(dirname "$0")" && pwd)"
REPO="$(cd "$ROOT/../.." && pwd)"
LEAN_DIR="$ROOT/lean"
ZIG_CACHE="${TMPDIR:-/tmp}/rocarena-zig-cache"
PREDICATE_NAME="isArenaCompatibleLowLevel"

# Write RocArena/OpTable.lean (from src/base/LowLevel.zig) to "$1".
gen_optable() {
  zig run --cache-dir "$ZIG_CACHE" \
    --dep lowlevel \
    -Mroot="$ROOT/tools/optable.zig" \
    -Mlowlevel="$REPO/src/base/LowLevel.zig" \
    2> "$1"
}

# Write RocArena/OpVerdict.lean to "$1": the verdicts of the compiler's own
# isArenaCompatibleLowLevel. src/lir/escape_arena.zig cannot be compiled on its own
# (it imports the LIR module graph), so the function's source text is cut out of it
# into a one-function module that needs only LowLevel. If the function is renamed,
# moved or its signature changes, extraction fails and so does this script.
gen_verdicts() {
  local out="$1" work
  work="$(mktemp -d)"
  python3 - "$REPO/src/lir/escape_arena.zig" "$work/predicate.zig" "$PREDICATE_NAME" <<'PY'
import pathlib, sys
src_path, out_path, name = sys.argv[1], sys.argv[2], sys.argv[3]
lines = pathlib.Path(src_path).read_text().splitlines()
sig = "fn %s(op: LIR.LowLevel, rc: LIR.LowLevel.RcEffect, target_is_ptr: bool) bool {" % name
starts = [i for i, line in enumerate(lines) if line == sig]
if len(starts) != 1:
    sys.exit("ERROR: expected exactly one line `%s` in %s, found %d" % (sig, src_path, len(starts)))
end = next((i for i in range(starts[0], len(lines)) if lines[i] == "}"), None)
if end is None:
    sys.exit("ERROR: %s in %s has no closing brace at column 0" % (name, src_path))
body = "\n".join(lines[starts[0]:end + 1])
pathlib.Path(out_path).write_text(
    "const LIR = struct {\n"
    "    pub const LowLevel = @import(\"lowlevel\").LowLevel;\n"
    "};\n\n"
    "pub " + body + "\n")
PY
  zig run --cache-dir "$ZIG_CACHE" \
    --dep lowlevel --dep predicate \
    -Mroot="$ROOT/tools/compat_verdicts.zig" \
    -Mlowlevel="$REPO/src/base/LowLevel.zig" \
    --dep lowlevel \
    -Mpredicate="$work/predicate.zig" \
    2> "$out"
  rm -rf "$work"
}

cmd_optable() {
  local tmp
  tmp="$(mktemp -d)"
  gen_optable "$tmp/OpTable.lean"
  gen_verdicts "$tmp/OpVerdict.lean"
  mv "$tmp/OpTable.lean" "$LEAN_DIR/RocArena/OpTable.lean"
  mv "$tmp/OpVerdict.lean" "$LEAN_DIR/RocArena/OpVerdict.lean"
  rmdir "$tmp"
  echo "wrote $LEAN_DIR/RocArena/OpTable.lean"
  echo "wrote $LEAN_DIR/RocArena/OpVerdict.lean"
}

# Every theorem named here must depend on nothing but propext, Classical.choice and
# Quot.sound. A name that no longer exists makes `lean` fail, which fails the script.
AUDITED_THEOREMS=(
  escape_join_lub
  escape_leq_antisymm
  alignUp_ge
  alignUp_dvd
  alignUp_minimal
  fast_path_in_bounds
  slow_path_max_pad_sufficient
  slow_path_slab_capacity_sufficient
  initState_invariant
  step_preserves_invariant
  run_preserves_invariant
  reachable_invariant
  read_returns_live_payload
  no_dangling_interior_ptr
  promoted_cell_holds_no_heap_ptr
  rc_step_targets_live_heap
  promoted_cells_see_no_rc_traffic
  stack_slot_unique_occupancy
  arena_cells_disjoint_below_cursor
  marks_nested
  own_region_return_resets_to_mark
  caller_region_return_keeps_arena
  loop_backedge_resets_to_mark
  step_simulates_heap
  run_simulates_heap
  promoted_observable_equiv
  heap_cells_persist
  heap_run_cells_persist
  heap_read_exact
  stale_read_not_simulated
  witnessGood_reachable
  unguarded_reset_breaks_agreement
  lean_predicate_agrees_with_zig
  arena_compat_general_branch_is_definitional
  optable_populated
  arena_compat_never_observes_refcount
  arena_compat_never_mutates_memory
  arena_compat_never_checks_uniqueness
  arena_compat_never_consumes_args
  arena_compat_never_shares_args
  arena_compat_retain_result_requires_non_ptr
  arena_compat_may_allocate_only_fresh_alloc
  arena_compat_retain_args_only_fresh_alloc
  arena_compat_may_rc_strictly_bounded
  arena_compat_rejects_critical_unsafe_ops
  arena_compat_borrowed_projections_exact
  arena_compat_fresh_allocs_present
)

cmd_check_axioms() {
  local input out name
  input="import RocArena"$'\n'
  for name in "${AUDITED_THEOREMS[@]}"; do
    input+="#print axioms RocArena.$name"$'\n'
  done
  out="$(printf '%s' "$input" | lake -d "$LEAN_DIR" env lean --stdin)"
  AUDIT_OUT="$out" python3 - "${#AUDITED_THEOREMS[@]}" <<'PY'
import os, re, sys
expected = int(sys.argv[1])
allowed = {"propext", "Classical.choice", "Quot.sound"}
text = " ".join(os.environ["AUDIT_OUT"].split())
none = re.findall(r"'RocArena\.[\w.]+' does not depend on any axioms", text)
some = re.findall(r"'(RocArena\.[\w.]+)' depends on axioms: \[([^\]]*)\]", text)
bad = []
for name, axioms in some:
    extra = {a.strip() for a in axioms.split(",")} - allowed
    if extra:
        bad.append("%s: %s" % (name, ", ".join(sorted(extra))))
if bad:
    sys.exit("ERROR: non-standard axioms:\n  " + "\n  ".join(bad))
if len(none) + len(some) != expected:
    sys.exit("ERROR: audited %d theorems, expected %d" % (len(none) + len(some), expected))
print("axiom audit: PASS (%d theorems; only propext, Classical.choice, Quot.sound)" % expected)
PY
}

cmd_check() {
  # 1. Both generated files must match what the Zig sources produce now.
  local tmp
  tmp="$(mktemp -d)"
  gen_optable "$tmp/OpTable.lean"
  if ! diff -u "$LEAN_DIR/RocArena/OpTable.lean" "$tmp/OpTable.lean"; then
    echo "ERROR: RocArena/OpTable.lean is out of sync with src/base/LowLevel.zig. Run: models/arena/run.sh optable" >&2
    exit 1
  fi
  gen_verdicts "$tmp/OpVerdict.lean"
  if ! diff -u "$LEAN_DIR/RocArena/OpVerdict.lean" "$tmp/OpVerdict.lean"; then
    echo "ERROR: RocArena/OpVerdict.lean is out of sync with $PREDICATE_NAME in src/lir/escape_arena.zig (or with src/base/LowLevel.zig)." >&2
    echo "Run: models/arena/run.sh optable, then update the Lean predicate in RocArena/Syntax.lean until lean_predicate_agrees_with_zig builds." >&2
    exit 1
  fi
  rm -rf "$tmp"

  # 2. No sorry, axiom declaration or native_decide in non-comment Lean code.
  if ! python3 - "$LEAN_DIR" <<'PY'
import pathlib, re, sys
root = pathlib.Path(sys.argv[1])
bad = []
for p in sorted(list((root / "RocArena").glob("*.lean")) + [root / "RocArena.lean", root / "Main.lean"]):
    text = p.read_text()
    text = re.sub(r'/-.*?-/', lambda m: "\n" * m.group(0).count("\n"), text, flags=re.S)
    for idx, line in enumerate(text.splitlines(), 1):
        code = re.sub(r'--.*$', '', line)
        if re.search(r'\bsorry\b|\baxiom\b|\bnative_decide\b', code):
            bad.append(f"{p}:{idx}: {line.strip()}")
if bad:
    print("\n".join(bad), file=sys.stderr)
    sys.exit(1)
PY
  then
    echo "ERROR: forbidden sorry, axiom, or native_decide found in Lean sources." >&2
    exit 1
  fi

  # 3. Build every module and the summary executable. `lean_predicate_agrees_with_zig`
  #    fails here if the Lean predicate differs from the Zig verdicts.
  lake -d "$LEAN_DIR" build

  # 4. Axiom audit and summary.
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

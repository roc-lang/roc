# TODO: Builtin Oracles Completion & Upstream Issue Plan (PR #13883)

> **Temporary.** Delete each task section as it lands. Delete this file completely once the final task completes.
> Track every compiler bug's root cause, regression test SHA, and fix SHA in `ORACLES_ISSUES_LOG.md` so we can file clean upstream GitHub issues on `roc-lang/roc` at the end while the oracle suite lands independently.

## Ground Rules (mandatory for every agent & human)

1. **Read `AGENTS.md` and `design.md` first.** No workarounds, fallbacks, or heuristics; compiler invariants are debug assertions only (`unreachable` in release).
2. **Fast host-only debug loop ONLY until Wave 3** (aligned with `AGENTS.md`—never run full `zig build roc`, full `zig build minici`, or `ReleaseFast` during inner loops; never report Debug compiler runtime timings):
   - **Iterative edit/rebuild loop (preferred whenever making multiple edits):** run a background watch loop `zig build roc-debug -Dhost-only -Dincremental --watch` (add `-Dstrip=true` when debugger line info is not needed). Zig 0.17 keeps the incremental compiler process alive only under `--watch`, cutting rebuilds to ~1 s (CLI) / ~5–13 s (eval/LIR). Do **not** pass `-Dincremental` on one-shot builds.
   - **One-shot debug build:** `zig build roc-debug` or `zig build roc-debug -Dhost-only` (~15 s; add `-Dstrip=true` for ~14 s / ~1 GB RSS).
   - **Targeted unit/eval tests (always pass `-Dhost-only` + tight filters):** `zig build run-test-zig-module-lir -Dhost-only -- --test-filter "..."`, `run-test-zig-module-check -Dhost-only`, `run-test-zig-module-postcheck -Dhost-only`, `run-test-eval -Dhost-only -- --filter "..."` (avoid unfiltered `run-test-eval` during inner loops because its 70 `.serial = true` deep-nesting cases in `eval_deep_nesting_tests.zig` run 1-by-1 at the end).
   - **CLI tests:** `zig build run-test-cli -Dhost-only -- --suite <suite> --filter "<filter>"` (add `--llvm-only` only when specifically verifying `--opt=size`/`--opt=speed`).
   - **Oracle smoke:** `python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke <target>`.
   - **Routine broader sweep (when needed):** `zig build minici -- --minici-fast`.
3. **Every compiler fix requires:**
   - A regression test outside `test/builtin-oracles/` proven to fail before the fix and pass after it.
   - Independent review before cherry-picking/merging onto `builtin-oracles`.
4. **Continuous cleanup & logging on EVERY integration (Coordinator-only):**
   - Always place temporary task worktrees under `/home/lbw/Documents/Github/roc-oracles-<task>` (never on `/`).
   - Cherry-pick/merge the reviewed fix onto `builtin-oracles`.
   - Immediately remove the task's temporary git worktree (`git worktree remove`) and delete its local scratch branch.
   - Remove the completed task section from this `TODO.md`.
   - Record discovery source, root cause, regression test SHA, and fix SHA(s) in `ORACLES_ISSUES_LOG.md`.
   - Record any contract/doc decisions in PR #13883's `## Decisions` section (describe `Dec` only as a fixed-point decimal).

## Current State

- **Already landed & removed from this list:** `T-capture-entry`, `T-segv` (core + hardening), `T-errstop` (both fixes + tests), `T-maptry` (upstream PR #13914 + oracle fix), `T-lebytes`, `T-unique` (`d178147ab6`..`12fd9983b8`, reviewed & integrated), `T-codec-dicthash-size` (`dbba7f65a6`), and `T-roc-debug` (draft PR #14028, merged into `builtin-oracles` at `857b34265b`).
- **Stale worktrees:** 42 stale worktrees (37 `roc-oracles*` + 5 root-partition snap worktrees) already pruned. Active worktrees:
  - `/home/lbw/Documents/Github/roc-oracles` (`builtin-oracles` @ `857b34265b`+tracking)
  - `/home/lbw/Documents/Github/roc-oracles-fix-polyconst` (`fix/fix-polyconst` @ `b8c4682849`)
  - `/home/lbw/Documents/Github/roc-oracles-fix-dispatch` (`fix/fix-dispatch` @ `2855e2b15b`)
  - `/home/lbw/Documents/Github/roc-oracles-fix-codec` (`fix/fix-codec` @ `b1c879a89e`—**reference only, do not merge**)

## Execution Waves

- **Wave 1 (6 parallel tracks from `builtin-oracles`):** `T-polyconst` (priority—unblocks Wave 2), `T-dispatch`, `T-simdstore`, `T-delayed`, `T-rowjoin`, `T-intrange-boxy`.
- **Wave 2 (after `T-polyconst`):** `T-codec` Task 1 (design-first) + Task 2 (Bug D).
- **Wave 3 (final gate—after ALL tasks above are removed):** `listHoTry` mutation sweep → full Debug smoke → file clean upstream GitHub issues from `ORACLES_ISSUES_LOG.md` → delete `TODO.md` & `ORACLES_ISSUES_LOG.md` → final `ReleaseFast` smoke + single full `zig build minici`.

---

## Wave 1 Tasks (Parallel)

### T-polyconst: One runtime representation for closed codec types (coded, verification incomplete—unblocks T-codec)

Worktree `/home/lbw/Documents/Github/roc-oracles-fix-polyconst`, branch `fix/fix-polyconst` @ `b8c4682849` (based on `38aad597b5`):
- `1cf841d14d` (fix 1), `969bcdf6a3` (comment fixup—fold via autosquash), `b8c4682849` (fix 2).
- Decision ("a closed codec type has exactly one runtime representation", "a generated `ParseTagUnionSpec` carries its payload parsers") is already in PR #13883's Decisions.

Root cause: a closed `FieldNames(S)` / `FieldName(S)` / `ParseTagUnionSpec(S, …)` got the public view wherever no producer reached it inside the draft (function values carried as data, polymorphic-constant instance roots), disagreeing with format methods under a codec contract.

Next steps (use fast debug loop):
1. Rebase onto Wave 0 `builtin-oracles` (inherits `roc-debug`) and squash fixup `969bcdf6a3`.
2. Run `zig build run-test-eval -Dhost-only` (fix 2 + PTUS tests have not been through it yet) and prove new eval tests fail pre-fix.
3. Run `zig build run-test-cli -Dhost-only -- --suite subcommands --filter FieldNames --filter parse_tag_union --filter ParseTagUnionSpec --filter 'issue 13052' --filter parser --filter Parser --filter 'field names'` and platforms suite with `--filter field_names --filter parser --filter record_parser`.
4. Run oracle smoke: `heFieldNames`, `heCodecDispatch`, `elemsTryCodec`, `elemsSetCodec`.
5. Decide whether the remaining `freezeRelations` sites (const roots, template instantiation) also need `materializePendingCodecViews`.
6. Get independent review, integrate onto `builtin-oracles`, remove worktree `/home/lbw/Documents/Github/roc-oracles-fix-polyconst`, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

### T-dispatch: Unresolved `parser_for` dispatch passes `roc check` (coded, needs final verification & re-review)

Worktree `/home/lbw/Documents/Github/roc-oracles-fix-dispatch`, branch `fix/fix-dispatch` @ `2855e2b15b` (based on `0a9d94d48e`).
- Decision (rule (a), already recorded in PR #13883): a lambda parameter never excuses an unresolved body-required `where` contract.
- Fix in `src/check/Check.zig`: `lambda_param_pinnable` pins value dispatches only; `receiverIsInstantiatedArgument` replaces `instantiationArgumentsCanPin` (including `!use_is_called`).

Next steps (use fast debug loop):
1. Rebase onto Wave 0 `builtin-oracles` and squash `f6058cac33` + `2855e2b15b` into one root-cause commit.
2. Run `zig build roc-debug -Dhost-only`, `zig build run-test-zig-module-check -Dhost-only`, `zig build run-snapshot-tool -Dhost-only`, filtered `zig build run-test-cli -Dhost-only`, and `zig build run-test-eval -Dhost-only`.
3. Verify the reviewer's corpus (`c02, c03, c09–c13, c17, c18, c24–c26, c29, c32, c33, c35, c43, c44`, confirming `c13` is rejected) and confirm new tests fail pre-fix.
4. Send for re-review, integrate onto `builtin-oracles`, remove worktree `/home/lbw/Documents/Github/roc-oracles-fix-dispatch`, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

### T-simdstore: ARC certifier loses discriminant→container link at join body (root cause known)

Create fresh worktree from Wave 0 `builtin-oracles`. Affects `simdStore` (`store!`): `"payload read of discriminant 1 on a value proven to hold discriminant 0"`. **Emitted LIR is correct**; the certifier walks an infeasible arm after `jump j284` reusing discriminant local `l5867`.

Root cause in `src/lir/arc_certify.zig`:
- `stateFromSummary` rebuilds a join body's state from `LocalSummary`, which carries `known_variant` per value but not `State.variant_discriminants`, so `switch_stmt` pruning cannot find the container.

Next steps:
1. Add a `CertifyTest` unit test modelled on `certifyKnownVariantJoin` (bind RC tag union, `disc = ref.discriminant tag`, switch on `disc` with default arm declaring `join J`, remainder `jump J`, J's body switching on `disc` with `case 1: ref.tag_payload_struct tag v1`) and confirm it fails at HEAD.
2. Add a `variant_discriminants` summary component (mapping discriminant local → container dense repr, met by intersection over incoming jumps), include in `summaryDigest` and summary merging, re-establish via `setVariantDiscriminant` in `stateFromSummary`, and document in `design.md` ("Debug Borrow Certifier").
3. Verify `zig build run-test-zig-module-lir` and `python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke simdStore`.
4. Get independent review, integrate, remove temporary worktree, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

### T-delayed: `lambda_solve` "delayed image was expanded … after the group finished"

Create fresh worktree from Wave 0 `builtin-oracles`. Affects `fdDecRange`, `fdDecRangeLen`, `convNumeral`, `intRange` (`roc build` panics; `roc check` passes).

Path: `finishSolve` (`src/postcheck/lambda_solved/solve.zig:1718`, final `eraseCallablesHeldByBoxesFrom(0)`) → `markErasedCallablesReachedByTypeInner` (`:3028`) → `unify(func.callable, erased)` (`:3073`) → `processUnifyPair` (`:4495`) → `expandImage` → `imageIsSealed` (`:1190`).
Hypotheses:
- (a) `generalizeGroup` creates/leaves images after `finishBindingGroup`'s erasure walk.
- (b) A root-group box reaches images whose chain `home` is a sealed group (`consChain` sets `.home = outer_row.home`).

Next steps:
1. Instrument `expandImage` to log box var + group, image inst/home/group/`isGeneric`, path from box to image, and whether var was created in `generalizeGroup` to decide (a) vs (b).
2. Reduce to a minimal eval regression test in `src/eval/test/eval_regression_repros.zig`.
3. Fix the stage `design.md` assigns (**do not weaken the invariant**).
4. Verify all 4 oracle targets (`fdDecRange`, `fdDecRangeLen`, `convNumeral`, `intRange`) + `run-test-zig-module-postcheck -Dhost-only` + `run-test-eval -Dhost-only`.
5. Get independent review, integrate, remove temporary worktree, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

### T-rowjoin: "row join value and destination had different representations"

Create fresh worktree from Wave 0 `builtin-oracles`. Affects `elemsIterPipeline`.
Assert in `rowWidenStep` (`src/postcheck/solved_lir_lower.zig:7813–7830`) fires on a function body's return expression; `Lambda Solved`'s `relateReturnedExpr` (`src/postcheck/lambda_solved/solve.zig:2382–2385`) either missed a `row_join_edges` entry or left a mismatch in a callable slot/capture inside `Iter`.

Next steps:
1. Add temporary logging before the assert printing `current_fn` and both types to identify the exact spec and differing position.
2. Reduce to a standalone repro and add an eval/echo regression test.
3. Fix the stage that failed to record or relate the edge (do not weaken the assert).
4. Verify `elemsIterPipeline` smoke + `run-test-zig-module-postcheck -Dhost-only` + `run-test-eval -Dhost-only`.
5. Get independent review, integrate, remove temporary worktree, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

### T-intrange-boxy: `.boxy` `Iter` steps allocate per item

Create fresh worktree from Wave 0 `builtin-oracles`. Under `--opt=dev` / `--opt=interpreter`, `intRange` reports per-item allocations even for a uniquely owned `(0.U8).to(n)` walked inside the measured region (`design.md` promises constant step closures for a uniquely owned chain; leading suspect is `Iter.next = |iterator| (iterator.step)()` borrowing `iterator` so `reuse_closure` never fires).

Next steps:
1. Run allocation slope probe (`n=3` vs `n=10`) for manual `Iter.next` loop and `Iter.fold` over `to`, `until`, `range_exclusive_to(n).iter()`.
2. Inspect `ROC_LIR_DUMP` on the step lambda and `Iter.next` (`reuse_closure` + reuse variant targeting).
3. Fix any compiler/builtin defect, add `allocations_at_most` cases to `src/eval/test/eval_iter_alloc_tests.zig`, and settle the `.boxy` allocation contract for `intRange` (record in PR Decisions).
4. Get independent review, integrate, remove temporary worktree, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

---

## Wave 2 Tasks (After `T-polyconst` Lands)

### T-codec: Monotype codec contracts addressed by checked cursor + Bug D

Reference-only worktree `/home/lbw/Documents/Github/roc-oracles-fix-codec` (`b1c879a89e`—**do not merge**, reuse `test/cli/CodecForwardedDictKey.roc` and its 6 runner entries, then delete the worktree when done).

- **Task 1 (design-first, blocked by `T-polyconst`):**
  1. Write the design into `design.md` and get design reviewed **before coding**:
     - Checker records each dict's key route explicitly with its generated call.
     - Monotype Phase A and Phase B address roles, routes, and helper defs (`GeneratedParserDefAddress` / `GeneratedEncoderDefAddress`, `FrozenPreparedCodecCalls`, `EncodeTask`, parser entry points) by **checked cursor** (contract view, derivation, checked type), not sealed type (mirroring `static_dispatch_registry.zig`'s `method_role`).
     - Debug-assert every prepared call is consumed in Phase B.
     - Delete `checkedDictKeyIsVariable` and the shape fallback.
  2. Implement and verify required test matrix under both strategies (`--specialize=yes` and `--specialize=no`, required to agree): `A, B, e_both, e_pair_overlap, e_nested_nominal, e_forwarded_value, C (Tree(k)), mutual, recursive, p_keyed, p_nested`, plus `elemsDictHash` smoke.
- **Task 2 (Bug D, can run in parallel with Task 1):**
  - Under `--specialize=no`, parsing `Dict(k, Str)` generically over `k` panics at `src/boxy_runtime/walk.zig:663` (derived `insert` call's `k.is_eq`/`k.to_hash` arrive as `.structural` evidence instead of `.constraint`; suspect `instantiateGeneratedCodecMethodTarget` in `src/check/Check.zig`). Fix checker evidence recording, add regression test, check whether Bug C (`Tree(k)`, mutual, recursive) is the same defect.
- Integrate, remove `/home/lbw/Documents/Github/roc-oracles-fix-codec` and temporary worktrees, log SHAs in `ORACLES_ISSUES_LOG.md`, and remove this section.

---

## Wave 3: Final Upstream Issues & Release Verification Gate (ONLY after ALL tasks above are done)

1. Re-run `listHoTry`'s source-level mutation sweep (the 19 mutants previously confounded by `map_try!`).
2. Run full Debug smoke across all 193+ targets (`python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke`)—confirm 100% pass.
3. **File clean upstream GitHub issues on `roc-lang/roc`** from every unfiled entry in `ORACLES_ISSUES_LOG.md` (each explicitly stating the source—found by the builtin correctness oracle suite / specific oracle target—along with root cause, minimal regression test, and proposed fix / commit SHAs, written in the plain, human style of https://gist.github.com/lukewilliamboswell/d233264c1285f907d3442e5a923a9888) so compiler fixes can land upstream independently of the oracle suite.
4. Clean branch history: fix commit title `3f94a65a4c`, delete temporary `TODO.md` and `ORACLES_ISSUES_LOG.md`, rebase/drop temporary #13895 commits once #13895 lands on `main`, and update PR #13883's progress list & `## Decisions`.
5. **Final full-verification pass (once, in order):**
   - `zig build roc -Doptimize=ReleaseFast -Dstrip=false`
   - Full smoke cold (`--jobs 4`, vendored packages only) then warm (`--jobs 8`) → update PR #13883 Measurements table
   - Full `zig build minici` (once!)
   - Confirm `builtin-oracles` CI job green on GitHub.

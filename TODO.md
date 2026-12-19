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

- **Already landed & removed from this list:** `T-capture-entry`, `T-segv` (core + hardening), `T-errstop` (both fixes + tests), `T-maptry` (upstream PR #13914 + oracle fix), `T-lebytes`, `T-unique` (`d178147ab6`..`12fd9983b8`, reviewed & integrated), `T-codec-dicthash-size` (`dbba7f65a6`), `T-roc-debug` (draft PR #14028, merged into `builtin-oracles` at `857b34265b`), `T-simdstore` (`1b6412c7e4`, reviewed & integrated), `T-intrange-boxy` (`1a6944963f`, reviewed & integrated), `T-dispatch` (`4b100c9169`, reviewed & integrated), `T-polyconst` (`6ca200a02a`, `9c5699b930`, `aaf58353a7`, reviewed & integrated), `T-rowjoin` (`68ef2f223e`, reviewed & integrated), and `T-delayed` (`86289d25b3`, reviewed & integrated).
- **Stale worktrees:** 42 stale worktrees (37 `roc-oracles*` + 5 root-partition snap worktrees) already pruned. Active worktrees:
  - `/home/lbw/Documents/Github/roc-oracles` (`builtin-oracles` @ `857b34265b`+tracking)
  - `/home/lbw/Documents/Github/roc-oracles-fix-polyconst` (`fix/fix-polyconst` @ `b8c4682849`)
  - `/home/lbw/Documents/Github/roc-oracles-fix-dispatch` (`fix/fix-dispatch` @ `2855e2b15b`)
  - `/home/lbw/Documents/Github/roc-oracles-fix-codec` (`fix/fix-codec` @ `b1c879a89e`—**reference only, do not merge**)

## Execution Waves

- **Wave 1 (ALL 6 tracks landed):** `T-simdstore`, `T-intrange-boxy`, `T-dispatch`, `T-polyconst`, `T-rowjoin`, `T-delayed`.
- **Wave 2 (in progress):** `T-codec` Task 1 (design-first) + Task 2 (Bug D).
- **Wave 2B (sweep-discovered fixes & suite upgrades — HOLD Wave 3 until done):** `T-arc-field-take` (`#13722`), `T-http-header-u64`, `T-arc-setbuild-field-death`, `T-arc-setreserve-uniqueness`, `T-suite-upgrades`.
- **Wave 3 (HELD — only after ALL Wave 2 & 2B tasks above are removed):** `listHoTry` mutation sweep → full Debug smoke → file/update remaining upstream GitHub issues from `ORACLES_ISSUES_LOG.md` → delete `TODO.md` & `ORACLES_ISSUES_LOG.md` → final `ReleaseFast` smoke + single full `zig build minici`.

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

## Wave 2B Tasks (Sweep-Discovered Compiler/Builtin Fixes & Suite Upgrades)

### T-arc-field-take: `post-check arc` panic `ARC field take reached an absent aggregate resource` (upstream `#13722`)
- Affects `dictInsertAlias`, `dictInsertOverwriteRefcounted`, `dictOps`, `dictRefcountAlias` under plain Debug `--smoke` (`--opt=speed`).
- Root cause site: `src/lir/arc.zig:3679-3697` calls `takeResidualField` (`src/lir/arc.zig:9049-9055`) when `complete_take_root == null` even if `take_root` is absent from `segment.owned`.
- Add regression test outside `test/builtin-oracles/` proven to fail pre-fix and pass post-fix, fix cleanly per `design.md`, verify all 4 `dict*` smoke targets + `run-test-zig-module-lir -Dhost-only` + `run-test-eval -Dhost-only` + lints, get independent review, integrate, remove worktree, and update `ORACLES_ISSUES_LOG.md` (linking upstream `#13722`).

### T-http-header-u64: `Encoding.HttpHeaderEncoding.parse_u64` accepts Roc literal syntax (`2_7`, `+1`, `0x...`, `1e2`)
- Affects `heHttpHeader` (`"COnTENt-LEnGTH:2_7"` -> `WrongError`).
- Root cause site: `src/build/roc/Builtin.roc:2205-2213` calls unguarded `u64_from_str` instead of validating RFC 9110 `1*DIGIT` (`[0-9]+`) like `Json.is_json_unsigned_int_literal`.
- Add regression test outside `test/builtin-oracles/` proven to fail pre-fix and pass post-fix, fix cleanly, verify `heHttpHeader` smoke + `run-test-builtin-unit` / `run-test-eval -Dhost-only` + lints, get independent review, integrate, remove worktree, and log in `ORACLES_ISSUES_LOG.md`.

### T-arc-setbuild-field-death: ARC misses field-death release of dead unique `list` after `Set.from_list(list)` while sibling `keeper` stays live
- Affects `elemsSetBuild` (`Set.from_list from a spare capacity: Leaked`, 5 live vs 4, `deallocs: 0`; distinct from `#14025`).
- Repro site: `test/builtin-oracles/targets/elems/setBuild.roc:157-177` (fuzz repros saved in `/home/lbw/Documents/Github/roc-oracles-sweep/.zig-cache/fuzz-sweep-reports/run_t8/*/explore/failures/`).
- Diagnose ARC field-death / `Set.from_list` interaction (`src/lir/arc.zig` / `arc_dismantle.zig`), add minimal regression test outside `test/builtin-oracles/` proven to fail pre-fix and pass post-fix, fix cleanly per `design.md`, verify `elemsSetBuild` smoke + `run-test-zig-module-lir -Dhost-only` + `run-test-eval -Dhost-only` + lints, get independent review, integrate, remove worktree, and log in `ORACLES_ISSUES_LOG.md`.

### T-arc-setreserve-uniqueness: ARC loses uniqueness on `prepared.entries` entering `Set.reserve`, shrinking capacity
- Affects `setCollisions` (`Set.reserve capacity: TooSmall`; distinct from `#13719`).
- Repro site: `test/builtin-oracles/set-model/Model.roc:205-217` (`TooSmall` triggers on `!shared and after < before`, meaning `prepared.entries` entered `listReserve` with `rc >= 2` despite no live alias).
- Diagnose ARC/uniqueness loss on `prepared.entries` entering `Set.reserve`, add minimal regression test outside `test/builtin-oracles/` proven to fail pre-fix and pass post-fix, fix cleanly per `design.md`, verify `setCollisions` smoke + `run-test-zig-module-lir -Dhost-only` + `run-test-eval -Dhost-only` + lints, get independent review, integrate, remove worktree, and log in `ORACLES_ISSUES_LOG.md`.

### T-suite-upgrades: Oracle, benchmark, budget, mutant, and `ci/builtin_oracles.py` harness upgrades
- Execute the full audit & upgrade plan in `/home/lbw/.gemini/antigravity-cli/brain/c57c99bd-c5f9-47b7-9c61-f9fb0cf871ef/builtin_oracles_audit_and_upgrade_plan.md`:
  - Priority 1: switch 9 `Bench.workload`s to `Bench.in_place`; fix defective/undersized workloads (`listHoIter`, `setOps`, `setCollisions`, `setInsert`, `strCodec`, `listRange`, `listMutRemove`, `strBytes`, `streamPipeline`, `ctxStr`, `fdDecRange`, 3-point `cases` arrays).
  - Priority 2: add missing `Bench.*` workloads for 9 variable-size targets (`ctxDict`, `ctxSet`, `ctxListStr`, `ctxRecord`, `fdFloatRange`, `convDigits`, `elemsBox`, `elemsTryCodec`, `elemsTryHash`) + missing worst-case/laziness/crypto/collection workloads (Two-Way `needle.len > 16`, periodic `listHoSplit`, `Iter`/`Stream`/`listHoTry`/`listHoFold` `Constant` short-circuit, multi-chunk `heSha256`/`heBlake3`, bulk ops).
  - Priority 3: add `dictCollisions` target + Two-Way `needle.len > 16` + Wyhash domain/framing/`0..32` tail sweep + `iterPipeline` laziness/pull-demand checks + `listAliasing`/`listConcat`/`listSort*`/`ListHoProbe` slice-pad/ZST/matrix/crypto/edge upgrades.
  - Priority 4: fix allocation budgets (`JsonScalar`, `strLiteral`, `listHoCodec`, `PullStream`, `elemsDictHash`, `elemsTryCodec`, `heCodecDispatch`, `heFieldNames`, `heJsonScalars`, `heHttpHeader`, `heJsonDoc`, `iterPipeline`, `dictApi`), wire `dictApi` `.with_goals`, replace tautological `mutant:` checks and fix all 29 fuzz-exposed oracle/budget/mutant bugs (`Verdict`/`Ctx`/`HashProbe`/`convFloatWidth`/`dictApi`/`heHashCompound`/`elemsTryCodec`/`elemsSetCodec`/`listMutRemove`/`listMutPoint`/`listMutWithin`/`fdDecPow`/`heJsonScalars`/`heJsonDoc`/`listMutBuild`/`elemsIterPipeline`/`elemsStreamPipeline`/`convFloatToStr`/`strToF32`/`strToF64`/`fdDecRange`/`intTimes`/`listHoIter`/`listHoJoin`/`listHoKeep`/`listHoTry`).
  - Priority 5: upgrade `ci/builtin_oracles.py` (`--fuzz`, default `--bench`, `--opt=speed|size|dev`, `--specialize=yes|no`, `validate()` requiring user-defined `Star.measure!`, mode-aware repro commands, `--keep-binaries`, `summary.txt`, optional coverage-file cleanup).
  - Verify all updated/new targets pass `--smoke`, `--bench`, and `--fuzz` sweeps + `run-check-builtin-format` / formatting / tidy / git lints + independent review.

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

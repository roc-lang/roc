# TODO: hand-off for PR #13883 (builtin oracles)

> **Temporary.** This file exists only to hand the work between machines. Delete it before #13883 merges.

Integration branch `builtin-oracles` (draft PR roc-lang/roc#13883). Each fix is developed on its own `fix/*` branch from an integration commit, gets an independent review, and is then cherry-picked onto `builtin-oracles`. The fix branches below are pushed to the fork (`lukewilliamboswell/roc`, the same remote as `builtin-oracles`) as `oracles-handoff/<name>`. For example, `fix/fix-unique` is pushed as `oracles-handoff/fix-unique`. Fetch one with `git fetch fork oracles-handoff/fix-unique:fix/fix-unique`. Branches marked WIP have uncompiled or unverified changes.

## Ground rules (agreed with the user)

- Read `AGENTS.md` and `design.md` first. No workarounds, fallbacks or heuristics; compiler invariants are debug assertions only (`unreachable` in release).
- Every compiler fix needs a regression test outside the oracle suite that fails before the fix and passes after it. Each fix also gets an independent review before integration.
- **Debug compilers only** (`zig build roc`) until one final ReleaseFast pass at the very end. A Debug `roc` still compiles `--opt=speed` programs through LLVM. Never report timings of a Debug compiler.
- Run `zig build minici` **once, at the very end**. Iterate with narrow steps: `zig build run-test-eval`, `run-test-zig-module-<name>`, `run-test-cli`.
- `-fincremental` does not work for this repo on Zig 0.17.1 (see the `roc-debug` issue, linked below).
- Decide contract and doc questions yourself, and record each one in the PR description's "## Decisions" section. Describe Dec only as a fixed-point decimal.
- Keep the PR description current.
- The oracle runner is `ci/builtin_oracles.py`, with the modes `--smoke`, `--replay`, `--coverage` and `--jobs N`. Run one target with `python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke <target>`.

## Integration state

`builtin-oracles` HEAD is `0e7322b130`. A full Debug smoke run there passed **184 of 193** targets. The failures:

| Target(s) | Failure | Task |
|---|---|---|
| `listHoTry` | `map_try!` over-release | T-maptry |
| `fdDecRange`, `fdDecRangeLen`, `convNumeral`, `intRange` | `postcheck invariant violated: a delayed image was expanded in a generalized group's types after the group finished` (`src/postcheck/lambda_solved/solve.zig:1190`) | T-delayed |
| `simdStore` | ARC certifier: `payload read of discriminant 1 on a value proven to hold discriminant 0` in `store!` | T-simdstore |
| `elemsIterPipeline` | `row join value and destination had different representations` (`src/postcheck/solved_lir_lower.zig:7827`) | T-rowjoin |
| `elemsDictHash` | `checked generated codec contract was missing required method call encode_key_u8` (Monotype) | T-codec |
| `convLeBytes` | oracle budget is stale (not a compiler bug) | T-lebytes |

There is also one known double free in integrated code, which no oracle catches: see **T-capture-entry**. Fix it before anything else lands.

The last ReleaseFast smoke run was at `0530adfaa4`, 85 commits before `0e7322b130`. These failures therefore do **not** show that Debug and ReleaseFast differ. They may be regressions within those 85 commits, or internal checks that ReleaseFast compiles to `unreachable`. Bisect with Debug compilers if the cause is unclear.

## Suggested order

1. **T-capture-entry.** A double free in integrated code.
2. Integrate what is already reviewed:
   - T-segv's `0efe710862` (the hardening WIP can follow);
   - T-errstop's `e137bca573`;
   - T-unique `458162ee7f`;
   - T-maptry once its unit test runs.
   Re-run the Debug smoke after each.
3. Finish verifying T-polyconst and integrate it. Then design T-codec task 1 and get it reviewed.
4. Finish the WIP: T-dispatch, T-errstop (`987e323e12`), T-segv hardening. Each goes back to its reviewer.
5. Root-cause T-delayed, T-rowjoin, T-simdstore and T-intrange-boxy, and update the convLeBytes and `listHoTry` oracles (T-lebytes, T-maptry step 4).
6. "After the fixes land" below.

## Tasks

Each task names its branch. "HEAD" means the branch head when work paused. The repro commands assume a Debug `roc` at `zig-out/bin/roc`. To get the `--replace-dep` paths for a target, run `python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke <target>`: on failure it prints the full `roc build` command line.

### T-unique: keep_if double free over a unique seamless slice (ready to integrate, with follow-ups)

Branch `fix/fix-unique`, HEAD `458162ee7f`, based on `38aad597b5`. Under `--opt=speed`, `drop_first(1)` (a unique slice), then `swap(0, 0)`, then `keep_if` on heap strings freed strings twice. ARC's check-free `list_owned_unique` stamp let `keep_if` cut the slice with `list_set_len_unsafe`, as if it owned the whole allocation.

What the fix does:
- `LowLevel.listOwnershipAssumption()` gives an exhaustive classification of what each op assumes about its list.
- `src/lir/owned_query_gate.zig` refuses a proven answer that could reach a `whole_allocation` op.
- The in-place arm of `keep_if` now swaps rejected items to the end and cuts with `List.drop_last`, so it is slice-correct.

The test is `test/echo/keep_if_over_unique_seamless_slice.roc`, with four CLI cases. It catches the bug only with a Debug compiler at `--opt=speed`.

The independent review found the fix correct and the `keep_if` rewrite merge-worthy. It found the gate **not sound as a general alias analysis**, although nothing reachable today exploits that. Follow-ups:
1. Make the gate's "may hold" relation explicit and complete. Today it links values only through RC-effect rows. It misses `ptr_load`/`ptr_store` (`args_stored_into`), `ptr_cast`, `list_move_out_unsafe` and `list_map_extract_unsafe`. Use either an exhaustive per-op `resultMayHoldArg` switch, or link every argument to the result whenever the result layout can hold a refcounted value. Add these two unit tests; both fail on `458162ee7f`, because the gate allows what it should refuse:
   - `list = []; flag = list_owned_unique(list); _ = ptr_store(p, list); x = ptr_load(p); list_set_len_unsafe(x, 0)`
   - `outer1 = list_map_write_unsafe(outer0, i, list); m = list_move_out_unsafe(outer1, i); list_set_len_unsafe(m, i)`
2. The claim that "a call ends the search because the callee asks its own query" is false. `sort_impl` asks once, and `sort_direct`, `sort_wide`, `quadsort` and `flux_sort` never ask again. Either summarise "parameter i may reach a `whole_allocation` op" bottom-up over call-graph SCCs, or enforce the rule the code actually relies on: `list_set_len_unsafe` appears only behind `list_map_can_reuse` in the same procedure. Fix the claim in `owned_query_gate.zig`, `design.md` and `loop_append_promote.zig`.
3. Compute the gate once per procedure (union-find) and share the result between ARC and loop promotion. Today the cost is fixed-point visits × proven queries × procedure size.
4. The `window` doc says "writes only below the length", but the sort writes into the spare capacity of its scratch list. Correct the doc.
5. Missing tests:
   - `keep_if`'s query staying check-free (the admitted side);
   - zero-sized items through the proven arm;
   - an allocation-counting test (`allocations_at_most`, `optimized: true`);
   - `keep_if_try`, `sort` and `update` over a unique slice.

### T-lebytes: convLeBytes oracle budget is stale (oracle change, no compiler bug)

`a9fc00588a` ("Return a unique list from copy-on-write ops given no-op arguments") made `listAppendLeBytes` with `count == 0` copy a shared input, so its `result_unique` claim holds (`src/builtins/list.zig:1270`). That change is deliberate and tested:
- `src/eval/test/rc_conformance_tests.zig:1224`;
- `test/echo/no_op_copy_on_write_keeps_shared_list.roc`.

The oracle `test/builtin-oracles/targets/numconv/convLeBytes.roc` still allows `Probe.none` for every `count == 0` case. Its "count zero" example (shape 3, shared) now allocates once: 24 bytes, i.e. 16 bytes of data plus the header.

Fix: in `append_budget`, charge one copy when `count == 0` and the shape is shared (3), or a slice (4), after checking that `makeUniqueFor` copies slices. Keep `Probe.none` for the unique shapes 0, 1 and 2. Update the doc comment, add an "append nothing shared" goal, and record the behaviour in the PR's Decisions.

### T-delayed: lambda_solve "delayed image was expanded … after the group finished"

Branch `fix/fix-delayed-image` (no commits). Affects `fdDecRange`, `fdDecRangeLen`, `convNumeral` and `intRange`. Plain `roc build` with no `--opt` panics too; `roc check` passes.

Path: `specializeAndEvaluate` → `prepareMonotypeToSolved` → `solve()` → `finishSolve` (`src/postcheck/lambda_solved/solve.zig:1718`, the final `eraseCallablesHeldByBoxesFrom(0)`) → `markErasedCallablesReachedByTypeInner` (`:3028`) → `unify(func.callable, erased)` (`:3073`) → `processUnifyPair` (`:4495`) → `expandImage` → `imageIsSealed` (`:1190`).

The walk can expand a sealed image in two places:
- directly, at about `:3053` (`content == .image => expandImage`), with no sealed check;
- through the unify of a callable that has not been erased yet.

design.md "Lambda Set Generalization" forbids expanding or relating an image in a finished generalized group's types. The Box most likely comes from roc-star: `Star.measure!` boxes a generic result into the hosted `scope_finish_return! : U64, Box(a) => …`, and `build_for_host` boxes the Target, which holds closures. All four targets use `Range`/`Iter`, whose `step` is a closure.

Two hypotheses:
- (a) `generalizeGroup` creates or leaves images after `finishBindingGroup`'s erasure walk.
- (b) The root-group box reaches images whose chain `home` is a sealed group (`consChain` sets `.home = outer_row.home` at `:1063`).

Next steps:
1. Instrument the expand: the box var and its group; the image's inst, home and group, and `isGeneric`; the path from the box to the image; and whether the var was created during `generalizeGroup`. That decides between (a) and (b).
2. Reduce to a module-kind eval test (`src/eval/test/eval_regression_repros.zig`): a generic function that boxes a value containing a closure, called through another generalized function, plus a top-level constant.
3. Fix the stage design.md assigns. **Do not weaken the invariant.**

### T-simdstore: ARC certifier loses the discriminant→container link at a join body (root cause known)

Branch `fix/fix-simdstore-arc` (no commits). `simdStore`, proc `store!`: "payload read of discriminant 1 on a value proven to hold discriminant 0". **The emitted LIR is correct.** The flagged read is in an arm that cannot run: an inlined `Ok(snapshot) == expected` that reuses the discriminant local `l5867` after `jump j284`. The certifier is wrong to walk that arm.

Root cause, in `src/lir/arc_certify.zig` at `0e7322b130`:
- `stateFromSummary` (about lines 3684–3790) rebuilds a join body's state from a `LocalSummary`. That summary carries `known_variant` per value (added in `9f3bfddb46`), but not the scalar-discriminant→container association (`State.variant_discriminants`).
- So the `switch_stmt` pruning (about lines 6126–6182) can't find the container, and walks the infeasible case.
- The existing test "certify known variant prunes a join body's infeasible arm" (about line 11818) re-reads `ref.discriminant` inside the join body, so it never covers this.

Next steps:
1. Write a `CertifyTest` unit test modelled on `certifyKnownVariantJoin`. Bind an RC tag union, take `disc = ref.discriminant tag`, and switch on `disc` with a default arm that declares `join J`. J's remainder does `jump J`, and J's body switches on `disc` again with `case 1: ref.tag_payload_struct tag v1`. It should fail at HEAD with this exact message. A source repro was attempted and does not reproduce, because the real shape needs CSE to reuse the discriminant.
2. Fix: add a summary component mapping each discriminant local to its container's dense repr, meeting by intersection over every jump into the join. Include it in `summaryDigest` and in summary merging, re-establish it with `setVariantDiscriminant` in `stateFromSummary`, and document it in design.md "Debug Borrow Certifier".
3. Settle whether this is a regression: run a Debug build at `aafa0bacf2` (= `dafe249fc4^`). The certifier code predates the field-death commits, so a regression there would come from reshaped LIR.

### T-rowjoin: "row join value and destination had different representations"

Branch `fix/fix-rowjoin` (no commits). Affects `elemsIterPipeline`. Not yet root-caused: the Debug build never finished because the disk filled up.

The assert in `rowWidenStep` (`src/postcheck/solved_lir_lower.zig` about lines 7813–7830) checks `typesEquivalentInMode(.value_encoding, target_ty, lowerExprContextTy(value))`, and it fires on a function body's return expression. Per design.md "Row Coercion Primitive" and "Row Joins" (about lines 14144–14430), Lambda Solved's `relateReturnedExpr` must have unified the two sides. Either:
- a join edge was missing from `row_join_edges`;
- or the difference is in a callable slot or capture inside an `Iter`.

Both `row_widen` handlers are at `src/postcheck/lambda_solved/solve.zig` lines 2382–2385.

Suspects:
- `Iter.len_if_known` / `Stream.len_if_known` (`Builtin.roc` about lines 3630 and 3952), which return a destructured `Try(U64, [Unknown])` into an open result;
- `Iter.first` / `product` / `min` / `max` returning `Err(IterWasEmpty)`;
- in the oracle, `product_ref`, `extreme_ref` and `custom`'s `Err(NoMore)`.

Next steps:
1. Add a temporary printer before the assert that prints `current_fn` and walks both types: tag labels, field names, named types, callable variants. That shows which spec and position differ.
2. Reduce to a standalone app.
3. Fix the stage that failed to record or relate the edge, not the assert.
4. Add an eval/echo test.

### T-capture-entry: ARC field-death entry points double-free a TCE pass-through record param (integrated code, regression)

On `builtin-oracles`. Introduced by `0a3e3c703a` ("Release unread fields of parameter containers where their bodies begin"), with tests in `0e7322b130`. The independent re-review found it **not sound**.

The counterexample is a self-tail-recursive loop over the procedure's own record parameter, passed through unchanged, where some refcounted field is read on no path:
- `trmc.zig` `installJoin` (about line 1360) makes the proc args the join params, with a bare entering `jump` and no `set_local`.
- In `src/lir/arc_dismantle.zig` `compute` (about line 4882), `is_join_param = candidate.join_starts.items.len != 0` is false for that param, so its body point is the proc body and the unread field is released before the entering jump.
- In `src/lir/arc.zig`, `placeSolveJoinParamsInto` / `placeSurvivingParam` (about lines 4967 and 5009) assume entering edges hand over a full unit, so the exit path dismantles the field a second time.

It is reachable whenever params are pinned owned. That is the case for `--opt=dev` (`owned_proc_signatures`, `src/cli/lowering_policy.zig:202`) and for compile-time finalization (`src/eval/compile_time_finalization.zig:999`).

LIR unit test that fails at `0e7322b130` with `ARC: proc=0 stmt=15: use of dead refcounted local 0 (walking body of join 0)`:
```zig
test "TCE loop over own record param, pass-through only" {
    var f = try ArcTest.init(testing.allocator);
    defer f.deinit();
    const tl = try twoListsAndNumberLayout(&f); // {list_i64, list_i64, i64}
    const p = try f.local(tl);
    const t = try f.local(.i64);
    const x = try f.local(f.list_i64);
    const loop_id = f.freshJoinPointId();
    const ret = try f.ret(t);
    const use_x = try f.expectStmt(x, ret);
    const exit_arm = try f.assignRefField(x, p, 0, use_x);
    const j1 = try f.store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const j2 = try f.store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const inner = try f.switchStmt(t, j1, j2, null);
    const dispatch = try f.switchStmt(t, exit_arm, inner, null);
    const body = try f.assignRefField(t, p, 2, dispatch);
    const enter = try f.store.addCFStmt(.{ .jump = .{ .target = loop_id } }, .test_fixture);
    const loop = try f.store.addCFStmt(.{ .join = .{ .id = loop_id, .params = try f.span(&.{p}), .body = body, .remainder = enter } }, .test_fixture);
    const proc = try f.addProc(&.{p}, loop, .i64);
    f.store.getProcSpecPtr(proc).stable_signature = true; // owned param, as under --opt=dev
    try f.run();
}
```

End-to-end candidate (untested; run with `roc --no-cache --opt=dev file.roc`; expected output `1007`):
```roc
walk : { xs: List(U64), ys: List(U64), n: U64 }, U64 -> U64
walk = |r, acc| {
    if acc >= 1000 { acc + List.len(r.xs) } else { walk(r, acc + r.n) }
}
main! = |args| {
    k = List.len(args)
    echo!(Str.inspect(walk({ xs: List.repeat(1, 5 + k), ys: List.repeat(2, 6 + k), n: 3 }, 0)))
    Ok({})
}
```

Next steps:
1. Proposed fix, not yet verified: in `arc_dismantle.zig:4882`, use the solver's explicit flag, `is_join_param = solution.isJoinParam(local)`. Then such a param gets the join-body point, which normalizes correctly.
2. Add the unit test above and the `--opt=dev` program as a CLI/echo test. Confirm the end-to-end failure at `0e7322b130` and success at `591ebcf6b4`.
3. Run `run-test-zig-module-lir` and `run-test-eval`.
4. The scan of join params costs O(proc statements) per candidate. Precompute a local→join-bodies map once per proc.
5. Check other owned-pinned paths: CTFE, and TCE with a loop entry.

The review also checked these, all fine: the certifier really checks entry placements (a mutation test aborted all six fixtures); seven adversarial fixtures; the changed "RC join loop retains an aggregate param projection" expectation; and receipts exclusion.

### T-segv: boxy lambda-scope template records (core fix reviewed sound; hardening WIP, uncompiled)

Branch `fix/fix-segv`: `0efe710862` (reviewed sound), then WIP `f822153939`, which has **never been compiled**.

`0efe710862` adds procedure-less, invisible export records (`boxy_scope_templates`, cache format 30→31) for lambda owners a unit never lowers, such as a constant's entry wrapper. That fixes these crashes, which were confirmed fixed by `0efe710862` alone:
- `roc check` segfaulting when re-exporting a constant of a closure-carrying type;
- the `intRange` `--opt=dev` / `--opt=interpreter` crash ("a link's encoding names a template worker its module's object exports no record of").

WIP `f822153939` makes the review's hardening changes:
1. The scope set comes from the real encoder (`StoredFn.recordExportedLinkTemplates`, `Program.noteLinkTemplate`), replacing a hand-mirrored walk.
2. A shared `ExportInterfaces.putUnit`, also used by the three test harnesses.
3. The extended `test/fx/reexported_closure_constant` and a compile-module test.
4. `min_export_record_size` fixed.

Watch for these on the first build:
- `?u32` vs `u32` comparisons in `noteLinkTemplate`.
- `Encoder.worker` reaching a `.root` key on an exported lambda's outer chain.
- The import-side debug assert firing in harnesses that lower only some producer units.

Next steps:
1. Build and run: `zig build roc`, `run-test-zig-module-compile`, `run-test-cli -- --suite platforms --filter reexported_closure_constant`, `run-test-cli-platforms-boxy -- --filter reexported_closure_constant`, `run-test-eval`.
2. Fix what fails, split the WIP into focused commits on top of `0efe710862`, then integrate.
3. If the hardening is not ready, `0efe710862` alone can be integrated first.

### T-errstop: roc test past type errors (two fixes; second needs its WIP finished)

Branch `fix/fix-erroneous-stop`, based on `38aad597b5`:
- `e137bca573`: Boxy codec family phantom `_shape`. Reviewed: integrate.
- `46dc937ce9`: retire code reaching a rejected anonymous-recursion cycle. Reviewed: integrate with changes.
- WIP `987e323e12` addresses every review item and has **never been compiled**:
  1. **Binding panic:** an `own_reaching` bitset drives the consumer and statement passes, and rejected `s_decl`/`s_var`/`s_for` patterns get `poisonPatternBindings`.
  2. **Untaken code crashing eagerly:** fixed by the same change. `appendEvaluationOperands` also gives `.e_match` its scrutinee.
  3. **Cost:** the walk is now one linear reverse-edge pass (`RejectedCycleReach`, `visitRejectedCycleNodeRoots`).
  4. **Duplicated helper:** the shared `types.nominalHoldsArguments` is used by `contractEnv` and `Converter.appendChildren`. It changes what conversion visits, so re-run the codec tests first.
  5. **Tests:** four new fixtures (`test/cli/AnonymousRecursionCallBoundByName.roc`, `…CallNeverRun.roc`, `…InMatchScrutinee.roc`, `test/echo/anonymous_recursion_call_bound_by_name.roc`). The `parallel_cli_runner.zig` entries are **not written**.

Repros, inline (these are the fixtures' content):
```roc
# binding panic: on 46dc937ce9, "checked artifact invariant violated: local lookup pattern N is not reached by the checked bodies"
expect {
    s = List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
    s == [0]
}
# lazy code: after the fix every expect passes
expect {
    n = if Bool.False List.map([Nil], |x| if x == Cons(x) 1.U64 else 0) else []
    List.len(n) == 0
}
expect {
    n = match 4.U64 {
        3 => List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
        _ => []
    }
    List.len(n) == 0
}
```

Next steps:
1. `zig build roc` and fix compile errors.
2. Probe each fixture under `--specialize=no|yes` and `--opt=dev|speed`.
3. Add runner entries following the 13243 pattern (default, specialize=yes, dev, speed, all `.not_contains = &no_panic_or_invariant_needles`), plus echo run/build entries. Show that each fails on `46dc937ce9` where it applies.
4. Re-run the earlier green filters (the CLI subcommands, eval `issue 11992|erroneous|recursi`, check module `nonymous|infinite|recursive`).
5. Split the WIP into focused commits.

Still open: the release hang of the original program is unverified, and that program still fails under `--specialize=yes` because of the FieldNames-as-value Monotype bug (see T-polyconst).

### T-maptry: one call lending and handing over the same list (fixed, WIP)

Branch `fix/fix-maptry`, WIP `9d38f6154d` on `252d52d5d9`.

Root cause: in `src/lir/arc.zig`, `callArgOwnership`'s owned-position branch moved a value's only unit into an owned parameter even when another position of the same call lent the same ownership place as borrowed. So `f(x, x)` with `f(borrowed, owned)` at x's last use over-released x. In `listHoTry`, `HoEffect.run!` gets `names` both as `case.hold` (borrowed) and inside the `op!` closure capture (owned).

The fix:
- `placeLentAtOtherPosition` (`arc.zig` about line 6458) blocks the transfer at about line 7549 and in the outcome preflight at about line 7416.
- The certifier's `applyCall` (`arc_certify.zig` about line 6874) now requires borrowed args to stay live after owned positions are consumed.
- design.md updated.

Tests: an eval test in `src/eval/test/eval_regression_repros.zig` (about line 508, "a list lent and handed over by one call stays intact for the lent position"; full suite green) and a LIR unit test in `arc.zig` (about line 20960). The unit test's fixture was changed to store `given` into a pair, and that version has **not been run**.

Next steps:
1. Run `run-test-zig-module-lir -- --test-filter "lent and handed over"`.
2. Optionally, show the tests fail with the fix disabled.
3. Run the Debug `listHoTry` smoke.
4. **Oracle-side:** examples "no failure keep all" and "no failure keep some" (`ListHoProbe.ramp(40, 1)`) exceed roc-star's trace-rule capacity (`[roc-star invalid observation] RuleCapacity`; `HoEffect.visits` makes 2n-1 = 79 rules). Shrink them, then confirm 14/14 goals. Then re-run the `listHoTry` mutation sweep.
5. Drop the "WIP:".

### T-codec: Monotype codec contracts addressed by sealed type (redesign not started)

Branches, both from `aafa0bacf2`:
- `fix/fix-codec-dicthash-size` @ `8b0549ac93`: **done**. The `elemsDictHash` "full table" example exceeded roc-star's 128-container decode budget, so the example now uses keys 8..31. Re-verify the smoke with a Debug compiler that has a working forwarded-key fix.
- `fix/fix-codec` @ `b1c879a89e`: **reference only, do not merge**. The review rejected it because it reconstructs the checker's route (`checkedDictKeyIsVariable`, plus a shape fallback) and keys Phase B by sealed type. It does fix the `elemsDictHash` `encode_key_u8` invariant, and its tests are reusable: `test/cli/CodecForwardedDictKey.roc` and six runner entries.

Task 1, the redesign (not started; write it into design.md and get it reviewed before coding, and code it only after T-polyconst lands):
- The checker records each dict's key route explicitly with its generated call.
- Monotype Phase A and Phase B address roles, routes and helper defs (`GeneratedParserDefAddress` / `GeneratedEncoderDefAddress`, `FrozenPreparedCodecCalls`, the EncodeTask machine and the parser entry points) by a **checked cursor** (contract view, derivation, checked type), not by sealed type. Assign roles the way `static_dispatch_registry.zig` (about line 2050) assigns `method_role`.
- Add a debug-only assert that every prepared call is consumed in Phase B.
- Delete `checkedDictKeyIsVariable` and the shape fallback.
- Required tests, run under both strategies and required to agree: A, B, e_both, e_pair_overlap, e_nested_nominal, e_forwarded_value, C (Tree(k)), mutual, recursive, p_keyed and p_nested, plus the `elemsDictHash` build.

Task 2, Bug D (partly root-caused): under `--specialize=no`, parsing `Dict(k, Str)` generically over k panics at `src/boxy_runtime/walk.zig:663`. The derived `insert` call's `k.is_eq`/`k.to_hash` dictionary params arrive as `.structural` evidence over checked type 650 (likely the private codec instance's copy of k), not as `.constraint` on the definition's k. The suspected site is `instantiateGeneratedCodecMethodTarget` (`src/check/Check.zig` about line 65200; copy pairs at about line 57766). The checker should record constraint evidence. Bug C (Tree(k), mutual, recursive) may be the same defect.

e_both repro, for task 1. Boxy and the checker give `Ok(1110)`; `--specialize=yes` gives `Ok(2010)` in release, or "overlapping direct call roles" in Debug. Run with `roc test --no-cache --specialize=yes|no`:
```roc
Format := [Default].{
	encode_u8 : U8, U64 -> Try(U64, [])
	encode_u8 = |value, state| Ok(state + value.to_u64())
	encode_str : Str, U64 -> Try(U64, [])
	encode_str = |value, state| Ok(state + value.count_utf8_bytes())
	encode_tuple : U64, U64, (U64, (U64, (U64 -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])
	encode_tuple = |state, _count, write| write(state, |items, write_item| write_item(items))
	encode_dict : U64, U64, (U64, (U64, (U64 -> Try(U64, [])), (U64 -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])
	encode_dict = |state, _count, write| write(state, |items, write_key, write_value| write_value(write_key(items)?))
	encode_key_start : Format, U64 -> Try(U64, [])
	encode_key_start = |_, state| Ok(state + 100)
	encode_key_str : Format, Str, U64 -> Try(U64, [])
	encode_key_str = |_, key, state| Ok(state + 1000 + key.count_utf8_bytes())
	encode_key_u8 : Format, U8, U64 -> Try(U64, [])
	encode_key_u8 = |_, key, state| Ok(state + 1000 + key.to_u64())
}
run : a -> Try(U64, [])
	where [a.encoder_for : Format -> (a, U64 -> Try(U64, []))]
run = |x| {
	Shape : a
	Shape.encoder_for(Format.Default)(x, 0)
}
enc : (Dict(k, U8), Dict(Str, U8)) -> Try(U64, [])
	where [k.encoder_for : Format -> (k, U64 -> Try(U64, []))]
enc = |x| run(x)
expect enc((Dict.single("ab", 3), Dict.single("ab", 3))) == Ok(1110)
```

### T-intrange-boxy: `.boxy` Iter steps allocate per item (likely defect, unconfirmed)

Branch `fix/fix-devseg` @ `0710185659` (unchanged). Under `--opt=dev` and `--opt=interpreter`, `intRange` reports "touched the heap" for every example. This requires `0efe710862` to build at all. There are two effects:
1. **Intrinsic to `.boxy`:** the measured thunk `|| walk(iter, cap)` holds `iter` in a heap capture created before the region. Its call is the last use (`reuse_closure`), so it is freed inside the region: deallocs = allocs + 1. See design.md "Function Values" and erased-worker reuse (about lines 20003–20078 and 28238). Frame Callables don't apply across objects.
2. **Probably a defect:** `allocs` equals the number of items walked, even for a uniquely owned `(0.U8).to(n)` built and walked inside the region (n=3: allocs 5, deallocs 5; `--opt=speed`: 0). design.md (about lines 20080–20103) promises a constant number of step closures for a uniquely owned chain. `U8.to`'s step (`Builtin.roc` about line 7998) recurses through `U8.to(next, end)` in result position, which should route to the reuse variant. The leading suspect is `Iter.next = |iterator| (iterator.step)()` (`Builtin.roc` about line 3362) borrowing `iterator`, so the step never dies at the erased call.

Next steps:
1. Slope probe: allocations at n=3 vs n=10 for a manual `Iter.next` loop and for `Iter.fold`, over `to`, `until` and `range_exclusive_to(n).iter()`.
2. `ROC_LIR_DUMP` on the step lambda and on `next`: does the erased call carry `reuse_closure`? Does `U8.to` target the reuse variant?
3. Fix, and add `allocations_at_most` cases to `src/eval/test/eval_iter_alloc_tests.zig`, which today has nothing for `Int.to`/`until` or a manual `Iter.next` loop.
4. Oracle: decide the per-strategy allocation contract. For example, build the iterator inside the thunk and assert constant allocations (stats at n vs 2n) rather than absolute zero under `.boxy`. Record the choice in Decisions.

Repro app (roc-star; build with the vendored `--replace-dep` paths, run `OUT --target=rep check --report-dir=DIR`, then read `DIR/run.log`):
```roc
app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }
import pf.Fuzz
import pf.Star
walk : Iter(t), U64 -> U64
walk = |iter, limit| {
	var $rest = iter
	var $n = 0.U64
	var $going = Bool.True
	while $going and $n < limit {
		match Iter.next($rest) {
			One({ item: _, rest }) => { $n = $n + 1
				$rest = rest }
			Skip({ rest }) => { $rest = rest }
			Done => { $going = Bool.False }
		}
	}
	$n
}
show_stats : Str, Star.Stats -> Str
show_stats = |label, s| "${label}: allocs ${s.allocs.to_str()} deallocs ${s.deallocs.to_str()} entry ${s.entry_live_allocs.to_str()}/${s.entry_live_bytes.to_str()} exit ${s.exit_live_allocs.to_str()}/${s.exit_live_bytes.to_str()} req ${s.requested_bytes.to_str()}"
test! : U8 => Fuzz.Outcome
test! = |n| {
	iter = (0.U8).to(n)
	a = Star.measure!("shared", || walk(iter, 41))
	ra = show_stats("shared", a.stats)
	b = walk(iter, 41)
	m = Star.start_measure!("direct")
	c = walk((0.U8).to(n), 41)
	sc = m.finish!()
	rc = show_stats("direct", sc)
	crash "n=${n.to_str()} a=${a.value.to_str()} b=${b.to_str()} c=${c.to_str()} | ${ra} | ${rc}"
}
target = Fuzz.target_with!({ examples: [Fuzz.example({ name: "three", revision: "1", make: || 3 })], name: "rep", generator: Fuzz.u8_in(0, 5), test!, show: Str.inspect })
```

### T-dispatch: unresolved `parser_for` dispatch passes `roc check` (option (a) coded, WIP)

Branch `fix/fix-dispatch`, based on `0a9d94d48e`:
- `f6058cac33`: the superseded site-scoped attempt, which the review rejected as an unsound lambda-parameter excuse.
- `2855e2b15b`: WIP, "Never let a lambda parameter pin a body-required where contract".

The decision (rule (a), already recorded in the PR): a lambda parameter never excuses an unresolved body-required where-contract.

Repro (`roc file.roc`). Before the fix: it type-checks, then crashes with "dispatch on a value that can never exist". After: MISSING METHOD, and a runtime error at `Json.parse`.
```roc
parse_dropped : Str -> Try(List(U64), [InvalidJson(Str)])
parse_dropped = |text| Json.parse(text).map_ok(|l| l.drop_last(1))

main! = |args| {
	suffix = Str.join_with(args.drop_first(1), "")
	echo!(Str.inspect(parse_dropped(Str.concat("[1,2,3]", suffix))))
	Ok({})
}
```

Root cause: `finishAmbiguityPinnableSets` in `src/check/Check.zig` put every lambda's params into `pinnable_vars`. Fix:
- Lambda params now go into a separate `lambda_param_pinnable` set, which pins value dispatches only.
- `instantiationArgumentsCanPin` is replaced by `receiverIsInstantiatedArgument`, which applies only when all of these hold:
  - the receiver is directly an argument type;
  - every constraint is a where contract;
  - the rank is generalized and the source is an instantiation;
  - no current resolution is required;
  - the use is not a callee (`use_is_called`).
- design.md is updated.

Tests:
- `src/check/test/lambda_param_pinning_frontier_test.zig`, covering many rejected and accepted cases;
- `test/snapshots/static_dispatch_unresolved_through_callback.md`, regenerated;
- `test/echo/missing_method_parser_outside_callback.roc`, plus four CLI runner entries.

Verified before the last `use_is_called` change: the check module, the snapshot tool (only this snapshot changed), `run-test-cli` (4988 passed) and `run-test-eval` (2708 passed).

Next steps:
1. Re-run `zig build roc`, `run-test-zig-module-check`, `run-snapshot-tool`, `run-test-cli` and `run-test-eval`.
2. Rebuild the reviewer's corpus from the review's case list (c02, c03, c09–c13, c17, c18, c24–c26, c29, c32, c33, c35, c43, c44) and confirm c13 is now rejected.
3. Show the new tests fail with `git show 0a9d94d48e:src/check/Check.zig`.
4. Squash into one root-cause commit and send it for re-review.

### T-polyconst: one runtime representation for closed codec types (fixed, verification incomplete)

Branch `fix/fix-polyconst`, based on `38aad597b5`:
- `1cf841d14d` (fix 1);
- `969bcdf6a3` (a comment-only fixup; fold it in with `git rebase -i --autosquash 38aad597b5`);
- `b8c4682849` (fix 2).

The decision ("a closed codec type has exactly one runtime representation", "a generated ParseTagUnionSpec carries its payload parsers") is already in the PR's Decisions.

Root cause: a closed `FieldNames(S)` / `FieldName(S)` / `ParseTagUnionSpec(S, …)` got the public view wherever no producer reached it inside the draft. That covers function values carried as data (format payloads, boxes, constants, wrappers) and polymorphic-constant instance roots. Format methods under a codec contract receive the generated view, so the two disagreed. The symptoms:
- "FieldNames name bound argument was not the generated field-names representation";
- "a read of polymorphic constant root N names no instance (edge use)";
- "generated codec intrinsic was deferred outside a generated codec contract".

Fix 1: a closed `FieldNames(S)` / `FieldName(S)` over a closed record is the generated representation, built from S alone, in `src/postcheck/monotype/`:
- type-store lowering (`Builder.lowerNominalBackingType`);
- graph instantiation (`stepInstNominal`);
- relation freeze (`materializePendingCodecViews` in `finalizeBodyDraftGraph`).

A closed non-record shape lowers as a zero-branch match.

Fix 2: a closed `ParseTagUnionSpec` over a closed tag union is backed by one payload-parser closure per payload (`payload_<Tag>_<index>`). The derived parser fills them, and `lowerParseTagUnionDecode` calls them, so no contract is needed at `.parse`. Dead machinery is removed and design.md is updated.

Tests (eval, `underEachStrategy`, in `src/eval/test/eval_regression_repros.zig`):
- FieldNames: a1, a3–a5, b1–b3, b5, b6;
- polymorphic constants: ConstPlain, ConstProc, ConstLambda;
- never-called wrappers in lists and constants;
- PTUS: p2, p4, and never-called `.parse` in lists.

Every reviewer probe passes under both strategies with HEAD and failed before. The postcheck module tests pass. `run-test-eval` was green with fix 1 alone (2733 passed).

Next steps:
1. Run `zig build run-test-eval` at HEAD (fix 2 plus the PTUS tests have not been through it).
2. Show the new eval tests fail at `38aad597b5`.
3. Run `run-test-cli -- --suite subcommands --filter FieldNames --filter parse_tag_union --filter ParseTagUnionSpec --filter 'issue 13052' --filter parser --filter Parser --filter 'field names'` and the platforms suite with `--filter field_names --filter parser --filter record_parser`.
4. Run the oracle smoke: `heFieldNames heCodecDispatch elemsTryCodec elemsSetCodec`.
5. Squash the fixup.
6. Known gap: only `finalizeBodyDraftGraph` materializes pending codec views. The other `freezeRelations` sites (const roots, template instantiation) don't. Decide whether they need to.

This fix unblocks T-codec task 1. It also fixes the `--specialize=yes` failure that T-errstop's original program still hits.


### T-roc-debug: faster compiler rebuilds (descoped)

Tracked in roc-lang/roc#13895: the measurements, the spurious `builtin_compiler` → `compiler_identity` dependency, the host-only objects design and the `-fincremental` findings. It is not part of this PR.


## After the fixes land

- Re-run `listHoTry`'s source-level mutation sweep. 19 of its mutants were confounded by the `map_try!` over-release.
- Re-run the full Debug smoke and update the PR description's progress list and "## Decisions".
- Rewrite history before merge. Fix the integer framing in commit title `3f94a65a4c`. Drop this `TODO.md`.
- Final pass, in this order:
  1. Build a ReleaseFast compiler: `zig build roc -Doptimize=ReleaseFast -Dstrip=false`.
  2. Run the full smoke cold (empty Roc and package caches, packages from the vendored archives only, `--jobs 4`), then warm (`--jobs 8`). Update the PR's Measurements table, which still shows 76 targets.
  3. Re-check CI time for the `builtin-oracles` job with 193+ targets.
  4. Run `zig build minici` once.
  5. Confirm the `builtin-oracles` CI job on GitHub.
- roc-star issue lukewilliamboswell/roc-star#146: the host crashes when run with no arguments. It doesn't affect the runner, which always passes arguments.

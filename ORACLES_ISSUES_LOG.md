# Running Log of Compiler Issues Found by Builtin Oracles

> **Temporary.** Track every compiler/runtime bug uncovered by the builtin oracles here as each fix lands. When all tasks in `TODO.md` are complete, turn every unfiled entry below into a clean GitHub issue on `roc-lang/roc`—explicitly stating the discovery source (the builtin correctness oracle suite / PR #13883 and exact oracle target), root cause, minimal regression test, and proposed fix / commit SHAs, following the human-writing style guide at https://gist.github.com/lukewilliamboswell/d233264c1285f907d3442e5a923a9888—then delete this file before merging PR #13883.

## Entry Format (add on every compiler-fix integration)

```markdown
### <Task ID>: <Short title>
- **Status:** Integrated on `builtin-oracles` / Needs GH issue | Filed: `#NNNN` | Upstreamed: PR `#NNNN`
- **Discovery source:** Builtin correctness oracle suite (PR #13883), target(s): `<target names>` (or `<how discovered>`)
- **Root cause:** <stage, invariant/bug, why it happened>
- **Regression test(s):** `<commit SHA>` (`<file path & test name>`, verified fails pre-fix, passes post-fix)
- **Fix commit(s):** `<commit SHA(s)>` (`<brief summary + design.md updates>`)
- **Notes / Decisions:** <any contract or design notes>
```

---

## Already Upstreamed (no new GH issue needed)

### T-maptry: One call lending and handing over the same value
- **Status:** Upstreamed in `roc-lang/roc` PR #13914 (`a7c7058a0f`, fixes #13447); oracle trace-rule cap fixed in `b5b8154da4`.
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `listHoTry` (`map_try!`)
- **Root cause:** `callArgOwnership` moved a value's only owned unit into an owned call parameter even when another position of the same call lent the same ownership place as borrowed.

---

## Integrated on `builtin-oracles` (Ready for GH Issue Filing)

### T-capture-entry: ARC unread parameter field deaths and TCE pass-through loop double-free
- **Status:** Filed: `#14041` (https://github.com/roc-lang/roc/issues/14041)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `listMutBuild` + integrated ARC field-death coverage
- **Root cause:**
  1. Unread fields of owned parameter containers were held until the record's last read instead of released where their bodies begin (`0a3e3c703a`), and field-death / whole-move residuals lacked a committed-container assertion (`591ebcf6b4`).
  2. For a self-tail-recursive loop (`trmc.zig` `installJoin`) passing a procedure's own owned record parameter straight through as a join param, `arc_dismantle.zig` checked `candidate.join_starts.items.len != 0` (false for bare entering jumps) instead of `solution.isJoinParam(local)`, releasing the unread field at the proc entry AND dismantling it a second time on exit (`90c5c1fadd`).
- **Regression test(s):** `0e7322b130` (field-death points on loops/joins/shared tails/views/moves), `90c5c1fadd` (TCE pass-through record parameter LIR unit test + `--opt=dev` echo test)
- **Fix commit(s):** `591ebcf6b4`, `0a3e3c703a`, `0e7322b130`, `90c5c1fadd`

### T-segv: Boxy lambda-scope template records missing for unlowered lambda owners
- **Status:** Filed: `#14042` (https://github.com/roc-lang/roc/issues/14042)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `intRange` (`--opt=dev` / `--opt=interpreter`) and `reexported_closure_constant` (`roc check` segfault)
- **Root cause:** A unit that never lowered a lambda owner (such as a re-exported constant's entry wrapper) emitted no export record for its template worker, causing `roc check` to segfault and `--opt=dev`/`--opt=interpreter` to hit `"a link's encoding names a template worker its module's object exports no record of"`.
- **Regression test(s):** `418189a883`, `878f5c6e01`, `59d9c50911` (`test/fx/reexported_closure_constant` + compile-module scope-template unit tests)
- **Fix commit(s):** `418189a883` (procedure-less `boxy_scope_templates` export records, cache format 30→31), `878f5c6e01` (`min_export_record_size = 102`), `3a5ebac1b0` (shared `ExportInterfaces.putUnit`), `8a8b2507ac` (source scope-template records from `StoredFn` encoder), `59d9c50911`

### T-errstop (part 1): Boxy codec family phantom `_shape` argument included in variables
- **Status:** Filed: `#14043` (https://github.com/roc-lang/roc/issues/14043)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), codec family / `Encoding.FieldName.FieldNames`
- **Root cause:** Generated codec family variable collection and Boxy type conversion visited the phantom `_shape` type parameter of `Encoding.FieldName.FieldNames` and `Encoding.FieldName`, even though Boxy drops `_shape`.
- **Regression test(s):** Included in `77d127dedc`, `abf6f9c56b`
- **Fix commit(s):** `77d127dedc`, `abf6f9c56b` (shared `boxy.types.nominalHoldsArguments` across type conversion and codec envs + `design.md`)

### T-errstop (part 2): Erroneous anonymous-recursion cycles reached lowering and crashed or hung
- **Status:** Commented on `#13758` (https://github.com/roc-lang/roc/issues/13758#issuecomment-7860434347)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `roc test` / `roc run` / `roc build` past anonymous-recursion type errors
- **Root cause:** Settled infinite-type checking marked a cycle variable `.err` without retiring expressions reaching it when no binding root's type reached the cycle (e.g. `List.map([Nil], |x| if x == Cons(x) 1 else 0)`), so Boxy/Monotype lowered erroneous checked types and crashed/hung. A linear reverse-edge reachability pass (`RejectedCycleReach`) tracking `own_reaching` separately from call/dispatch reaching retires only expressions that truly evaluate the cycle without poisoning sound bindings or untaken branches/lambdas.
- **Regression test(s):** `12480f40fe` (`test/cli/AnonymousRecursionCallBoundByName.roc`, `...CallNeverRun.roc`, `...InMatchScrutinee.roc`, `test/echo/anonymous_recursion_call_bound_by_name.roc` + `parallel_cli_runner.zig` entries)
- **Fix commit(s):** `d8fc8447fb`, `ea3fe5ecad`, `12480f40fe`

### T-unique: `List.keep_if` double-free over unique seamless slice & `owned_query_gate` soundness
- **Status:** Filed: `#14044` (https://github.com/roc-lang/roc/issues/14044)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `listMut*` / unique seamless slice under `--opt=speed`
- **Root cause:** ARC check-free `list_owned_unique` proofs (and loop versioning carried flags) cover unique seamless slices and unallocated lists, whereas `list_set_len_unsafe` assumes ownership of the whole allocation. `List.keep_if`'s in-place arm cut a unique seamless slice of heap strings with `list_set_len_unsafe`, freeing rejected/moved strings twice.
- **Regression test(s):** `d178147ab6` (`test/echo/keep_if_over_unique_seamless_slice.roc` + ARC/loop promotion unit tests), `2244e6fe1c` (pointer/list move gate unit tests), `8689076275` (SCC gate tests), `4cc565c6b7` (`src/lir/arc.zig`, `src/lir/loop_append_promote.zig`, `src/eval/test/lir_inline_test.zig`), `12fd9983b8` (`test/echo/unique_seamless_slice_in_place_ops.roc`, `src/eval/test/eval_regression_repros.zig`)
- **Fix commit(s):** `d178147ab6` (`LowLevel.listOwnershipAssumption()` + `src/lir/owned_query_gate.zig` + slice-safe `List.keep_if`), `2244e6fe1c` (complete may-hold relation for pointer/list moves), `8689076275` (call-graph SCC summary & once-per-proc `ProcGate`), `59d228ccfa` (docs), `4cc565c6b7` (`Uniqueness.checkCondition` view-chain seeding + `owned_query_gate` invariant hardening + `loop_append_promote` `proc_gate` invalidation), `3018f2f204` (interpreter check-free `list_owned_unique` parity), `12fd9983b8` (`allocation_test_lower_options` + seamless-slice tests)

### T-simdstore: ARC certifier loses discriminant-to-container link at join bodies
- **Status:** Commented on `#13955` (https://github.com/roc-lang/roc/issues/13955#issuecomment-7860434599)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `simdStore` (`store!`)
- **Root cause:** In `src/lir/arc_certify.zig`, `LocalSummary` carried `known_variant` per summarized value across joins, but `Summary`/`JoinGroup` did not carry `State.variant_discriminants` (scalar discriminant local -> container dense repr). `stateFromSummary` therefore rebuilt join-body states without `variant_discriminants`, preventing `switch_stmt` pruning from finding the container when reusing a discriminant local read before a join (hitting `"payload read of discriminant 1 on a value proven to hold discriminant 0"` even though emitted LIR was sound).
- **Regression test(s):** `1b6412c7e4` (`src/lir/arc_certify.zig`: `"certify reused discriminant across join prunes infeasible variant arm"`, `"certify reused discriminant drops association when overwritten on another jump"`, `"certify reused discriminant tracks container across alias partition refinement"`, `"certify reused discriminant across nested join frame exit"`, verified fails pre-fix at `9083ce92f1`, passes post-fix)
- **Fix commit(s):** `1b6412c7e4` (carry `variant_discriminants` in `Summary`/`JoinGroup`, `summaryDigest`, intersection meet across same/refined partitions, `stateFromSummary` restoration, and `buildArrivalFrame`/`mergeFrameRecord` frame preservation gated by region scalar writes + `design.md` `"Debug Borrow Certifier"` update)

### T-intrange-boxy: `KnownTagJump` fails to thread flag loops through short-circuit header joins (`.boxy` `Iter` O(N) allocations)
- **Status:** Filed: `#14045` (https://github.com/roc-lang/roc/issues/14045)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `intRange` (`--opt=dev` / `--opt=interpreter`)
- **Root cause:** In `walk`'s `while $going and $n < limit { match Iter.next($rest) { ... Done => { $going = Bool.False } } }`, the short-circuit `and` introduces an intermediate join `j2 params=[cond]` whose remainder writes `cond` directly via payload-free `assign_tag` and jumps back to `j2`. `KnownTagJump.candidateAt` (`src/lir/known_tag_jump.zig`) stopped at the outer switch arm when `exitObserves` rejected `j2`, did not handle payload-free `assign_tag` or directly written join parameters (only `set_local`), and cleared outer `env` bindings across forwarding joins. Failing to thread `Done` to the loop exit kept `$rest` live on the `Done` back-edge, causing ARC to `incref $rest` before `Iter.next($rest)` so `step` closure refcount became 2 and `reuse_closure` could not repack in place.
- **Regression test(s):** `1a6944963f` (`src/lir/known_tag_jump.zig`: `"known tag jump threads a flag loop through a short-circuit header join"`, `"known tag jump rejects an unmatched set_local alongside a directly written parameter"`, `"known tag jump lets a later direct assign_tag overwrite an earlier set_local"`; `src/eval/test/eval_iter_alloc_tests.zig`: 6 `.boxy` `allocations_at_most` cases for `U8.to`, `U8.until`, and `U8.range_exclusive_to.iter()` across flag-loop `walk` and `Iter.fold`; verified fails pre-fix, passes post-fix on interpreter, dev, and wasm)
- **Fix commit(s):** `1a6944963f` (`src/lir/known_tag_jump.zig`, `src/eval/inspected.zig`, `src/eval/test/parallel_runner.zig`, `src/eval/test/eval_iter_alloc_tests.zig`, `design.md` `"Known-tag jump threading"`)
- **Notes / Decisions:** Under `--opt=speed` (`.lss`), integer range iterators are zero-alloc / zero-dealloc (`IntModel.none!`). Under `--opt=dev` / `--opt=interpreter` (`.boxy`), a uniquely owned integer range iterator walked to completion allocates O(1) closures (`<= 2` for `walk`/`for`, `<= 3` for `Iter.fold` because `Iter.fold` borrows via `Iter.iter`), whereas `intRange.roc`'s `IntModel.none!` (`allocs == 0, deallocs == 0`) is strictly an `.lss` contract because `observe!` constructs and shares `iter` outside and captures it in `|| walk(iter, cap)`. Also observed an unrelated pre-existing `.boxy` issue in `IntModel.pick` (`arc_dismantle` hoisting `ref.field` before `erased_capture_load_borrowed` + `dyn.table_entry` defines the descriptor).

### T-dispatch: Lambda parameters erroneously pinned body-required `where` contracts (`Json.parse`, `Json.to_str`, `Iter.sum`)
- **Status:** Filed: `#14046` (https://github.com/roc-lang/roc/issues/14046)
- **Discovery source:** Builtin correctness oracle suite / static dispatch callback audit (`Json.parse(text).map_ok(|l| l.drop_last(1))`, reviewer corpus `c02..c44` including `c13`, `c32`, `c33`)
- **Root cause:** `finishAmbiguityPinnableSets` (`src/check/Check.zig`) added all checked lambda parameters into `pinnable_vars` for every ambiguity candidate. Because body-required `where` contracts (`parser_for`, `encoder_for`, `default`/`plus`) dispatch on the type alone and a lambda's caller can pass values leaving the receiver open (`[]`, `Err`, function values), lambda parameters never pin them. In addition, `instantiationArgumentsCanPin` checked transitive reachability, `recordCalleeUseConsumer` missed callees forwarded through `e_block`/`e_if`/`e_match`, and `judgeAmbiguityCandidate`'s generalized-rank argument-position escape ran before excluding `lambda_param_pinnable`.
- **Regression test(s):** `4b100c9169` (`src/check/test/lambda_param_pinning_frontier_test.zig`: 28 unit cases including `c13`, `c32`, `c33`, `held_if`, `held_block`, `held_match`, `held_eta`, `apply`, `List.map`, `wrap`/`go2`; `test/echo/missing_method_parser_outside_callback.roc` + 4 runner entries in `src/cli/test/parallel_cli_runner.zig`; `test/snapshots/static_dispatch_unresolved_through_callback.md`; verified pre-fix `missing_method_parser_outside_callback.roc` passed `roc check` erroneously and crashed at runtime with `"dispatch on a value that can never exist"`)
- **Fix commit(s):** `4b100c9169` (`src/check/Check.zig`: separate `lambda_param_pinnable` for value dispatches only, replace `instantiationArgumentsCanPin` with `receiverIsInstantiatedArgument` excluding `lambda_param_pinnable` and `!use_is_called`, walk value-producing result positions in `recordCalleeUseConsumer`; `design.md`: `"Generalized rank is not evidence..."`)
- **Notes / Decisions:** Decision (rule (a), already recorded in PR #13883): a lambda parameter never excuses an unresolved body-required `where` contract.

### T-polyconst: Closed codec types (`FieldNames`, `FieldName`, `ParseTagUnionSpec`) had conflicting runtime representations across producers, polymorphic constants, and freeze boundaries
- **Status:** Filed: `#14047` (https://github.com/roc-lang/roc/issues/14047)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `heFieldNames`, `heCodecDispatch`, `elemsTryCodec`, `elemsSetCodec`
- **Root cause:** A closed `FieldNames(S)` / `FieldName(S)` / `ParseTagUnionSpec(S, ...)` received `.checked_public` wherever no producer reached it inside the body draft (function values in data, boxes, polymorphic-constant instance roots), disagreeing with format methods under a codec contract (`ParseTagUnionSpec.parse` also inherited payload codec contracts rather than reading payload parsers from the spec). In addition, three `freezeRelations` sites (`lowerContextFreeSpecializationType`, `lowerNominalBackingType`, `instantiateTemplateRootAt`) froze without calling `materializePendingCodecViews`, and `codecShapeRecordFields` / `codecShapeTagRow` rejected `.unresolved` row tails at freeze even as `sealNode` materialized them to `{}` / `[]`.
- **Regression test(s):** `6ca200a02a`, `9c5699b930`, `aaf58353a7` (`src/eval/test/eval_regression_repros.zig`: 21 `underEachStrategy` tests across `.lss` and `.boxy` `(specialize=no)`; `src/postcheck/monotype/solve.zig`: `"codecShapeRecordFields and codecShapeTagRow distinguish open rows from freeze defaults"`; verified pre-fix failure on `9083ce92f1` and `04030e09f9`)
- **Fix commit(s):** `6ca200a02a` (closed `FieldNames`/`FieldName` generated representation + `design.md`), `9c5699b930` (`ParseTagUnionSpec` carries its payload parsers + `design.md`), `aaf58353a7` (`materializePendingCodecViews` at all 4 `freezeRelations` sites + `InstGraph.CodecShapeMode` `.open`/`.at_freeze` with `row_default` precedence + `design.md`)
- **Notes / Decisions:** Decisions already in PR #13883: a closed codec type has exactly one runtime representation, and a generated `ParseTagUnionSpec` carries its payload parsers.

### T-rowjoin: Widened match-closed uncommitted tag rows failed to lift into target nominals
- **Status:** Filed: `#14048` (https://github.com/roc-lang/roc/issues/14048)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `elemsIterPipeline`
- **Root cause:** In `src/check/Check.zig`, `widenedRowCopy` only tracked kept-tail rows in `widened_kept_tail_rows`, skipping liftable re-opened closed rows (`uncommitted_tag_tail` where `kept_tail == null`), failed to mark unliftable copies (`!tagRowCanLift`) with `annotation_tag_union`, and cleared `widened_kept_tail_rows` in `widenedClosedRowsCopy`. In addition, `probeBranchCompatible` and `checkBranchBodyAgainstExpected` missed checking `liftKeptTailSources` on branch lift ranges, and copies whose liftability settled later (after `IfCheck`/`MatchCheck` merged `branch_acc` with `expected_ret`, or at generalization boundaries / finalization) had no rank-scoped settlement pass (`liftPendingWidenedSources`). A match-closed `var` returned as `Try(...)` stayed a structural `[Err, Ok]` tag union while its widened copy became nominal `Try`, triggering `rowWidenStep`'s `"row join value and destination had different representations"` invariant in `src/postcheck/solved_lir_lower.zig`.
- **Regression test(s):** `68ef2f223e` (`src/eval/test/eval_regression_repros.zig`: `match_closed_var_widens_into_try`, `match_closed_var_in_branch_widens_into_try`, `match_closed_var_in_polymorphic_branch_widens_into_try`; `src/check/Check.zig` whitebox `.err`/`.suppressed_by_error` termination test; `src/check/test/uncommitted_record_tail_test.zig`: 7 new check unit tests; verified 3 eval cases crash pre-fix at `9083ce92f1` and pass post-fix)
- **Fix commit(s):** `68ef2f223e` (`src/check/Check.zig`: `tagRowCanLift`, `.boundary`-scoped `widened_kept_tail_rows`, `WidenedLiftScope` `.branch_settle`/`.boundary_open`/`.boundary`/`.finalize`, `freshFromContentAtRank` avoiding inner-rank leakage, `.err`/`.suppressed_by_error` termination, rollback ranges; `design.md` `"Row Subsumption"`)

### T-delayed: `lambda_solved` missed `.box` variables materialized in place into pre-allocated slots during `finishBindingGroup`
- **Status:** Filed: `#14049` (https://github.com/roc-lang/roc/issues/14049)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `fdDecRange`, `fdDecRangeLen`, `convNumeral`, `intRange` (`roc build`)
- **Root cause:** `solveBodies` (`src/postcheck/lambda_solved/solve.zig`) pre-allocates `local_tys` and `fn_tys` (holding lazy `.mono` leaves) before any binding group begins, while `finishBindingGroup` scanned `eraseCallablesHeldByBoxesFrom(group_erasure_scan_start)` by `TypeVarId` index. When a group materialized a `.box` in place (`Store.set`) into an older pre-allocated `TypeVarId` (`< group_erasure_scan_start`) containing a delayed `.image` from a discovery-only `.crash` stub, `finishBindingGroup` skipped the `.box`, `generalizeGroup` sealed the group, and `finishSolve`'s full scan later hit `imageIsSealed` (`"a delayed image was expanded in a generalized group's types after the group finished"`).
- **Regression test(s):** `86289d25b3` (`src/postcheck/lambda_solved/solve.zig`: `"pre-allocated box holding a delayed image erases when its group finishes before sealing"`, verified crashes pre-fix at `9083ce92f1` and passes post-fix alongside all 4 oracle targets)
- **Fix commit(s):** `86289d25b3` (`src/postcheck/lambda_solved/type.zig`: track every `TypeVarId` written with `.box` in `Store.boxes` on `Store.add`/`Store.set`; `src/postcheck/lambda_solved/solve.zig`: scan `boxes.items[group_erasure_box_start..]` in `finishBindingGroup` and `[0..]` in `finishSolve`; `design.md` `"Erased Callable Requirements"`)

### T-http-header-u64: `HttpHeaderEncoding.parse_u64` accepted Roc literal syntax in RFC 9110 header integers
- **Status:** Integrated on `builtin-oracles` (reviewed, needs GH issue)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `heHttpHeader` (`"COnTENt-LEnGTH:2_7"` -> `WrongError`)
- **Root cause:** `Encoding.HttpHeaderEncoding.parse_u64` (`src/build/roc/Builtin.roc:2205-2217`) called `u64_from_str` without validating RFC 9110 `1*DIGIT` (`[0-9]+`), accepting Roc integer literal syntax (`2_7`, `+1`, `-0`, `0x1`, `0b1`, `0o1`, `1e2`, etc.).
- **Regression test(s):** `562ff540ca` (`src/eval/test/eval_low_level_tests.zig`: `"low_level - HttpHeader U64 decoding accepts only ASCII decimal digits"`; `src/cli/test/http_header_decoder_platform_test.zig` invalid `Request-Count` checks; verified pre-fix failure on both `eval_low_level_tests` and `heHttpHeader` replay `crash-ec6f0048b780e56966f93475ef3410afd6b255a4`, and post-fix pass across interpreter, dev, wasm, and `--opt=speed`)
- **Fix commit(s):** `562ff540ca` (`src/build/roc/Builtin.roc`: added zero-alloc `http_header_is_digits` guard in `HttpHeaderEncoding.parse_u64`)

### T-codec (Task 2 / Bug D): Generic `Dict`/`Set` and nested/aliased codec calls lost `.constraint` dictionary forwarding under `--specialize=no`
- **Status:** Integrated on `builtin-oracles` (reviewed, needs GH issue)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `T-codec` generic `Dict(k, Str)` parsing under `--specialize=no` (`src/boxy_runtime/walk.zig:665`)
- **Root cause:** `EvidencePass.linkGeneratedCodecCalls` (`src/check/checked_artifact.zig`) resolved `.procedure`/`.local_proc`/`.callable_binding` codec calls (`Dict.insert`, `Set.insert`) before `publishScheme` populated templates and with an empty `current_chain`, so `k.is_eq`/`k.to_hash` fell back to `.structural` instead of `.constraint`. In addition, downstream consumers only forwarded top-level `.forwarded` calls rather than nested `.constraint` refs inside `.callable`/`.structural`/`.through_alias` evidence trees (`monotype/lower.zig` `ForwardedCodecVector`, `boxy/codec.zig` `dict_slots` + snapshot-variable correlation across nested `.structural` derivations + `.through_alias` param interfaces + alias/open-row subject leaf expansion, and cross-module `active_codec_contract` in `aliasTargetEdge`).
- **Regression test(s):** `88dabf3e8e` (`src/eval/test/eval_regression_repros.zig`: `"generic Dict parser forwards key is_eq and to_hash constraint dictionaries"`, `"generic Set parser forwards elem is_eq and to_hash constraint dictionaries"`, `"generic codec forwards dictionaries through nested structural derivation inside callable target"`, `"generic codec forwards dictionaries through exact procedure alias and type-variable alias subject"`, `"generic codec forwards dictionaries through nested tuple and tag-union key inside callable target"`, `"cross-module generic parser forwards dictionaries through exact procedure alias codec"`; verified pre-fix `--specialize=no` crashes at `src/boxy_runtime/walk.zig:665`, passes post-fix on both `--specialize=yes` and `--specialize=no`)
- **Fix commit(s):** `88dabf3e8e` (`src/check/checked_artifact.zig`: `DeferredCodecCallableCall` in `linkForwardedCodecCalls`, `codec_derivations_linking`, fixpoint `.forwarded` propagation, `renamedVar` in `beginEvidenceNode`, `.through_alias` support; `src/postcheck/monotype/lower.zig`: `ForwardedCodecVector`, `checkedEvidenceRefIndex`, `generatedCodecTargetEvidenceSource`, cross-module `active_codec_contract`; `src/postcheck/boxy/{codec,body,lower}.zig`: `dict_slots`, `correlateCheckedRoots`/`nestedDerivationEnv`, `appendSubjectLeaves`, `nodeParamInfo`, `dictionaryOfRef`; `design.md` `"Structural Serialization Methods"`)
- **Notes / Decisions:** Confirmed Bug C (`Tree(k)`, mutual, recursive) is separate from Bug D (`Tree(U64)` and concrete mutual codecs pass under `--specialize=no`, whereas generic `Tree(k)` fails due to Task 1 contract calls / `validateDerivedCodecVariable` skipping `nominal_backing_depth > 0`).

### T-arc-setbuild-field-death: `arc_dismantle` kept whole containers across `merge_lender`s, preventing dead sibling field release
- **Status:** Integrated on `builtin-oracles` (reviewed, needs GH issue)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `elemsSetBuild` (`Set.from_list` spare capacity leak, distinct from `#14025`)
- **Root cause:** `arc_solve.collectMergeLenders` walked every borrowed merged borrow (`join_param` and `borrow_many`) up to its root anchors and marked both the field read and the owning container in `Solution.merge_lender`, and `arc_dismantle.compute` called `analysis.keepWhole(local)` on every `merge_lender`. That disqualified the entire owning record from dismantling when another field flowed into a borrowed `join` loop parameter (e.g. `for k in hidden` after `Set.from_list(list)`), preventing early field-death release of the dead `list` field.
- **Regression test(s):** `b855e6478f` (`src/lir/arc.zig`: 4 new `"RC field death: ..."` tests for borrowed join params / `borrow_many` / nested struct views + updated `"RC join param borrowing a field of an owned struct releases only the unread field early"`; `test/fx/record_field_release.roc` `for_loop_sibling!` + `src/cli/test/fx_test_specs.zig`; verified pre-fix failure on `ff836d560a` and `elemsSetBuild` crash replay `crash-de74ffd7db9cc16a7914596d9d3c449297268389`, and post-fix pass)
- **Fix commit(s):** `b855e6478f` (`src/lir/arc_solve.zig`: `Solution.mergeSourcesOf` immediate lenders; `src/lir/arc_dismantle.zig`: thread `mergeSourcesOf` into `borrow_child_edges` / `lent_results` / `collectBorrowForest` visited set, replace `keepWhole` with `no_hold` / disqualifying only borrowed `merge_lender`s so owned containers remain free to dismantle)

### T-codec (Task 1): Generated codecs addressed by checked cursor and explicit `DictKeyRoute` (plus iterative `linkForwardedCodecCalls`)
- **Status:** Integrated on `builtin-oracles` (reviewed, needs GH issue—check `#14021`)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `elemsDictHash` (`checked generated codec contract was missing required method call encode_key_u8`) and forwarded dict key / sealed-shape collision matrix (`A, B, e_both, e_pair_overlap, e_nested_nominal, e_forwarded_value, Tree(k), mutual, recursive, p_keyed, p_nested`)
- **Root cause:** Monotype Phase A/B and Boxy addressed generated codec calls, helper defs, and `Dict` key routes by sealed shape (`FormatCodecCallAddress`, `CustomCodecCallAddress`, `checkedDictKeyIsVariable`) rather than checked cursor, causing sealed-type collisions (`(Str, k)` vs `(k, Str)`, `Wrap(Str)` vs `Wrap(k)` at `k = Str`, `Set` vs `List`, forwarded dict keys) and missing method calls; additionally `Check.zig` skipped `.rigid` codec validation inside `nominal_backing_depth > 0`, and `EvidencePass.linkForwardedCodecCalls` recursed linearly across alternating custom/derived parser nesting (`issue 11698` stack overflow).
- **Regression test(s):** `2bfdf0c139` (`test/cli/CodecForwardedDictKey.roc` 7 cases + `test/cli/CodecCheckedCursor.roc` 22 matrix cases, both verified under `--specialize=yes` and `--specialize=no` across `interpreter`, `dev`, `speed` in `src/cli/test/parallel_cli_runner.zig`; verified pre-fix failure on `68ef2f223e` and `elemsDictHash`, and post-fix pass; also passes `issue 11698: custom parsers nesting derived record parsers` in `eval`)
- **Fix commit(s):** `8f1a0d8255` (`design.md` spec), `2bfdf0c139` (`src/canonicalize/ModuleEnv.zig`, `src/check/static_dispatch_registry.zig`, `src/check/codec_identity.zig`, `src/check/Check.zig`: explicit `DictKeyRoute` + `.rigid` validation inside `nominal_backing_depth > 0`; `src/check/checked_artifact.zig`: route verification + iterative `queueForwardedCodecLink`/`drainPendingCodecLinks`; `src/postcheck/monotype/lower.zig`: `CheckedCodecCursor`, `FrozenPreparedCodecCalls`, `FrozenNestedCodecTransition`, `GeneratedParserDefAddress`/`GeneratedEncoderDefAddress` + alias-transparent `IdentitySeed.extra`, `debugVerifyAllConsumed`, deleted `checkedDictKeyIsVariable` and shape fallbacks; `src/postcheck/boxy/codec.zig`: `dict_routes`/`key_routes`, `forwardedRootSubjects`, `bindCheckedTypeVars`, `Resolved.callable` `.env`)

### T-arc-field-take: `arc_dismantle` aliased owned canonicalized reads to their dominating representative (`#13722`)
- **Status:** Integrated on `builtin-oracles` (`#13722`, needs follow-up comment with fix SHA; initial report: https://github.com/roc-lang/roc/issues/13722#issuecomment-7860433976)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `dictInsertAlias`, `dictInsertOverwriteRefcounted`, `dictOps`, `dictRefcountAlias` (`post-check arc: panic: ARC field take reached an absent aggregate resource`)
- **Root cause:** Dominance-based projection canonicalization (`projected_container` / `projected_root`) in `src/lir/arc_dismantle.zig` treated owned canonicalized reads (`!solution.isBorrowed(local)`) as borrowed transparent aliases of their dominating representative (`Analysis.resolveRoot`, `Analysis.noteDef`, `classifyStatement` for `.tag_payload`/`.tag_payload_struct`, `projected_root` propagation, `candidate_order`, `below_head`, `path_takes` `on_path`, and `materialized_as_alias`). In addition, `representativeHoldsTake` missed `.struct_` `tag_payload_struct` payload views of dismantled `union_root` containers. Downstream partial field takes through an owned canonicalized read therefore kept `take.root` pointing to the dismantled representative while `arc` moved ownership into the local, crashing `takeResidualField`.
- **Regression test(s):** `67324898e1` (`src/lir/arc.zig`: 5 new `try f.run()` unit tests covering owned canonicalized `.field`, `.tag_payload_struct`, `projected_root` isolation, dominating borrowed `tag_payload_struct` of owned `tag_union`, and projected candidate read from owned canonicalized local; verified pre-fix failures on `ff836d560a`/`db9a2c93fe` and post-fix pass alongside all 4 `dict*` smoke targets)
- **Fix commit(s):** `67324898e1` (`src/lir/arc_dismantle.zig` + `design.md`)

### T-arc-setreserve-uniqueness: Non-demanding `.list` field reads (`List.len(data.entries)`) blocked `Set.reserve` uniqueness
- **Status:** Integrated on `builtin-oracles` (reviewed, needs GH issue)
- **Discovery source:** Builtin correctness oracle suite (PR #13883), `setCollisions` (`Set.reserve capacity: TooSmall`, distinct from `#13719`)
- **Root cause:** In `Builtin.roc` (`dict_ensure_capacity`, `List.reserve(data.entries, desired - List.len(data.entries))`), `.lss` lowered `entries = ref.field data[1]` before `List.len(data.entries)` (`entries_copy = ref.field data_alias[1]; list_len(entries_len_arg)`). Because `entries_copy` was an RC `.field` read of `.list`, `arc_solve.zig` emitted an RC `.read` on `data_alias`, forcing `data_alias` out of `representation_alias` and preventing `arc_dismantle.zig` from taking `data[1]` into `entries`. `dict_ensure_capacity` and `Builtin.Set.reserve` therefore kept `borrowed=1` (`rc == 2`), causing `listReserve` to shrink capacity.
- **Regression test(s):** `31fee4f62d` (`src/lir/arc.zig`: `"RC list representation field read after reserve does not block field take or parameter benefit"`, `"RC representation-only list field read after list_reserve does not retain or extend struct lifetime"`; `test/echo/set_reserve_preserves_capacity.roc` + 3 `parallel_cli_runner.zig` entries; `src/eval/test/eval_set_tests.zig`: `"Set.reserve preserves excess capacity on unique colliding set"`; verified pre-fix failure on `ff836d560a` and `setCollisions` crash replay `crash-869ce582435468f1367598b842136df74f6376b3`, and post-fix pass including `ROC_VERIFY_ARC=1`)
- **Fix commit(s):** `31fee4f62d` (`src/lir/arc_solve.zig`: `UniqueFact.field_repr` + `Solution.representation_list_field`; `src/lir/arc_dismantle.zig` + `src/lir/arc.zig`: skip `noteFieldRead`/projection/liveness/`ReadBeforeRebindGraph` for `isRepresentationListField`; `src/lir/arc_certify.zig`: `isFieldUntaken` + shell-backed/unbacked `.list`/`.list_of_zst` field binding in `bindPayloadReadWithShell`; `design.md`)

### Smaller `builtin-oracles` compiler/doc commits to verify against `origin/main` before filing
- `0530adfaa4`: Exempt only maybe-initialized join parameters from read-based release
- `585c1e3fea`: Treat checked float arithmetic as a compiler invariant in every backend
- `f4989b42d4`: State exactly what a loop promotion owned flag of one guarantees
- `428f3c7847`, `9021a2814c`, `0627d3838c`: Builtin doc clarifications (`_try` truncation, `List.clear`, signed `mod_by`)

### Newly Exposed Open Bugs from `T-suite-upgrades` (`--bench` / `--fuzz`, Ready for GH Issue Deduplication & Filing)
- **Bug (perf / `Str.contains`):** `strSearch --bench` (`two-way periodic contains`): `Str.contains` scales quadratically (`> Linear`) on periodic `needle.len > 16` (`Str.split_first` and `Str.split_last` pass `Linear`).
- **Bug (perf / `Iter.concat`):** `elemsIterPipeline --bench` (`left-nested Iter.concat`): scales quadratically (`exponent ~ 2.00` in instructions/allocs/time at `Builtin:3433`).
- **Bug (codec / `Dict` internal layout):** `elemsDictHash --fuzz`: `Dict` uses compiler-derived `parser_for`/`encoder_for : _` over internal `HashMap({ entries, buckets, max_entries_before_grow, shifts })`, so equal dictionaries with different bucket/shift layouts encode differently (`Dict.encoder_for (heap) encoded equal dictionaries in the same order differently`).

---

## Pending Tasks (append entry here as each Wave 1–2 fix lands)

- [x] **T-polyconst**: Closed codec types (`FieldNames`, `FieldName`, `ParseTagUnionSpec`) runtime representation (`6ca200a02a`, `9c5699b930`, `aaf58353a7`)
- [x] **T-dispatch**: Lambda parameter pinning body-required `where` contract (`4b100c9169`)
- [x] **T-simdstore**: ARC certifier `LocalSummary` missing `variant_discriminants` at join bodies (`1b6412c7e4`)
- [x] **T-delayed**: `lambda_solve`: delayed image expanded after generalized group finished (`86289d25b3`)
- [x] **T-rowjoin**: `solved_lir_lower`: row join value and destination representation mismatch (`68ef2f223e`)
- [x] **T-intrange-boxy**: `.boxy` `Iter` steps allocating per item (`U8.to` / `KnownTagJump` threading, `1a6944963f`)
- [x] **T-codec (Task 1)**: Monotype codec contracts addressed by checked cursor instead of sealed type (`8f1a0d8255`, `2bfdf0c139`)
- [x] **T-codec (Task 2 / Bug D)**: Generic `Dict(k, Str)` parsing under `--specialize=no` (`.structural` vs `.constraint` evidence, `88dabf3e8e`)
- [x] **T-arc-field-take** (`#13722`): `post-check arc` panic `ARC field take reached an absent aggregate resource` on `dictInsertAlias`, `dictInsertOverwriteRefcounted`, `dictOps`, `dictRefcountAlias` (`67324898e1`; initial comment: https://github.com/roc-lang/roc/issues/13722#issuecomment-7860433976—post follow-up comment with fix SHA)
- [x] **T-http-header-u64**: `Encoding.HttpHeaderEncoding.parse_u64` calls unguarded `u64_from_str`, accepting Roc literal syntax (`2_7`) in RFC 9110 headers (`heHttpHeader`, `562ff540ca`)
- [x] **T-arc-setbuild-field-death**: ARC misses field-death release of dead unique `list` after `Set.from_list(list)` while sibling `keeper` stays live (`elemsSetBuild`, `b855e6478f`)
- [x] **T-arc-setreserve-uniqueness**: ARC loses uniqueness on `prepared.entries` entering `Set.reserve`, shrinking capacity (`setCollisions`, `31fee4f62d`)

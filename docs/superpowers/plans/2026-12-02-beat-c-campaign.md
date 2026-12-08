# Campaign: Beat C Runtime Performance While Preserving Fast Compilation

**Worktree:** `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign` (branch `beat-c-campaign`, branched off `upstream/main` at `4962c6b3f1`, `2026-12-02 22:03 ET`)
**Prerequisite Milestone (in `formal-native-compiler`):** `--opt=native` outperforms LLVM (`--opt=speed`) on 17/17 native benchmarks (`0.86x` geomean, `2.6x` faster builds) and 17/17 Wasm benchmarks (`0.80x` geomean, `2.3x–2.4x` faster builds), with 381/381 Z3 `unsat` proofs and 105/105 `minici` green.
**Campaign Goal:** Close the remaining semantic and codegen gaps between Roc `--opt=native` and optimized C (`clang -O3`), decisively outperforming idiomatic/production C and reaching `~0.95x–1.05x` parity with hand-tuned C across allocation-heavy, numeric/array, and call-heavy workloads, while staying within a **`<= +8%` total post-check compile-time budget** (preserving `>= 2x–4x` faster builds than LLVM).

## Non-Negotiable Compiler Invariants (`AGENTS.md` & `design.md`)

- **Zero heuristics, fallbacks, or workarounds:** Every analysis and transformation consumes explicit compiler data (`LowLevel.RcEffect`, `RangeProve` facts, `layout.Store`, `LirStore` CFG/call-graph) via exact dataflow or exact structural checks. No cost-model heuristics.
- **Strict RC boundary:** Backends never invent reference-counting policy. Stack/arena promotion and RC elision happen explicitly in LIR with an independent Debug verifier; backends only lower explicit LIR statements mechanically.
- **No Debug benchmarks:** Never benchmark or report timings, instruction counts, or memory stats from a Debug compiler. Always build and verify `ReleaseFast` before benchmarking.
- **Formal verification & certification:** Every new rewrite rule is proven `unsat` in Z3 (`tools/verify_arena/`, `tools/verify_lir/`, `tools/isle_zig/`), and every new IR transform ships with an independent Debug certifier.
- **Fast compilation budget:** Every pass must be strictly linear or near-linear (`O(P + S)` per call-graph wave), parallelizable, and O(1)-fast to skip on non-matching procedures.
- **Timestamps:** Report all clock times in US Eastern Time (`America/New_York`), explicitly labeled `ET`.

---

## Merge & Conflict Strategy (Track A vs. Track B)

While `formal-native-compiler` finishes Windows amd64 (`x86_64_windows`) and merges/rebases, this campaign separates work into two tracks:

- **Track A (Conflict-Free: execute now in `beat-c-campaign` off `upstream/main`):** Brand-new standalone modules, runtime primitives, Z3 proof suites, LIR analysis/planning passes, and unit tests that touch **zero** files modified by `formal-native-compiler`.
- **Track B (Post-Rebase on `formal-native-compiler`):** Pipeline wiring into `checked_pipeline.zig`, `LirStore.zig`, `arc.zig`, `LirToMach.zig`, `MachIR.zig`, `InternalAbi.zig`, `EmitPipeline.zig`, `LirCodeGen.zig`, and `WasmCodeGen.zig`.

---

## Stage 1: Scoped Static Arena & Stack Promotion (Start Here)

**Target Compile-Time Cost:** `~1–3%` post-check (expected net `~0%` or faster downstream because eliminating RC calls shrinks `RegAlloc` and code size).
**Target Runtime Impact:** `2x–5x` on allocation-heavy tree/AST/parser workloads (`binary_trees`, `json_parse_20k`, `dict_100k`), `~1.0x` parity with manual-arena C.

### Track A (Conflict-Free: Build Now)

- [x] **1A.1 Non-Vacuous Formal Z3 Proof Suite (`tools/verify_arena/verify_arena.py`)**
  - Exact 32-bit (Wasm32) and 64-bit (native) bitvector proofs of `ScopedArena.alloc` fast-path and `checkedMinSlab` / `allocSlow` payload placement, plus symbolic operational proofs (`OP1`–`OP4`) of escape propagation, `ptr_store`, `frame_call`, bidirectional `heap_tainted` storage-class isolation, loop backedge + exit liveness, and caller-arena purity.
  - Paired with **11 mandatory mutation self-checks** proving that weakening any guard (C1, C2, PadUnder on 32/64-bit; C3, C5, C6, C7, C8 operationally) produces a concrete `sat` counterexample.
- [x] **1A.2 Scoped Bump-Arena Runtime Primitive (`src/builtins/scoped_arena.zig`)**
  - Implemented freestanding `ScopedArena` backed strictly by `RocOps.alloc`/`RocOps.dealloc` (16B backing slabs with exact `alignment - slab_alignment` intra-slab padding, checked address-space overflow crashing cleanly via `roc_ops.crash`, geometric slab chaining up to 1 MiB, O(1) `mark`/`reset`, `resetRetainingFirstSlab` warm-slab retention across loop iterations, and zero-leak `deinit`).
  - Verified with C1/C2/M1 regression tests (including POSIX fork trap verification of `allocSlow` overflow) and a 400-seed randomized property oracle checking alignment, slab bounds, non-overlap, byte-pattern integrity, warm retention, and zero leaks.
- [x] **1A.3 Exact Interprocedural LIR Escape & Arena Inference Pass (`src/lir/escape_arena.zig` + `src/lir/escape_arena_fuzz_test.zig`)**
  - Exact execution flow CFG (`BodyClone.forEachFlowSuccessor` + `jump -> join.body`), iterative Tarjan SCC natural-loop detection, backward bitset liveness across loop backedges and exit edges, recursive pointer-carrying layout inspection, explicit allowlist of arena-compatible `LowLevel` ops, bidirectional `heap_tainted` equivalence propagation, two-phase strictly monotone call-graph SCC fixpoint (`O(P + S + E)`), CSR-indexed `Plan` lookups, and a genuinely independent structural certifier (`verifyPlan`) with negative mutation tests covering every `VerifyError` variant.
  - Verified against a compositional typed LIR fuzzer and independent tagged-pointer reference interpreter (`src/lir/escape_arena_fuzz_test.zig`, 500 random multi-procedure programs checking exact semantic equivalence, zero UAF, zero RC/mutating ops on stack/arena, zero interior heap leaks, and zero caller-arena heap leaks).
- [x] **1A.4 Mechanized Lean 4 Soundness Model (`models/arena/`, pre-Stage 1B)**
  - Built standalone Lean 4 (`v4.36.0`) mechanized proof package under `models/arena/` with `tools/optable.zig` auto-extracting all **535 real `LowLevel` ops** from `src/base/LowLevel.zig` into `OpTable.lean` (418 scalar-target arena-compatible, 416 pointer-target arena-compatible, 117 strictly heap-requiring).
  - Proved **zero-`sorry`, zero-`native_decide`, zero-custom-axiom** kernel-checked theorems across `OpAudit.lean` (13 exhaustive `decide` audits over all 535 extracted ops) and `Theorems.lean` (escape semilattice laws, `ScopedArena` fast-path and `alignment - slab_alignment` exact slow-path padding arithmetic, small-step operational preservation of S1-S5 invariants including caller-arena return survival and unique stack-slot reuse, and single/multi-step value-preserving simulation against all-heap execution), automated via `models/arena/run.sh check`.

### Track B (Post-Rebase on `formal-native-compiler`)

- [x] **1B.1 Explicit LIR Arena Region & Stack-Box Representation + Post-ARC Lowering, Callee Specialization, RC Elision, and Independent Certifier (`src/lir/LIR.zig`, `src/lir/LirStore.zig`, `src/lir/lir_image.zig`, `src/lir/arena_lower.zig`, `src/lir/arena_lower_fuzz_test.zig`, `src/lir/checked_pipeline.zig`)**
  - Added explicit LIR statements `arena_enter` / `arena_exit` (`ArenaExitMode`), `AllocStorage` on allocation sites (`LowLevelExtra.alloc_storage`, `CFStmt.assign_list.storage`), `CallExtra.pass_arena`, `OriginKind.arena_lower`, and `LirStore.proc_arena_info` (`ProcArenaInfo`) with `LirImage` v90 serialization while preserving `@sizeOf(CFStmt) == 32`, `@alignOf(CFStmt) == 4`, and `@sizeOf(LirProcSpec) == 256`.
  - Implemented post-ARC `ArenaLower.run` (`src/lir/arena_lower.zig`): exact post-ARC interprocedural escape/taint/storage-class analysis, pure caller-arena callee specialization (`make_tree` -> `make_tree__arena` with `takes_caller_arena = true`, `join_points`, and derived `code_key`), explicit LIFO `arena_enter` / `arena_exit` scope placement (including `.reset_retaining_first_slab` on loop backedges and `.deinit` before all terminals), storage stamping (`.stack_frame` / `.scoped_arena`), cumulative `stack_probe` accounting, and RC statement elision on proven pure-promoted components, wired into `CheckedPipeline` after `comptime_value_guards` behind `TargetConfig.enable_scoped_arenas: bool = false` until Stage 1B.2.
  - Implemented genuinely independent structural certifier `ArenaLower.verifyLowered` (zero shared analysis helpers with `run`, independently re-deriving CFG, LIFO mark stacks, ABI agreement, `join_points` consistency, interprocedural summaries, undirected S1/S3/S4 components, and exact backward-liveness + forward-reachability S2 use-after-reset / stack-slot cycle-reentry checks).
  - Hardened across **two independent adversarial reviews** (closing all 6 P0 + 6 P1 + 5 P2 first-round findings and all 2 P0 + 1 P1 + 3 P2 second-round findings, culminating in explicit `APPROVE`); verified with **824/824 LIR tests (`0 leaks`)**, flagship end-to-end `binary_trees` (0 heap allocs, 0 RC ops, O(1) peak slab bytes across 4x..40x iterations), **300-seed compositional typed LIR differential fuzzer** running real `Arc.insert` (+ Debug `ArcCertify`) + real `ScopedArena` leak-checking VM, nested/paired loop `.stack_frame` + dual-caller inner-loop `takes_caller_arena` + ZST box regression tests, and adversarial negative certifier suites, plus `run-test-zig-module-backend` and `run-check-unreachable-rationale`.
- [x] **1B.2 Mechanical Backend Lowering (`src/builtins/dev_wrappers.zig`, `src/builtins/builtin_registry.zig`, `src/lir/checked_pipeline.zig`, `src/cli/lowering_policy.zig`, `src/backend/native/LirToMach.zig`, `src/backend/dev/LirCodeGen.zig`, `src/backend/llvm/MonoLlvmCodeGen.zig`, `src/backend/wasm/WasmCodeGen.zig`, `src/eval/interpreter.zig`, `src/eval/inspected.zig`)**
  - Registered 6 freestanding `ScopedArena` C-ABI runtime wrappers (`roc_builtins_scoped_arena_{alloc,reset,reset_retaining_first_slab,deinit,list_with_capacity,str_with_capacity}`) via `in_process_host.ops()`, and wired `enable_scoped_arenas` into `LirPolicy` and `src/cli/lowering_policy.zig` (`optimizeLirForOpt(opt)`).
  - Mechanically lowered `.stack_frame`, `.scoped_arena`, `arena_enter`, `arena_exit`, and `pass_arena` / `takes_caller_arena` across all 4 backends (Native `LirToMach` with overflow-safe inline bump-pointer fast path and inline `.reset`/`.deinit` fast paths, Dev `LirCodeGen` with `isPureScalarNativePipelineEligible` enabled for arena ops, LLVM `MonoLlvmCodeGen` for 64-bit and wasm32 including tail drivers and cold word-triple shims, Wasm `WasmCodeGen` including split mode and persistent stack memory) plus the LIR interpreter (with LIFO `active_owned_arenas` crash-unwind cleanup and O(1) per-statement `.stack_frame` box slot reuse), with zero backend RC reasoning.
  - Hardened across independent adversarial review + re-review (closing 1 P0 erased-callable `longjmp` UAF/leak, 3 P1s across Wasm list alignment, interpreter loop `.stack_frame` O(1) reuse, and per-`CFStmtId` stack box slots in Native/Dev, plus 2 P2s, achieving explicit `APPROVE`); verified across `builtins`, `lir`, `backend` (662 tests, dual-ISA AArch64+x86-64, live Dev + Native-opt JIT, live Wasm Bytebox), `backend-llvm` (39 tests, 64-bit + wasm32), `eval` (end-to-end real Roc program matching across Interpreter, Dev, Wasm, and LLVM with zero leaks), and `trmc-lir` (direct + erased-callable crash unwind and 20,000-iteration O(1) loop `.stack_frame` box reuse).
- [x] **1B.3 Verify & Benchmark (`ReleaseFast`)**
  - Fixed 3 MiniCI issues (`src/lir/arena_lower.zig` `u64` -> `usize` casts for `wasm32-freestanding` playground and dead `base` import, `src/eval/inspected.zig` explicit error set for `tidy`, and 7 `@fromBackingInt(0)` lints in `src/lir/loop_interchange.zig` and `src/lir/arena_lower_fuzz_test.zig`; committed as `7f9996bbe5`).
  - Verified full MiniCI across all 89 runnable test/check phases (`run-check-test-wiring` through `run-test-strategy-differential`, plus `run-check-zig-format`, `run-check-git-lints`, `run-check-type-checker-patterns`, `run-check-enum-from-int-zero`, `run-check-postcheck-architecture`, `run-check-panic`, `run-check-unreachable-rationale`, `run-check-cli-global-stdio`): **89 passed, 0 failed, 0 crashed** (only pre-existing uncommitted local diffs in `loop_vectorize*.zig`, `escape_arena_fuzz_test.zig`, and deleted `tools/bench_c/` files failed the 4 worktree-wide source lints).
  - Built and verified `Roc compiler version release-fast-7f9996bb` and ran the 16-workload head-to-head harness (`tools/bench_c/bench_c.py --opts native,speed`, rev 2, net of process start, `2026-12-04 00:49 ET`, logged to `docs/superpowers/plans/bench_c_log.md`): **16/16 Agree**, net geomean `--opt=native` **1.34x vs. C-idio** / **2.70x vs. C-tuned** (`dec_finance` `0.47x`/`0.52x`, `json_parse_100k` `0.88x`/`0.80x`, `dict_800k` `0.86x`, `sort_2m` `0.86x`, `collatz_400k` `1.00x`/`1.00x`).
  - **Root-cause benchmark diagnosis (`binary_trees` `105.84 ms`, `3.54x` vs. C-idio / `11.62x` vs. C-tuned):** Disassembly + symbol inspection of all 16 binaries revealed `ArenaLower` promoted 0/16 benchmarks because (1) TRMC rewrites recursive ADT constructors (`make_tree`) into `ptr_alloca` + `box_alloc_zeroed` + `ptr_cast` + `ptr_store` + `ptr_load`, which `ArenaLower` currently rejects, and (2) ARC emits explicit `incref`/`decref` on unboxed children inside read-only traversals (`check_tree`), tainting its parameter unless `ArenaLower` also specializes read-only borrowed callees with RC elision.
- [x] **1B.4 Unlock Real-World ADT/Tree Promotion in `ArenaLower` (TRMC Pointer Ops + Immortal `.static_data` + Read-Only Callee RC-Elision Specialization)**
  - Extended `ArenaLower.run` and the genuinely independent `ArenaLower.verifyLowered` certifier (`src/lir/arena_lower.zig`) to soundly handle TRMC pointer ops (`ptr_alloca`, `ptr_cast`, `ptr_store`, `ptr_load`) with exact bidirectional pointer-alias edges, raw `.ptr` escape/param-mutation guards, pointer-vs-non-pointer `ptr_cast` rejection, immortal `.static_data` literals (`Tree.Leaf`), returning-loop caller-arena builders with ancestor `loop_forbids_reset` + undirected component demotion, and unified `VariantKey{ .proc, .takes_caller_arena, .arena_param_mask }` read-only RC-elided callee specialization (`check_tree` -> `check_tree__arena_read`).
  - Hardened across an independent adversarial review + re-review (closing 1 P0 pointer/non-pointer `ptr_cast` gap, 2 P1s in OOM `loop_members`/`loops` ownership and `verifyLowered` `>64` params summary, and 2 P2s, achieving explicit `APPROVE`); verified with `run-test-zig-module-lir` (TRMC returning-loop builder, multi-param mixed `(arena, heap)` / `(arena, arena)` VM differential test with 0 leaks, and 6 adversarial negative certifier cases), `run-test-zig-module-backend`, `run-test-zig-trmc-lir`, and `run-test-zig-module-eval` (end-to-end real Roc TRMC `binary_trees` passing across Interpreter, Dev, Wasm, and LLVM with zero leaks); committed as `8cb5fea21b`.
  - Built and verified `Roc compiler version release-fast-8cb5fea2` and ran the 16-workload head-to-head harness (`tools/bench_c/bench_c.py --opts native,speed`, rev 2, net of process start, `2026-12-04 08:39 ET`, logged to `docs/superpowers/plans/bench_c_log.md`): **`binary_trees` dropped from `105.84 ms` to `17.94 ms` (`5.90x` speedup)**, now **beating idiomatic C (`30.62 ms`) by `1.71x` (`0.59x` Roc/C-idio)** and closing to `1.90x` vs. hand-tuned arena C (`9.44 ms`). Whole-suite net geomean improved from **1.34x -> 1.18x vs. C-idio** and **2.70x -> 2.40x vs. C-tuned** (**16/16 Agree**; 5 workloads beat idiomatic C and 1 ties).

---

## Stage 2: Exact Post-`RangeProve` Auto-Vectorization

**Target Compile-Time Cost:** `~2–5%` post-check (`O(1)` rejection on non-matching procedures via explicit `ProcShapes`).
**Target Runtime Impact:** `2x–8x` on contiguous numeric, array, string-scan, hash, and crypto loops.

### Track A (Conflict-Free: Can Build Analysis & Planner Now)

- [x] **2A.1 Formal Z3 Vectorization Proof Suite (`tools/verify_lir/verify_vectorize.py`)**
  - Proved **198 `unsat` array-memory theorems** (`V1`–`V5`) + **10/10 `sat` mutation self-checks** (`M1`–`M10`) in ~15s covering:
    - `V1`: 64-bit unsigned trip-count guard (`start < end`), overflow-free `vec_end = end - ((end - start) % W)` partition, and non-wrapping `iv * elem_bytes` byte-offset addressing (`M1` catches naive `i + W <= end` wrap).
    - `V2`: Genuine Z3 `Array` memory proofs for contiguous stride-1 binary and unary elementwise maps (`8x16`, `16x8`, `32x4`, `64x2`, separate and same-index in-place; `M2` catches cross-index dependence, `M9` catches signed `simd_abs_wrap` misapplied to unsigned `u8`).
    - `V3`: Commutative-monoid horizontal reductions (`add_wrap`, `xor`, `or`, `and`, `umin`, `umax`, `smin`, `smax`) with exact identities and arbitrary initial accumulators (`M3` catches non-associative subtraction, `M4` catches wrong `0` AND identity).
    - `V4`: Checked integer overflow flags, guarded-store/trap equivalence (`uadd`, `usub`, `sadd`, `ssub`), and unsigned checked addition reduction equivalence (`M5`/`M6` catch missing check and store-before-check; `M10` catches signed checked `i8` reduction silently missing overflow).
    - `V5`: Genuine IEEE-754 `f32x4` and `f64x2` (`RNE`) packed 128-bit bitvector array-memory equivalence (`add`, `sub`, `mul`, `div`, `sqrt`, `broadcast_mul_add`, `broadcast_fma`; `M7` catches float horizontal reduction reassociation, `M8` catches FMA vs unfused `mul+add`).
- [x] **2A.2 Exact Counted-Loop Vectorizer Planner, Independent Certifier, and 128-bit SIMD Rewriter (`src/lir/loop_vectorize.zig`, `src/lir/loop_vectorize_fuzz_test.zig`)**
  - Implemented exact post-`RangeProve` counted-loop recognizer with full-CFG kill-aware dominance (supporting `switch_stmt` guards like `LoopAppendPromote` and 2D nested inner loops while killing outer-loop backedge redefinitions), strict execution-order def-before-use, exit-region liveness checks, non-aliasing, strict IEEE-754 float-reduction rejection, signed checked-reduction rejection, and cross-backend SIMD op/width gating (`LLVM` + `Dev` + `Wasm` + `ARC`).
  - Implemented genuinely independent structural certifier (`verifyPlan`) using iterative bitset dominator fixpoint + full 27-field candidate re-derivation and equality checking, plus linear ARC-clean 128-bit SIMD rewriter (`rewritePlan`) maintaining `proc.frame_locals` and leaving the original scalar loop verbatim as the `< W` epilogue.
  - Hardened across **two independent adversarial reviews** (closing 15 P0s + 1 latent P1); verified with **771/771 LIR tests** (`0 leaks`), a **500-seed compositional typed LIR differential fuzzer** running bit-exact scalar vs. 128-bit SIMD oracle + real `Arc.insert` + debug `ArcCertify` on every rewritten loop, and explicit regression tests for every adversarial P0/P1 exploit.

### Track B (Post-Rebase on `formal-native-compiler`)

- [x] **2B.1a Wire `LoopInterchange -> LoopVectorize` Post-ARC + In-Place 128-bit Stores + Guarded Checked-Add 4x NEON Reductions (`6535ef876e`, `ba222ad083`, `c40ba12159`)**
  - Added `LowLevel.simd_store_16_in_place_unchecked` (`elem_size` in `{1, 2, 4, 8}`, zero COW branch) across all 5 backends (Native `LirToMach`, Dev `LirCodeGen` + lifted `elem_size == 8` load assert, LLVM `MonoLlvmCodeGen`, Wasm `WasmCodeGen` SIMD128 `v128.store align=0` + V1 `emitMemCopy` + `u64x2` `gt_lanes`/`gte_lanes`, and LIR Interpreter).
  - Wired `LoopInterchange -> LoopVectorize` (with Debug `verifyPlan`) post-ARC immediately after `PureGvnLicm.runPostArcScalarPipelineParallel` (`src/lir/checked_pipeline.zig`, `src/cli/lowering_policy.zig`), unlocking unique-unswitched `list_set_in_place_unsafe` loops, Galois-dual length dataflow (`PlanProc.provesMustHaveLen` vs `VerifyProc.certifiesMustHaveLen`), `.i128_literal` integer step constants, and guarded unsigned `checked_add` reductions with horizontal-fold carry replay.
  - Eliminated NEON hot-loop bottlenecks via exact per-op `vbinop` `early_clobber_defs` (`MachIR.zig`), RHS-based unsigned carry checks (`simd_gt_lanes(rhs, next)`), 4x/2x multi-accumulator reduction unrolling with balanced carry-tree OR and post-loop tree combine (`loop_vectorize.zig`), and exact modular `vload128`/`vstore128` base+offset folding (`MachOpt.zig`).
  - Hardened across two independent adversarial reviews (`APPROVE`, zero remaining findings) and verified across `lir` (831/831), `backend`, `backend-llvm`, `eval` (`list_sum_200m` exact `--opt=native` pipeline test), and `trmc-lir`.
  - Built and verified `Roc compiler version release-fast-c40ba121` and benchmarked via `bench_c.py --opts native,speed` (`2026-12-04 13:21 ET`, logged to `docs/superpowers/plans/bench_c_log.md`): **`list_sum_200m` improved from `24.52 ms` (`1.88x` C-idio) to `18.99 ms` (`1.43x` C-idio, `2.6x` faster than LLVM `--opt=speed` at `49.49 ms`)**, bringing the 16-workload net geomean to a new best of **`1.17x` vs. C-idio** (`2.37x` vs. C-tuned) with **16/16 Agree**.
- [x] **2B.1b Float SIMD (`f32x4` & `f64x2`) Across All Backends + `float_elemwise_map` + Late Vector Base+Offset Folding (`2561bdf14c`)**
  - Added compiler-internal 128-bit IEEE-754 float SIMD layouts (`layout.Vector.{f32x4, f64x2}`, `layout.Idx.{f32x4 = 25, f64x2 = 26}`, `num_primitives = 27`, `FORMAT_VERSION = 91`) and 7 float SIMD `LowLevel` ops (`simd_fadd`, `simd_fsub`, `simd_fmul`, `simd_fdiv`, `simd_fneg`, `simd_fabs`, `simd_fsqrt`) across `builtins/simd.zig`, `LowLevel.zig`, `lir` (`packed_data.zig` NaN canonicalization, `range_prove.zig`), `postcheck`, Interpreter, Native (`MachIR`/`SimdEmit`/`LirToMach`/`EmitPipeline` AArch64 NEON + x86-64 SSE2/AVX2), Dev (`LirCodeGen` with shared FP/vector register-pool spilling under Windows x64 6-XMM pressure), LLVM (`MonoLlvmCodeGen`/`ValuePlan`), and Wasm (`WasmLayout`/`WasmModule`/`WasmCodeGen` SIMD128 + Wasm 1.0 scalar-emulated + `abi/call.zig` `RegClass.float`).
  - Unlocked `float_elemwise_map` (`f32x4`/`f64x2`, including `num_negate`/`num_abs`/`num_sqrt` + `num_float_add`/`sub`/`mul`/`num_div_by`, keeping float reductions strictly scalar) in `src/lir/loop_vectorize.zig` with compositional differential fuzzer coverage in `src/lir/loop_vectorize_fuzz_test.zig` and end-to-end real Roc `F64`/`F32` map tests across Interpreter, Dev, Wasm, and LLVM.
  - Added late `foldVectorBaseOffsets` right after post-LICM `eliminateAddShlCse` in `src/backend/native/MachOpt.zig`; verified via `otool -tV` that `list_sum_200m`'s 4x-unrolled NEON loop now emits 20 instructions total for 8 `U64` elements with full overflow checks and all 4 loads folded into `[x1]`, `[x1, #0x10]`, `[x1, #0x20]`, `[x1, #0x30]`.
  - Passed independent adversarial review (`APPROVE`, after fixing a Windows x64 6-XMM register-pool spill bug in `dev/LirCodeGen.zig` and pinning it with a regression test) and all 7 test suites + lints (`builtins`, `layout`, `lir`, `backend`, `backend-llvm`, `eval`, `trmc-lir`).
  - Built and verified `Roc compiler version release-fast-2561bdf1` and benchmarked via `bench_c.py --opts native,speed` (`2026-12-04 16:17 ET`, logged to `docs/superpowers/plans/bench_c_log.md`): **`list_sum_200m` improved to `18.28 ms` (`1.41x` C-idio, `1.40x` C-tuned, `2.58x` faster than LLVM `--opt=speed`)**; 16-workload net geomean **`1.17x` vs. C-idio** (`2.36x` vs. C-tuned) with **16/16 Agree** (`0 DIFF`) and fast native builds (`38–94 ms` on 14/16 workloads).
- [x] **2B.1c Affine `base + iv` Indexing (`LoopInterchange -> LoopVectorize` Handoff), Simultaneous Nested-Loop `RangeProve` Invariants, and Multi-Affine `MachOpt` Bounds Hoisting (`db74f99027`)**
  - Extended `src/lir/range_prove.zig` to admit newly exposed nested-loop list-length candidates during assumption rounds (`live_pending == true`) and resolve them together by simultaneous induction, unlocking outer+inner loop invariants.
  - Fixed a latent post-ARC `PureGvnLicm` bug in `src/lir/pure_gvn_licm.zig` via `rebuildProcJoinPoints` whenever `total_rewrites > 0`, keeping `LirProcSpec.join_points` in exact lockstep with `CFStmt.join.body` (verified by `ArenaLower.verifyLowered` on `nbody_f64`).
  - Extended `src/lir/loop_vectorize.zig` with affine `row_base + iv` indexing (`.affine_index` body op, `base_local` on loads/stores, same-base self-aliasing check, expanded `isLengthPreservingListOp`, independent `PlanProc` and `VerifyProc` dominating `<`/`<=`/`>`/`>=`/`==` comparison + linear `base + limit <= len` and 2D product `outer_iv * limit + limit <= outer_lim * limit <= len` bounds provers, with self-referential `x = x + y` / `x = x * y` rejection pinned by tests).
  - Added exhaustive `Inst.writesMemory()` in `src/backend/native/MachIR.zig` and updated `src/backend/native/MachOpt.zig` for store-free/call-free stack-slot LICM (plus `vstore128` escape tracking) and multi-affine `hoistLoopBoundsChecks` (`max_affine_specs = 8` with per-iteration def-dominance checks), eliminating both `row_a + k` and `row_b + k` overflow/bounds checks and stack reloads inside `matmul_f64`'s `k` loop and unlocking 2x unrolling.
  - Passed independent adversarial review + re-audit (`APPROVE`, fixing 1 CRITICAL, 1 HIGH, 1 MEDIUM, and 1 LOW finding) and all 7 test suites + lints (`builtins`, `layout`, `lir`, `backend`, `backend-llvm`, `eval` real-Roc 2D affine F64 `i-k-j` matmul across Interpreter/Dev/Wasm/LLVM, `trmc-lir`).
  - Built and verified `Roc compiler version release-fast-db74f990` and benchmarked via `bench_c.py --opts native,speed` (`2026-12-04 17:57 ET`, logged to `docs/superpowers/plans/bench_c_log.md`): **`matmul_f64` dropped from `69.93 ms` (`1.78x` C-idio / `4.62x` C-tuned) to `50.07 ms` (`1.31x` C-idio / `3.40x` C-tuned, `1.40x` speedup, and `1.50x` faster than LLVM `--opt=speed`)**; `closure_pipe` also improved from `27.99 ms` (`1.92x`) to `25.06 ms` (`1.78x`). Whole-suite 16-workload net geomean reached a new campaign best of **`1.14x` vs. C-idio** (`2.32x` vs. C-tuned) with **16/16 Agree** (`0 DIFF`).

---

## Stage 3: Perfect-Nest Loop Interchange & Register Blocking

**Target Compile-Time Cost:** `< 1%` post-check (only triggers on perfectly nested 2–3 deep pure scalar counted loops).
**Target Runtime Impact:** `2x–6x` on 2D/3D numeric kernels (`matmul_f64`, stencils, image filters).

### Track A / B

- [x] **3.1 Exact 2–3 Level Perfect-Nest Interchange (`src/lir/loop_interchange.zig`, `src/lir/loop_interchange_fuzz_test.zig`, `tools/verify_lir/verify_interchange.py`)**
  - Proved **102 `unsat` Z3 theorems** (`I0`–`I4`) + **9/9 `sat` mutation self-checks** (`M1`–`M9`) covering O(1) zero-trip guard equivalence, universal 64-bit modular 2D affine injectivity, distinct-cell 2D map & transpose array-memory equivalence (`u8`/`u32`/`u64` + IEEE-754 `f32`/`f64` + arbitrary uninterpreted pure functions), per-outer-slice accumulation `(j, k) -> (k, j)` exact non-reassociating IEEE-754 bit-pattern preservation for 3-level matmul, and 2D associative+commutative integer reductions (including simultaneous slice-store + reduction multi-carry nests).
  - Implemented exact 2–3 level perfect-nest recognizer (`analyzeProc`), genuinely independent iterative-bitset-dominator structural certifier (`verifyPlan`), and linear ARC-clean single-parent-tree rewriter (`rewritePlan`) with strict `proven_no_wrap` store injectivity, signed `add nsw` reduction rejection, and deterministic locality profitability scoring.
  - Hardened across **two independent adversarial reviews** (closing 8 P0s, 3 P1s, and 4 P2s); verified with **100% passing LIR tests (`0 leaks`)**, a **300-seed compositional typed LIR differential fuzzer** (random depth 1–3 pure DAGs + multi-carry nests + strict IEEE-754 `f32`/`f64` + real `Arc.insert` + debug `ArcCertify`), 3-level `f64` matmul `(i, j, k) -> (i, k, j)`, and end-to-end `LoopInterchange -> LoopVectorize` 128-bit SIMD synergy.

---

## Stage 4: Closed-World Internal ABI Beyond C (`~0%` Compile-Time Cost)

**All Stage 4 work is Track B (Post-Rebase on `formal-native-compiler`, touching `InternalAbi.zig`, `LirToMach.zig`, `EmitPipeline.zig`, `RegAlloc.zig`, `LirCodeGen.zig`).**

- [ ] **4.1 `preserve_most` Cold/Slow-Path Calling Convention**
  - Mark slow-path runtime/RC/grow helpers (`list_append` grow stub, `roc_alloc`, `box_drop_queued`, cold `decref` slow paths, arena slab-grow) as `preserve_most` so cold calls inside hot loops impose **zero** register clobbers on the hot path.
- [ ] **4.2 Direct FPR / `vec128` Argument & Return Passing in `roc_internal`**
  - Pass and return `f32`, `f64`, and `vec128` directly in FPR/SIMD registers (`D0..D7` / `XMM0..XMM7`) on internal `.roc` calls instead of bitcasting through GPRs.
- [ ] **4.3 Multi-Register Returns & Shadow-Space-Free Internal ABI on x86-64 / Windows amd64**
  - Lift x86-64 internal register returns from 16B to 24B–32B (`RAX, RDX, RCX, R8`), matching AArch64's zero-`sret` `RocStr`/`RocList` returns.
  - On Windows amd64 internal `.roc` calls: 7–8 GPR args + 6+ XMM args, **0 bytes shadow space**, and 24B–32B register returns (keeping Win64 C ABI strictly at C/builtin/host/exported boundaries).
- [ ] **4.4 Unpacked `Try` / Tag-Union Returns & Scalarized Mixed-Class Struct Passing**
  - Return `Try(T, E)` payload words in `R0..R2` and discriminant in a dedicated register (zero stack packing / `sret` for `Try(Str, E)` / `Try(List, E)`).
  - Pass small-to-medium structs unpacked directly across GPRs + FPRs.
- [ ] **4.5 Pinned Scoped-Arena Pointer Integration**
  - Keep active scoped-arena state accessible with minimal register pressure alongside pinned `roc_ops` (`X20`/`R12`).

---

## Stage 5: Head-to-Head C Benchmark Suite & Final Verification Gate

- [x] **5.1 Fair Head-to-Head C Benchmark Harness (`tools/bench_c/`)**
  - Built 16-workload head-to-head harness (`tools/bench_c/bench_c.py`, `c_idiomatic/` compiled `-O3`, `c_tuned/` compiled `-O3 -march=native -flto`, plus standalone libc `malloc`/`free` Roc host `tools/bench_c/roc_platform/`) with strict `ReleaseFast` gate, process spawn floor calibration, exact stdout verification (`16/16 YES`), and plain Markdown logging (`docs/superpowers/plans/bench_c_log.md`).
  - Recorded initial `main` LLVM (`--opt=speed`, `release-fast-2d4cb192`) baseline on Apple Silicon (`2026-12-03 11:09 ET`): `1.27x` geomean vs. Idiomatic C and `1.66x` geomean vs. Hand-Tuned C (top gaps: `binary_trees` `4.51x`, `bytecode_vm` `4.23x`, `aoc_parse_160k` `3.37x`, `json_to_str_50k` `2.02x`, `matmul_f64` `1.99x`). Re-run with `--opt=native` after rebasing onto `formal-native-compiler`.
- [ ] **5.2 Full Certification Gate**
  - 100% Z3 `unsat` across all proof suites (`verify_arena`, `verify_lir`, `verify_peepholes`, `verify_wasm`, `verify_vectorize`).
  - Debug certifiers (`arc_certify`, `escape_arena.verifyPlan`, `RegAllocCertify`, `WasmCertify`) 100% green.
  - Full `zig build minici` 100% green (`0 failed, 0 crashed`).
  - Verified `ReleaseFast` compile-time budget (`<= +8%` post-check vs pre-campaign baseline; still `>= 2x` faster than LLVM).

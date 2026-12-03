#!/usr/bin/env python3
"""
Non-vacuous Z3 verification for Stage 1 (Scoped Static Arena & Stack Promotion).

Unlike axiom-only encodings, every theorem here is paired with explicit mutation
self-checks (`must_find_counterexample`): if a safety guard is weakened or omitted
(matching concrete bugs C1, C2, C3, C5, C6, C7, C8 found during adversarial review),
Z3 MUST produce a concrete `sat` counterexample.

Part 1: Exact bitvector verification of `src/builtins/scoped_arena.zig` for both
        32-bit (Wasm32) and 64-bit (native) `usize`.
Part 2: Symbolic operational-semantics verification of `src/lir/escape_arena.zig`
        covering escape propagation, `ptr_store`, `frame_call`, bidirectional
        `heap_tainted` storage-class isolation, loop backedge + exit liveness,
        and caller-arena callee purity.

Run:
    python3 tools/verify_arena/verify_arena.py
"""

import sys
from z3 import (
    And,
    BitVec,
    BitVecVal,
    Bool,
    BoolVal,
    Implies,
    Int,
    If,
    Not,
    Or,
    Solver,
    UGE,
    UGT,
    ULE,
    ULT,
    ZeroExt,
    sat,
    unsat,
)


def prove(name: str, formula) -> None:
    """Assert `formula` is valid (negation is `unsat`)."""
    s = Solver()
    s.add(Not(formula))
    res = s.check()
    if res != unsat:
        print(f"FAIL [{name}]: expected unsat, got {res}")
        if res == sat:
            print("  counterexample:", s.model())
        sys.exit(1)
    print(f"PASS [PROVEN] {name}")


def expect_mutant_caught(name: str, formula) -> None:
    """Assert a mutated (broken) rule is genuinely refuted (`Not(formula)` is `sat`)."""
    s = Solver()
    s.add(Not(formula))
    res = s.check()
    if res != sat:
        print(f"FAIL [MUTANT NOT CAUGHT: {name}]: expected sat counterexample, got {res}")
        sys.exit(1)
    print(f"PASS [MUTANT CAUGHT] {name}")


def bv_sat_add(a, b, bits: int):
    """Exact bitvector model of Zig's `a +| b`."""
    max_val = BitVecVal((1 << bits) - 1, bits)
    s = a + b
    return If(ULT(s, a), max_val, s)


def bv_is_pow2(x, bits: int):
    zero = BitVecVal(0, bits)
    one = BitVecVal(1, bits)
    return And(UGT(x, zero), (x & (x - one)) == zero)


# =============================================================================
# PART 1: Exact Bitvector Verification of `src/builtins/scoped_arena.zig`
# =============================================================================


def verify_scoped_arena_bitvectors(bits: int) -> None:
    """Prove fast-path and slow-path memory safety for `usize` of width `bits`."""
    tag = f"{bits}-bit"
    slab_align = BitVecVal(16, bits)
    # SlabHeader has 4 usize-sized fields: prev, total_bytes, alignment, _pad.
    # 4 * 4 = 16 bytes on 32-bit; 4 * 8 = 32 bytes on 64-bit.
    header_bytes = BitVecVal(4 * (bits // 8), bits)
    zero = BitVecVal(0, bits)
    one = BitVecVal(1, bits)

    # --- BV1: Fast-path allocation safety ---
    slab_start = BitVec(f"slab_start_{bits}", bits)
    cursor = BitVec(f"cursor_{bits}", bits)
    limit = BitVec(f"limit_{bits}", bits)
    size = BitVec(f"size_{bits}", bits)
    align = BitVec(f"align_{bits}", bits)

    mask = align - one
    aligned = bv_sat_add(cursor, mask, bits) & (~mask)

    valid_state = And(
        bv_is_pow2(align, bits),
        UGT(size, zero),
        ULE(slab_start, cursor),
        ULE(cursor, limit),
    )

    # Exact fast-path condition from `ScopedArena.alloc`:
    fast_guard = And(
        ULE(cursor, limit),
        UGE(aligned, cursor),
        ULE(aligned, limit),
        ULE(size, limit - aligned),
    )

    next_cursor = aligned + size
    fast_post = And(
        (aligned & mask) == zero,          # Properly aligned
        UGE(aligned, slab_start),          # Never before slab payload start
        ULE(aligned, limit),               # Aligned address within slab
        UGE(next_cursor, aligned),         # `aligned + size` does not wrap
        ULE(next_cursor, limit),           # Entire `[aligned, aligned + size)` fits in slab
        UGE(next_cursor, cursor),          # Monotonic cursor bump
    )
    prove(
        f"BV1 ({tag}): ScopedArena.alloc fast-path alignment, bounds, no-wrap, monotonicity",
        Implies(And(valid_state, fast_guard), fast_post),
    )

    # Mutant C1: omit `ULE(aligned, limit)` (the original bug in commit 2ee33eaea7).
    buggy_c1_guard = And(
        ULE(cursor, limit),
        UGE(aligned, cursor),
        ULE(size, limit - aligned),
    )
    expect_mutant_caught(
        f"Mutant C1 ({tag}): omitting `aligned <= limit` breaks fast-path bounds",
        Implies(And(valid_state, buggy_c1_guard), fast_post),
    )

    # --- BV2: Slow-path checkedMinSlab and payload placement ---
    base_addr = BitVec(f"base_addr_{bits}", bits)
    slab_bytes = BitVec(f"slab_bytes_{bits}", bits)

    max_pad = If(UGT(align, slab_align), align - slab_align, zero)
    # Exact checked addition in `ScopedArena.checkedMinSlab`:
    header_and_pad = header_bytes + max_pad
    no_ovf_1 = UGE(header_and_pad, header_bytes)
    min_slab = header_and_pad + size
    no_ovf_2 = UGE(min_slab, header_and_pad)
    checked_ok = And(no_ovf_1, no_ovf_2)

    # True mathematical sum in wider bitvector (bits + 2) cannot overflow:
    w = bits + 2
    math_sum = ZeroExt(2, header_bytes) + ZeroExt(2, max_pad) + ZeroExt(2, size)
    max_usize_wide = BitVecVal((1 << bits) - 1, w)

    prove(
        f"BV2a ({tag}): checkedMinSlab accepts iff true sum <= MAX_USIZE",
        Implies(
            And(bv_is_pow2(align, bits), UGT(size, zero)),
            checked_ok == ULE(math_sum, max_usize_wide),
        ),
    )

    # Mutant C2: saturating `+` with `min_slab < size` check (original bug).
    buggy_min_slab = bv_sat_add(bv_sat_add(header_bytes, max_pad, bits), size, bits)
    buggy_c2_accepts = Not(ULT(buggy_min_slab, size))
    expect_mutant_caught(
        f"Mutant C2 ({tag}): saturating `+|` with `min_slab < size` misses overflow",
        Implies(
            And(bv_is_pow2(align, bits), UGT(size, zero)),
            Implies(buggy_c2_accepts, ULE(math_sum, max_usize_wide)),
        ),
    )

    # Backing slab returned by `roc_ops.alloc(slab_alignment, slab_bytes)`:
    # aligned to 16 bytes, at least `min_slab` bytes, non-wrapping in address space.
    slab_end = base_addr + slab_bytes
    backing_valid = And(
        bv_is_pow2(align, bits),
        UGT(size, zero),
        checked_ok,
        (base_addr & (slab_align - one)) == zero,
        UGE(slab_bytes, min_slab),
        UGE(slab_end, base_addr),
    )

    payload_start = base_addr + header_bytes
    payload_addr = If(
        ULE(align, slab_align),
        payload_start,
        (payload_start + max_pad) & (~mask),
    )
    payload_end = payload_addr + size

    slow_post = And(
        UGE(payload_start, base_addr),                     # `base + header` no wrap
        UGE(payload_start + max_pad, payload_start),       # `payload_start + max_pad` no wrap
        UGE(payload_addr, payload_start),                  # Never overlaps SlabHeader
        (payload_addr & mask) == zero,                     # Exact requested alignment
        UGE(payload_end, payload_addr),                    # `payload_addr + size` no wrap
        ULE(payload_end, slab_end),                        # Fits inside allocated slab
    )
    prove(
        f"BV2b ({tag}): allocSlow placement is aligned, preserves SlabHeader, never wraps or overflows",
        Implies(backing_valid, slow_post),
    )

    # Mutant PadUnder: under-reserving `max_pad = align - 2 * slab_align` fails for align >= 32.
    bad_pad = If(UGT(align, BitVecVal(32, bits)), align - BitVecVal(32, bits), zero)
    bad_min = header_bytes + bad_pad + size
    bad_backing = And(
        bv_is_pow2(align, bits),
        UGT(align, BitVecVal(32, bits)),
        UGT(size, zero),
        UGE(header_bytes + bad_pad, header_bytes),
        UGE(bad_min, header_bytes + bad_pad),
        (base_addr & (slab_align - one)) == zero,
        slab_bytes == bad_min,
        UGE(base_addr + slab_bytes, base_addr),
    )
    bad_payload_addr = (payload_start + (align - slab_align)) & (~mask)
    expect_mutant_caught(
        f"Mutant PadUnder ({tag}): smaller max_pad causes payload_addr + size > slab_end",
        Implies(bad_backing, ULE(bad_payload_addr + size, base_addr + slab_bytes)),
    )


# =============================================================================
# PART 2: Symbolic Operational Model of `src/lir/escape_arena.zig`
# =============================================================================

# Storage classes
SC_HEAP = 0
SC_STACK = 1
SC_PROC_ARENA = 2
SC_LOOP_ARENA = 3


def verify_escape_arena_operational(
    *,
    drop_ptr_store: bool = False,
    drop_bidir_taint: bool = False,
    drop_loop_exit_liveness: bool = False,
    drop_frame_tail_call: bool = False,
    allow_mixed_caller_arena: bool = False,
):
    """
    Build a 4-node symbolic LIR program and verify our analysis rules against
    actual runtime reachability of bad states (UAF, RC-on-non-heap, storage
    disagreement, or caller-arena heap leak).

    Nodes 0..3 represent locals in a procedure (or caller/callee pair).
    Each boolean relation is universally quantified by Z3 across all possible
    CFGs/dataflow graphs of size 4!
    """
    N = 4

    # Symbolic program graph:
    # `flow[u][v]`: value flows from local u to local v (copy, struct/tag/box wrap,
    #               ptr_load/ptr_cast, join-param init, etc.)
    flow = [[Bool(f"flow_{u}_{v}") for v in range(N)] for u in range(N)]
    # `is_alloc[u]`: local u is defined by an arena-eligible flat-interior allocation
    is_alloc = [Bool(f"is_alloc_{u}") for u in range(N)]
    # `is_heap_source[u]`: local u originates from a heap source (param, external call, literal, non-flat alloc)
    is_heap_source = [Bool(f"is_heap_src_{u}") for u in range(N)]
    # `is_rc_op[u]`: local u is consumed by an RC/uniqueness/dealloc/retain builtin
    is_rc_op = [Bool(f"is_rc_op_{u}") for u in range(N)]
    # `is_ptr_store[u]`: local u is stored into external/out-pointer memory via `ptr_store`
    is_ptr_store = [Bool(f"is_ptr_store_{u}") for u in range(N)]
    # `is_ret[u]`: local u is returned by the procedure
    is_ret = [Bool(f"is_ret_{u}") for u in range(N)]
    # `is_frame_tail_arg[u]`: local u is passed as an argument to a frame-replacing tail call
    is_frame_tail_arg = [Bool(f"is_frame_tail_arg_{u}") for u in range(N)]
    # `in_loop[u]`: allocation u is inside loop L
    in_loop = [Bool(f"in_loop_{u}") for u in range(N)]
    # `live_backedge[u]`: local u is live across loop L's backedge (e.g. loop-carried join param)
    live_backedge = [Bool(f"live_backedge_{u}") for u in range(N)]
    # `live_exit[u]`: local u is live across an exit edge of loop L (e.g. used after loop)
    live_exit = [Bool(f"live_exit_{u}") for u in range(N)]

    # --- Ground-truth runtime reachability (`reach[a][v]`: alloc/source `a` can reach local `v`) ---
    # Transitive reflexive closure of `flow` (length <= N-1 is exact on N nodes).
    reach = [[BoolVal(u == v) for v in range(N)] for u in range(N)]
    for _ in range(N):
        nxt = []
        for u in range(N):
            row = []
            for v in range(N):
                step = Or(reach[u][v], *[And(reach[u][k], flow[k][v]) for k in range(N)])
                row.append(step)
            nxt.append(row)
        reach = nxt

    # --- Analysis pass equations (exact least fixpoint in N rounds, exact for N=4) ---
    lfp_ext = [
        Or(
            *(
                ([is_ptr_store[u]] if not drop_ptr_store else [])
                + ([is_frame_tail_arg[u]] if not drop_frame_tail_call else [])
            )
        )
        if (not drop_ptr_store or not drop_frame_tail_call)
        else BoolVal(False)
        for u in range(N)
    ]
    lfp_ret = [is_ret[u] for u in range(N)]
    lfp_loop = [
        live_backedge[u] if drop_loop_exit_liveness else Or(live_backedge[u], live_exit[u])
        for u in range(N)
    ]
    lfp_taint = [Or(is_heap_source[u], is_rc_op[u]) for u in range(N)]

    for _ in range(N):
        lfp_ext = [
            Or(lfp_ext[u], *[And(flow[u][v], lfp_ext[v]) for v in range(N)])
            for u in range(N)
        ]
        lfp_ret = [
            Or(lfp_ret[u], *[And(flow[u][v], lfp_ret[v]) for v in range(N)])
            for u in range(N)
        ]
        lfp_loop = [
            Or(lfp_loop[u], *[And(flow[u][v], lfp_loop[v]) for v in range(N)])
            for u in range(N)
        ]
        lfp_taint = [
            Or(
                lfp_taint[u],
                *[And(flow[k][u], lfp_taint[k]) for k in range(N)],
                *(
                    [And(flow[u][v], lfp_taint[v]) for v in range(N)]
                    if not drop_bidir_taint
                    else []
                ),
            )
            for u in range(N)
        ]

    # Placement decision for each allocation node `a` (mirroring `escape_arena.zig`):
    # - Inside a loop: ONLY eligible for `SC_LOOP_ARENA` (or loop-local stack slot)
    #   when NOT `lfp_loop[a]`, NOT `lfp_taint[a]`, NOT `lfp_ext[a]`, NOT `lfp_ret[a]`.
    #   Loop-escaping allocations NEVER fall back to `SC_PROC_ARENA` (stays `SC_HEAP`).
    # - Outside a loop (`Not(in_loop[a])`): eligible for `SC_STACK`/`SC_PROC_ARENA`
    #   when NOT `lfp_taint[a]`, NOT `lfp_ext[a]`, NOT `lfp_ret[a]`.
    placed_loop_arena = [
        And(is_alloc[a], in_loop[a], Not(lfp_taint[a]), Not(lfp_ext[a]), Not(lfp_ret[a]), Not(lfp_loop[a]))
        for a in range(N)
    ]
    placed_proc_local = [
        And(
            is_alloc[a],
            Not(in_loop[a]),
            Not(lfp_taint[a]),
            Not(lfp_ext[a]),
            Not(lfp_ret[a]),
        )
        for a in range(N)
    ]
    placed_non_heap = [Or(placed_loop_arena[a], placed_proc_local[a]) for a in range(N)]

    # Caller-arena callee eligibility:
    # A callee is caller-arena eligible iff:
    # - at least one local alloc reaches `is_ret`
    # - no local alloc reaching `is_ret` escapes externally or is heap-tainted
    # - AND (unless mutated) NO `is_heap_source` can reach `is_ret`!
    any_alloc_returns = Or(*[And(is_alloc[a], lfp_ret[a]) for a in range(N)])
    all_ret_allocs_clean = And(*[
        Implies(And(is_alloc[a], lfp_ret[a]), And(Not(lfp_ext[a]), Not(lfp_taint[a])))
        for a in range(N)
    ])
    no_heap_source_returns = And(*[
        Implies(is_heap_source[h], Not(lfp_ret[h])) for h in range(N)
    ])
    if allow_mixed_caller_arena:
        is_caller_arena_callee = And(any_alloc_returns, all_ret_allocs_clean)
    else:
        is_caller_arena_callee = And(any_alloc_returns, all_ret_allocs_clean, no_heap_source_returns)

    # --- Runtime Safety Properties (ground truth via `reach`) ---
    # OP1: No UAF at return, frame-replacing tail call, or external `ptr_store`
    op1 = And(*[
        Implies(
            And(placed_non_heap[a], reach[a][v]),
            And(Not(is_ret[v]), Not(is_ptr_store[v]), Not(is_frame_tail_arg[v])),
        )
        for a in range(N)
        for v in range(N)
    ])

    # OP2: No RC/uniqueness op on non-heap cell AND no storage-class disagreement
    # (no join node `v` can receive BOTH a non-heap alloc `a` and a heap source `h`).
    op2 = And(
        *[
            Implies(And(placed_non_heap[a], reach[a][v]), Not(is_rc_op[v]))
            for a in range(N)
            for v in range(N)
        ],
        *[
            Implies(
                And(placed_non_heap[a], is_heap_source[h], reach[a][v], reach[h][v]),
                BoolVal(False),
            )
            for a in range(N)
            for h in range(N)
            for v in range(N)
        ],
    )

    # OP3: No loop-arena UAF across backedge OR loop exit.
    op3 = And(*[
        Implies(
            And(placed_loop_arena[a], reach[a][v]),
            And(Not(live_backedge[v]), Not(live_exit[v])),
        )
        for a in range(N)
        for v in range(N)
    ])

    # OP4: Caller-arena purity: if a callee is caller-arena eligible, NO heap
    # source can reach any return local (otherwise the caller skips decref on a
    # heap-allocated branch and leaks it).
    op4 = Implies(
        is_caller_arena_callee,
        And(*[
            Implies(And(is_heap_source[h], is_ret[v]), Not(reach[h][v]))
            for h in range(N)
            for v in range(N)
        ]),
    )

    return op1, op2, op3, op4


def main() -> None:
    print("=== Part 1: Exact Bitvector Proofs of ScopedArena (32-bit & 64-bit) ===")
    verify_scoped_arena_bitvectors(32)
    verify_scoped_arena_bitvectors(64)

    print("\n=== Part 2: Symbolic Operational Proofs of EscapeArena + Mutation Checks ===")
    op1, op2, op3, op4 = verify_escape_arena_operational()
    prove("OP1: No UAF via return, ptr_store, or frame-replacing tail call", op1)
    prove("OP2: No RC-op on non-heap cell and no join storage-class disagreement", op2)
    prove("OP3: No loop-iter-arena UAF across backedge or loop exit", op3)
    prove("OP4: Caller-arena callee never leaks a mixed heap branch", op4)

    # Mandatory mutation self-checks proving OP1-OP4 are non-vacuous:
    m_c3_op1, _, _, _ = verify_escape_arena_operational(drop_ptr_store=True)
    expect_mutant_caught("Mutant C3: dropping ptr_store escape breaks OP1 (UAF)", m_c3_op1)

    _, m_c5_op2, _, _ = verify_escape_arena_operational(drop_bidir_taint=True)
    expect_mutant_caught(
        "Mutant C5: dropping backward heap_tainted propagation breaks OP2 (storage disagreement)",
        m_c5_op2,
    )

    _, _, m_c6_op3, _ = verify_escape_arena_operational(drop_loop_exit_liveness=True)
    expect_mutant_caught("Mutant C6: ignoring loop-exit liveness breaks OP3 (loop-exit UAF)", m_c6_op3)

    m_c7_op1, _, _, _ = verify_escape_arena_operational(drop_frame_tail_call=True)
    expect_mutant_caught("Mutant C7: ignoring frame-replacing tail call breaks OP1 (UAF)", m_c7_op1)

    _, _, _, m_c8_op4 = verify_escape_arena_operational(allow_mixed_caller_arena=True)
    expect_mutant_caught(
        "Mutant C8: allowing mixed heap+local branch in caller-arena callee breaks OP4 (leak)",
        m_c8_op4,
    )

    print("\nAll Stage 1 bitvector proofs, operational proofs, and mutation self-checks passed!")


if __name__ == "__main__":
    main()

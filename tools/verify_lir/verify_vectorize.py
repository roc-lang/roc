#!/usr/bin/env python3
"""
Stage 2A.1 Z3 lemma suite for exact counted-loop auto-vectorization
(`src/lir/loop_vectorize.zig`).

What this script establishes, and what it does not
--------------------------------------------------
Every check here is a lemma about bitvector arithmetic or about a small Z3
array model of list memory. The script never reads, parses, or runs the Zig
pass or the LIR it emits, so no bug in the planner, the certifier, or the
rewriter can make a check here fail. The correspondence between a lemma and
the code is by inspection only. The executable evidence about the pass itself
is `src/lir/loop_vectorize_fuzz_test.zig`.

Scope tags
----------
Each UNSAT obligation carries one of two tags, and the summary prints the two
counts separately:

  today   the element width, operation, and memory shape are ones
          `rewritePlan` can emit at this commit: loads of 8/16/32-bit
          integers, in-place stores of 8-bit integers, reductions
          add_wrap/xor/or/and, with a 128-bit main loop and scalar epilogue.
  future  anything else: 64-bit lanes, min/max, checked arithmetic (V4),
          floats (V5), a destination list distinct from the loaded list
          (V2_mem, V2_unary: the planner rejects every loop that loads from a
          list other than the one it stores to), and 16/32-bit stores.

How strong each family is
-------------------------
The summary also prints, per family, how many obligations `z3.simplify`
closes on its own, before any solver search. That number is measured on every
run, not claimed.

  V1  Trip count, entry guard, `vec_end = end - ((end - start) & (W - 1))`,
      and byte offsets. These need real bitvector reasoning and die under the
      guard mutations M1, M11, M12.
  V2  One 128-bit batch of an elementwise map, scalar store chain versus
      packed load / lane op / packed store. Both sides apply the *same Python
      lambda* to the same `Select` terms, so these hold for any lane function
      whatsoever: `V2_schema_uninterpreted_*` proves the schema with an
      uninterpreted function. They check the pack/unpack/store-chain memory
      model and nothing about any particular operation or about how a SIMD
      instruction behaves. Lane semantics of the backend's SIMD ops are
      assumed, not proved.
  V3  `V3_axioms_*` are textbook associativity/commutativity/identity facts.
      `V3_2batch_*` compares a scalar left fold with lane-parallel
      accumulation over exactly two batches, combining as
      `init op (l0 op l1 op ...)`, which is not the order the rewriter emits;
      see N3 for the emitted order and for arbitrarily many batches.
  V4  Checked-overflow lemmas for a transformation that is not implemented.
      `V4_guarded_*` constrains memory only when no lane overflows, so it does
      not rule out storing before the overflow check (see gap G1 below).
      `V4_unsigned_checked_add_reduction_equiv` is one 4-element, 2-lane
      instance, not a general theorem.
  V5  Float maps for a transformation that is not implemented; same schema
      as V2 and op-independent for the same reason.
  N1  In-place elementwise map, any number of batches: a loop invariant
      (`memory == closed-form spec up to iv`) with base case, vector step,
      scalar step, so main loop plus epilogue and the scalar loop reach the
      same final memory. The lane function is uninterpreted: any pure function
      of the loaded element and loop-invariant values.
  N2  Epilogue hand-off: at vector-loop exit `iv_vec == vec_end`, the epilogue
      has fewer than W iterations left, and it starts in bounds.
  N3  Reductions, any number of batches, combined exactly as the rewriter's
      exit block does, `((init op lane0) op lane1) ... op lane(W-1)`: base
      case (identity splat) and induction step over one batch from an
      arbitrary accumulator state.

Not modelled anywhere in this script: aliasing between lists, refcounts and
copy-on-write, loop termination, the structure of the LIR control-flow graph,
live-out values, and whether the planner's legality checks are sufficient.

SAT checks
----------
A "theorem mutation" rebuilds one of the UNSAT obligations above with a single
guard weakened and requires a counterexample; it shows that guard is load
bearing in that obligation. A "standalone" SAT check is an independent
satisfiable formula; it illustrates a hazard but says nothing about whether
any theorem here would notice it.

  M1   V1_step with the loop guard `i + W <= end` instead of `i < vec_end`
  M2   V2_inplace with the store index shifted by one (cross-index dependence)
  M3   V3_2batch with subtraction as the reduction operator
  M4   V3_2batch for AND with identity 0
  M5   V4_guarded with the vector overflow check removed
  M6   standalone; could not be converted, see G1
  M7   V3_2batch schema (at 2 lanes) with IEEE-754 f32 addition as the operator
  M8   V5 map whose vector side uses fused multiply-add
  M9   V2_unary where the scalar side is unsigned abs (identity) on u8
  M10  V4 checked-add reduction instance with signed overflow
  M11  V1_partition with mask W instead of W - 1
  M12  V1_partition without the entry guard
  M13  N1 vector step without the `iv < vec_end` loop guard
  M14  N1 vector step with the store index shifted by one
  M15  N2 exit hand-off without the lane-alignment invariant
  M16  N3 step with subtraction as the reduction operator
  M17  N3 base case for AND with identity 0

  G1   Documented gap. `V4_guarded_*` with the store made unconditional
       (store before the overflow check) is still UNSAT, because the theorem
       says nothing about memory when a lane overflows. M6 therefore remains a
       standalone formula and no theorem here excludes that bug.
"""

from __future__ import annotations

import argparse
import sys
import time
import z3

BV64 = z3.BitVecSort(64)
BV128 = z3.BitVecSort(128)

TODAY = "today"
FUTURE = "future"

# Element widths `rewritePlan` can load / store today (see `canEmitSimd*Now`).
LOAD_BITS_TODAY = (8, 16, 32)
STORE_BITS_TODAY = (8,)
REDUCTION_OPS_TODAY = ("add_wrap", "xor", "or", "and")
MAP_BINARY_OPS_TODAY_8BIT = ("add_wrap", "sub_wrap", "and", "or", "xor")

LANE_CONFIGS = [(8, 16), (16, 8), (32, 4), (64, 2)]


def scope_if(today: bool) -> str:
    return TODAY if today else FUTURE


class FamilyStats:
    def __init__(self) -> None:
        self.today = 0
        self.future = 0
        self.simplify_only = 0


class ProofRunner:
    def __init__(self, verbose: bool = False) -> None:
        self.verbose = verbose
        self.proved = 0
        self.proved_today = 0
        self.proved_future = 0
        self.simplify_only = 0
        self.families: dict[str, FamilyStats] = {}
        self.theorem_mutations_expected = 0
        self.theorem_mutations_caught = 0
        self.standalone_expected = 0
        self.standalone_caught = 0
        self.gaps_documented = 0
        self.failures: list[str] = []

    def _fail(self, msg: str) -> None:
        self.failures.append(msg)
        print(msg, file=sys.stderr)

    def check_unsat(
        self,
        name: str,
        formula: z3.BoolRef,
        family: str,
        scope: str,
        timeout_ms: int = 30000,
    ) -> None:
        """Prove an obligation: `formula` (the negated claim) must be unsatisfiable."""
        assert scope in (TODAY, FUTURE)
        closed_by_simplifier = z3.is_false(z3.simplify(formula))
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.unsat:
            self.proved += 1
            stats = self.families.setdefault(family, FamilyStats())
            if scope == TODAY:
                self.proved_today += 1
                stats.today += 1
            else:
                self.proved_future += 1
                stats.future += 1
            if closed_by_simplifier:
                self.simplify_only += 1
                stats.simplify_only += 1
            if self.verbose:
                note = " simplify-only" if closed_by_simplifier else ""
                print(f"  unsat [{scope:6}] {name}{note}")
        else:
            msg = f"FAIL [{name}]: expected unsat, got {res}"
            if res == z3.sat:
                msg += " (counterexample found)"
            self._fail(msg)

    def check_theorem_mutation(
        self,
        name: str,
        mutates: str,
        formula: z3.BoolRef,
        timeout_ms: int = 30000,
    ) -> None:
        """`formula` is the obligation `mutates` rebuilt with one guard weakened; it must be sat."""
        self.theorem_mutations_expected += 1
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.sat:
            self.theorem_mutations_caught += 1
            if self.verbose:
                print(f"  sat   [mutation of {mutates}] {name}")
        else:
            self._fail(f"FAIL [MUTATION {name} of {mutates}]: expected sat counterexample, got {res}")

    def check_standalone_sat(self, name: str, formula: z3.BoolRef, timeout_ms: int = 30000) -> None:
        """An independent satisfiable formula. Not a mutation of any theorem in this file."""
        self.standalone_expected += 1
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.sat:
            self.standalone_caught += 1
            if self.verbose:
                print(f"  sat   [standalone] {name}")
        else:
            self._fail(f"FAIL [STANDALONE {name}]: expected sat, got {res}")

    def check_documented_gap(self, name: str, mutates: str, formula: z3.BoolRef, timeout_ms: int = 30000) -> None:
        """A mutated theorem that is known to stay unsat: the theorem does not exclude this bug.

        If this ever turns sat the theorem was strengthened; convert the gap
        into a `check_theorem_mutation` and update the module docstring.
        """
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.unsat:
            self.gaps_documented += 1
            if self.verbose:
                print(f"  gap   [{mutates} does not exclude] {name}")
        else:
            self._fail(
                f"FAIL [GAP {name}]: {mutates} now rejects this mutation (got {res}); "
                "turn it into a theorem mutation and update the docstring"
            )


# ---------------------------------------------------------------------------
# Bitvector helpers & 128-bit memory pack/unpack
# ---------------------------------------------------------------------------

def bv64(v: int) -> z3.BitVecRef:
    return z3.BitVecVal(v, 64)


def bv_umin(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BitVecRef:
    return z3.If(z3.ULT(a, b), a, b)


def bv_umax(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BitVecRef:
    return z3.If(z3.UGT(a, b), a, b)


def bv_smin(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BitVecRef:
    return z3.If(a < b, a, b)


def bv_smax(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BitVecRef:
    return z3.If(a > b, a, b)


def bv_signed_abs_wrap(x: z3.BitVecRef) -> z3.BitVecRef:
    zero = z3.BitVecVal(0, x.size())
    return z3.If(x < zero, -x, x)


def load_vec128(mem: z3.ArrayRef, base: z3.BitVecRef, bits: int, lanes: int) -> z3.BitVecRef:
    """Pack `lanes` contiguous elements starting at `base` into a 128-bit little-endian vector."""
    # Lane `lanes-1` in MSB, lane `0` in LSB.
    parts = [z3.Select(mem, base + z3.BitVecVal(lanes - 1 - k, 64)) for k in range(lanes)]
    return z3.Concat(*parts)


def get_lane(vec: z3.BitVecRef, k: int, bits: int) -> z3.BitVecRef:
    lo = k * bits
    hi = lo + bits - 1
    return z3.Extract(hi, lo, vec)


def store_vec128(mem: z3.ArrayRef, base: z3.BitVecRef, vec: z3.BitVecRef, bits: int, lanes: int) -> z3.ArrayRef:
    """Unpack a 128-bit little-endian vector into `lanes` contiguous memory slots."""
    cur = mem
    for k in range(lanes):
        cur = z3.Store(cur, base + z3.BitVecVal(k, 64), get_lane(vec, k, bits))
    return cur


def make_vec128(lane_vals: list[z3.BitVecRef]) -> z3.BitVecRef:
    return z3.Concat(*reversed(lane_vals))


# ---------------------------------------------------------------------------
# V1: 64-bit Unsigned Trip-Count, Guard, Partition & Byte-Offset Addressing
# ---------------------------------------------------------------------------

def vec_end_of(start: z3.BitVecRef, end: z3.BitVecRef, mask_value: int) -> z3.BitVecRef:
    """`vec_end` exactly as `rewriteIntegerLoop` computes it: limit - ((limit - iv) & mask)."""
    return end - ((end - start) & bv64(mask_value))


def v1_partition_formula(
    start: z3.BitVecRef,
    end: z3.BitVecRef,
    lanes: int,
    *,
    mask_value: int | None = None,
    entry_guard: bool = True,
) -> z3.BoolRef:
    w = bv64(lanes)
    trip = end - start
    vec_end = vec_end_of(start, end, lanes - 1 if mask_value is None else mask_value)
    cond_valid = z3.ULE(start, end) if entry_guard else z3.BoolVal(True)
    inv = z3.And(
        z3.ULE(start, vec_end),
        z3.ULE(vec_end, end),
        z3.URem(vec_end - start, w) == bv64(0),
        z3.ULT(end - vec_end, w),
        (vec_end - start) + (end - vec_end) == trip,
    )
    return z3.And(cond_valid, z3.Not(inv))


def v1_step_pre(
    start: z3.BitVecRef,
    end: z3.BitVecRef,
    i: z3.BitVecRef,
    lanes: int,
    *,
    naive_guard: bool = False,
) -> z3.BoolRef:
    w = bv64(lanes)
    vec_end = vec_end_of(start, end, lanes - 1)
    loop_guard = z3.ULE(i + w, end) if naive_guard else z3.ULT(i, vec_end)
    return z3.And(
        z3.ULE(start, end),
        z3.ULE(start, i),
        loop_guard,
        z3.URem(i - start, w) == bv64(0),
    )


def v1_step_formula(
    start: z3.BitVecRef,
    end: z3.BitVecRef,
    i: z3.BitVecRef,
    lanes: int,
    *,
    naive_guard: bool = False,
) -> z3.BoolRef:
    w = bv64(lanes)
    vec_end = vec_end_of(start, end, lanes - 1)
    i_next = i + w
    lanes_in_bounds = [
        z3.And(z3.UGE(i + bv64(k), i), z3.ULT(i + bv64(k), end))
        for k in range(lanes)
    ]
    step_post = z3.And(
        z3.UGT(i_next, i),
        z3.ULE(i_next, vec_end),
        z3.URem(i_next - start, w) == bv64(0),
        *lanes_in_bounds,
    )
    return z3.And(v1_step_pre(start, end, i, lanes, naive_guard=naive_guard), z3.Not(step_post))


def prove_v1_trip_count(runner: ProofRunner) -> None:
    family = "V1 trip count, partition, byte offsets"
    start, end = z3.BitVecs("start end", 64)
    i = z3.BitVec("i", 64)
    for bits, lanes in LANE_CONFIGS:
        scope = scope_if(bits in LOAD_BITS_TODAY)
        elem_bytes = bits // 8

        # Guarded vector partition when start <= end.
        runner.check_unsat(f"V1_partition_W{lanes}", v1_partition_formula(start, end, lanes), family, scope)

        # Step induction: if start <= i < vec_end and (i - start) % W == 0,
        # then i + W does not wrap u64, i + W <= vec_end, and every lane i + k < end.
        runner.check_unsat(f"V1_step_no_wrap_W{lanes}", v1_step_formula(start, end, i, lanes), family, scope)

        # Byte-offset addressing: if end <= max_elems where max_elems * elem_bytes < 2^64,
        # then for any i < vec_end, i * elem_bytes + 16 does not wrap u64 and equals exact byte addr.
        max_elems = bv64((1 << 64) // elem_bytes - 1)
        byte_pre = z3.And(v1_step_pre(start, end, i, lanes), z3.ULE(end, max_elems))
        byte_off = i * bv64(elem_bytes)
        end_byte = end * bv64(elem_bytes)
        byte_post = z3.And(
            z3.ULE(byte_off, end_byte),
            z3.UGT(byte_off + bv64(16), byte_off),
            z3.ULE(byte_off + bv64(16), end_byte),
        )
        runner.check_unsat(f"V1_byte_offset_W{lanes}", z3.And(byte_pre, z3.Not(byte_post)), family, scope)

    # M1: the naive loop guard `i + W <= end` wraps u64 when end is near UINT64_MAX.
    runner.check_theorem_mutation(
        "M1_naive_i_plus_w_u64_wrap",
        "V1_step_no_wrap_W4",
        v1_step_formula(start, end, i, 4, naive_guard=True),
    )
    # M11: mask W instead of W - 1 breaks the partition.
    runner.check_theorem_mutation(
        "M11_mask_is_lanes_not_lanes_minus_one",
        "V1_partition_W16",
        v1_partition_formula(start, end, 16, mask_value=16),
    )
    # M12: without the entry guard the partition is meaningless when start > end.
    runner.check_theorem_mutation(
        "M12_no_entry_guard",
        "V1_partition_W16",
        v1_partition_formula(start, end, 16, entry_guard=False),
    )


# ---------------------------------------------------------------------------
# V2: One-batch array-memory elementwise maps (binary + unary)
# ---------------------------------------------------------------------------

def v2_inplace_formula(
    dst0: z3.ArrayRef,
    src_b: z3.ArrayRef,
    base: z3.BitVecRef,
    probe: z3.BitVecRef,
    bits: int,
    lanes: int,
    fn,
    *,
    store_shift: int = 0,
) -> z3.BoolRef:
    """Same-index in-place map: dst[base+k+shift] = fn(dst[base+k], src_b[base+k])."""
    shift = bv64(store_shift)
    # The index range (including a shifted store) must not wrap u64.
    no_wrap = z3.ULE(base, bv64((1 << 64) - lanes - store_shift))

    mem_sc_ip = dst0
    for k in range(lanes):
        idx = base + bv64(k)
        mem_sc_ip = z3.Store(mem_sc_ip, idx + shift, fn(z3.Select(mem_sc_ip, idx), z3.Select(src_b, idx)))

    vd_ip = load_vec128(dst0, base, bits, lanes)
    vb = load_vec128(src_b, base, bits, lanes)
    vres_ip = make_vec128([fn(get_lane(vd_ip, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
    mem_vec_ip = store_vec128(dst0, base + shift, vres_ip, bits, lanes)

    return z3.And(no_wrap, z3.Select(mem_sc_ip, probe) != z3.Select(mem_vec_ip, probe))


def v2_unary_formula(
    dst0: z3.ArrayRef,
    src_a: z3.ArrayRef,
    base: z3.BitVecRef,
    probe: z3.BitVecRef,
    bits: int,
    lanes: int,
    scalar_fn,
    vector_fn,
) -> z3.BoolRef:
    no_wrap = z3.ULE(base, bv64((1 << 64) - lanes))
    mem_sc_u = dst0
    for k in range(lanes):
        idx = base + bv64(k)
        mem_sc_u = z3.Store(mem_sc_u, idx, scalar_fn(z3.Select(src_a, idx)))

    va = load_vec128(src_a, base, bits, lanes)
    vres_u = make_vec128([vector_fn(get_lane(va, k, bits)) for k in range(lanes)])
    mem_vec_u = store_vec128(dst0, base, vres_u, bits, lanes)
    return z3.And(no_wrap, z3.Select(mem_sc_u, probe) != z3.Select(mem_vec_u, probe))


def prove_v2_elemwise_maps(runner: ProofRunner) -> None:
    fam_mem = "V2 one-batch map, separate destination"
    fam_inplace = "V2 one-batch map, in place"
    fam_unary = "V2 one-batch unary map, separate destination"
    fam_schema = "V2 schema with an uninterpreted lane function"

    for bits, lanes in LANE_CONFIGS:
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src_a = z3.Const(f"src_a_{bits}", mem_sort)
        src_b = z3.Const(f"src_b_{bits}", mem_sort)
        dst0 = z3.Const(f"dst0_{bits}", mem_sort)
        base, probe = z3.BitVecs(f"base_{bits} probe_{bits}", 64)
        splat_c = z3.BitVec(f"splat_c_{bits}", bits)

        # Ensure [base, base + lanes) does not wrap u64.
        no_wrap = z3.ULE(base, bv64((1 << 64) - lanes))

        bin_ops = [
            ("add_wrap", lambda x, y: x + y),
            ("sub_wrap", lambda x, y: x - y),
            ("mul_wrap", lambda x, y: x * y),
            ("and", lambda x, y: x & y),
            ("or", lambda x, y: x | y),
            ("xor", lambda x, y: x ^ y),
            ("umin", bv_umin),
            ("umax", bv_umax),
            ("smin", bv_smin),
            ("smax", bv_smax),
            ("affine_splat", lambda x, y: (x * splat_c) + y),
        ]

        for op_name, fn in bin_ops:
            # 1) Separate destination array: dst[base+k] = fn(src_a[base+k], src_b[base+k]).
            #    Not emitted today: the planner requires the loaded list to be the stored list.
            mem_sc = dst0
            for k in range(lanes):
                idx = base + bv64(k)
                mem_sc = z3.Store(mem_sc, idx, fn(z3.Select(src_a, idx), z3.Select(src_b, idx)))

            va = load_vec128(src_a, base, bits, lanes)
            vb = load_vec128(src_b, base, bits, lanes)
            vres = make_vec128([fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            mem_vec = store_vec128(dst0, base, vres, bits, lanes)

            runner.check_unsat(
                f"V2_mem_{bits}x{lanes}_{op_name}",
                z3.And(no_wrap, z3.Select(mem_sc, probe) != z3.Select(mem_vec, probe)),
                fam_mem,
                FUTURE,
            )

            # 2) Same-index in-place map: dst[base+k] = fn(dst[base+k], src_b[base+k]).
            #    Emitted today for 8-bit elements when the second operand is loop
            #    invariant (the instance where `src_b` is a constant array).
            today = bits in STORE_BITS_TODAY and op_name in MAP_BINARY_OPS_TODAY_8BIT
            runner.check_unsat(
                f"V2_inplace_{bits}x{lanes}_{op_name}",
                v2_inplace_formula(dst0, src_b, base, probe, bits, lanes, fn),
                fam_inplace,
                scope_if(today),
            )

        # Unary ops over array memory: bit_not, signed neg_wrap, signed abs_wrap (i8/i16/i32)
        un_ops = [
            ("bit_not", lambda x: ~x),
            ("neg_wrap", lambda x: -x),
        ]
        if bits in (8, 16, 32):
            un_ops.append(("signed_abs_wrap", bv_signed_abs_wrap))

        for op_name, ufn in un_ops:
            runner.check_unsat(
                f"V2_unary_{bits}x{lanes}_{op_name}",
                v2_unary_formula(dst0, src_a, base, probe, bits, lanes, ufn, ufn),
                fam_unary,
                FUTURE,
            )

        # The V2 schema holds for an arbitrary (uninterpreted) lane function, which is
        # why none of the per-operation theorems above says anything about its operation.
        any_fn = z3.Function(f"any_lane_fn_{bits}", elem_sort, elem_sort, elem_sort)
        runner.check_unsat(
            f"V2_schema_uninterpreted_{bits}x{lanes}",
            v2_inplace_formula(dst0, src_b, base, probe, bits, lanes, any_fn),
            fam_schema,
            scope_if(bits in STORE_BITS_TODAY),
        )

    # M2: cross-index loop-carried dependence a[i+1] = a[i] + b[i] differs when vectorized.
    m2_sort = z3.ArraySort(BV64, z3.BitVecSort(32))
    m2_dst = z3.Const("m2_dst", m2_sort)
    m2_src = z3.Const("m2_src", m2_sort)
    m2_base, m2_probe = z3.BitVecs("m2_base m2_probe", 64)
    runner.check_theorem_mutation(
        "M2_cross_index_dependence",
        "V2_inplace_32x4_add_wrap",
        v2_inplace_formula(m2_dst, m2_src, m2_base, m2_probe, 32, 4, lambda x, y: x + y, store_shift=1),
    )

    # M9: `num_abs` on an unsigned u8 element is the identity; signed `simd_abs_wrap` is not (P0-2).
    m9_sort = z3.ArraySort(BV64, z3.BitVecSort(8))
    m9_dst = z3.Const("m9_dst", m9_sort)
    m9_src = z3.Const("m9_src", m9_sort)
    m9_base, m9_probe = z3.BitVecs("m9_base m9_probe", 64)
    runner.check_theorem_mutation(
        "M9_signed_abs_on_unsigned_u8",
        "V2_unary_8x16_signed_abs_wrap",
        v2_unary_formula(m9_dst, m9_src, m9_base, m9_probe, 8, 16, lambda x: x, bv_signed_abs_wrap),
    )


# ---------------------------------------------------------------------------
# V3: Commutative-Monoid Horizontal Reductions (QF_BV + Axioms)
# ---------------------------------------------------------------------------

def v3_two_batch_formula(tag: str, bits: int, lanes: int, op, ident: z3.BitVecRef, extra: z3.BoolRef | None = None) -> z3.BoolRef:
    """Scalar left fold over 2 * lanes elements vs lane-parallel accumulation + horizontal fold.

    The combine here is `init op (l0 op l1 op ...)`; the rewriter emits
    `((init op l0) op l1) ...`, which N3 models.
    """
    init_acc = z3.BitVec(f"init_{tag}", bits)
    mem = z3.Const(f"rmem_{tag}", z3.ArraySort(BV64, z3.BitVecSort(bits)))
    base = z3.BitVec(f"rbase_{tag}", 64)
    no_wrap = z3.ULE(base, bv64((1 << 64) - 2 * lanes))

    # Scalar left-to-right over 2 * lanes elements
    sc = init_acc
    for k in range(2 * lanes):
        sc = op(sc, z3.Select(mem, base + bv64(k)))

    # Vector: splat(ident), accumulate batch 0 and batch 1 lane-wise, then horizontal fold + combine with init_acc
    acc_lanes = [ident for _ in range(lanes)]
    for batch in range(2):
        v = load_vec128(mem, base + bv64(batch * lanes), bits, lanes)
        acc_lanes = [op(acc_lanes[k], get_lane(v, k, bits)) for k in range(lanes)]

    h = acc_lanes[0]
    for k in range(1, lanes):
        h = op(h, acc_lanes[k])
    vec_total = op(init_acc, h)

    parts = [no_wrap, sc != vec_total]
    if extra is not None:
        parts.append(extra)
    if tag.startswith("fp"):
        # Exclude NaN/infinity inputs so a counterexample is a rounding difference,
        # not a NaN payload artefact of `fpToIEEEBV`.
        fp_sort = z3.Float32() if bits == 32 else z3.Float64()
        for k in range(2 * lanes):
            e = z3.fpBVToFP(z3.Select(mem, base + bv64(k)), fp_sort)
            parts.append(z3.Not(z3.fpIsNaN(e)))
            parts.append(z3.Not(z3.fpIsInf(e)))
        e0 = z3.fpBVToFP(init_acc, fp_sort)
        parts.append(z3.Not(z3.fpIsNaN(e0)))
        parts.append(z3.Not(z3.fpIsInf(e0)))
    return z3.And(*parts)


def reduction_specs(bits: int):
    all_ones = z3.BitVecVal((1 << bits) - 1, bits)
    zero = z3.BitVecVal(0, bits)
    smin_val = z3.BitVecVal(1 << (bits - 1), bits)
    smax_val = z3.BitVecVal((1 << (bits - 1)) - 1, bits)
    return [
        ("add_wrap", lambda x, y: x + y, zero),
        ("xor", lambda x, y: x ^ y, zero),
        ("or", lambda x, y: x | y, zero),
        ("and", lambda x, y: x & y, all_ones),
        ("umin", bv_umin, all_ones),
        ("umax", bv_umax, zero),
        ("smin", bv_smin, smax_val),
        ("smax", bv_smax, smin_val),
    ]


def prove_v3_reductions(runner: ProofRunner) -> None:
    fam_axioms = "V3 monoid axioms"
    fam_2batch = "V3 two-batch reduction, init op hfold order"
    for bits, lanes in LANE_CONFIGS:
        x, y, z = z3.BitVecs(f"rx_{bits} ry_{bits} rz_{bits}", bits)
        for name, op, ident in reduction_specs(bits):
            scope = scope_if(bits in LOAD_BITS_TODAY and name in REDUCTION_OPS_TODAY)
            # 1) Universal monoid + commutativity axioms
            axioms = z3.And(
                op(op(x, y), z) == op(x, op(y, z)),  # associativity
                op(x, y) == op(y, x),                # commutativity
                op(ident, x) == x,                   # left identity
                op(x, ident) == x,                   # right identity
            )
            runner.check_unsat(f"V3_axioms_{bits}b_{name}", z3.Not(axioms), fam_axioms, scope)

            # 2) Concrete 2-batch (2 * lanes) scalar vs lane-parallel + horizontal fold
            #    with arbitrary initial accumulator `init_acc`.
            if name in ("add_wrap", "xor", "or", "and") or lanes <= 4:
                runner.check_unsat(
                    f"V3_2batch_{bits}x{lanes}_{name}",
                    v3_two_batch_formula(f"{bits}_{name}", bits, lanes, op, ident),
                    fam_2batch,
                    scope,
                )

    # M3: subtraction is not associative, so lane-parallel accumulation changes the result.
    runner.check_theorem_mutation(
        "M3_sub_non_associative",
        "V3_2batch_32x4_add_wrap",
        v3_two_batch_formula("m3_sub", 32, 4, lambda a, b: a - b, z3.BitVecVal(0, 32)),
    )

    # M4: identity 0 for a bitwise AND reduction zeroes the result.
    runner.check_theorem_mutation(
        "M4_and_wrong_identity_zero",
        "V3_2batch_32x4_and",
        v3_two_batch_formula("m4_and", 32, 4, lambda a, b: a & b, z3.BitVecVal(0, 32)),
    )

    # M7: IEEE-754 addition is not associative, so a float horizontal sum is not bit-exact.
    rm = z3.RNE()
    f32 = z3.Float32()

    def f32_add(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BitVecRef:
        return z3.fpToIEEEBV(z3.fpAdd(rm, z3.fpBVToFP(a, f32), z3.fpBVToFP(b, f32)))

    # -0.0 is the exact additive identity of IEEE-754 addition under RNE. To keep
    # the float search fast the schema is instantiated with 2 lanes (4 elements)
    # and the initial accumulator is pinned to -0.0; both only narrow the search.
    runner.check_theorem_mutation(
        "M7_float_horizontal_reassoc",
        "V3_2batch schema at 2 lanes",
        v3_two_batch_formula(
            "fp_m7",
            32,
            2,
            f32_add,
            z3.BitVecVal(0x8000_0000, 32),
            extra=z3.BitVec("init_fp_m7", 32) == z3.BitVecVal(0x8000_0000, 32),
        ),
        timeout_ms=120000,
    )


# ---------------------------------------------------------------------------
# V4: Checked Integer Overflow Detection & Guarded-Store Equivalence
# (models a checked-arithmetic SIMD path that `rewritePlan` does not emit)
# ---------------------------------------------------------------------------

def uadd_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    w = a.size()
    ext = z3.ZeroExt(1, a) + z3.ZeroExt(1, b)
    return z3.Extract(w, w, ext) == z3.BitVecVal(1, 1)


def usub_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    # Borrow out of the (w+1)-bit subtraction. Defined independently of the
    # `a <_u b` flag trick so that `V4_usub_flag_*` is not `X != X`.
    w = a.size()
    ext = z3.ZeroExt(1, a) - z3.ZeroExt(1, b)
    return z3.Extract(w, w, ext) == z3.BitVecVal(1, 1)


def sadd_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    w = a.size()
    s = a + b
    sa = z3.Extract(w - 1, w - 1, a)
    sb = z3.Extract(w - 1, w - 1, b)
    ss = z3.Extract(w - 1, w - 1, s)
    return z3.And(sa == sb, ss != sa)


def ssub_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    w = a.size()
    d = a - b
    sa = z3.Extract(w - 1, w - 1, a)
    sb = z3.Extract(w - 1, w - 1, b)
    sd = z3.Extract(w - 1, w - 1, d)
    return z3.And(sa != sb, sd != sa)


def v4_guarded_formula(
    tag: str,
    bits: int,
    lanes: int,
    arith_fn,
    ov_fn,
    *,
    vector_checks_overflow: bool = True,
    store_is_guarded: bool = True,
) -> z3.BoolRef:
    mem_sort = z3.ArraySort(BV64, z3.BitVecSort(bits))
    src_a = z3.Const(f"ov_sa_{tag}", mem_sort)
    src_b = z3.Const(f"ov_sb_{tag}", mem_sort)
    dst0 = z3.Const(f"ov_d0_{tag}", mem_sort)
    base, probe = z3.BitVecs(f"ov_base_{tag} ov_probe_{tag}", 64)
    no_wrap = z3.ULE(base, bv64((1 << 64) - lanes))

    # Scalar loop: trap on first overflowing lane; otherwise store all lanes
    sc_ov = z3.BoolVal(False)
    mem_sc = dst0
    for k in range(lanes):
        idx = base + bv64(k)
        ak = z3.Select(src_a, idx)
        bk = z3.Select(src_b, idx)
        sc_ov = z3.Or(sc_ov, ov_fn(ak, bk))
        mem_sc = z3.Store(mem_sc, idx, arith_fn(ak, bk))

    # Vector guarded store: check ANY lane overflow BEFORE storing; if none, store vector
    va = load_vec128(src_a, base, bits, lanes)
    vb = load_vec128(src_b, base, bits, lanes)
    if vector_checks_overflow:
        vec_ov = z3.Or(*[ov_fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
    else:
        vec_ov = z3.BoolVal(False)
    vres = make_vec128([arith_fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
    stored = store_vec128(dst0, base, vres, bits, lanes)
    mem_vec = z3.If(vec_ov, dst0, stored) if store_is_guarded else stored

    # Trap equivalence + memory equivalence when no trap occurs.
    # Note: nothing is required of memory when a trap occurs.
    equiv = z3.And(
        sc_ov == vec_ov,
        z3.Implies(z3.Not(sc_ov), z3.Select(mem_sc, probe) == z3.Select(mem_vec, probe)),
    )
    return z3.And(no_wrap, z3.Not(equiv))


def v4_checked_add_reduction_formula(tag: str, bits: int, ov_fn) -> z3.BoolRef:
    """One instance: 4 elements, 2 lanes. Scalar traps iff the lane-parallel version traps."""
    u_init, u0, u1, u2, u3 = z3.BitVecs(f"{tag}_init {tag}0 {tag}1 {tag}2 {tag}3", bits)
    sc_u_ov = z3.Or(
        ov_fn(u_init, u0),
        ov_fn(u_init + u0, u1),
        ov_fn(u_init + u0 + u1, u2),
        ov_fn(u_init + u0 + u1 + u2, u3),
    )
    l0_ov = ov_fn(u0, u2)
    l1_ov = ov_fn(u1, u3)
    h_ov = ov_fn(u0 + u2, u1 + u3)
    c_ov = ov_fn(u_init, (u0 + u2) + (u1 + u3))
    vec_u_ov = z3.Or(l0_ov, l1_ov, h_ov, c_ov)
    return sc_u_ov != vec_u_ov


def prove_v4_checked_overflow(runner: ProofRunner) -> None:
    fam_flags = "V4 overflow flag identities"
    fam_guarded = "V4 guarded checked map, one batch"
    fam_red = "V4 unsigned checked-add reduction, one 4-element instance"
    checked_ops = [
        ("uadd", lambda x, y: x + y, uadd_ov),
        ("usub", lambda x, y: x - y, usub_ov),
        ("sadd", lambda x, y: x + y, sadd_ov),
        ("ssub", lambda x, y: x - y, ssub_ov),
    ]
    for bits, lanes in [(32, 4), (64, 2)]:
        # Exact SIMD bit-trick overflow flag equivalence
        a, b = z3.BitVecs(f"ov_a_{bits} ov_b_{bits}", bits)
        zero = z3.BitVecVal(0, bits)
        s = a + b
        d = a - b

        # Unsigned add overflow <=> (a + b) <_u a
        runner.check_unsat(f"V4_uadd_flag_{bits}b", uadd_ov(a, b) != z3.ULT(s, a), fam_flags, FUTURE)
        # Unsigned sub overflow <=> a <_u b
        runner.check_unsat(f"V4_usub_flag_{bits}b", usub_ov(a, b) != z3.ULT(a, b), fam_flags, FUTURE)
        # Signed add overflow <=> ((a ^ s) & (b ^ s)) <_s 0
        runner.check_unsat(f"V4_sadd_flag_{bits}b", sadd_ov(a, b) != (((a ^ s) & (b ^ s)) < zero), fam_flags, FUTURE)
        # Signed sub overflow <=> ((a ^ b) & (a ^ d)) <_s 0
        runner.check_unsat(f"V4_ssub_flag_{bits}b", ssub_ov(a, b) != (((a ^ b) & (a ^ d)) < zero), fam_flags, FUTURE)

        # Guarded-store & trap equivalence over array memory for all 4 checked ops
        for name, arith_fn, ov_fn in checked_ops:
            runner.check_unsat(
                f"V4_guarded_{name}_{bits}x{lanes}",
                v4_guarded_formula(f"{name}_{bits}", bits, lanes, arith_fn, ov_fn),
                fam_guarded,
                FUTURE,
            )

    # Unsigned checked addition: one 4-element / 2-lane instance in which the scalar
    # fold overflows iff some lane add, the horizontal add, or the combine overflows.
    runner.check_unsat(
        "V4_unsigned_checked_add_reduction_equiv",
        v4_checked_add_reduction_formula("u", 32, uadd_ov),
        fam_red,
        FUTURE,
    )

    # M5: Missing overflow trap on checked add map (unguarded wrap vs checked scalar)
    runner.check_theorem_mutation(
        "M5_missing_overflow_check",
        "V4_guarded_uadd_32x4",
        v4_guarded_formula("m5", 32, 4, lambda x, y: x + y, uadd_ov, vector_checks_overflow=False),
    )

    # G1: storing before the overflow check. The theorem does not constrain memory
    # on a trap, so this mutation is NOT caught; recorded as a gap, not as a kill.
    runner.check_documented_gap(
        "G1_store_before_overflow_check",
        "V4_guarded_uadd_32x4",
        v4_guarded_formula("g1", 32, 4, lambda x, y: x + y, uadd_ov, store_is_guarded=False),
    )

    # M6 (standalone, see G1): a trap can coincide with a slot whose would-be stored
    # value differs from the original contents.
    m6_a0, m6_b0, m6_a1, m6_b1, m6_orig = z3.BitVecs("m6_a0 m6_b0 m6_a1 m6_b1 m6_orig", 32)
    m6_trap = z3.Or(uadd_ov(m6_a0, m6_b0), uadd_ov(m6_a1, m6_b1))
    m6_corrupted_slot0 = m6_a0 + m6_b0
    runner.check_standalone_sat(
        "M6_store_before_overflow_check",
        z3.And(m6_trap, m6_corrupted_slot0 != m6_orig),
    )

    # M10: signed checked addition reduction: reassociation misses or invents a trap (P0-10).
    runner.check_theorem_mutation(
        "M10_signed_checked_reduction_misses_trap",
        "V4_unsigned_checked_add_reduction_equiv",
        v4_checked_add_reduction_formula("s", 32, sadd_ov),
    )


# ---------------------------------------------------------------------------
# V5: IEEE-754 Float32 / Float64 (RNE) one-batch array-memory maps
# (models float SIMD that `rewritePlan` does not emit)
# ---------------------------------------------------------------------------

def v5_map_formula(
    tag: str,
    bits: int,
    lanes: int,
    scalar_fn,
    vector_fn,
    *,
    probe_lane: int | None = None,
    extra: list[z3.BoolRef] | None = None,
) -> z3.BoolRef:
    """`probe_lane` pins the probed slot to one lane; `extra` adds finite-input constraints.

    Both only narrow the search for a counterexample and are used by M8 alone.
    """
    mem_sort = z3.ArraySort(BV64, z3.BitVecSort(bits))
    src_a = z3.Const(f"fp_sa_{tag}", mem_sort)
    src_b = z3.Const(f"fp_sb_{tag}", mem_sort)
    dst0 = z3.Const(f"fp_d0_{tag}", mem_sort)
    base, probe = z3.BitVecs(f"fp_base_{tag} fp_probe_{tag}", 64)
    if probe_lane is not None:
        probe = base + bv64(probe_lane)
    no_wrap = z3.ULE(base, bv64((1 << 64) - lanes))

    # Scalar lane-by-lane memory update
    mem_sc = dst0
    for k in range(lanes):
        idx = base + bv64(k)
        mem_sc = z3.Store(mem_sc, idx, scalar_fn(z3.Select(src_a, idx), z3.Select(src_b, idx)))

    # 128-bit packed vector load -> per-lane IEEE-754 op -> 128-bit packed store
    va = load_vec128(src_a, base, bits, lanes)
    vb = load_vec128(src_b, base, bits, lanes)
    vres = make_vec128([vector_fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
    mem_vec = store_vec128(dst0, base, vres, bits, lanes)

    parts = [no_wrap, z3.Select(mem_sc, probe) != z3.Select(mem_vec, probe)]
    if extra is not None:
        # Exclude NaN/infinity inputs so a counterexample is a rounding difference,
        # not a NaN payload artefact of `fpToIEEEBV`.
        fp_sort = z3.Float32() if bits == 32 else z3.Float64()
        for k in range(lanes) if probe_lane is None else [probe_lane]:
            idx = base + bv64(k)
            for src in (src_a, src_b):
                e = z3.fpBVToFP(z3.Select(src, idx), fp_sort)
                parts.append(z3.Not(z3.fpIsNaN(e)))
                parts.append(z3.Not(z3.fpIsInf(e)))
        parts.extend(extra)
    return z3.And(*parts)


def prove_v5_ieee754_floats(runner: ProofRunner) -> None:
    family = "V5 one-batch float map"
    rm = z3.RNE()
    for fname, fp_sort, bits, lanes in [
        ("f32x4", z3.Float32(), 32, 4),
        ("f64x2", z3.Float64(), 64, 2),
    ]:
        splat_bv = z3.BitVec(f"fp_splat_{fname}", bits)
        splat_fp = z3.fpBVToFP(splat_bv, fp_sort)

        def to_fp(bv: z3.BitVecRef, fp_sort=fp_sort) -> z3.FPRef:
            return z3.fpBVToFP(bv, fp_sort)

        def to_bv(fp: z3.FPRef) -> z3.BitVecRef:
            return z3.fpToIEEEBV(fp)

        fp_ops = [
            ("add", lambda x, y, to_fp=to_fp: to_bv(z3.fpAdd(rm, to_fp(x), to_fp(y)))),
            ("sub", lambda x, y, to_fp=to_fp: to_bv(z3.fpSub(rm, to_fp(x), to_fp(y)))),
            ("mul", lambda x, y, to_fp=to_fp: to_bv(z3.fpMul(rm, to_fp(x), to_fp(y)))),
            ("div", lambda x, y, to_fp=to_fp: to_bv(z3.fpDiv(rm, to_fp(x), to_fp(y)))),
            ("sqrt", lambda x, _y, to_fp=to_fp: to_bv(z3.fpSqrt(rm, to_fp(x)))),
            (
                "broadcast_mul_add",
                lambda x, y, to_fp=to_fp, splat_fp=splat_fp: to_bv(z3.fpAdd(rm, z3.fpMul(rm, to_fp(x), splat_fp), to_fp(y))),
            ),
            (
                "broadcast_fma",
                lambda x, y, to_fp=to_fp, splat_fp=splat_fp: to_bv(z3.fpFMA(rm, to_fp(x), splat_fp, to_fp(y))),
            ),
        ]

        for op_name, fn in fp_ops:
            runner.check_unsat(
                f"V5_ieee754_mem_{fname}_{op_name}",
                v5_map_formula(f"{fname}", bits, lanes, fn, fn),
                family,
                FUTURE,
            )

        if fname == "f32x4":
            # M8: scalar unfused mul+add vs vector fused multiply-add rounds differently.
            ops = dict(fp_ops)
            runner.check_theorem_mutation(
                "M8_fma_vs_unfused_mul_add",
                "V5_ieee754_mem_f32x4_broadcast_mul_add",
                v5_map_formula(
                    "m8",
                    bits,
                    lanes,
                    ops["broadcast_mul_add"],
                    ops["broadcast_fma"],
                    probe_lane=0,
                    extra=[z3.Not(z3.fpIsNaN(splat_fp)), z3.Not(z3.fpIsInf(splat_fp))],
                ),
                timeout_ms=120000,
            )


# ---------------------------------------------------------------------------
# N1: In-place elementwise map over any number of batches (loop invariant)
# ---------------------------------------------------------------------------
#
# State: list memory `M`, index `i`. `m0` is the memory at loop entry and `f`
# an arbitrary pure function of (loaded element, loop-invariant value).
#
#   Spec_j(p) = f(m0[p], c)  if start <= p < j
#               m0[p]        otherwise
#   Inv(j, M): for all p, M[p] == Spec_j(p)
#
#   base:         Inv(start, m0)
#   vector step:  Inv(i, M) and start < end and start <= i < vec_end and W | (i - start)
#                 ==> Inv(i + W, M') where M' is one packed load / lane op / packed store,
#                     and i + W <= vec_end, and every lane index is < end (in bounds)
#   scalar step:  Inv(j, M) and start <= j < end ==> Inv(j + 1, Store(M, j, f(M[j], c)))
#
# The scalar loop is base + scalar steps to `end`. The rewritten loop is base +
# vector steps to `vec_end` (N2 shows that is where it exits) + scalar steps
# from `vec_end` to `end`. Both end in Inv(end, .), hence in the same memory.
#
# The universally quantified hypothesis Inv(i, M) is supplied only at the
# indices the step reads (the probe and the W loaded slots). Assuming less
# than the full invariant keeps the obligation quantifier free and is sound.

def n1_terms(bits: int, tag: str):
    elem_sort = z3.BitVecSort(bits)
    mem_sort = z3.ArraySort(BV64, elem_sort)
    m0 = z3.Const(f"n1_m0_{tag}", mem_sort)
    mem = z3.Const(f"n1_M_{tag}", mem_sort)
    start, end, i, probe = z3.BitVecs(f"n1_start_{tag} n1_end_{tag} n1_i_{tag} n1_probe_{tag}", 64)
    c = z3.BitVec(f"n1_c_{tag}", bits)
    f = z3.Function(f"n1_f_{tag}", elem_sort, elem_sort, elem_sort)

    def spec(j: z3.BitVecRef, p: z3.BitVecRef) -> z3.BitVecRef:
        return z3.If(z3.And(z3.ULE(start, p), z3.ULT(p, j)), f(z3.Select(m0, p), c), z3.Select(m0, p))

    return m0, mem, start, end, i, probe, c, f, spec


def n1_base_formula(bits: int, tag: str) -> z3.BoolRef:
    m0, _mem, start, _end, _i, probe, _c, _f, spec = n1_terms(bits, tag)
    return z3.Select(m0, probe) != spec(start, probe)


def n1_vector_step_formula(
    bits: int,
    lanes: int,
    tag: str,
    *,
    loop_guard: bool = True,
    store_shift: int = 0,
) -> z3.BoolRef:
    _m0, mem, start, end, i, probe, c, f, spec = n1_terms(bits, tag)
    w = bv64(lanes)
    vec_end = vec_end_of(start, end, lanes - 1)
    read_slots = [i + bv64(k) for k in range(lanes)]

    pre = z3.And(
        z3.ULT(start, end),  # entry guard emitted by the rewriter
        z3.ULE(start, i),
        z3.ULE(i, vec_end),
        z3.URem(i - start, w) == bv64(0),
        z3.ULT(i, vec_end) if loop_guard else z3.BoolVal(True),
        *[z3.Select(mem, q) == spec(i, q) for q in [probe] + read_slots],
    )

    loaded = load_vec128(mem, i, bits, lanes)
    result = make_vec128([f(get_lane(loaded, k, bits), c) for k in range(lanes)])
    mem_next = store_vec128(mem, i + bv64(store_shift), result, bits, lanes)
    i_next = i + w

    post = z3.And(
        z3.Select(mem_next, probe) == spec(i_next, probe),
        z3.ULE(start, i_next),
        z3.ULE(i_next, vec_end),
        z3.URem(i_next - start, w) == bv64(0),
        *[z3.ULT(q, end) for q in read_slots],
    )
    return z3.And(pre, z3.Not(post))


def n1_scalar_step_formula(bits: int, tag: str) -> z3.BoolRef:
    _m0, mem, start, end, j, probe, c, f, spec = n1_terms(bits, tag)
    pre = z3.And(
        z3.ULE(start, j),
        z3.ULT(j, end),
        z3.Select(mem, probe) == spec(j, probe),
        z3.Select(mem, j) == spec(j, j),
    )
    mem_next = z3.Store(mem, j, f(z3.Select(mem, j), c))
    j_next = j + bv64(1)
    post = z3.And(
        z3.Select(mem_next, probe) == spec(j_next, probe),
        z3.ULE(start, j_next),
        z3.ULE(j_next, end),
    )
    return z3.And(pre, z3.Not(post))


def prove_n1_map_induction(runner: ProofRunner) -> None:
    family = "N1 in-place map, any number of batches"
    for bits, lanes in LANE_CONFIGS:
        scope = scope_if(bits in STORE_BITS_TODAY)
        tag = f"{bits}x{lanes}"
        runner.check_unsat(f"N1_base_{tag}", n1_base_formula(bits, tag), family, scope)
        runner.check_unsat(f"N1_vector_step_{tag}", n1_vector_step_formula(bits, lanes, tag), family, scope)
        runner.check_unsat(f"N1_scalar_step_{tag}", n1_scalar_step_formula(bits, tag), family, scope)

    # M13: without the `iv < vec_end` loop guard the batch runs past vec_end.
    runner.check_theorem_mutation(
        "M13_vector_step_without_loop_guard",
        "N1_vector_step_8x16",
        n1_vector_step_formula(8, 16, "m13", loop_guard=False),
    )
    # M14: storing one slot ahead of the load index (loop-carried dependence).
    runner.check_theorem_mutation(
        "M14_vector_step_store_shifted",
        "N1_vector_step_8x16",
        n1_vector_step_formula(8, 16, "m14", store_shift=1),
    )


# ---------------------------------------------------------------------------
# N2: Epilogue hand-off of the induction variable
# ---------------------------------------------------------------------------
#
# The vector join's header is `iv_vec < vec_end`; its exit block assigns the
# scalar induction variable from `iv_vec` and jumps to the original scalar
# loop, which then runs while `iv < end`.

def n2_exit_formula(lanes: int, tag: str, *, alignment_invariant: bool = True) -> z3.BoolRef:
    start, end, i = z3.BitVecs(f"n2_start_{tag} n2_end_{tag} n2_i_{tag}", 64)
    w = bv64(lanes)
    vec_end = vec_end_of(start, end, lanes - 1)
    pre = z3.And(
        z3.ULT(start, end),  # entry guard
        z3.ULE(start, i),
        # Loop invariant of the vector join: the iv stays a whole number of batches
        # from start (N1 / V1_step preserve it), so it cannot step over vec_end.
        z3.And(z3.ULE(i, vec_end), z3.URem(i - start, w) == bv64(0)) if alignment_invariant else z3.ULE(i, end),
        z3.Not(z3.ULT(i, vec_end)),  # header condition failed
    )
    post = z3.And(
        i == vec_end,
        z3.ULE(start, i),
        z3.ULE(i, end),           # the epilogue starts in bounds
        z3.ULT(end - i, w),       # and has fewer than W iterations left
    )
    return z3.And(pre, z3.Not(post))


def n2_zero_batches_formula(lanes: int, tag: str) -> z3.BoolRef:
    """Entered with fewer than W elements: the header fails at once and iv is handed back unchanged."""
    start, end = z3.BitVecs(f"n2z_start_{tag} n2z_end_{tag}", 64)
    w = bv64(lanes)
    vec_end = vec_end_of(start, end, lanes - 1)
    pre = z3.And(z3.ULT(start, end), z3.ULT(end - start, w))
    post = z3.And(vec_end == start, z3.Not(z3.ULT(start, vec_end)))
    return z3.And(pre, z3.Not(post))


def prove_n2_epilogue_handoff(runner: ProofRunner) -> None:
    family = "N2 epilogue hand-off of the induction variable"
    for bits, lanes in LANE_CONFIGS:
        scope = scope_if(bits in LOAD_BITS_TODAY)
        runner.check_unsat(f"N2_exit_iv_W{lanes}", n2_exit_formula(lanes, f"W{lanes}"), family, scope)
        runner.check_unsat(f"N2_zero_batches_W{lanes}", n2_zero_batches_formula(lanes, f"W{lanes}"), family, scope)

    # M15: without the alignment invariant the vector loop could exit past vec_end.
    runner.check_theorem_mutation(
        "M15_exit_without_alignment_invariant",
        "N2_exit_iv_W16",
        n2_exit_formula(16, "m15", alignment_invariant=False),
    )


# ---------------------------------------------------------------------------
# N3: Reductions over any number of batches, in the rewriter's combine order
# ---------------------------------------------------------------------------
#
# The vector join carries one accumulator vector `v`, initialised to
# splat(identity). Each batch does `v := v op e` lane-wise. The exit block
# computes, with `simd_get_lane_unchecked` and the scalar op,
#
#     H(init, v) = ((init op v[0]) op v[1]) ... op v[W-1]
#
# and assigns it to the scalar accumulator parameter before the epilogue.
#
#   Invariant:  s == H(init, v), where s is the accumulator the scalar loop
#               holds after the same elements.
#   base:       H(init, splat(identity)) == init
#   step:       s == H(init, v)  ==>  fold(s, e[0..W)) == H(init, v op e)
#               for both scalar operand orders (`acc op e` and `e op acc`).
#
# At exit the epilogue receives H(init, v), which the invariant says is the
# scalar accumulator at `vec_end`, and N2 says the iv is `vec_end`.

def zig_exit_fold(op, init: z3.BitVecRef, lane_vals: list[z3.BitVecRef]) -> z3.BitVecRef:
    acc = init
    for v in lane_vals:
        acc = op(acc, v)
    return acc


def n3_base_formula(bits: int, lanes: int, tag: str, op, ident: z3.BitVecRef) -> z3.BoolRef:
    init = z3.BitVec(f"n3b_init_{tag}", bits)
    return zig_exit_fold(op, init, [ident for _ in range(lanes)]) != init


def n3_step_formula(bits: int, lanes: int, tag: str, op) -> z3.BoolRef:
    init = z3.BitVec(f"n3_init_{tag}", bits)
    s = z3.BitVec(f"n3_s_{tag}", bits)
    v = [z3.BitVec(f"n3_v{k}_{tag}", bits) for k in range(lanes)]
    e = [z3.BitVec(f"n3_e{k}_{tag}", bits) for k in range(lanes)]

    pre = s == zig_exit_fold(op, init, v)
    s_left = s
    s_right = s
    for k in range(lanes):
        s_left = op(s_left, e[k])    # acc = acc op elem
        s_right = op(e[k], s_right)  # acc = elem op acc
    v_next = [op(v[k], e[k]) for k in range(lanes)]
    handed_off = zig_exit_fold(op, init, v_next)
    return z3.And(pre, z3.Or(s_left != handed_off, s_right != handed_off))


def prove_n3_reduction_induction(runner: ProofRunner) -> None:
    family = "N3 reduction, any number of batches, rewriter combine order"
    for bits, lanes in LANE_CONFIGS:
        for name, op, ident in reduction_specs(bits):
            if name not in REDUCTION_OPS_TODAY:
                continue
            scope = scope_if(bits in LOAD_BITS_TODAY)
            tag = f"{bits}x{lanes}_{name}"
            runner.check_unsat(f"N3_base_{tag}", n3_base_formula(bits, lanes, tag, op, ident), family, scope)
            runner.check_unsat(f"N3_step_{tag}", n3_step_formula(bits, lanes, tag, op), family, scope)

    # M16: subtraction as the reduction operator breaks the batch step.
    runner.check_theorem_mutation(
        "M16_step_with_subtraction",
        "N3_step_8x16_add_wrap",
        n3_step_formula(8, 16, "m16", lambda a, b: a - b),
    )
    # M17: identity 0 for AND makes the zero-batch hand-off lose `init`.
    runner.check_theorem_mutation(
        "M17_base_and_identity_zero",
        "N3_base_8x16_and",
        n3_base_formula(8, 16, "m17", lambda a, b: a & b, z3.BitVecVal(0, 8)),
    )


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[1])
    parser.add_argument("-v", "--verbose", action="store_true", help="print every check with its scope tag")
    args = parser.parse_args()

    t0 = time.monotonic()
    runner = ProofRunner(verbose=args.verbose)
    prove_v1_trip_count(runner)
    prove_v2_elemwise_maps(runner)
    prove_v3_reductions(runner)
    prove_v4_checked_overflow(runner)
    prove_v5_ieee754_floats(runner)
    prove_n1_map_induction(runner)
    prove_n2_epilogue_handoff(runner)
    prove_n3_reduction_induction(runner)
    dt = time.monotonic() - t0

    name_width = max(len(name) for name in runner.families) if runner.families else 10
    print(f"{'family':<{name_width}}  today  future  closed by z3.simplify alone")
    for name, stats in runner.families.items():
        print(f"{name:<{name_width}}  {stats.today:5d}  {stats.future:6d}  {stats.simplify_only:5d}")

    print(
        f"verify_vectorize.py: {runner.proved} UNSAT obligations proved: "
        f"{runner.proved_today} for configurations rewritePlan emits today, "
        f"{runner.proved_future} for configurations it does not emit yet "
        f"({runner.simplify_only} of the {runner.proved} are closed by z3.simplify alone)"
    )
    print(
        f"verify_vectorize.py: {runner.theorem_mutations_caught}/{runner.theorem_mutations_expected} "
        f"one-guard theorem mutations and {runner.standalone_caught}/{runner.standalone_expected} "
        f"standalone SAT formulas found counterexamples; "
        f"{runner.gaps_documented} documented gap(s) where a mutated theorem stays UNSAT; {dt:.2f}s"
    )
    print(
        "verify_vectorize.py: these are lemmas about arithmetic and a memory model; "
        "nothing here reads or executes loop_vectorize.zig"
    )
    if runner.failures:
        print(f"FAILED ({len(runner.failures)} failures)", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

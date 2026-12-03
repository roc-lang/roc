#!/usr/bin/env python3
"""
Stage 2A.1 Formal Z3 Verification Suite for Exact Counted-Loop Auto-Vectorization.

Proves bit-exact semantic equivalence between scalar counted loops and 128-bit
SIMD-vectorized main loops + scalar epilogues using genuine Z3 array-memory
models (no syntactic tautologies) and mandatory SAT mutation self-checks:

  V1: 64-bit unsigned trip-count guard (start >= end vs start < end), overflow-free
      vector/epilogue partition (vec_end = end - ((end - start) % W)), and
      non-wrapping byte-offset addressing (iv * elem_bytes).
  V2: Contiguous stride-1 elementwise maps (separate dst and same-index in-place)
      over Z3 Array memory models across 8x16, 16x8, 32x4, 64x2, including
      binary arithmetic/bitwise ops and unary ops (bit_not, signed neg_wrap,
      signed abs_wrap for i8/i16/i32).
  V3: Horizontal reductions over associative+commutative integer monoids
      (add_wrap, bit_xor, bit_or, bit_and, umin, umax, smin, smax) with exact
      identity elements and arbitrary initial accumulator.
  V4: Checked integer overflow semantics:
      - Elementwise checked add/sub guarded-store & trap equivalence.
      - Unsigned checked add reduction IS overflow-equivalent under reassociation.
  V5: Exact IEEE-754 Float32 (f32x4) and Float64 (f64x2) RNE array-memory
      equivalence via packed 128-bit bitvector loads/stores (preserving exact
      IEEE-754 bit patterns including NaNs, signed zeros, and subnormals).

  Mandatory SAT mutation self-checks (M1-M10) verify that broken transformations
  produce concrete counterexamples:
    M1: Naive `i + W <= end` u64 wrap-around bug
    M2: Cross-index loop-carried dependence (`a[i+1] = a[i] + 1`)
    M3: Non-associative subtraction reduction
    M4: Wrong identity `0` for bitwise AND reduction
    M5: Missing overflow trap on checked add map
    M6: Store-before-overflow-check memory corruption
    M7: IEEE-754 float horizontal sum reassociation
    M8: FMA vs unfused mul+add rounding difference
    M9: Signed `simd_abs_wrap` misapplied to unsigned `u8` lane (P0-2)
    M10: Signed checked `i8` addition reduction reassociation misses overflow (P0-10)
"""

from __future__ import annotations

import sys
import time
import z3

BV64 = z3.BitVecSort(64)
BV128 = z3.BitVecSort(128)


class ProofRunner:
    def __init__(self) -> None:
        self.proved = 0
        self.mutations_caught = 0
        self.failures: list[str] = []

    def check_unsat(self, name: str, formula: z3.BoolRef, timeout_ms: int = 30000) -> None:
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.unsat:
            self.proved += 1
        else:
            msg = f"FAIL [{name}]: expected unsat, got {res}"
            if res == z3.sat:
                msg += f" (counterexample found)"
            self.failures.append(msg)
            print(msg, file=sys.stderr)

    def check_sat_mutation(self, name: str, formula: z3.BoolRef, timeout_ms: int = 30000) -> None:
        s = z3.Solver()
        s.set("timeout", timeout_ms)
        s.add(formula)
        res = s.check()
        if res == z3.sat:
            self.mutations_caught += 1
        else:
            msg = f"FAIL [MUTATION {name}]: expected sat counterexample, got {res}"
            self.failures.append(msg)
            print(msg, file=sys.stderr)


# ---------------------------------------------------------------------------
# Bitvector helpers & 128-bit memory pack/unpack
# ---------------------------------------------------------------------------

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

def prove_v1_trip_count(runner: ProofRunner) -> None:
    start, end = z3.BitVecs("start end", 64)
    for bits, lanes in [(8, 16), (16, 8), (32, 4), (64, 2)]:
        elem_bytes = bits // 8
        w = z3.BitVecVal(lanes, 64)
        mask = z3.BitVecVal(lanes - 1, 64)

        # Guarded vector partition when start < end:
        trip = end - start
        rem = trip & mask
        vec_end = end - rem
        # Alternative formulation used by rewriter: rem = (limit - start) & (W - 1); vec_end = limit - rem
        # Prove all invariants simultaneously under ULE(start, end):
        cond_valid = z3.ULE(start, end)
        inv = z3.And(
            z3.ULE(start, vec_end),
            z3.ULE(vec_end, end),
            z3.URem(vec_end - start, w) == z3.BitVecVal(0, 64),
            z3.ULT(end - vec_end, w),
            (vec_end - start) + (end - vec_end) == trip,
        )
        runner.check_unsat(f"V1_partition_W{lanes}", z3.And(cond_valid, z3.Not(inv)))

        # Step induction: if start <= i < vec_end and (i - start) % W == 0,
        # then i + W does not wrap u64, i + W <= vec_end, and every lane i + k < end.
        i = z3.BitVec("i", 64)
        step_pre = z3.And(
            z3.ULE(start, end),
            z3.ULE(start, i),
            z3.ULT(i, vec_end),
            z3.URem(i - start, w) == z3.BitVecVal(0, 64),
        )
        i_next = i + w
        lanes_in_bounds = [
            z3.And(z3.UGE(i + z3.BitVecVal(k, 64), i), z3.ULT(i + z3.BitVecVal(k, 64), end))
            for k in range(lanes)
        ]
        step_post = z3.And(
            z3.UGT(i_next, i),
            z3.ULE(i_next, vec_end),
            z3.URem(i_next - start, w) == z3.BitVecVal(0, 64),
            *lanes_in_bounds,
        )
        runner.check_unsat(f"V1_step_no_wrap_W{lanes}", z3.And(step_pre, z3.Not(step_post)))

        # Byte-offset addressing: if end <= max_elems where max_elems * elem_bytes < 2^64,
        # then for any i < vec_end, i * elem_bytes + 16 does not wrap u64 and equals exact byte addr.
        max_elems = z3.BitVecVal((1 << 64) // elem_bytes - 1, 64)
        byte_pre = z3.And(step_pre, z3.ULE(end, max_elems))
        byte_off = i * z3.BitVecVal(elem_bytes, 64)
        end_byte = end * z3.BitVecVal(elem_bytes, 64)
        byte_post = z3.And(
            z3.ULE(byte_off, end_byte),
            z3.UGT(byte_off + z3.BitVecVal(16, 64), byte_off),
            z3.ULE(byte_off + z3.BitVecVal(16, 64), end_byte),
        )
        runner.check_unsat(f"V1_byte_offset_W{lanes}", z3.And(byte_pre, z3.Not(byte_post)))

    # M1: Naive `i + W <= end` wraps around u64 when end is near UINT64_MAX!
    i_m1, end_m1 = z3.BitVecs("i_m1 end_m1", 64)
    w4 = z3.BitVecVal(4, 64)
    runner.check_sat_mutation(
        "M1_naive_i_plus_w_u64_wrap",
        z3.And(
            z3.ULT(i_m1, end_m1),
            z3.ULE(i_m1 + w4, end_m1),
            z3.ULT(i_m1 + w4, i_m1),  # wrapped!
        ),
    )


# ---------------------------------------------------------------------------
# V2: Genuine Array-Memory Stride-1 Elementwise Maps (Binary + Unary)
# ---------------------------------------------------------------------------

def prove_v2_elemwise_maps(runner: ProofRunner) -> None:
    for bits, lanes in [(8, 16), (16, 8), (32, 4), (64, 2)]:
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src_a = z3.Const(f"src_a_{bits}", mem_sort)
        src_b = z3.Const(f"src_b_{bits}", mem_sort)
        dst0 = z3.Const(f"dst0_{bits}", mem_sort)
        base, probe = z3.BitVecs(f"base_{bits} probe_{bits}", 64)
        splat_c = z3.BitVec(f"splat_c_{bits}", bits)

        # Ensure [base, base + lanes) does not wrap u64.
        no_wrap = z3.ULE(base, z3.BitVecVal((1 << 64) - lanes, 64))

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
            # 1) Separate destination array: dst[base+k] = fn(src_a[base+k], src_b[base+k])
            mem_sc = dst0
            for k in range(lanes):
                idx = base + z3.BitVecVal(k, 64)
                mem_sc = z3.Store(mem_sc, idx, fn(z3.Select(src_a, idx), z3.Select(src_b, idx)))

            va = load_vec128(src_a, base, bits, lanes)
            vb = load_vec128(src_b, base, bits, lanes)
            vres = make_vec128([fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            mem_vec = store_vec128(dst0, base, vres, bits, lanes)

            runner.check_unsat(
                f"V2_mem_{bits}x{lanes}_{op_name}",
                z3.And(no_wrap, z3.Select(mem_sc, probe) != z3.Select(mem_vec, probe)),
            )

            # 2) Same-index in-place map: dst[base+k] = fn(dst[base+k], src_b[base+k])
            mem_sc_ip = dst0
            for k in range(lanes):
                idx = base + z3.BitVecVal(k, 64)
                mem_sc_ip = z3.Store(mem_sc_ip, idx, fn(z3.Select(mem_sc_ip, idx), z3.Select(src_b, idx)))

            vd_ip = load_vec128(dst0, base, bits, lanes)
            vres_ip = make_vec128([fn(get_lane(vd_ip, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            mem_vec_ip = store_vec128(dst0, base, vres_ip, bits, lanes)

            runner.check_unsat(
                f"V2_inplace_{bits}x{lanes}_{op_name}",
                z3.And(no_wrap, z3.Select(mem_sc_ip, probe) != z3.Select(mem_vec_ip, probe)),
            )

        # Unary ops over array memory: bit_not, signed neg_wrap, signed abs_wrap (i8/i16/i32)
        un_ops = [
            ("bit_not", lambda x: ~x),
            ("neg_wrap", lambda x: -x),
        ]
        if bits in (8, 16, 32):
            un_ops.append(("signed_abs_wrap", bv_signed_abs_wrap))

        for op_name, ufn in un_ops:
            mem_sc_u = dst0
            for k in range(lanes):
                idx = base + z3.BitVecVal(k, 64)
                mem_sc_u = z3.Store(mem_sc_u, idx, ufn(z3.Select(src_a, idx)))

            va = load_vec128(src_a, base, bits, lanes)
            vres_u = make_vec128([ufn(get_lane(va, k, bits)) for k in range(lanes)])
            mem_vec_u = store_vec128(dst0, base, vres_u, bits, lanes)

            runner.check_unsat(
                f"V2_unary_{bits}x{lanes}_{op_name}",
                z3.And(no_wrap, z3.Select(mem_sc_u, probe) != z3.Select(mem_vec_u, probe)),
            )

    # M2: Cross-index loop-carried dependence a[i+1] = a[i] + 1 differs when vectorized!
    m2_arr = z3.Const("m2_arr", z3.ArraySort(BV64, z3.BitVecSort(32)))
    b2 = z3.BitVec("b2", 64)
    sc2 = m2_arr
    for k in range(4):
        idx = b2 + z3.BitVecVal(k, 64)
        sc2 = z3.Store(sc2, idx + z3.BitVecVal(1, 64), z3.Select(sc2, idx) + z3.BitVecVal(1, 32))
    v2_in = load_vec128(m2_arr, b2, 32, 4)
    v2_out = make_vec128([get_lane(v2_in, k, 32) + z3.BitVecVal(1, 32) for k in range(4)])
    vec2 = store_vec128(m2_arr, b2 + z3.BitVecVal(1, 64), v2_out, 32, 4)
    runner.check_sat_mutation(
        "M2_cross_index_dependence",
        z3.And(
            z3.ULE(b2, z3.BitVecVal((1 << 64) - 8, 64)),
            z3.Select(sc2, b2 + z3.BitVecVal(2, 64)) != z3.Select(vec2, b2 + z3.BitVecVal(2, 64)),
        ),
    )

    # M9: Signed `simd_abs_wrap` applied to unsigned `u8` lane silently miscompiles (P0-2)!
    u8_x = z3.BitVec("u8_x", 8)
    runner.check_sat_mutation(
        "M9_signed_abs_on_unsigned_u8",
        bv_signed_abs_wrap(u8_x) != u8_x,
    )


# ---------------------------------------------------------------------------
# V3: Commutative-Monoid Horizontal Reductions (QF_BV + Axioms)
# ---------------------------------------------------------------------------

def prove_v3_reductions(runner: ProofRunner) -> None:
    for bits, lanes in [(8, 16), (16, 8), (32, 4), (64, 2)]:
        all_ones = z3.BitVecVal((1 << bits) - 1, bits)
        zero = z3.BitVecVal(0, bits)
        smin_val = z3.BitVecVal(1 << (bits - 1), bits)
        smax_val = z3.BitVecVal((1 << (bits - 1)) - 1, bits)

        red_specs = [
            ("add_wrap", lambda x, y: x + y, zero),
            ("xor", lambda x, y: x ^ y, zero),
            ("or", lambda x, y: x | y, zero),
            ("and", lambda x, y: x & y, all_ones),
            ("umin", bv_umin, all_ones),
            ("umax", bv_umax, zero),
            ("smin", bv_smin, smax_val),
            ("smax", bv_smax, smin_val),
        ]

        x, y, z = z3.BitVecs(f"rx_{bits} ry_{bits} rz_{bits}", bits)
        for name, op, ident in red_specs:
            # 1) Universal monoid + commutativity axioms
            axioms = z3.And(
                op(op(x, y), z) == op(x, op(y, z)),  # associativity
                op(x, y) == op(y, x),                # commutativity
                op(ident, x) == x,                   # left identity
                op(x, ident) == x,                   # right identity
            )
            runner.check_unsat(f"V3_axioms_{bits}b_{name}", z3.Not(axioms))

            # 2) Concrete 2-batch (2 * lanes) scalar vs lane-parallel + horizontal fold
            #    with arbitrary initial accumulator `init_acc`.
            if name in ("add_wrap", "xor", "or", "and") or lanes <= 4:
                init_acc = z3.BitVec(f"init_{bits}_{name}", bits)
                mem = z3.Const(f"rmem_{bits}_{name}", z3.ArraySort(BV64, z3.BitVecSort(bits)))
                base = z3.BitVec(f"rbase_{bits}_{name}", 64)
                no_wrap = z3.ULE(base, z3.BitVecVal((1 << 64) - 2 * lanes, 64))

                # Scalar left-to-right over 2 * lanes elements
                sc = init_acc
                for k in range(2 * lanes):
                    sc = op(sc, z3.Select(mem, base + z3.BitVecVal(k, 64)))

                # Vector: splat(ident), accumulate batch 0 and batch 1 lane-wise, then horizontal fold + combine with init_acc
                acc_lanes = [ident for _ in range(lanes)]
                for batch in range(2):
                    v = load_vec128(mem, base + z3.BitVecVal(batch * lanes, 64), bits, lanes)
                    acc_lanes = [op(acc_lanes[k], get_lane(v, k, bits)) for k in range(lanes)]

                h = acc_lanes[0]
                for k in range(1, lanes):
                    h = op(h, acc_lanes[k])
                vec_total = op(init_acc, h)

                runner.check_unsat(
                    f"V3_2batch_{bits}x{lanes}_{name}",
                    z3.And(no_wrap, sc != vec_total),
                )

    # M3: Non-associative subtraction reduction fails
    a, b, c = z3.BitVecs("sub_a sub_b sub_c", 32)
    runner.check_sat_mutation("M3_sub_non_associative", ((a - b) - c) != (a - (b - c)))

    # M4: Wrong identity 0 for bitwise AND reduction fails
    x_and = z3.BitVec("x_and", 32)
    runner.check_sat_mutation("M4_and_wrong_identity_zero", (z3.BitVecVal(0, 32) & x_and) != x_and)


# ---------------------------------------------------------------------------
# V4: Checked Integer Overflow Detection & Guarded-Store Equivalence
# ---------------------------------------------------------------------------

def uadd_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    w = a.size()
    ext = z3.ZeroExt(1, a) + z3.ZeroExt(1, b)
    return z3.Extract(w, w, ext) == z3.BitVecVal(1, 1)


def usub_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
    return z3.ULT(a, b)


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


def prove_v4_checked_overflow(runner: ProofRunner) -> None:
    for bits, lanes in [(32, 4), (64, 2)]:
        # Exact SIMD bit-trick overflow flag equivalence
        a, b = z3.BitVecs(f"ov_a_{bits} ov_b_{bits}", bits)
        zero = z3.BitVecVal(0, bits)
        s = a + b
        d = a - b

        # Unsigned add overflow <=> (a + b) <_u a
        runner.check_unsat(f"V4_uadd_flag_{bits}b", uadd_ov(a, b) != z3.ULT(s, a))
        # Unsigned sub overflow <=> a <_u b
        runner.check_unsat(f"V4_usub_flag_{bits}b", usub_ov(a, b) != z3.ULT(a, b))
        # Signed add overflow <=> ((a ^ s) & (b ^ s)) <_s 0
        runner.check_unsat(f"V4_sadd_flag_{bits}b", sadd_ov(a, b) != (((a ^ s) & (b ^ s)) < zero))
        # Signed sub overflow <=> ((a ^ b) & (a ^ d)) <_s 0
        runner.check_unsat(f"V4_ssub_flag_{bits}b", ssub_ov(a, b) != (((a ^ b) & (a ^ d)) < zero))

        # Guarded-store & trap equivalence over array memory for all 4 checked ops
        mem_sort = z3.ArraySort(BV64, z3.BitVecSort(bits))
        src_a = z3.Const(f"ov_sa_{bits}", mem_sort)
        src_b = z3.Const(f"ov_sb_{bits}", mem_sort)
        dst0 = z3.Const(f"ov_d0_{bits}", mem_sort)
        base, probe = z3.BitVecs(f"ov_base_{bits} ov_probe_{bits}", 64)
        no_wrap = z3.ULE(base, z3.BitVecVal((1 << 64) - lanes, 64))

        for name, arith_fn, ov_fn in [
            ("uadd", lambda x, y: x + y, uadd_ov),
            ("usub", lambda x, y: x - y, usub_ov),
            ("sadd", lambda x, y: x + y, sadd_ov),
            ("ssub", lambda x, y: x - y, ssub_ov),
        ]:
            # Scalar loop: trap on first overflowing lane; otherwise store all lanes
            sc_ov = z3.BoolVal(False)
            mem_sc = dst0
            for k in range(lanes):
                idx = base + z3.BitVecVal(k, 64)
                ak = z3.Select(src_a, idx)
                bk = z3.Select(src_b, idx)
                sc_ov = z3.Or(sc_ov, ov_fn(ak, bk))
                mem_sc = z3.Store(mem_sc, idx, arith_fn(ak, bk))

            # Vector guarded store: check ANY lane overflow BEFORE storing; if none, store vector
            va = load_vec128(src_a, base, bits, lanes)
            vb = load_vec128(src_b, base, bits, lanes)
            vec_ov = z3.Or(*[ov_fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            vres = make_vec128([arith_fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            mem_vec = z3.If(vec_ov, dst0, store_vec128(dst0, base, vres, bits, lanes))

            # Trap equivalence + memory equivalence when no trap occurs
            equiv = z3.And(
                sc_ov == vec_ov,
                z3.Implies(z3.Not(sc_ov), z3.Select(mem_sc, probe) == z3.Select(mem_vec, probe)),
            )
            runner.check_unsat(
                f"V4_guarded_{name}_{bits}x{lanes}",
                z3.And(no_wrap, z3.Not(equiv)),
            )

    # Unsigned checked addition reduction IS overflow-equivalent under 2-lane reassociation!
    # Proof (u32, 4 elements): 0 + a0 + a1 + a2 + a3 overflows u32 iff
    # (init + a0 + a2) overflows OR (a1 + a3) overflows OR (lane0 + lane1) overflows.
    u_init, u0, u1, u2, u3 = z3.BitVecs("u_init u0 u1 u2 u3", 32)
    sc_u_ov = z3.Or(
        uadd_ov(u_init, u0),
        uadd_ov(u_init + u0, u1),
        uadd_ov(u_init + u0 + u1, u2),
        uadd_ov(u_init + u0 + u1 + u2, u3),
    )
    l0_ov = uadd_ov(u0, u2)
    l1_ov = uadd_ov(u1, u3)
    h_ov = uadd_ov(u0 + u2, u1 + u3)
    c_ov = uadd_ov(u_init, (u0 + u2) + (u1 + u3))
    vec_u_ov = z3.Or(l0_ov, l1_ov, h_ov, c_ov)
    runner.check_unsat("V4_unsigned_checked_add_reduction_equiv", sc_u_ov != vec_u_ov)

    # M5: Missing overflow trap on checked add map (unguarded wrap vs checked scalar)
    m5_a, m5_b = z3.BitVecs("m5_a m5_b", 32)
    m5_sc_traps = uadd_ov(m5_a, m5_b)
    m5_vec_traps = z3.BoolVal(False)
    runner.check_sat_mutation(
        "M5_missing_overflow_check",
        z3.And(m5_sc_traps != m5_vec_traps, (m5_a + m5_b) == z3.BitVecVal(0, 32)),
    )

    # M6: Store-before-overflow-check corrupts memory on trap
    m6_a0, m6_b0, m6_a1, m6_b1, m6_orig = z3.BitVecs("m6_a0 m6_b0 m6_a1 m6_b1 m6_orig", 32)
    m6_trap = z3.Or(uadd_ov(m6_a0, m6_b0), uadd_ov(m6_a1, m6_b1))
    m6_corrupted_slot0 = m6_a0 + m6_b0
    runner.check_sat_mutation(
        "M6_store_before_overflow_check",
        z3.And(m6_trap, m6_corrupted_slot0 != m6_orig),
    )

    # M10: Signed checked `i8` addition reduction reassociation SILENTLY MISSES OVERFLOW (P0-10)!
    # Concrete counterexample exists (e.g. [100, 100, -100, 0]): scalar traps, 2-lane vector does not!
    s0, s1, s2, s3 = z3.BitVecs("s0 s1 s2 s3", 8)
    sc_s_ov = z3.Or(
        sadd_ov(s0, s1),
        sadd_ov(s0 + s1, s2),
        sadd_ov(s0 + s1 + s2, s3),
    )
    vec_s_ov = z3.Or(
        sadd_ov(s0, s2),
        sadd_ov(s1, s3),
        sadd_ov(s0 + s2, s1 + s3),
    )
    runner.check_sat_mutation(
        "M10_signed_checked_reduction_misses_trap",
        z3.And(sc_s_ov, z3.Not(vec_s_ov)),
    )


# ---------------------------------------------------------------------------
# V5: Genuine IEEE-754 Float32 / Float64 (RNE) Array-Memory Equivalence
# ---------------------------------------------------------------------------

def prove_v5_ieee754_floats(runner: ProofRunner) -> None:
    rm = z3.RNE()
    for fname, fp_sort, bits, lanes in [
        ("f32x4", z3.Float32(), 32, 4),
        ("f64x2", z3.Float64(), 64, 2),
    ]:
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src_a = z3.Const(f"fp_sa_{fname}", mem_sort)
        src_b = z3.Const(f"fp_sb_{fname}", mem_sort)
        dst0 = z3.Const(f"fp_d0_{fname}", mem_sort)
        base, probe = z3.BitVecs(f"fp_base_{fname} fp_probe_{fname}", 64)
        splat_bv = z3.BitVec(f"fp_splat_{fname}", bits)
        splat_fp = z3.fpBVToFP(splat_bv, fp_sort)
        no_wrap = z3.ULE(base, z3.BitVecVal((1 << 64) - lanes, 64))

        def to_fp(bv: z3.BitVecRef) -> z3.FPRef:
            return z3.fpBVToFP(bv, fp_sort)

        def to_bv(fp: z3.FPRef) -> z3.BitVecRef:
            return z3.fpToIEEEBV(fp)

        fp_ops = [
            ("add", lambda x, y: to_bv(z3.fpAdd(rm, to_fp(x), to_fp(y)))),
            ("sub", lambda x, y: to_bv(z3.fpSub(rm, to_fp(x), to_fp(y)))),
            ("mul", lambda x, y: to_bv(z3.fpMul(rm, to_fp(x), to_fp(y)))),
            ("div", lambda x, y: to_bv(z3.fpDiv(rm, to_fp(x), to_fp(y)))),
            ("sqrt", lambda x, _y: to_bv(z3.fpSqrt(rm, to_fp(x)))),
            ("broadcast_mul_add", lambda x, y: to_bv(z3.fpAdd(rm, z3.fpMul(rm, to_fp(x), splat_fp), to_fp(y)))),
            ("broadcast_fma", lambda x, y: to_bv(z3.fpFMA(rm, to_fp(x), splat_fp, to_fp(y)))),
        ]

        for op_name, fn in fp_ops:
            # Scalar lane-by-lane memory update
            mem_sc = dst0
            for k in range(lanes):
                idx = base + z3.BitVecVal(k, 64)
                mem_sc = z3.Store(mem_sc, idx, fn(z3.Select(src_a, idx), z3.Select(src_b, idx)))

            # 128-bit packed vector load -> per-lane IEEE-754 op -> 128-bit packed store
            va = load_vec128(src_a, base, bits, lanes)
            vb = load_vec128(src_b, base, bits, lanes)
            vres = make_vec128([fn(get_lane(va, k, bits), get_lane(vb, k, bits)) for k in range(lanes)])
            mem_vec = store_vec128(dst0, base, vres, bits, lanes)

            runner.check_unsat(
                f"V5_ieee754_mem_{fname}_{op_name}",
                z3.And(no_wrap, z3.Select(mem_sc, probe) != z3.Select(mem_vec, probe)),
            )

    # M7: IEEE-754 float horizontal sum reassociation is NOT bit-equivalent!
    f0, f1, f2, f3 = z3.FPs("f0 f1 f2 f3", z3.Float32())
    sc_sum = z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, f0, f1), f2), f3)
    vec_sum = z3.fpAdd(rm, z3.fpAdd(rm, f0, f2), z3.fpAdd(rm, f1, f3))
    runner.check_sat_mutation(
        "M7_float_horizontal_reassoc",
        z3.And(
            z3.Not(z3.fpIsNaN(f0)),
            z3.Not(z3.fpIsNaN(f1)),
            z3.Not(z3.fpIsNaN(f2)),
            z3.Not(z3.fpIsNaN(f3)),
            z3.fpToIEEEBV(sc_sum) != z3.fpToIEEEBV(vec_sum),
        ),
    )

    # M8: Fused FMA vs unfused mul+add differs in IEEE-754 rounding!
    fa, fb, fc = z3.FPs("fa fb fc", z3.Float32())
    unfused = z3.fpAdd(rm, z3.fpMul(rm, fa, fb), fc)
    fused = z3.fpFMA(rm, fa, fb, fc)
    runner.check_sat_mutation(
        "M8_fma_vs_unfused_mul_add",
        z3.And(
            z3.Not(z3.fpIsNaN(fa)),
            z3.Not(z3.fpIsNaN(fb)),
            z3.Not(z3.fpIsNaN(fc)),
            z3.fpToIEEEBV(unfused) != z3.fpToIEEEBV(fused),
        ),
    )


def main() -> int:
    t0 = time.monotonic()
    runner = ProofRunner()
    prove_v1_trip_count(runner)
    prove_v2_elemwise_maps(runner)
    prove_v3_reductions(runner)
    prove_v4_checked_overflow(runner)
    prove_v5_ieee754_floats(runner)
    dt = time.monotonic() - t0

    print(
        f"verify_vectorize.py: {runner.proved} UNSAT proofs passed, "
        f"{runner.mutations_caught}/10 SAT mutation self-checks caught in {dt:.2f}s"
    )
    if runner.failures:
        print(f"FAILED ({len(runner.failures)} failures)", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

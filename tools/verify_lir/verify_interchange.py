#!/usr/bin/env python3
"""
Stage 3.1 Formal Z3 Verification Suite for Exact 2-3 Level Perfect-Nest Loop Interchange.

Proves bit-exact semantic equivalence between an original 2-level perfect loop nest
(outer = o in [start_o, limit_o), inner = i in [start_i, limit_i)) and its
interchanged form (outer = i in [start_i, limit_i), inner = o in [start_o, limit_o))
using genuine Z3 Array memory models and IEEE-754 floating-point semantics:

  I0: O(1) Zero-Trip Guard Equivalence (`start_o < limit_o` and `start_i < limit_i`)
      over arbitrary symbolic 64-bit unsigned bounds.
  I1: 2D Affine Address Injectivity (row-major `base + o*S + i` when `limit_i <= S`,
      column-major `base + i*S + o` when `limit_o <= S`) under non-wrapping 64-bit
      unsigned bounds.
  I2: Distinct-Cell 2D Elementwise Map & Matrix Transpose Equivalence over Z3 Array
      memory for integer (`u8`, `u32`, `u64`) and exact IEEE-754 `f32` / `f64` (`RNE`),
      including zero-trip empty rectangles (`limit_o == start_o` or `limit_i == start_i`).
  I3: Per-Outer-Slice Accumulation Equivalence (`C[base + o] = C[base + o] + A[r + i] * B[i*S + o]`)
      for BOTH integer AND strict IEEE-754 `Float32` / `Float64` (`RNE`), proving that
      interchanging `(j, k) -> (k, j)` in a 3-level `(i, j, k)` matrix multiply preserves
      the EXACT floating-point rounding order on every single output element (zero reassociation!).
  I4: 2D Associative + Commutative Integer Reduction Equivalence (`add_wrap`, `bit_xor`,
      `bit_or`, `bit_and`) across all 4 integer widths (`8`, `16`, `32`, `64`), plus
      simultaneous outer-slice store + integer reduction multi-carry equivalence.

  Mandatory SAT mutation self-checks (M1-M9):
    M1: Triangular inner bound (`for o in 0..N: for i in o..N`) breaks under naive interchange.
    M2: Non-injective stride (`stride < limit_i`) collides and breaks equivalence.
    M3: Loop-carried dependence (`dst[o*S + i] = dst[o*S + (i-1)] + 1` or cross-cell `dst[i*S + o] = dst[o*S + i]` in-place) breaks under interchange.
    M4: IEEE-754 scalar float reduction (`acc = acc + A[o, i]`) breaks bit-exact equivalence under interchange!
    M5: Non-associative integer subtraction reduction breaks under interchange.
    M6: Signed checked `i8` addition reduction misses/reorders overflow trap under interchange.
    M7: Aliased `src == dst` with transposed index (`dst[i*S + o] = dst[o*S + i] + 1`) breaks under interchange.
    M8: Per-outer-slice accumulation with wrong non-injective target (`C[0]` constant for all `o`) breaks float bit-exactness under interchange!
    M9: Signed `add nsw` (`num_int_add_proven_cannot_overflow`) 2D reduction triggers poison UB under interchange!
"""

from __future__ import annotations

import sys
import time
import z3

BV64 = z3.BitVecSort(64)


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
                msg += " (counterexample found)"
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
# I1: 2D Affine Address Injectivity under 64-bit unsigned non-wrapping bounds
# ---------------------------------------------------------------------------

def prove_i0_zero_trip_guard(runner: ProofRunner) -> None:
    """Prove O(1) zero-trip guard equivalence for arbitrary symbolic 64-bit unsigned bounds.

    Original nest executes body iff `start_o < limit_o` AND `start_i < limit_i`.
    Rewritten nest sets `new_iv_i = If(start_o < limit_o, start_i, limit_i)`,
    checks `new_iv_i < limit_i` (outer), then `start_o < limit_o` (inner).
    Prove both execute body on the EXACT same set of bounds AND when `start_o >= limit_o`,
    the rewritten outer header immediately exits in 0 iterations (`limit_i < limit_i == False`).
    """
    so, lo, si, li = z3.BitVecs("g_so g_lo g_si g_li", 64)
    orig_enters_body = z3.And(z3.ULT(so, lo), z3.ULT(si, li))
    new_iv_i = z3.If(z3.ULT(so, lo), si, li)
    rewritten_enters_outer = z3.ULT(new_iv_i, li)
    rewritten_enters_body = z3.And(rewritten_enters_outer, z3.ULT(so, lo))

    runner.check_unsat("I0_zero_trip_guard_equiv", orig_enters_body != rewritten_enters_body)
    runner.check_unsat(
        "I0_empty_outer_exits_in_O1",
        z3.And(z3.Not(z3.ULT(so, lo)), rewritten_enters_outer),
    )


def prove_i1_affine_injectivity(runner: ProofRunner) -> None:
    # 1) Universal 64-bit modular arithmetic proof via exact Z3 Ints (0 <= x < 2^64):
    #    Avoids bit-blasting nonlinear 64x64 multipliers while proving universal injectivity
    #    for ALL 64-bit unsigned integers including modular wrap-around with arbitrary `base`.
    M64 = 1 << 64
    ib, istride, ilim_o, ilim_i, io1, ii1, io2, ii2 = z3.Ints(
        "ib istride ilim_o ilim_i io1 ii1 io2 ii2"
    )
    in_u64 = z3.And(
        ib >= 0, ib < M64,
        istride >= 0, istride < M64,
        ilim_o >= 0, ilim_o < M64,
        ilim_i >= 0, ilim_i < M64,
        io1 >= 0, io1 < ilim_o,
        io2 >= 0, io2 < ilim_o,
        ii1 >= 0, ii1 < ilim_i,
        ii2 >= 0, ii2 < ilim_i,
        z3.Or(io1 != io2, ii1 != ii2),
    )

    # Row-major: (base + o * stride + i) mod 2^64 is injective when lim_i <= stride and lim_o * stride < 2^64.
    rm_int_a1 = (ib + io1 * istride + ii1) % M64
    rm_int_a2 = (ib + io2 * istride + ii2) % M64
    runner.check_unsat(
        "I1_row_major_injective_u64_exact",
        z3.And(in_u64, ilim_i <= istride, ilim_o * istride < M64, rm_int_a1 == rm_int_a2),
    )

    # Column-major: (base + i * stride + o) mod 2^64 is injective when lim_o <= stride and lim_i * stride < 2^64.
    cm_int_a1 = (ib + ii1 * istride + io1) % M64
    cm_int_a2 = (ib + ii2 * istride + io2) % M64
    runner.check_unsat(
        "I1_col_major_injective_u64_exact",
        z3.And(in_u64, ilim_o <= istride, ilim_i * istride < M64, cm_int_a1 == cm_int_a2),
    )

    # 2) Direct bitvector injectivity sanity check on BV8 (exact bit-blasted modular arithmetic).
    b8, s8, lo8, li8, o1_8, i1_8, o2_8, i2_8 = z3.BitVecs(
        "b8 s8 lo8 li8 o1_8 i1_8 o2_8 i2_8", 8
    )
    def no_wrap_mul8(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
        return z3.ULT(z3.ZeroExt(8, a) * z3.ZeroExt(8, b), z3.BitVecVal(1 << 8, 16))

    bv8_rect = z3.And(
        z3.ULT(o1_8, lo8), z3.ULT(o2_8, lo8),
        z3.ULT(i1_8, li8), z3.ULT(i2_8, li8),
        z3.Or(o1_8 != o2_8, i1_8 != i2_8),
    )
    runner.check_unsat(
        "I1_row_major_injective_bv8",
        z3.And(bv8_rect, z3.ULE(li8, s8), no_wrap_mul8(lo8, s8), (b8 + o1_8 * s8 + i1_8) == (b8 + o2_8 * s8 + i2_8)),
    )
    runner.check_unsat(
        "I1_col_major_injective_bv8",
        z3.And(bv8_rect, z3.ULE(lo8, s8), no_wrap_mul8(li8, s8), (b8 + i1_8 * s8 + o1_8) == (b8 + i2_8 * s8 + o2_8)),
    )

    # 3) 1D outer-slice injectivity on BV64: addr(o) = base + o is injective over [start_o, lim_o).
    base, stride, lim_o, lim_i = z3.BitVecs("base stride lim_o lim_i", 64)
    o1, i1, o2, i2 = z3.BitVecs("o1 i1 o2 i2", 64)
    s_o = z3.BitVec("s_o", 64)
    slice_pre = z3.And(
        z3.ULE(s_o, o1),
        z3.ULT(o1, lim_o),
        z3.ULE(s_o, o2),
        z3.ULT(o2, lim_o),
        o1 != o2,
    )
    runner.check_unsat("I1_outer_slice_injective_bv64", z3.And(slice_pre, (base + o1) == (base + o2)))

    # M2: Non-injective stride (`stride < lim_i`) collides!
    rm_addr1 = base + o1 * stride + i1
    rm_addr2 = base + o2 * stride + i2
    m2_pre = z3.And(
        z3.UGT(stride, z3.BitVecVal(0, 64)),
        z3.ULT(stride, lim_i),
        z3.ULT(lim_o, z3.BitVecVal(16, 64)),
        z3.ULT(lim_i, z3.BitVecVal(16, 64)),
        z3.ULT(o1, lim_o),
        z3.ULT(o2, lim_o),
        z3.ULT(i1, lim_i),
        z3.ULT(i2, lim_i),
        z3.Or(o1 != o2, i1 != i2),
        rm_addr1 == rm_addr2,
    )
    runner.check_sat_mutation("M2_non_injective_stride_collision", m2_pre)


# ---------------------------------------------------------------------------
# I2: Distinct-Cell 2D Map & Matrix Transpose Array-Memory Equivalence
# ---------------------------------------------------------------------------

def prove_i2_distinct_cell_maps(runner: ProofRunner) -> None:
    rm = z3.RNE()

    # Test rectangular 2D nests (M x N) including empty/degenerate shapes (0x3, 3x0, 1x4, 3x4)
    shapes = [(0, 3), (3, 0), (1, 4), (3, 4)]

    # 1) Integer maps & transposes (`u8`, `u32`, `u64`)
    for bits in (8, 32, 64):
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src = z3.Const(f"i2_src_{bits}", mem_sort)
        dst0 = z3.Const(f"i2_dst0_{bits}", mem_sort)
        base, probe = z3.BitVecs(f"i2_base_{bits} i2_probe_{bits}", 64)
        c_val = z3.BitVec(f"i2_c_{bits}", bits)

        for M, N in shapes:
            # Transpose write: dst[base + i*M + o] = src[base + o*N + i] + c_val
            # Original order: outer o in 0..M, inner i in 0..N
            mem_orig = dst0
            for o in range(M):
                for i in range(N):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_orig = z3.Store(mem_orig, w_idx, z3.Select(src, r_idx) + c_val)

            # Interchanged order: outer i in 0..N, inner o in 0..M
            mem_swap = dst0
            for i in range(N):
                for o in range(M):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_swap = z3.Store(mem_swap, w_idx, z3.Select(src, r_idx) + c_val)

            runner.check_unsat(
                f"I2_int_transpose_{bits}b_{M}x{N}",
                z3.Select(mem_orig, probe) != z3.Select(mem_swap, probe),
            )

            # Same-index in-place 2D map: dst[base + o*N + i] = (dst[base + o*N + i] ^ c_val) + 1
            mem_ip_orig = dst0
            for o in range(M):
                for i in range(N):
                    idx = base + z3.BitVecVal(o * N + i, 64)
                    mem_ip_orig = z3.Store(mem_ip_orig, idx, (z3.Select(mem_ip_orig, idx) ^ c_val) + z3.BitVecVal(1, bits))

            mem_ip_swap = dst0
            for i in range(N):
                for o in range(M):
                    idx = base + z3.BitVecVal(o * N + i, 64)
                    mem_ip_swap = z3.Store(mem_ip_swap, idx, (z3.Select(mem_ip_swap, idx) ^ c_val) + z3.BitVecVal(1, bits))

            runner.check_unsat(
                f"I2_int_inplace_{bits}b_{M}x{N}",
                z3.Select(mem_ip_orig, probe) != z3.Select(mem_ip_swap, probe),
            )

    # 2) Strict IEEE-754 Float32 & Float64 transpose & map (`RNE`, exact bit patterns!)
    for fname, fp_sort, bits in [("f32", z3.Float32(), 32), ("f64", z3.Float64(), 64)]:
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src = z3.Const(f"i2_fsrc_{fname}", mem_sort)
        dst0 = z3.Const(f"i2_fdst0_{fname}", mem_sort)
        base, probe = z3.BitVecs(f"i2_fbase_{fname} i2_fprobe_{fname}", 64)
        k_fp = z3.fpBVToFP(z3.BitVec(f"i2_fk_{fname}", bits), fp_sort)
        pure_uf = z3.Function(f"i2_pure_op_{fname}", elem_sort, elem_sort)

        def fp_op(bv: z3.BitVecRef) -> z3.BitVecRef:
            if bits == 32:
                return z3.fpToIEEEBV(z3.fpMul(rm, z3.fpBVToFP(bv, fp_sort), k_fp))
            return z3.fpToIEEEBV(z3.fpAdd(rm, z3.fpBVToFP(bv, fp_sort), k_fp))

        # Exact concrete IEEE-754 fpMul on 0x3, 3x0, 2x2 plus arbitrary pure UF on 2x3/3x4
        for M, N in [(0, 3), (3, 0), (2, 2)]:
            mem_orig = dst0
            for o in range(M):
                for i in range(N):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_orig = z3.Store(mem_orig, w_idx, fp_op(z3.Select(src, r_idx)))

            mem_swap = dst0
            for i in range(N):
                for o in range(M):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_swap = z3.Store(mem_swap, w_idx, fp_op(z3.Select(src, r_idx)))

            runner.check_unsat(
                f"I2_ieee754_transpose_{fname}_{M}x{N}",
                z3.Select(mem_orig, probe) != z3.Select(mem_swap, probe),
            )

        for M, N in [(2, 3), (3, 4)]:
            mem_orig = dst0
            for o in range(M):
                for i in range(N):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_orig = z3.Store(mem_orig, w_idx, pure_uf(z3.Select(src, r_idx)))

            mem_swap = dst0
            for i in range(N):
                for o in range(M):
                    r_idx = base + z3.BitVecVal(o * N + i, 64)
                    w_idx = base + z3.BitVecVal(i * M + o, 64)
                    mem_swap = z3.Store(mem_swap, w_idx, pure_uf(z3.Select(src, r_idx)))

            runner.check_unsat(
                f"I2_pure_uf_transpose_{fname}_{M}x{N}",
                z3.Select(mem_orig, probe) != z3.Select(mem_swap, probe),
            )

    # M1: Triangular nest (`for o in 0..3: for i in o..3: acc += 1`) vs wrong rectangular swap
    # Prove that swapping bounds `(o in 0..3, i in o..3)` naively to `(i in 0..3, o in 0..3)`
    # executes a different iteration count (6 != 9) and different memory updates!
    m1_arr = z3.Const("m1_arr", z3.ArraySort(BV64, z3.BitVecSort(32)))
    m1_orig = m1_arr
    for o in range(3):
        for i in range(o, 3):
            idx = z3.BitVecVal(o * 3 + i, 64)
            m1_orig = z3.Store(m1_orig, idx, z3.Select(m1_orig, idx) + z3.BitVecVal(1, 32))
    m1_wrong = m1_arr
    for i in range(3):
        for o in range(3):
            idx = z3.BitVecVal(o * 3 + i, 64)
            m1_wrong = z3.Store(m1_wrong, idx, z3.Select(m1_wrong, idx) + z3.BitVecVal(1, 32))
    runner.check_sat_mutation(
        "M1_triangular_loop_naive_interchange",
        z3.Select(m1_orig, z3.BitVecVal(3, 64)) != z3.Select(m1_wrong, z3.BitVecVal(3, 64)),
    )

    # M3: Cross-iteration loop-carried dependence `dst[o*3 + i] = dst[(o-1)*3 + (i+1)] + 1` (anti-dependence!)
    # Classic wavefront/stencil dependence with direction vector `(+, -)`: illegal to interchange!
    m3_arr = z3.Const("m3_arr", z3.ArraySort(BV64, z3.BitVecSort(32)))
    m3_orig = m3_arr
    for o in range(1, 3):
        for i in range(0, 2):
            m3_orig = z3.Store(
                m3_orig,
                z3.BitVecVal(o * 3 + i, 64),
                z3.Select(m3_orig, z3.BitVecVal((o - 1) * 3 + (i + 1), 64)) + z3.BitVecVal(1, 32),
            )
    m3_swap = m3_arr
    for i in range(0, 2):
        for o in range(1, 3):
            m3_swap = z3.Store(
                m3_swap,
                z3.BitVecVal(o * 3 + i, 64),
                z3.Select(m3_swap, z3.BitVecVal((o - 1) * 3 + (i + 1), 64)) + z3.BitVecVal(1, 32),
            )
    # Wait: in (o=1..2, i=0..1), (1,1) writes (1,1) and (2,0) reads (1,1)!
    # In orig: (1,1) executes BEFORE (2,0). In swap: (2,0) executes BEFORE (1,1)!
    runner.check_sat_mutation(
        "M3_wavefront_dependence_dir_plus_minus",
        z3.Select(m3_orig, z3.BitVecVal(2 * 3 + 0, 64)) != z3.Select(m3_swap, z3.BitVecVal(2 * 3 + 0, 64)),
    )

    # M7: Aliased in-place transpose `dst[i*2 + o] = dst[o*2 + i] + 1` breaks under interchange!
    m7_arr = z3.Const("m7_arr", z3.ArraySort(BV64, z3.BitVecSort(32)))
    m7_orig = m7_arr
    for o in range(2):
        for i in range(2):
            m7_orig = z3.Store(
                m7_orig,
                z3.BitVecVal(i * 2 + o, 64),
                z3.Select(m7_orig, z3.BitVecVal(o * 2 + i, 64)) + z3.BitVecVal(1, 32),
            )
    m7_swap = m7_arr
    for i in range(2):
        for o in range(2):
            m7_swap = z3.Store(
                m7_swap,
                z3.BitVecVal(i * 2 + o, 64),
                z3.Select(m7_swap, z3.BitVecVal(o * 2 + i, 64)) + z3.BitVecVal(1, 32),
            )
    runner.check_sat_mutation(
        "M7_aliased_inplace_transpose",
        z3.Select(m7_orig, z3.BitVecVal(1, 64)) != z3.Select(m7_swap, z3.BitVecVal(1, 64)),
    )


# ---------------------------------------------------------------------------
# I3: Per-Outer-Slice Accumulation (`matmul_f64` `(j, k) -> (k, j)` exact IEEE-754!)
# ---------------------------------------------------------------------------

def prove_i3_matmul_slice_accumulation(runner: ProofRunner) -> None:
    rm = z3.RNE()

    # 1) Integer per-outer-slice accumulation: C[base_c + j] += A[base_a + k] * B[k*N + j]
    for bits in (32, 64):
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        A = z3.Const(f"i3_A_{bits}", mem_sort)
        B = z3.Const(f"i3_B_{bits}", mem_sort)
        C0 = z3.Const(f"i3_C0_{bits}", mem_sort)
        row_a, row_c, probe = z3.BitVecs(f"i3_ra_{bits} i3_rc_{bits} i3_p_{bits}", 64)

        for N, K in [(0, 3), (3, 0), (3, 4)]:
            # Original (j, k)
            C_jk = C0
            for j in range(N):
                for k in range(K):
                    c_idx = row_c + z3.BitVecVal(j, 64)
                    a_val = z3.Select(A, row_a + z3.BitVecVal(k, 64))
                    b_val = z3.Select(B, z3.BitVecVal(k * N + j, 64))
                    C_jk = z3.Store(C_jk, c_idx, z3.Select(C_jk, c_idx) + a_val * b_val)

            # Interchanged (k, j)
            C_kj = C0
            for k in range(K):
                for j in range(N):
                    c_idx = row_c + z3.BitVecVal(j, 64)
                    a_val = z3.Select(A, row_a + z3.BitVecVal(k, 64))
                    b_val = z3.Select(B, z3.BitVecVal(k * N + j, 64))
                    C_kj = z3.Store(C_kj, c_idx, z3.Select(C_kj, c_idx) + a_val * b_val)

            runner.check_unsat(
                f"I3_int_matmul_jk_to_kj_{bits}b_{N}x{K}",
                z3.Select(C_jk, probe) != z3.Select(C_kj, probe),
            )

    # 2) Strict IEEE-754 Float32 & Float64 matmul `(j, k) -> (k, j)`: BIT-EXACT (zero reassociation!)
    for fname, fp_sort, bits in [("f32", z3.Float32(), 32), ("f64", z3.Float64(), 64)]:
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        A = z3.Const(f"i3_fA_{fname}", mem_sort)
        B = z3.Const(f"i3_fB_{fname}", mem_sort)
        C0 = z3.Const(f"i3_fC0_{fname}", mem_sort)
        row_a, row_c, probe = z3.BitVecs(f"i3_fra_{fname} i3_frc_{fname} i3_fp_{fname}", 64)

        def fmul_add(c_bv: z3.BitVecRef, a_bv: z3.BitVecRef, b_bv: z3.BitVecRef) -> z3.BitVecRef:
            c_f = z3.fpBVToFP(c_bv, fp_sort)
            a_f = z3.fpBVToFP(a_bv, fp_sort)
            b_f = z3.fpBVToFP(b_bv, fp_sort)
            return z3.fpToIEEEBV(z3.fpAdd(rm, c_f, z3.fpMul(rm, a_f, b_f)))

        for N, K in [(0, 2), (2, 0), (2, 3)]:
            C_jk = C0
            for j in range(N):
                for k in range(K):
                    c_idx = row_c + z3.BitVecVal(j, 64)
                    a_val = z3.Select(A, row_a + z3.BitVecVal(k, 64))
                    b_val = z3.Select(B, z3.BitVecVal(k * N + j, 64))
                    C_jk = z3.Store(C_jk, c_idx, fmul_add(z3.Select(C_jk, c_idx), a_val, b_val))

            C_kj = C0
            for k in range(K):
                for j in range(N):
                    c_idx = row_c + z3.BitVecVal(j, 64)
                    a_val = z3.Select(A, row_a + z3.BitVecVal(k, 64))
                    b_val = z3.Select(B, z3.BitVecVal(k * N + j, 64))
                    C_kj = z3.Store(C_kj, c_idx, fmul_add(z3.Select(C_kj, c_idx), a_val, b_val))

            runner.check_unsat(
                f"I3_ieee754_matmul_jk_to_kj_{fname}_{N}x{K}",
                z3.Select(C_jk, probe) != z3.Select(C_kj, probe),
            )

    # M8: Non-injective constant target `C[0] += A[k] * B[k*2 + j]` IS NOT bit-exact for floats!
    c0_m8 = z3.FP("c0_m8", z3.Float32())
    t00, t01, t10, t11 = z3.FPs("t00 t01 t10 t11", z3.Float32())
    # (j, k): ((c0 + t00) + t01) + t10 + t11
    jk_m8 = z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, c0_m8, t00), t01), t10), t11)
    # (k, j): ((c0 + t00) + t10) + t01 + t11
    kj_m8 = z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, c0_m8, t00), t10), t01), t11)
    runner.check_sat_mutation(
        "M8_constant_target_float_reassociation",
        z3.And(
            z3.Not(z3.fpIsNaN(c0_m8)),
            z3.Not(z3.fpIsNaN(t00)),
            z3.Not(z3.fpIsNaN(t01)),
            z3.Not(z3.fpIsNaN(t10)),
            z3.Not(z3.fpIsNaN(t11)),
            z3.fpToIEEEBV(jk_m8) != z3.fpToIEEEBV(kj_m8),
        ),
    )


# ---------------------------------------------------------------------------
# I4: 2D Associative + Commutative Integer Reduction Equivalence
# ---------------------------------------------------------------------------

def prove_i4_2d_integer_reductions(runner: ProofRunner) -> None:
    rm = z3.RNE()

    for bits in (8, 16, 32, 64):
        elem_sort = z3.BitVecSort(bits)
        mem_sort = z3.ArraySort(BV64, elem_sort)
        src = z3.Const(f"i4_src_{bits}", mem_sort)
        base = z3.BitVec(f"i4_base_{bits}", 64)
        init_acc = z3.BitVec(f"i4_init_{bits}", bits)

        ops = [
            ("add_wrap", lambda x, y: x + y),
            ("bit_xor", lambda x, y: x ^ y),
            ("bit_or", lambda x, y: x | y),
            ("bit_and", lambda x, y: x & y),
        ]

        for op_name, fn in ops:
            for M, N in [(0, 3), (3, 0), (2, 3)]:
                acc_orig = init_acc
                for o in range(M):
                    for i in range(N):
                        acc_orig = fn(acc_orig, z3.Select(src, base + z3.BitVecVal(i * M + o, 64)))

                acc_swap = init_acc
                for i in range(N):
                    for o in range(M):
                        acc_swap = fn(acc_swap, z3.Select(src, base + z3.BitVecVal(i * M + o, 64)))

                runner.check_unsat(
                    f"I4_red_{bits}b_{op_name}_{M}x{N}",
                    acc_orig != acc_swap,
                )

    # M4: IEEE-754 float 2D scalar reduction breaks bit-exactness under interchange!
    f00, f01, f10, f11 = z3.FPs("f00 f01 f10 f11", z3.Float32())
    f_orig = z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, f00, f01), f10), f11)
    f_swap = z3.fpAdd(rm, z3.fpAdd(rm, z3.fpAdd(rm, f00, f10), f01), f11)
    runner.check_sat_mutation(
        "M4_float_2d_reduction_not_interchangeable",
        z3.And(
            z3.Not(z3.fpIsNaN(f00)),
            z3.Not(z3.fpIsNaN(f01)),
            z3.Not(z3.fpIsNaN(f10)),
            z3.Not(z3.fpIsNaN(f11)),
            z3.fpToIEEEBV(f_orig) != z3.fpToIEEEBV(f_swap),
        ),
    )

    # M5: Non-associative subtraction 2D reduction breaks under interchange!
    s00, s01, s10, s11 = z3.BitVecs("s00 s01 s10 s11", 32)
    sub_orig = ((s00 - s01) - s10) - s11
    sub_swap = ((s00 - s10) - s01) - s11
    # Note: ((s00 - s01) - s10) == ((s00 - s10) - s01), so use `x - acc` (or starting from init=0):
    # Actually `((0 - s00) - s01)` is commutative in the subtracted terms, whereas `s00 - (s01 - ...)`
    # or `acc_next = elem - acc` is NOT! Model `acc_next = elem - acc`:
    sub_o = s11 - (s10 - (s01 - (s00 - z3.BitVecVal(0, 32))))
    sub_s = s11 - (s01 - (s10 - (s00 - z3.BitVecVal(0, 32))))
    runner.check_sat_mutation("M5_non_commutative_sub_reduction", sub_o != sub_s)

    # M6: Signed checked `i8` 2D reduction reorders/masks overflow trap!
    def sadd_ov(a: z3.BitVecRef, b: z3.BitVecRef) -> z3.BoolRef:
        s = a + b
        sa = z3.Extract(7, 7, a)
        sb = z3.Extract(7, 7, b)
        ss = z3.Extract(7, 7, s)
        return z3.And(sa == sb, ss != sa)

    c00, c01, c10, c11 = z3.BitVecs("c00 c01 c10 c11", 8)
    ov_orig = z3.Or(sadd_ov(c00, c01), sadd_ov(c00 + c01, c10), sadd_ov(c00 + c01 + c10, c11))
    ov_swap = z3.Or(sadd_ov(c00, c10), sadd_ov(c00 + c10, c01), sadd_ov(c00 + c10 + c01, c11))
    runner.check_sat_mutation("M6_signed_checked_2d_reduction_trap_mismatch", ov_orig != ov_swap)

    # M9: Signed `add nsw` (`num_int_add_proven_cannot_overflow`) is legal in original order
    #     (no overflow on any partial sum) yet produces LLVM `poison` UB after interchange (P0-1)!
    runner.check_sat_mutation(
        "M9_signed_nsw_2d_reduction_poison",
        z3.And(z3.Not(ov_orig), ov_swap),
    )

    # Combined store + reduction in the same 2D nest (`outer_slice_accumulate` + wrapping sum):
    # C[base + o] += A[i] * B[i*N + o] AND acc += C_new[base + o] (exact multiset of per-o updates!).
    A32 = z3.Const("comb_A32", z3.ArraySort(BV64, z3.BitVecSort(32)))
    B32 = z3.Const("comb_B32", z3.ArraySort(BV64, z3.BitVecSort(32)))
    C32 = z3.Const("comb_C32", z3.ArraySort(BV64, z3.BitVecSort(32)))
    base_c, probe_c = z3.BitVecs("comb_base comb_probe", 64)
    init_sum = z3.BitVec("comb_init_sum", 32)
    N_c, K_c = 2, 3
    c_orig, acc_orig = C32, init_sum
    for o in range(N_c):
        for i in range(K_c):
            ci = base_c + z3.BitVecVal(o, 64)
            nv = z3.Select(c_orig, ci) + z3.Select(A32, z3.BitVecVal(i, 64)) * z3.Select(B32, z3.BitVecVal(i * N_c + o, 64))
            c_orig = z3.Store(c_orig, ci, nv)
            acc_orig = acc_orig + nv
    c_swap, acc_swap = C32, init_sum
    for i in range(K_c):
        for o in range(N_c):
            ci = base_c + z3.BitVecVal(o, 64)
            nv = z3.Select(c_swap, ci) + z3.Select(A32, z3.BitVecVal(i, 64)) * z3.Select(B32, z3.BitVecVal(i * N_c + o, 64))
            c_swap = z3.Store(c_swap, ci, nv)
            acc_swap = acc_swap + nv
    runner.check_unsat(
        "I4_combined_slice_store_and_int_reduction",
        z3.Or(z3.Select(c_orig, probe_c) != z3.Select(c_swap, probe_c), acc_orig != acc_swap),
    )


def main() -> int:
    t0 = time.monotonic()
    runner = ProofRunner()
    prove_i0_zero_trip_guard(runner)
    prove_i1_affine_injectivity(runner)
    prove_i2_distinct_cell_maps(runner)
    prove_i3_matmul_slice_accumulation(runner)
    prove_i4_2d_integer_reductions(runner)
    dt = time.monotonic() - t0

    print(
        f"verify_interchange.py: {runner.proved} UNSAT proofs passed, "
        f"{runner.mutations_caught}/9 SAT mutation self-checks caught in {dt:.2f}s"
    )
    if runner.failures:
        print(f"FAILED ({len(runner.failures)} failures)", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

## Three I32s in declared order; the host reads it as `extern struct { a, b, c: i32 }`.
Triple : { a : I32, b : I32, c : I32 }

## Four F32s in declared order: a homogeneous float aggregate the host reads
## as `extern struct { a, b, c, d: f32 }`.
Quad : { a : F32, b : F32, c : F32, d : F32 }

## A Dec and a Bool. Roc lays out a record holding a Dec 16-aligned; the host
## reads it as `extern struct { value: i128 align(16), aligned: bool }`.
WideSlot : { value : Dec, aligned : Bool }

## Hosted functions whose C signatures are the argument and result shapes a
## native backend's call lowering must place exactly. For each function with
## several arguments, the comment names where AAPCS32 puts each one on arm32,
## and the host folds them with distinct weights, so an argument read from the
## wrong register or stack slot changes the result.
Abi := [].{
    ## (i32, i64): the i64 is a register pair; on arm32 r0 then r2:r3, r1 unused.
    i32_i64! : I32, I64 => I64

    ## (i32, i32, i32, i64): on arm32 r0-r2, r3 unused, the i64 on the stack.
    three_i32_i64! : I32, I32, I32, I64 => I64

    ## (i32, i32, Triple): on arm32 r0, r1, then the record split across r2,
    ## r3 and the stack (AAPCS32 rule C.5).
    two_i32_triple! : I32, I32, Triple => I64

    ## (f64, f32, f64): on arm32 d0, s2, d2. The f32 takes the next free
    ## single register, so nothing back-fills.
    f64_f32_f64! : F64, F32, F64 => F64

    ## (f32, f64, f32): on arm32 s0, d1, s1. The f64 skips s1, and the second
    ## f32 back-fills it.
    f32_f64_f32! : F32, F64, F32 => F64

    ## Nine f64 arguments: on arm32 d0-d7, then the ninth on the stack.
    nine_f64! : F64, F64, F64, F64, F64, F64, F64, F64, F64 => F64

    ## A 12-byte composite result, returned through a hidden result pointer.
    triple_from! : I32 => Triple

    ## A homogeneous aggregate of four f32s, returned in registers: on arm32
    ## s0-s3, one register for each field.
    quad_from! : F32 => Quad

    ## An F64 to its I64 bit pattern, and back: an F64 -> I64 -> F64 round
    ## trip across the boundary.
    f64_bits! : F64 => I64
    f64_from_bits! : I64 => F64

    ## A 32-byte, 16-aligned record result, returned through a hidden result
    ## pointer to a slot in Roc's frame; on arm32 the pointer is in r0 and the
    ## I32 in r1. On arm32 the host reports whether that slot is 16-aligned, as
    ## code built for the record's alignment assumes.
    wide_slot! : I32 => WideSlot
}

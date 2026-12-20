//! Ported low-level eval coverage from origin/main into the inspect-only runner.

const TestCase = @import("parallel_runner.zig").TestCase;

/// A closed erased forwarder defers two scalar tuples. The corresponding LIR
/// producer test pins their complete packet widths at both target word sizes.
fn pendingPacketBoundarySource(comptime fields: usize, comptime scalar: enum { u16, u32 }) []const u8 {
    const name = switch (scalar) {
        .u16 => "U16",
        .u32 => "U32",
    };
    const conversion = switch (scalar) {
        .u16 => "to_u16_wrap",
        .u32 => "to_u32_wrap",
    };
    const tuples = comptime blk: {
        var ty: []const u8 = "(";
        var value: []const u8 = "(";
        var different: []const u8 = "(";
        for (0..fields) |index| {
            const separator = if (index == 0) "" else ", ";
            ty = ty ++ separator ++ name;
            value = value ++ separator ++ "value";
            different = different ++ separator ++ if (index + 1 == fields) "value.plus_wrap(1)" else "value";
        }
        break :blk .{ .ty = ty ++ ")", .value = value ++ ")", .different = different ++ ")" };
    };
    return "{\n" ++
        "Packet : " ++ tuples.ty ++ "\n" ++
        "equal : Packet, Packet -> Bool\nequal = |a, b| a == b\n" ++
        "forward : Box((Packet, Packet -> Bool)), Packet, Packet -> Bool\n" ++
        "forward = |boxed, a, b| Box.unbox(boxed)(a, b)\n" ++
        "units = List.repeat(65.U16, 64)\n" ++
        "value = List.len(units)." ++ conversion ++ "()\n" ++
        "first = " ++ tuples.value ++ "\nsecond = " ++ tuples.value ++ "\n" ++
        "different = " ++ tuples.different ++ "\nboxed = Box.box(equal)\n" ++
        "(forward(boxed, first, second), forward(boxed, first, different), units.get(0))\n}";
}

const wide_utf_le_test_prefix =
    \\{
    \\utf16_bytes : List(U16) -> List(U8)
    \\utf16_bytes = |units| {
    \\    var $bytes = List.with_capacity(List.len(units) * 2)
    \\    for unit in units {
    \\        $bytes = $bytes.append(unit.to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(8).to_u8_wrap())
    \\    }
    \\    $bytes
    \\}
    \\utf32_bytes : List(U32) -> List(U8)
    \\utf32_bytes = |units| {
    \\    var $bytes = List.with_capacity(List.len(units) * 4)
    \\    for unit in units {
    \\        $bytes = $bytes.append(unit.to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(8).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(16).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(24).to_u8_wrap())
    \\    }
    \\    $bytes
    \\}
;

const wide_utf_be_test_prefix =
    \\{
    \\utf16_bytes : List(U16) -> List(U8)
    \\utf16_bytes = |units| {
    \\    var $bytes = List.with_capacity(List.len(units) * 2)
    \\    for unit in units {
    \\        $bytes = $bytes.append(unit.shr_wrap(8).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.to_u8_wrap())
    \\    }
    \\    $bytes
    \\}
    \\utf32_bytes : List(U32) -> List(U8)
    \\utf32_bytes = |units| {
    \\    var $bytes = List.with_capacity(List.len(units) * 4)
    \\    for unit in units {
    \\        $bytes = $bytes.append(unit.shr_wrap(24).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(16).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.shr_wrap(8).to_u8_wrap())
    \\        $bytes = $bytes.append(unit.to_u8_wrap())
    \\    }
    \\    $bytes
    \\}
;

const erased_callable_same_capture_reuse_source =
    \\{
    \\    make_boxed : Box(I64) -> Box(({} -> ({} -> I64)))
    \\    make_boxed = |state| Box.box(|_| |_| Box.unbox(state))
    \\
    \\    value = Box.unbox(make_boxed(Box.box(42)))({})({})
    \\    if value == 42 { "ok" } else { "wrong" }
    \\}
;

const erased_callable_long_owner_chain_source =
    \\{
    \\    make_boxed : Box(I64) -> Box(({} -> ({} -> I64)))
    \\    make_boxed = |state| Box.box(|_| |_| Box.unbox(state))
    \\
    \\    a00 = make_boxed(Box.box(42))
    \\    a01 = a00
    \\    a02 = a01
    \\    a03 = a02
    \\    a04 = a03
    \\    a05 = a04
    \\    a06 = a05
    \\    a07 = a06
    \\    a08 = a07
    \\    a09 = a08
    \\    a10 = a09
    \\    a11 = a10
    \\    a12 = a11
    \\    a13 = a12
    \\    a14 = a13
    \\    a15 = a14
    \\    a16 = a15
    \\    a17 = a16
    \\    a18 = a17
    \\    a19 = a18
    \\    a20 = a19
    \\    a21 = a20
    \\    a22 = a21
    \\    a23 = a22
    \\    a24 = a23
    \\    a25 = a24
    \\    a26 = a25
    \\    a27 = a26
    \\    a28 = a27
    \\    a29 = a28
    \\    a30 = a29
    \\    a31 = a30
    \\    a32 = a31
    \\    a33 = a32
    \\    a34 = a33
    \\    a35 = a34
    \\    a36 = a35
    \\    a37 = a36
    \\    a38 = a37
    \\    a39 = a38
    \\    value = Box.unbox(a39)({})({})
    \\    if value == 42 { "ok" } else { "wrong" }
    \\}
;

const erased_callable_aggregate_result_reuse_source =
    \\{
    \\    make_boxed : Box(I64) -> Box(({} -> { next : ({} -> I64), observed : I64 }))
    \\    make_boxed = |state| Box.box(|_| {
    \\        next_state = Box.box(Box.unbox(state) + 1)
    \\        { next: |_| Box.unbox(next_state), observed: Box.unbox(state) }
    \\    })
    \\
    \\    result = Box.unbox(make_boxed(Box.box(41)))({})
    \\    if result.observed == 41 and (result.next)({}) == 42 { "ok" } else { "wrong" }
    \\}
;

const erased_callable_aggregate_shared_source =
    \\{
    \\    make_boxed : Box(I64) -> Box(({} -> { next : ({} -> I64), observed : I64 }))
    \\    make_boxed = |state| Box.box(|_| {
    \\        next_state = Box.box(Box.unbox(state) + 1)
    \\        { next: |_| Box.unbox(next_state), observed: Box.unbox(state) }
    \\    })
    \\
    \\    shared = make_boxed(Box.box(41))
    \\    first = Box.unbox(shared)({})
    \\    second = Box.unbox(shared)({})
    \\    if first.observed == 41 and (first.next)({}) == 42 and second.observed == 41 and (second.next)({}) == 42 { "ok" } else { "wrong" }
    \\}
;

const erased_callable_tagged_aggregate_reuse_source =
    \\Machine := [Machine(Box((U64 -> Step)))]
    \\Step := [Emit({ machine : Machine, observed : U64 }), End]
    \\
    \\from_state : U64 -> Machine
    \\from_state = |state| Machine(Box.box(|wake| {
    \\    if state == 0 {
    \\        End
    \\    } else {
    \\        next = from_state(state - 1)
    \\        Emit({ machine: next, observed: state + wake })
    \\    }
    \\}))
    \\
    \\main =
    \\    match from_state(1) {
    \\        Machine(boxed) =>
    \\            match (Box.unbox(boxed))(41) {
    \\                Emit({ machine, observed }) =>
    \\                    match machine {
    \\                        Machine(next) =>
    \\                            match (Box.unbox(next))(0) {
    \\                                End => if observed == 42 { "ok" } else { "wrong" }
    \\                                Emit(_) => "wrong"
    \\                            }
    \\                    }
    \\                End => "wrong"
    \\            }
    \\    }
;

const erased_callable_mixed_demand_tag_source =
    \\Choice := [One({ next : ({} -> U64), observed : U64 }), Two({ first : ({} -> U64), second : ({} -> U64) })]
    \\
    \\make_boxed : Box(U64) -> Box(({} -> Choice))
    \\make_boxed = |state| Box.box(|_| {
    \\    next_state = Box.box(Box.unbox(state) + 1)
    \\    if Box.unbox(state) == 0 {
    \\        Two({ first: |_| Box.unbox(next_state), second: |_| Box.unbox(next_state) })
    \\    } else {
    \\        One({ next: |_| Box.unbox(next_state), observed: Box.unbox(state) })
    \\    }
    \\})
    \\
    \\main =
    \\    match (Box.unbox(make_boxed(Box.box(41))))({}) {
    \\        One({ next, observed }) => if observed == 41 and next({}) == 42 { "ok" } else { "wrong" }
    \\        Two(_) => "wrong"
    \\    }
;

/// Public value `tests`.
pub const tests = [_]TestCase{
    .{
        .name = "low_level - F32.from_bits to_bits roundtrip finite",
        .source =
        \\{
        \\bits = 1069547520
        \\F32.to_bits(F32.from_bits(bits))
        \\}
        ,
        .expected = .{ .inspect_str = "1069547520" },
    },
    .{
        .name = "low_level - F32.to_bits collapses every NaN representation",
        .source =
        \\{
        \\F32.to_bits(F32.from_bits(2143289345)) == 2143289344
        \\    and F32.to_bits(F32.from_bits(4290772993)) == 2143289344
        \\    and F32.to_bits(F32.from_bits(2139095041)) == 2143289344
        \\    and F32.to_bits(F32.from_bits(4286578689)) == 2143289344
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64.from_bits to_bits roundtrip finite",
        .source =
        \\{
        \\bits = 4609434218613702656
        \\F64.to_bits(F64.from_bits(bits))
        \\}
        ,
        .expected = .{ .inspect_str = "4609434218613702656" },
    },
    .{
        .name = "low_level - F64.to_bits collapses every NaN representation",
        .source =
        \\{
        \\F64.to_bits(F64.from_bits(9221120237041090561)) == 9221120237041090560
        \\    and F64.to_bits(F64.from_bits(18444492273895866369)) == 9221120237041090560
        \\    and F64.to_bits(F64.from_bits(9218868437227405313)) == 9221120237041090560
        \\    and F64.to_bits(F64.from_bits(18442240474082181121)) == 9221120237041090560
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - float to_str collapses NaN signs and payloads",
        .source =
        \\{
        \\F32.to_str(F32.from_bits(2143289345)) == "nan"
        \\    and F32.to_str(F32.from_bits(4290772993)) == "nan"
        \\    and F32.to_str(F32.from_bits(4286578689)) == "nan"
        \\    and F64.to_str(F64.from_bits(9221120237041090561)) == "nan"
        \\    and F64.to_str(F64.from_bits(18444492273895866369)) == "nan"
        \\    and F64.to_str(F64.from_bits(18442240474082181121)) == "nan"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - JSON encoding classifies every NaN representation identically",
        .source_kind = .module,
        .source =
        \\f32_result : Try(Str, [Infinity, NaN, NegativeInfinity])
        \\f32_result = Json.to_str_try(F32.from_bits(4286578689))
        \\f64_result : Try(Str, [Infinity, NaN, NegativeInfinity])
        \\f64_result = Json.to_str_try(F64.from_bits(18444492273895866369))
        \\main = f32_result == Err(NaN) and f64_result == Err(NaN)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - float hashes collapse NaN signs and payloads",
        .source_kind = .module,
        .source =
        \\F32Key := { value : F32 }.{
        \\    is_eq : F32Key, F32Key -> Bool
        \\    is_eq = |_, _| True
        \\    to_hash : F32Key, Hasher -> Hasher
        \\    to_hash = |key, hasher| F32.to_hash(key.value, hasher)
        \\}
        \\
        \\F64Key := { value : F64 }.{
        \\    is_eq : F64Key, F64Key -> Bool
        \\    is_eq = |_, _| True
        \\    to_hash : F64Key, Hasher -> Hasher
        \\    to_hash = |key, hasher| F64.to_hash(key.value, hasher)
        \\}
        \\
        \\f32_first : F32Key
        \\f32_first = { value: F32.from_bits(2143289345) }
        \\f32_second : F32Key
        \\f32_second = { value: F32.from_bits(4286578689) }
        \\f64_first : F64Key
        \\f64_first = { value: F64.from_bits(9221120237041090561) }
        \\f64_second : F64Key
        \\f64_second = { value: F64.from_bits(18442240474082181121) }
        \\
        \\main =
        \\    Dict.empty().insert(f32_first, 32).get(f32_second) == Ok(32)
        \\        and Dict.empty().insert(f64_first, 64).get(f64_second) == Ok(64)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 constants expose expected bits",
        .source =
        \\{
        \\F32.to_bits(F32.e) == 1076754516
        \\    and F32.to_bits(F32.pi) == 1078530011
        \\    and F32.to_bits(F32.tau) == 1086918619
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 classification handles NaN infinity and finite values",
        .source =
        \\{
        \\F32.is_nan(F32.nan)
        \\    and !F32.is_float_eq(F32.nan, F32.nan)
        \\    and !F32.is_float_eq(1.0, F32.nan)
        \\    and F32.is_float_eq(-0.0, 0.0)
        \\    and F32.is_float_eq(F32.infinity, F32.infinity)
        \\    and F32.is_float_eq(F32.negate(F32.infinity), F32.negate(F32.infinity))
        \\    and !F32.is_float_eq(F32.infinity, F32.negate(F32.infinity))
        \\    and F32.is_infinite(F32.infinity)
        \\    and F32.is_infinite(F32.negate(F32.infinity))
        \\    and F32.is_finite(1.0)
        \\    and !F32.is_finite(F32.nan)
        \\    and !F32.is_finite(F32.infinity)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 constants expose expected bits",
        .source =
        \\{
        \\F64.to_bits(F64.e) == 4613303445314885481
        \\    and F64.to_bits(F64.pi) == 4614256656552045848
        \\    and F64.to_bits(F64.tau) == 4618760256179416344
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 classification handles NaN infinity and finite values",
        .source =
        \\{
        \\F64.is_nan(F64.nan)
        \\    and !F64.is_float_eq(F64.nan, F64.nan)
        \\    and !F64.is_float_eq(1.0, F64.nan)
        \\    and F64.is_float_eq(-0.0, 0.0)
        \\    and F64.is_float_eq(F64.infinity, F64.infinity)
        \\    and F64.is_float_eq(F64.negate(F64.infinity), F64.negate(F64.infinity))
        \\    and !F64.is_float_eq(F64.infinity, F64.negate(F64.infinity))
        \\    and F64.is_infinite(F64.infinity)
        \\    and F64.is_infinite(F64.negate(F64.infinity))
        \\    and F64.is_finite(1.0)
        \\    and !F64.is_finite(F64.nan)
        \\    and !F64.is_finite(F64.infinity)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 sqrt and sqrt_try",
        .source =
        \\{
        \\match F32.sqrt_try(9.0) {
        \\    Ok(value) => F32.is_float_eq(value, 3.0)
        \\    Err(_) => False
        \\}
        \\    and match F32.sqrt_try(-1.0) {
        \\        Ok(_) => False
        \\        Err(SqrtOfNegative) => True
        \\    }
        \\    and F32.to_str(F32.sqrt(2.25)) == "1.5"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 sqrt and sqrt_try",
        .source =
        \\{
        \\match F64.sqrt_try(9.0) {
        \\    Ok(value) => F64.is_float_eq(value, 3.0)
        \\    Err(_) => False
        \\}
        \\    and match F64.sqrt_try(-1.0) {
        \\        Ok(_) => False
        \\        Err(SqrtOfNegative) => True
        \\    }
        \\    and F64.to_str(F64.sqrt(2.25)) == "1.5"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 pow",
        .source =
        \\{
        \\F32.pow(2.0, 3.0).to_str() == "8"
        \\    and F32.pow(9.0, 0.5).to_str() == "3"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 pow",
        .source =
        \\{
        \\F64.pow(2.0, 3.0).to_str() == "8"
        \\    and F64.pow(9.0, 0.5).to_str() == "3"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 trig",
        .source =
        \\{
        \\F32.sin(0.0).to_str() == "0"
        \\    and F32.cos(0.0).to_str() == "1"
        \\    and F32.tan(0.0).to_str() == "0"
        \\    and F32.asin(0.0).to_str() == "0"
        \\    and F32.acos(1.0).to_str() == "0"
        \\    and F32.atan(0.0).to_str() == "0"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 atan2 exact bits across backends",
        .source =
        \\{
        \\    angle = |y, x, expected| F32.atan2({ x: F32.from_bits(x), y: F32.from_bits(y) }).to_bits() == expected
        \\    angle(0, 0, 0)
        \\    and angle(2147483648, 0, 2147483648)
        \\    and angle(0, 2147483648, 1078530011)
        \\    and angle(2147483648, 2147483648, 3226013659)
        \\    and angle(1065353216, 1065353216, 1061752795)
        \\    and angle(1065353216, 3212836864, 1075235812)
        \\    and angle(3212836864, 1065353216, 3209236443)
        \\    and angle(2139095040, 2139095040, 1061752795)
        \\    and angle(2139095040, 4286578688, 1075235812)
        \\    and angle(3212836864, 2139095040, 2147483648)
        \\    and angle(2139095040, 1065353216, 1070141403)
        \\    and angle(1, 1065353216, 1)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 atan2 exact bits across backends",
        .source =
        \\{
        \\    angle = |y, x, expected| F64.atan2({ x: F64.from_bits(x), y: F64.from_bits(y) }).to_bits() == expected
        \\    angle(0, 0, 0)
        \\    and angle(9223372036854775808, 0, 9223372036854775808)
        \\    and angle(0, 9223372036854775808, 4614256656552045848)
        \\    and angle(9223372036854775808, 9223372036854775808, 13837628693406821656)
        \\    and angle(4607182418800017408, 4607182418800017408, 4605249457297304856)
        \\    and angle(4607182418800017408, 13830554455654793216, 4612488097114038738)
        \\    and angle(13830554455654793216, 4607182418800017408, 13828621494152080664)
        \\    and angle(9218868437227405312, 9218868437227405312, 4605249457297304856)
        \\    and angle(9218868437227405312, 18442240474082181120, 4612488097114038738)
        \\    and angle(13830554455654793216, 9218868437227405312, 9223372036854775808)
        \\    and angle(9218868437227405312, 4607182418800017408, 4609753056924675352)
        \\    and angle(1, 4607182418800017408, 1)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec atan2 axes quadrants and extreme ratio",
        .source =
        \\{
        \\    angle = |x, y| Dec.atan2({ x, y })
        \\    angle(0, 0) == 0
        \\    and angle(-1, 0) == Dec.pi
        \\    and (angle(1, 1) - Dec.pi / 4).abs() < 0.000000000000000064
        \\    and (angle(-1, -1) + Dec.pi * 0.75).abs() < 0.000000000000000064
        \\    and (angle(Dec.lowest, Dec.lowest) + Dec.pi * 0.75).abs() < 0.000000000000000064
        \\    and (angle(0.000000000000000001, Dec.highest) - Dec.pi / 2).abs() < 0.000000000000000064
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 transcendental exact bits agree across backends",
        .source =
        \\{
        \\    trig = |input, sin_bits, cos_bits, tan_bits|
        \\        F32.to_bits(F32.sin(F32.from_bits(input))) == sin_bits
        \\            and F32.to_bits(F32.cos(F32.from_bits(input))) == cos_bits
        \\            and F32.to_bits(F32.tan(F32.from_bits(input))) == tan_bits
        \\    inverse = |input, asin_bits, acos_bits, atan_bits|
        \\        F32.to_bits(F32.asin(F32.from_bits(input))) == asin_bits
        \\            and F32.to_bits(F32.acos(F32.from_bits(input))) == acos_bits
        \\            and F32.to_bits(F32.atan(F32.from_bits(input))) == atan_bits
        \\    atan = |input, expected| F32.to_bits(F32.atan(F32.from_bits(input))) == expected
        \\    trig(0x3f49_0fda, 0x3f35_04f3, 0x3f35_04f4, 0x3f7f_ffff)
        \\        and trig(0x3f49_0fdb, 0x3f35_04f3, 0x3f35_04f3, 0x3f80_0000)
        \\        and trig(0x3fc9_0fdb, 0x3f80_0000, 0xb33b_bd2f, 0xcbae_8a4a)
        \\        and trig(0x4040_0000, 0x3e10_81c3, 0xbf7d_7026, 0xbe11_f7b8)
        \\        and trig(0x40a0_0000, 0xbf75_7c10, 0x3e91_3c2b, 0xc058_5a5d)
        \\        and trig(0x60ad_78ec, 0x3f28_1569, 0x3f41_1723, 0x3f5e_d891)
        \\        and trig(0x7f7f_ffff, 0xbf05_99b3, 0x3f5a_5f96, 0xbf1c_9eca)
        \\        and inverse(0x3eff_ffff, 0x3f06_0a91, 0x3f86_0a92, 0x3eed_6337)
        \\        and inverse(0x3f00_0000, 0x3f06_0a92, 0x3f86_0a92, 0x3eed_6338)
        \\        and inverse(0x3f00_0001, 0x3f06_0a94, 0x3f86_0a91, 0x3eed_633a)
        \\        and inverse(0xbf40_0000, 0xbf59_1a99, 0x401a_ce94, 0xbf24_bc7d)
        \\        and atan(0x3f97_ffff, 0x3f5e_f386)
        \\        and atan(0x3f98_0000, 0x3f5e_f387)
        \\        and atan(0x401b_ffff, 0x3f97_3ab9)
        \\        and atan(0x401c_0000, 0x3f97_3ab9)
        \\        and atan(0x4c80_0000, 0x3fc9_0fdb)
        \\        and F32.to_bits(F32.pow(0.2, 3.3)) == 0x3ba1_c072
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 power subnormal exact bits agree across backends",
        .source =
        \\F32.to_bits(F32.pow(2.0, -126.0)) == 8388608
        \\    and F32.to_bits(F32.pow(2.0, -128.0)) == 2097152
        \\    and F32.to_bits(F32.pow(2.0, -149.0)) == 1
        \\    and F32.to_bits(F32.pow(2.0, -150.0)) == 0
        \\    and F32.to_bits(F32.pow(1.002557635307312, -34869.0)) == 1484514
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 pow exact bits agree across backends",
        .source =
        \\F64.to_bits(F64.pow(0.2, 3.3)) == 4572341155028887172
        \\    and F64.to_bits(F64.pow(17.54697502703452, 3.3204523365293763)) == 4668664093059486918
        \\    and F64.to_bits(F64.pow(2.0, -1022.0)) == 4503599627370496
        \\    and F64.to_bits(F64.pow(2.0, -1024.0)) == 1125899906842624
        \\    and F64.to_bits(F64.pow(2.0, -1074.0)) == 1
        \\    and F64.to_bits(F64.pow(2.0, -1075.0)) == 0
        \\    and F64.to_bits(F64.pow(10.0, -309.0)) == 202402253307311
        \\    and F64.to_bits(F64.pow(1.8742325878262631, 1111.0207098305914)) == 9141809972431046091
        \\    and F64.to_bits(F64.pow(0.5797239088410756, 1159.5420969274194)) == 499581428555801976
        \\    and F64.to_bits(F64.pow(7.165387657176249e-68, -1.0)) == 5611644167112383513
        \\    and F64.to_bits(F64.pow(6.72744224805919e51, 2.0)) == 6157604850463164499
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 tan matrix",
        .source =
        \\{
        \\within = |actual, expected, tolerance| F32.abs_diff(actual, expected) <= tolerance
        \\within(F32.tan(0.2), 0.20271003, 0.000001)
        \\    and within(F32.tan(F32.negate(0.2)), F32.negate(0.20271003), 0.000001)
        \\    and within(F32.tan(0.8923), 1.2404218, 0.000001)
        \\    and within(F32.tan(1.5), 14.10142, 0.00001)
        \\    and within(F32.tan(37.45), F32.negate(0.25439608), 0.000001)
        \\    and within(F32.tan(89.123), 2.2858377, 0.00001)
        \\    and F32.is_nan(F32.tan(F32.infinity))
        \\    and F32.is_nan(F32.tan(F32.negate(F32.infinity)))
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 trig",
        .source =
        \\{
        \\F64.sin(0.0).to_str() == "0"
        \\    and F64.cos(0.0).to_str() == "1"
        \\    and F64.tan(0.0).to_str() == "0"
        \\    and F64.asin(0.0).to_str() == "0"
        \\    and F64.acos(1.0).to_str() == "0"
        \\    and F64.atan(0.0).to_str() == "0"
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - reduction boundaries",
        .source =
        \\F64.to_bits(F64.sin(F64.from_bits(0x3fe9_21fb_5444_2d17))) == 0x3fe6_a09e_667f_3bcc
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x3fe9_21fb_5444_2d17))) == 0x3fe6_a09e_667f_3bce
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x3fe9_21fb_5444_2d17))) == 0x3fef_ffff_ffff_fffd
        \\    and F64.to_bits(F64.sin(F64.from_bits(0x3fe9_21fb_5444_2d19))) == 0x3fe6_a09e_667f_3bcd
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x3fe9_21fb_5444_2d19))) == 0x3fe6_a09e_667f_3bcc
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x3fe9_21fb_5444_2d19))) == 0x3ff0_0000_0000_0001
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x3ff9_21fb_5444_2d17))) == 0x4329_153d_9443_ed0b
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x3ff9_21fb_5444_2d18))) == 0x434d_0296_7c31_cdb5
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x3ff9_21fb_5444_2d19))) == 0xc336_17a1_5494_767a
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - quadrants",
        .source =
        \\F64.to_bits(F64.sin(F64.from_bits(0x4008_0000_0000_0000))) == 0x3fc2_1038_6db6_d55b
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x4008_0000_0000_0000))) == 0xbfef_ae04_be85_e5d2
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x4008_0000_0000_0000))) == 0xbfc2_3ef7_1254_b86f
        \\    and F64.to_bits(F64.sin(F64.from_bits(0x4014_0000_0000_0000))) == 0xbfee_af81_f5e0_9933
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x4014_0000_0000_0000))) == 0x3fd2_2785_706b_4ad9
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x4014_0000_0000_0000))) == 0xc00b_0b4b_739b_bb07
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - 1e20 reduction",
        .source =
        \\F64.to_bits(F64.sin(F64.from_bits(0x4415_af1d_78b5_8c40))) == 0xbfe4_a5e6_05fd_6450
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x4415_af1d_78b5_8c40))) == 0x3fe8_7272_0fc6_0d3d
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x4415_af1d_78b5_8c40))) == 0xbfeb_06fb_be99_5394
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - 1e100 reduction",
        .source =
        \\F64.to_bits(F64.sin(F64.from_bits(0x54b2_49ad_2594_c37d))) == 0xbfd8_5c5e_5b92_9359
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x54b2_49ad_2594_c37d))) == 0x3fed_9757_4968_41f5
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x54b2_49ad_2594_c37d))) == 0xbfda_5807_d6f7_6f7d
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - max finite reduction",
        .source =
        \\F64.to_bits(F64.sin(F64.from_bits(0x7fef_ffff_ffff_ffff))) == 0x3f74_52fc_98b3_4e97
        \\    and F64.to_bits(F64.cos(F64.from_bits(0x7fef_ffff_ffff_ffff))) == 0xbfef_ffe6_2ecf_ab75
        \\    and F64.to_bits(F64.tan(F64.from_bits(0x7fef_ffff_ffff_ffff))) == 0xbf74_530c_fe72_9484
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - inverse half boundary",
        .source =
        \\F64.to_bits(F64.asin(F64.from_bits(0x3fdf_ffff_ffff_ffff))) == 0x3fe0_c152_382d_7365
        \\    and F64.to_bits(F64.acos(F64.from_bits(0x3fdf_ffff_ffff_ffff))) == 0x3ff0_c152_382d_7366
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x3fdf_ffff_ffff_ffff))) == 0x3fdd_ac67_0561_bb4f
        \\    and F64.to_bits(F64.asin(F64.from_bits(0x3fe0_0000_0000_0000))) == 0x3fe0_c152_382d_7366
        \\    and F64.to_bits(F64.acos(F64.from_bits(0x3fe0_0000_0000_0000))) == 0x3ff0_c152_382d_7366
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x3fe0_0000_0000_0000))) == 0x3fdd_ac67_0561_bb4f
        \\    and F64.to_bits(F64.asin(F64.from_bits(0x3fe0_0000_0000_0001))) == 0x3fe0_c152_382d_7367
        \\    and F64.to_bits(F64.acos(F64.from_bits(0x3fe0_0000_0000_0001))) == 0x3ff0_c152_382d_7365
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x3fe0_0000_0000_0001))) == 0x3fdd_ac67_0561_bb51
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - inverse upper branch",
        .source =
        \\F64.to_bits(F64.asin(F64.from_bits(0x3fef_3332_ffff_ffff))) == 0x3ff5_8c2a_e9ab_49e8
        \\    and F64.to_bits(F64.acos(F64.from_bits(0x3fef_3332_ffff_ffff))) == 0x3fcc_ae83_54c7_1987
        \\    and F64.to_bits(F64.asin(F64.from_bits(0x3fef_3333_0000_0000))) == 0x3ff5_8c2a_e9ab_49ea
        \\    and F64.to_bits(F64.acos(F64.from_bits(0x3fef_3333_0000_0000))) == 0x3fcc_ae83_54c7_1975
        \\    and F64.to_bits(F64.asin(F64.from_bits(0xbfe8_0000_0000_0000))) == 0xbfeb_2353_15c6_80dc
        \\    and F64.to_bits(F64.acos(F64.from_bits(0xbfe8_0000_0000_0000))) == 0x4003_59d2_6f93_b6c3
        \\    and F64.to_bits(F64.atan(F64.from_bits(0xbfe8_0000_0000_0000))) == 0xbfe4_978f_a326_9ee1
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 transcendental exact bits agree across backends - atan boundaries",
        .source =
        \\F64.to_bits(F64.atan(F64.from_bits(0x3ff2_ffff_ffff_ffff))) == 0x3feb_de70_ed43_9fe6
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x3ff3_0000_0000_0000))) == 0x3feb_de70_ed43_9fe7
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x4003_7fff_ffff_ffff))) == 0x3ff2_e757_2883_3a54
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x4003_8000_0000_0000))) == 0x3ff2_e757_2883_3a54
        \\    and F64.to_bits(F64.atan(F64.from_bits(0x4410_0000_0000_0000))) == 0x3ff9_21fb_5444_2d18
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 tan matrix",
        .source =
        \\{
        \\within = |actual, expected, tolerance| F64.abs_diff(actual, expected) <= tolerance
        \\within(F64.tan(0.2), 0.2027100355086725, 0.000000000000001)
        \\    and within(F64.tan(F64.negate(0.2)), F64.negate(0.2027100355086725), 0.000000000000001)
        \\    and within(F64.tan(0.8923), 1.2404217445497098, 0.000000000000001)
        \\    and within(F64.tan(1.5), 14.101419947171719, 0.00000000000001)
        \\    and within(F64.tan(37.45), F64.negate(0.25439607116885656), 0.000000000001)
        \\    and within(F64.tan(89.123), 2.285837625135532, 0.000000000001)
        \\    and F64.is_nan(F64.tan(F64.infinity))
        \\    and F64.is_nan(F64.tan(F64.negate(F64.infinity)))
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 rounding to integers",
        .source =
        \\{
        \\F32.round_to_i32_try(3.4) == Ok(3)
        \\    and F32.round_to_i32_try(-3.6) == Ok(-4)
        \\    and F32.round_to_i32_try(2.5) == Ok(3)
        \\    and F32.round_to_i32_try(-2.5) == Ok(-3)
        \\    and F32.floor_to_i32_try(-3.2) == Ok(-4)
        \\    and F32.ceiling_to_u32_try(3.2) == Ok(4)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 rounding to integers",
        .source =
        \\{
        \\F64.round_to_i32_try(3.4) == Ok(3)
        \\    and F64.round_to_i32_try(-3.6) == Ok(-4)
        \\    and F64.round_to_i32_try(2.5) == Ok(3)
        \\    and F64.round_to_i32_try(-2.5) == Ok(-3)
        \\    and F64.floor_to_i32_try(-3.2) == Ok(-4)
        \\    and F64.ceiling_to_u32_try(3.2) == Ok(4)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 div_trunc_by truncates toward zero",
        .source = "F32.div_trunc_by(-7.5, 2.0)",
        .expected = .{ .inspect_str = "-3" },
    },
    .{
        .name = "low_level - F64 div_trunc_by truncates toward zero",
        .source = "F64.div_trunc_by(-7.5, 2.0)",
        .expected = .{ .inspect_str = "-3" },
    },
    .{
        .name = "low_level - F32 rem_by has dividend sign",
        .source = "F32.rem_by(-7.5, 2.0)",
        .expected = .{ .inspect_str = "-1.5" },
    },
    .{
        .name = "low_level - F64 rem_by has dividend sign",
        .source = "F64.rem_by(-7.5, 2.0)",
        .expected = .{ .inspect_str = "-1.5" },
    },
    .{
        .name = "low_level - F32 rem_by retains quotient bits for large dividends",
        .source = "F32.rem_by(10000000000.0, 3.0)",
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - F64 rem_by retains quotient bits for large dividends",
        .source = "F64.rem_by(100000000000000000000.0, 3.0)",
        .expected = .{ .inspect_str = "1" },
    },
    // Single float->int conversions, kept separate from the compound tests
    // above so a regression in one conversion isn't masked by `and`
    // short-circuiting. These pin the float-to-int wrapper ABI (the dev
    // backend must pass the float `val` through its CallBuilder so the
    // following integer args land in the right registers on Windows x64).
    .{
        .name = "low_level - F32 floor_to_i32_try returns signed value",
        .source =
        \\F32.floor_to_i32_try(-3.2)
        ,
        .expected = .{ .inspect_str = "Ok(-4)" },
    },
    .{
        .name = "low_level - F32 ceiling_to_u32_try returns unsigned value",
        .source =
        \\F32.ceiling_to_u32_try(3.2)
        ,
        .expected = .{ .inspect_str = "Ok(4)" },
    },
    .{
        .name = "low_level - F32 round_to_i32_try returns signed value",
        .source =
        \\F32.round_to_i32_try(2.5)
        ,
        .expected = .{ .inspect_str = "Ok(3)" },
    },
    .{
        .name = "low_level - F64 floor_to_i32_try returns signed value",
        .source =
        \\F64.floor_to_i32_try(-3.2)
        ,
        .expected = .{ .inspect_str = "Ok(-4)" },
    },
    .{
        .name = "low_level - F64 ceiling_to_u32_try returns unsigned value",
        .source =
        \\F64.ceiling_to_u32_try(3.2)
        ,
        .expected = .{ .inspect_str = "Ok(4)" },
    },
    .{
        .name = "low_level - F64 round_to_i32_try returns signed value",
        .source =
        \\F64.round_to_i32_try(2.5)
        ,
        .expected = .{ .inspect_str = "Ok(3)" },
    },
    .{
        .name = "low_level - Dec rounding to integers",
        .source =
        \\{
        \\Dec.round_to_i32_try(3.4) == Ok(3)
        \\    and Dec.round_to_i32_try(-3.6) == Ok(-4)
        \\    and Dec.round_to_i32_try(2.5) == Ok(3)
        \\    and Dec.round_to_i32_try(-2.5) == Ok(-3)
        \\    and Dec.floor_to_i32_try(-3.2) == Ok(-4)
        \\    and Dec.ceiling_to_u32_try(3.2) == Ok(4)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec boundary rounding to integers",
        .source =
        \\{
        \\Dec.round_to_i128(Dec.highest) == 170141183460469231732
        \\    and Dec.floor_to_i128(Dec.lowest) == -170141183460469231732
        \\    and Dec.ceiling_to_i128(Dec.highest) == 170141183460469231732
        \\    and Dec.round_to_i64_try(Dec.highest) == Err(OutOfRange)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // Rounding by floor(x + 0.5) rounds the sum itself: the largest float
        // below one half became 1, and an odd integer just past the last
        // fractional binade became the next even integer.
        .name = "low_level - float round_to_*_try rounds halfway away from zero exactly",
        .source =
        \\{
        \\    (
        \\        F64.round_to_i64_try(F64.from_bits(4602678819172646911)),
        \\        F64.round_to_i64_try(F64.from_bits(13826050856027422719)),
        \\        F64.round_to_u64_try(4503599627370497.0),
        \\        F64.round_to_i64_try(-4503599627370497.0),
        \\        F32.round_to_i32_try(F32.from_bits(1056964607)),
        \\        F32.round_to_u32_try(8388609.0),
        \\        F32.round_to_u8_try(F32.from_bits(3204448255)),
        \\        F32.round_to_i32_try(-8388609.0),
        \\        (F64.round_to_i64_try(2.5), F64.round_to_i64_try(-2.5), F64.round_to_i64_try(0.5), F64.round_to_i64_try(-0.5)),
        \\        (F32.round_to_i32_try(2.5), F32.round_to_i32_try(-2.5), F32.round_to_u8_try(254.5), F32.round_to_u8_try(255.5)),
        \\        (F64.round_to_i64_try(F64.div_by(1.0, 0.0)), F64.round_to_i64_try(F64.div_by(0.0, 0.0)), F32.round_to_i32_try(F32.div_by(-1.0, 0.0))),
        \\    )
        \\}
        ,
        .expected = .{ .inspect_str = "(Ok(0), Ok(0), Ok(4503599627370497), Ok(-4503599627370497), Ok(0), Ok(8388609), Ok(0), Ok(-8388609), (Ok(3), Ok(-3), Ok(1), Ok(-1)), (Ok(3), Ok(-3), Ok(255), Err(OutOfRange)), (Err(OutOfRange), Err(OutOfRange), Err(OutOfRange)))" },
    },
    .{
        .name = "low_level - Dec.abs lowest crashes on overflow",
        .source = "Dec.abs(Dec.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - Dec.negate lowest crashes on overflow",
        .source = "Dec.negate(Dec.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - unary minus on Dec.lowest crashes on overflow",
        .source = "{\n    x = Dec.lowest\n    -x\n}",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - Dec.negate just above lowest is exact",
        .source = "Dec.negate(Dec.from_attos(I128.lowest + 1)) == Dec.highest",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec.abs_diff of Dec.lowest and zero crashes on overflow",
        .source = "Dec.abs_diff(Dec.lowest, 0)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - Dec.abs_diff of Dec.highest and negative one crashes on overflow",
        .source = "Dec.abs_diff(-1, Dec.highest)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - Dec.abs_diff of Dec.highest and zero is exact",
        .source = "Dec.abs_diff(0, Dec.highest) == Dec.highest",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec.abs_diff just above lowest is exact",
        .source = "Dec.abs_diff(Dec.from_attos(I128.lowest + 1), 0) == Dec.highest",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec.lowest divided by negative one crashes on overflow",
        .source = "Dec.lowest / -1.0",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - I64.abs lowest crashes on overflow",
        .source = "I64.abs(I64.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - I64.negate lowest crashes on overflow",
        .source = "I64.negate(I64.lowest)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - I64.abs and I64.negate one above lowest",
        .source = "(I64.abs(I64.lowest + 1), I64.negate(I64.lowest + 1))",
        .expected = .{ .inspect_str = "(9223372036854775807, 9223372036854775807)" },
    },
    .{
        .name = "low_level - 64-bit abs_diff when the subtraction overflows",
        .source = "(I64.abs_diff(I64.highest, I64.lowest), I64.abs_diff(I64.lowest, I64.highest), U64.abs_diff(0, U64.highest), U64.abs_diff(U64.highest, 1), I64.abs_diff(-1, 1))",
        .expected = .{ .inspect_str = "(18446744073709551615, 18446744073709551615, 18446744073709551615, 18446744073709551614, 2)" },
    },
    .{
        .name = "low_level - Str.is_empty returns True for empty string",
        .source =
        \\{
        \\x = Str.is_empty("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.is_empty returns False for non-empty string",
        .source =
        \\{
        \\x = Str.is_empty("hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.is_empty in conditional",
        .source =
        \\{
        \\x = if True {
        \\    Str.is_empty("")
        \\} else {
        \\    False
        \\}
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.concat with two non-empty strings",
        .source =
        \\{
        \\x = Str.concat("hello", "world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"helloworld\"" },
    },
    .{
        .name = "low_level - Str.concat with empty and non-empty string",
        .source =
        \\{
        \\x = Str.concat("", "test")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"test\"" },
    },
    .{
        .name = "low_level - Str.concat with non-empty and empty string",
        .source =
        \\{
        \\x = Str.concat("test", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"test\"" },
    },
    .{
        .name = "low_level - Str.concat with two empty strings",
        .source =
        \\{
        \\x = Str.concat("", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.concat with special characters",
        .source =
        \\{
        \\x = Str.concat("hello ", "world!")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world!\"" },
    },
    .{
        .name = "low_level - Str.concat with longer strings",
        .source =
        \\{
        \\x = Str.concat("This is a longer string that contains about one hundred characters for testing concatenation.", " This is the second string that also has many characters in it for testing longer string operations.")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"This is a longer string that contains about one hundred characters for testing concatenation. This is the second string that also has many characters in it for testing longer string operations.\"" },
    },
    .{
        .name = "low_level - Str.contains with substring in middle",
        .source =
        \\{
        \\x = Str.contains("foobarbaz", "bar")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.contains with non-matching strings",
        .source =
        \\{
        \\x = Str.contains("apple", "orange")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.contains with empty needle",
        .source =
        \\{
        \\x = Str.contains("anything", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.contains with substring at start",
        .source =
        \\{
        \\x = Str.contains("hello world", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.contains with substring at end",
        .source =
        \\{
        \\x = Str.contains("hello world", "world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.contains with empty haystack",
        .source =
        \\{
        \\x = Str.contains("", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.contains with identical strings",
        .source =
        \\{
        \\x = Str.contains("test", "test")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with equal strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("hello", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with different case",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("hello", "HELLO")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with different strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("hello", "world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with empty strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with empty and non-empty string",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("", "test")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals with longer strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("This is a longer string that contains about one hundred characters for testing purposes.", "THIS IS A LONGER STRING THAT CONTAINS ABOUT ONE HUNDRED CHARACTERS FOR TESTING purposes.")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals long and small strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("THIS IS A LONGER STRING THAT CONTAINS ABOUT ONE HUNDRED CHARACTERS FOR TESTING purposes.", "This")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals small and long strings",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("This", "THIS IS A LONGER STRING THAT CONTAINS ABOUT ONE HUNDRED CHARACTERS FOR TESTING purposes.")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals eq with non-ascii chars",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("COFFÉ", "coffÉ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.caseless_ascii_equals non-ascii casing difference",
        .source =
        \\{
        \\x = Str.caseless_ascii_equals("coffé", "coffÉ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.drop_prefix_caseless_ascii removes matching prefix",
        .source =
        \\{
        \\x = match Str.drop_prefix_caseless_ascii("Cache-Control: 0", "cache-control") {
        \\    Ok(rest) => rest
        \\    Err(_) => "missing"
        \\}
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\": 0\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix_caseless_ascii rejects punctuation case-bit pairs",
        .source =
        \\{
        \\x = match Str.drop_prefix_caseless_ascii("X_Auth: 0", "x\u(007F)auth") {
        \\    Ok(_) => False
        \\    Err(NotFound) => True
        \\}
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.with_ascii_lowercased with mixed case",
        .source =
        \\{
        \\x = Str.with_ascii_lowercased("HeLLo")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_lowercased with already lowercase",
        .source =
        \\{
        \\x = Str.with_ascii_lowercased("hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_lowercased with empty string",
        .source =
        \\{
        \\x = Str.with_ascii_lowercased("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_lowercased with non-ascii chars",
        .source =
        \\{
        \\x = Str.with_ascii_lowercased("COFFÉ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"coffÉ\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_uppercased with mixed case",
        .source =
        \\{
        \\x = Str.with_ascii_uppercased("HeLLo")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"HELLO\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_uppercased with already uppercase",
        .source =
        \\{
        \\x = Str.with_ascii_uppercased("HELLO")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"HELLO\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_uppercased with empty string",
        .source =
        \\{
        \\x = Str.with_ascii_uppercased("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_uppercased with non-ascii chars",
        .source =
        \\{
        \\x = Str.with_ascii_uppercased("coffÉ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"COFFÉ\"" },
    },
    .{
        .name = "low_level - Str.with_ascii_uppercased long text",
        .source =
        \\{
        \\x = Str.with_ascii_uppercased("coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ coffÉ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ COFFÉ\"" },
    },
    .{
        .name = "low_level - Str.trim with an empty string",
        .source =
        \\{
        \\x = Str.trim("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim with a whitespace string",
        .source =
        \\{
        \\x = Str.trim("   ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim with a non-whitespace string",
        .source =
        \\{
        \\x = Str.trim("  hello  ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.trim_start with an empty string",
        .source =
        \\{
        \\x = Str.trim_start("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim_start with a whitespace string",
        .source =
        \\{
        \\x = Str.trim_start("   ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim_start with a non-whitespace string",
        .source =
        \\{
        \\x = Str.trim_start("  hello  ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello  \"" },
    },
    .{
        .name = "low_level - Str.trim_end with an empty string",
        .source =
        \\{
        \\x = Str.trim_end("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim_end with a whitespace string",
        .source =
        \\{
        \\x = Str.trim_end("   ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.trim_end with a non-whitespace string",
        .source =
        \\{
        \\x = Str.trim_end("  hello  ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"  hello\"" },
    },
    .{
        // `{ a : Str }` and `{ b : Str }` commit one layout, so each
        // allow-listed low-level wrapper below lowers to one procedure shared
        // by both item types (design.md "Layout-Keyed Builtin
        // Procedures"). Refcounted items make every backend run ARC on
        // the shared procedures from both callers.
        .name = "low_level - layout-keyed wrappers shared across item types",
        .source =
        \\{
        \\xs : List({ a : Str })
        \\xs = List.append(List.prepend([{ a: "two" }], { a: "one" }), { a: "three" })
        \\ys : List({ b : Str })
        \\ys = List.concat(List.append(List.with_capacity(4), { b: "four" }), [{ b: "five" }, { b: "six" }])
        \\xs2 = match List.set(xs, 0, { a: "uno" }) {
        \\    Ok(list) => list
        \\    Err(_) => xs
        \\}
        \\ys2 = match List.swap(ys, 0, 2) {
        \\    Ok(list) => List.drop_at(list, 1)
        \\    Err(_) => ys
        \\}
        \\bx = Box.unbox(Box.box({ a: "boxed" }))
        \\by = Box.unbox(Box.box({ b: "boxed too" }))
        \\x_text = match List.get(xs2, 0) {
        \\    Ok(r) => r.a
        \\    Err(_) => "none"
        \\}
        \\y_text = match List.get(List.sublist(ys2, { start: 0, len: 1 }), 0) {
        \\    Ok(r) => r.b
        \\    Err(_) => "none"
        \\}
        \\count = List.len(xs) + List.len(xs2) + List.len(ys) + List.len(ys2)
        \\"${x_text} ${y_text} ${bx.a} ${by.b} ${count.to_str()}"
        \\}
        ,
        .expected = .{ .inspect_str = "\"uno six boxed boxed too 11\"" },
    },
    .{
        .name = "low_level - List.concat with two non-empty lists",
        .source =
        \\{
        \\x = List.concat([1, 2], [3, 4])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.concat with empty and non-empty list",
        .source =
        \\{
        \\x = List.concat([], [1, 2, 3])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.concat with two empty lists",
        .source =
        \\{
        \\x : List(U64)
        \\x = List.concat([], [])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.concat preserves order",
        .source =
        \\{
        \\x = List.concat([10, 20], [30, 40, 50])
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(10.0)" },
    },
    .{
        .name = "low_level - List.concat with Str.to_utf8 inside lambda (issue 8618)",
        .source =
        \\{
        \\test = |line| {
        \\    bytes = line.to_utf8()
        \\    List.concat([0], bytes)
        \\}
        \\
        \\x = test("abc")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "[0, 97, 98, 99]" },
    },
    .{
        .name = "top-level List.concat with Str.to_utf8 (value restriction check)",
        .source =
        \\{
        \\line = "abc"
        \\result = line.to_utf8().concat([0])
        \\result
        \\}
        ,
        .expected = .{ .inspect_str = "[97, 98, 99, 0]" },
    },
    .{
        .name = "low_level - List.concat with strings (refcounted elements)",
        .source =
        \\{
        \\x = List.concat(["hello", "world"], ["foo", "bar"])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.concat with nested lists (refcounted elements)",
        .source =
        \\{
        \\x = List.concat([[1, 2], [3]], [[4, 5, 6]])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.concat preserves reused input list after consuming call",
        .source =
        \\{
        \\repeat_helper = |acc, list, n| match n {
        \\    0 => acc
        \\    _ => repeat_helper(List.concat(acc, list), list, n - 1)
        \\}
        \\
        \\repeat = |list, n| repeat_helper([], list, n)
        \\
        \\result = repeat([1, 2], 3)
        \\result == [1, 2, 1, 2, 1, 2]
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - parse range with split_on and question",
        .source =
        \\{
        \\parse_range = |range_str| {
        \\    match range_str.split_on("-") {
        \\        [a, b] => Ok((I64.from_str(a)?, I64.from_str(b)?))
        \\        _ => Err(InvalidRangeFormat)
        \\    }
        \\}
        \\
        \\match parse_range("11-22") {
        \\    Ok((start, end)) => start + end == 33
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - repeating byte pattern detects duplicated digits",
        .source =
        \\{
        \\repeat_helper = |acc, list, n| match n {
        \\    0 => acc
        \\    _ => repeat_helper(acc.concat(list), list, n - 1)
        \\}
        \\
        \\repeat = |list, n| repeat_helper([], list, n)
        \\
        \\has_repeating_pattern : I64 -> Bool
        \\has_repeating_pattern = |x| {
        \\    s = x.to_str().to_utf8()
        \\    n = s.len()
        \\
        \\    var $d = 1
        \\    while $d <= n // 2 {
        \\        if n % $d == 0 {
        \\            slice = s.sublist({ start: 0, len: $d })
        \\            repeated = slice |> repeat(n // $d)
        \\            if repeated == s { return True }
        \\        }
        \\        $d = $d + 1
        \\    }
        \\
        \\    False
        \\}
        \\
        \\if has_repeating_pattern(12) { False } else { has_repeating_pattern(11) }
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - repeat helper concatenates byte lists",
        .source =
        \\{
        \\repeat_helper = |acc, list, n| match n {
        \\    0 => acc
        \\    _ => repeat_helper(acc.concat(list), list, n - 1)
        \\}
        \\
        \\repeat = |list, n| repeat_helper([], list, n)
        \\
        \\repeat([49], 2) == [49, 49]
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - for loop parses split ranges through question",
        .source =
        \\{
        \\parse_range = |range_str| {
        \\    match range_str.split_on("-") {
        \\        [a, b] => Ok((I64.from_str(a)?, I64.from_str(b)?))
        \\        _ => Err(InvalidRangeFormat)
        \\    }
        \\}
        \\
        \\part2 = |input| {
        \\    var $sum = 0
        \\
        \\    for range_str in input.trim().split_on(",") {
        \\        (start, end) = parse_range(range_str)?
        \\        $sum = $sum + start + end
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match part2("11-22") {
        \\    Ok(sum) => sum == 33
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - for loop parses literal ranges through question",
        .source =
        \\{
        \\parse_range = |range_str| {
        \\    match range_str.split_on("-") {
        \\        [a, b] => Ok((I64.from_str(a)?, I64.from_str(b)?))
        \\        _ => Err(InvalidRangeFormat)
        \\    }
        \\}
        \\
        \\part2 = |ranges| {
        \\    var $sum = 0
        \\
        \\    for range_str in ranges {
        \\        (start, end) = parse_range(range_str)?
        \\        $sum = $sum + start + end
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match part2(["11-22"]) {
        \\    Ok(sum) => sum == 33
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - for loop propagates question over ok value",
        .source =
        \\{
        \\sum_oks = |numbers| {
        \\    var $sum = 0
        \\
        \\    for n in numbers {
        \\        value = Ok(n)?
        \\        $sum = $sum + value
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match sum_oks([11, 22]) {
        \\    Ok(sum) => sum == 33
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - for loop destructures tuple from question",
        .source =
        \\{
        \\pair = |n| Ok((n, n))
        \\
        \\sum_pairs = |numbers| {
        \\    var $sum = 0
        \\
        \\    for n in numbers {
        \\        (a, b) = pair(n)?
        \\        $sum = $sum + a + b
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match sum_pairs([11]) {
        \\    Ok(sum) => sum == 22
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - for loop question through split tuple parser",
        .source =
        \\{
        \\parse_pair = |range_str| {
        \\    match range_str.split_on("-") {
        \\        [a, b] => Ok((a, b))
        \\        _ => Err(InvalidRangeFormat)
        \\    }
        \\}
        \\
        \\part2 = |ranges| {
        \\    var $sum = 0
        \\
        \\    for range_str in ranges {
        \\        (start, end) = parse_pair(range_str)?
        \\        $sum = $sum + start.to_utf8().len() + end.to_utf8().len()
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match part2(["11-22"]) {
        \\    Ok(sum) => sum == 4
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - repeating pattern parser returns accumulated sum",
        .source =
        \\{
        \\parse_range = |range_str| {
        \\    match range_str.split_on("-") {
        \\        [a, b] => Ok((I64.from_str(a)?, I64.from_str(b)?))
        \\        _ => Err(InvalidRangeFormat)
        \\    }
        \\}
        \\
        \\repeat_helper = |acc, list, n| match n {
        \\    0 => acc
        \\    _ => repeat_helper(acc.concat(list), list, n - 1)
        \\}
        \\
        \\repeat = |list, n| repeat_helper([], list, n)
        \\
        \\has_repeating_pattern : I64 -> Bool
        \\has_repeating_pattern = |x| {
        \\    s = x.to_str().to_utf8()
        \\    n = s.len()
        \\
        \\    var $d = 1
        \\    while $d <= n // 2 {
        \\        if n % $d == 0 {
        \\            slice = s.sublist({ start: 0, len: $d })
        \\            repeated = slice |> repeat(n // $d)
        \\            if repeated == s { return True }
        \\        }
        \\        $d = $d + 1
        \\    }
        \\
        \\    False
        \\}
        \\
        \\part2 = |input| {
        \\    var $sum = 0
        \\
        \\    for range_str in input.trim().split_on(",") {
        \\        (start, end) = parse_range(range_str)?
        \\
        \\        var $x = start
        \\        while $x <= end {
        \\            if has_repeating_pattern($x) {
        \\                $sum = $sum + $x
        \\            }
        \\            $x = $x + 1
        \\        }
        \\    }
        \\
        \\    Ok($sum)
        \\}
        \\
        \\match part2("11-22") {
        \\    Ok(sum) => sum == 33
        \\    Err(_) => False
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - List.concat with empty string list",
        .source =
        \\{
        \\x = List.concat([], ["a", "b", "c"])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.concat with zero-sized type",
        .source =
        \\{
        \\x : List({})
        \\x = List.concat([{}, {}], [{}, {}, {}])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        // With encoded capacity 10, the old LLVM fast path mistook a five-byte
        // allocation for enough space for the eight-byte store at offset one.
        // Requiring growth makes the invalid capacity observable as well as
        // checking the appended bytes, without relying on malloc detecting it.
        .name = "low_level - append_le_bytes grows past decoded capacity #11917",
        .source =
        \\{
        \\    bytes = List.with_capacity(5).append(1.U8)
        \\    result = 0x0807060504030201.U64.append_le_bytes_to(bytes, 8).ok_or([])
        \\    (result, result.capacity() >= result.len())
        \\}
        ,
        .expected = .{ .inspect_str = "([1, 1, 2, 3, 4, 5, 6, 7, 8], True)" },
    },
    .{
        .name = "low_level - append_le_bytes exact capacity and word slack #11917",
        .source =
        \\{
        \\    append_header = |capacity| {
        \\        bytes = List.with_capacity(capacity).append(1.U8)
        \\        result = 0x0807060504030201.U64.append_le_bytes_to(bytes, 4).ok_or([])
        \\        (result, result.capacity())
        \\    }
        \\    (append_header(5), append_header(8), append_header(9), append_header(13))
        \\}
        ,
        .expected = .{ .inspect_str = "(([1, 1, 2, 3, 4], 5), ([1, 1, 2, 3, 4], 8), ([1, 1, 2, 3, 4], 9), ([1, 1, 2, 3, 4], 13))" },
    },
    .{
        .name = "low_level - List.with_capacity of non refcounted elements creates empty list",
        .source =
        \\{
        \\x : List(U64)
        \\x = List.with_capacity(10)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.with_capacity of str (refcounted elements) creates empty list",
        .source =
        \\{
        \\x : List(Str)
        \\x = List.with_capacity(10)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.with_capacity of non refcounted elements can concat",
        .source =
        \\{
        \\y : List(U64)
        \\y = List.with_capacity(10)
        \\x = List.concat(y, [1])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - List.with_capacity of str (refcounted elements) can concat",
        .source =
        \\{
        \\y : List(Str)
        \\y = List.with_capacity(10)
        \\x = List.concat(y, ["hello", "world"])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.with_capacity without capacity, of str (refcounted elements) can concat",
        .source =
        \\{
        \\y : List(Str)
        \\y = List.with_capacity(0)
        \\x = List.concat(y, ["hello", "world"])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.with_capacity of zero-sized type creates empty list",
        .source =
        \\{
        \\x : List({})
        \\x = List.with_capacity(10)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.capacity reports reserved capacity",
        .source =
        \\{
        \\x : List(U64)
        \\x = List.with_capacity(10)
        \\List.capacity(x) >= 10
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // A capacity whose byte size overflows `usize` must crash, not wrap to a
    // tiny allocation the next write overruns. `2^61 + 1` U64s overflow 64 bits.
    .{
        .name = "low_level - List.reserve rejects growth whose byte size overflows",
        .source =
        \\{
        \\big : List(U64)
        \\big = List.reserve([1, 2, 3], 2305843009213693953)
        \\List.len(big)
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - List.with_capacity rejects a capacity whose byte size overflows",
        .source =
        \\{
        \\big : List(U64)
        \\big = List.with_capacity(2305843009213693953)
        \\List.len(big)
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - List.repeat rejects a count whose byte size overflows",
        .source = "List.len(List.repeat(0.U64, 2305843009213693953))",
        .expected = .{ .crash = {} },
    },
    // Empty records take no memory, so doubling reaches the longest list on
    // every target: 2^31 - 1 items on a 32-bit one, 2^63 - 1 on a 64-bit one.
    // A length that wrapped instead would never crash.
    .{
        .name = "low_level - doubling a list of empty records past the longest list crashes",
        .source =
        \\{
        \\    var $list = [{}]
        \\    var $doublings = 0
        \\    while $doublings < 64 {
        \\        $list = $list.concat($list)
        \\        $doublings = $doublings + 1
        \\    }
        \\    $list.len()
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    // wasm32-only boundaries: these fit a 64-bit address space, so native
    // backends would really allocate them.
    .{
        // `2^29 + 1` U64s wrap i32 to an 8-byte allocation.
        .name = "low_level - List.with_capacity rejects a byte size that overflows wasm32",
        .source =
        \\{
        \\big : List(U64)
        \\big = List.with_capacity(536870913)
        \\List.len(List.append(big, 7))
        \\}
        ,
        .expected = .{ .crash = {} },
        .skip = .{ .interpreter = true, .dev = true, .llvm = true },
    },
    .{
        .name = "low_level - Str.with_capacity rejects a capacity that overflows wasm32",
        .source = "Str.with_capacity(4294967301)",
        .expected = .{ .crash = {} },
        .skip = .{ .interpreter = true, .dev = true, .llvm = true },
    },
    .{
        // `2^32 + 1` once wrapped to a single repetition.
        .name = "low_level - Str.repeat rejects a count that overflows wasm32",
        .source = "Str.repeat(\"ab\", 4294967297)",
        .expected = .{ .crash = {} },
        .skip = .{ .interpreter = true, .dev = true, .llvm = true },
    },
    .{
        .name = "low_level - List.capacity of zero-sized items is at least their count on every backend",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\(List.len(x), List.capacity(x))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list concat has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.concat(x, [{}, {}])
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(5, 5)" },
    },
    .{
        .name = "low_level - zero-sized list rev keeps its capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.rev(x)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list sublist has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.sublist(x, { start: 1, len: 2 })
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list drop_at keeps its capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.drop_at(x, 0)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 3)" },
    },
    .{
        .name = "low_level - zero-sized list drop_swap has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.drop_swap(x, 0)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list prepend grows its capacity to its length",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.prepend(x, {})
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(4, 4)" },
    },
    .{
        .name = "low_level - prepend after drop_first pops and pushes at the front",
        .source =
        \\{
        \\var $xs = [10.U64, 20, 30, 40]
        \\for i in 0..<5.U64 {
        \\    $xs = $xs.drop_first(1).prepend(i)
        \\}
        \\$xs
        \\}
        ,
        .expected = .{ .inspect_str = "[4, 20, 30, 40]" },
    },
    .{
        .name = "low_level - prepend after drop_first releases popped heap strings",
        .source =
        \\{
        \\var $xs = [
        \\    Str.concat("first string long enough to live on the heap ", "a"),
        \\    Str.concat("second string long enough to live on the heap ", "b"),
        \\    Str.concat("third string long enough to live on the heap ", "c"),
        \\]
        \\for i in 0..<3.U64 {
        \\    $xs = $xs.drop_first(1).prepend(Str.concat("pushed string long enough to live on the heap ", i.to_str()))
        \\}
        \\$xs
        \\}
        ,
        .expected = .{ .inspect_str = "[\"pushed string long enough to live on the heap 2\", \"second string long enough to live on the heap b\", \"third string long enough to live on the heap c\"]" },
    },
    .{
        .name = "low_level - prepend after drop_first leaves a shared list unchanged",
        .source =
        \\{
        \\xs = [
        \\    Str.concat("first string long enough to live on the heap ", "a"),
        \\    Str.concat("second string long enough to live on the heap ", "b"),
        \\]
        \\ys = xs.drop_first(1)
        \\zs = ys.prepend(Str.concat("pushed string long enough to live on the heap ", "z"))
        \\(xs, ys, zs)
        \\}
        ,
        .expected = .{ .inspect_str = "([\"first string long enough to live on the heap a\", \"second string long enough to live on the heap b\"], [\"second string long enough to live on the heap b\"], [\"pushed string long enough to live on the heap z\", \"second string long enough to live on the heap b\"])" },
    },
    .{
        .name = "low_level - zero-sized list append grows its capacity to its length",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.append(x, {})
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(4, 4)" },
    },
    .{
        .name = "low_level - zero-sized list insert grows its capacity to its length",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.insert(x, 1, {}).ok_or([])
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(4, 4)" },
    },
    .{
        .name = "low_level - zero-sized list set keeps its capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.set(x, 1, {}).ok_or([])
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list swap keeps its capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.swap(x, 0, 2).ok_or([])
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list take_first has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.take_first(x, 2)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list take_last has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.take_last(x, 2)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list drop_first has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.drop_first(x, 1)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list drop_last has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.drop_last(x, 1)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        // The emptied list keeps its allocation: a uniquely owned list of
        // ten items with room for sixteen still has room for sixteen.
        .name = "low_level - clear keeps a unique list's capacity",
        .source =
        \\{
        \\x = List.append(List.with_capacity(16), 1.U8)
        \\r = List.clear(x)
        \\(List.len(r), List.capacity(r) >= 16)
        \\}
        ,
        .expected = .{ .inspect_str = "(0, True)" },
        // The wasm test mode's host imports report every list as shared,
        // so no list keeps its allocation there.
        .skip = .{ .wasm = true },
    },
    .{
        .name = "low_level - zero-sized list clear keeps its capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.clear(x)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(0, 3)" },
    },
    .{
        .name = "low_level - zero-sized list release_excess_capacity has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.release_excess_capacity(x)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list reserve records the reservation",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.reserve(x, 4)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 7)" },
    },
    .{
        .name = "low_level - zero-sized list repeat has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.repeat({}, 3)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list split_at has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.split_at(x, 1).others
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 2)" },
    },
    .{
        .name = "low_level - zero-sized list join has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.join([x, x])
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(6, 6)" },
    },
    .{
        .name = "low_level - zero-sized list map has no spare capacity",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.map(x, |e| e)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 3)" },
    },
    .{
        .name = "low_level - zero-sized list with_capacity records the reservation",
        .source =
        \\{
        \\r : List({})
        \\r = List.with_capacity(5)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(0, 5)" },
    },
    .{
        .name = "low_level - zero-sized list keeps its reservation as it fills and clears",
        .source =
        \\{
        \\r : List({})
        \\r = List.with_capacity(5).append({}).append({})
        \\c = List.clear(r)
        \\(List.len(r), List.capacity(r), List.len(c), List.capacity(c))
        \\}
        ,
        .expected = .{ .inspect_str = "(2, 5, 0, 5)" },
    },
    .{
        .name = "low_level - zero-sized list reserve below its capacity changes nothing",
        .source =
        \\{
        \\x : List({})
        \\x = [{}, {}, {}]
        \\r = List.reserve(List.reserve(x, 10), 2)
        \\(List.len(r), List.capacity(r))
        \\}
        ,
        .expected = .{ .inspect_str = "(3, 13)" },
    },
    .{
        .name = "low_level - List.append on non-empty list",
        .source =
        \\{
        \\x = List.append([0, 1, 2, 3], 4)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - List.reserve is public and preserves contents",
        .source =
        \\{
        \\x = List.reserve([0, 1, 2], 4)
        \\tail = List.append(x, 3)
        \\List.get(tail, 3)
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(3.0)" },
    },
    .{
        .name = "low_level - List.reserve supports repeated append",
        .source =
        \\{
        \\reserved = List.reserve([], 3)
        \\one = List.append(reserved, 1)
        \\two = List.append(one, 2)
        \\three = List.append(two, 3)
        \\List.len(three)
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.release_excess_capacity is public",
        .source =
        \\{
        \\reserved = List.reserve([1, 2], 8)
        \\trimmed = List.release_excess_capacity(reserved)
        \\List.len(trimmed)
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.append on empty list",
        .source =
        \\{
        \\x = List.append([], 0)
        \\got = List.get(x, 0)
        \\got
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(0.0)" },
    },
    .{
        .name = "low_level - List.append a list on empty list",
        .source =
        \\{
        \\x = List.append([], [])
        \\len = List.len(x)
        \\got = List.get(x, 0)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - List.get composite list element",
        .source =
        \\{
        \\got = List.get([[]], 0)
        \\got
        \\}
        ,
        .expected = .{ .inspect_str = "Ok([])" },
    },
    .{
        .name = "low_level - List.reserve composite empty list",
        .source =
        \\{
        \\x = List.reserve([], 1)
        \\List.len(x)
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.append composite empty list without get",
        .source =
        \\{
        \\x = List.append([], [])
        \\List.len(x)
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - List.append for strings",
        .source =
        \\{
        \\x = List.append(["cat", "chases"], "rat")
        \\len = List.len(x)
        \\got = List.get(x, 2)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.append for list of lists",
        .source =
        \\{
        \\x = List.append([[0, 1], [2, 3, 4], [5, 6, 7]], [8,9])
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.append for list of tuples",
        .source =
        \\{
        \\x = List.append([(-1, 0, 1), (2, 3, 4), (5, 6, 7)], (-2, -3, -4))
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.append for list of records",
        .source =
        \\{
        \\x = List.append([{x:"1", y: "1"}, {x: "2", y: "4"}, {x: "5", y: "7"}], {x: "2", y: "4"})
        \\len = List.len(x)
        \\tail = match List.get(x, 3) { Ok(rec) => rec.x, _ => "wrong"}
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.append for already refcounted elt",
        .source =
        \\{
        \\new = [8, 9]
        \\w = [new, new, new, [10, 11]]
        \\x = List.append([[0, 1], [2, 3, 4], [5, 6, 7]], new)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - List.append for list of tuples with strings (issue 8650)",
        .source =
        \\{
        \\x = List.append([("a", "b")], ("hello", "world"))
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.append tuple to empty list (issue 8758)",
        .source =
        \\{
        \\x = List.append([], ("hello", "world"))
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        // 2^32 does not fit a 32-bit target's word: the index saturates
        // instead of wrapping to 0.
        .name = "low_level - zero-sized List.sublist and List.drop_at take indexes of 2^32 and more",
        .source = "(List.sublist([{}, {}], { start: 4_294_967_296, len: 1 }), List.sublist([{}, {}], { start: 0, len: 4_294_967_296 }), List.drop_at([{}], 4_294_967_296), List.drop_at([{}, {}], 4_294_967_297))",
        .expected = .{ .inspect_str = "([], [{}, {}], [{}], [{}, {}])" },
    },
    .{
        .name = "low_level - List.drop_at on an empty list at index 0",
        .source =
        \\{
        \\x = List.drop_at([], 0)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.drop_at on an empty list at index >0",
        .source =
        \\{
        \\x = List.drop_at([], 10)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.drop_at on non-empty list",
        .source =
        \\{
        \\x = List.drop_at([1, 2, 3], 0)
        \\len = List.len(x)
        \\first = List.get(x, 0)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.drop_at out of bounds on non-empty list",
        .source =
        \\{
        \\x = List.drop_at([1, 2, 3, 4, 5], 10)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - List.drop_at on refcounted List(Str)",
        .source =
        \\{
        \\x = List.drop_at(["cat", "chases", "rat"], 1)
        \\len = List.len(x)
        \\second = List.get(x, 1)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.drop_at on refcounted List(List(Str))",
        .source =
        \\{
        \\x = List.drop_at([["two", "words"], [], ["a", "four", "word", "list"]], 1)
        \\len = List.len(x)
        \\second = Try.ok_or(List.get(x, 1), [])
        \\elt_len =  List.len(second)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - List.sublist on empty list",
        .source =
        \\{
        \\x = List.sublist([], {start: 0, len: 10})
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.sublist on non-empty list",
        .source =
        \\{
        \\x = List.sublist([0, 1, 2, 3, 4], {start: 1, len: 3})
        \\len = List.len(x)
        \\slice_start = List.get(x, 0)
        \\slice_end = List.get(x, 2)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.sublist start out of bounds",
        .source =
        \\{
        \\x = List.sublist([0, 1, 2, 3, 4], {start: 100, len: 3})
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.sublist requesting beyond end of list gives you input list",
        .source =
        \\{
        \\x = List.sublist([0, 1, 2, 3, 4], {start: 0, len: 10000})
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - U8.from_str parses explicit unsigned width",
        .source =
        \\{
        \\match U8.from_str("42") {
        \\    Ok(value) => value
        \\    Err(_) => 0.U8
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "low_level - U128.from_str parses explicit 128-bit integer",
        .source =
        \\{
        \\match U128.from_str("340282366920938463463374607431768211455") {
        \\    Ok(value) => U128.to_str(value)
        \\    Err(_) => "bad"
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "\"340282366920938463463374607431768211455\"" },
    },
    .{
        .name = "low_level - F32.from_str parses explicit float width",
        .source =
        \\{
        \\match F32.from_str("3.5") {
        \\    Ok(value) => F32.to_str(value)
        \\    Err(_) => "bad"
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "\"3.5\"" },
    },
    .{
        .name = "low_level - Dec.from_str parses explicit decimal",
        .source =
        \\{
        \\match Dec.from_str("12.5") {
        \\    Ok(value) => Dec.to_str(value)
        \\    Err(_) => "bad"
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "\"12.5\"" },
    },
    .{
        .name = "low_level - from_str_prefix worked example from issue 7010",
        .source =
        \\{
        \\    expect_lit : Str, Str -> Try(Str, [Expected(Str)])
        \\    expect_lit = |s, lit|
        \\        if Str.starts_with(s, lit) Ok(Str.drop_prefix(s, lit)) else Err(Expected(lit))
        \\
        \\    parse_line : Str -> Try(((U64, U64), U64), [OutOfRange, NotANumber, Expected(Str)])
        \\    parse_line = |line| {
        \\        { value: a, rest: r1 } = U64.from_str_prefix(line)?
        \\        r2 = expect_lit(r1, ",")?
        \\        { value: b, rest: r3 } = U64.from_str_prefix(r2)?
        \\        r4 = expect_lit(r3, " -> ")?
        \\        { value: c, rest: r5 } = U64.from_str_prefix(r4)?
        \\        if Str.is_empty(r5) Ok(((a, b), c)) else Err(Expected("end of line"))
        \\    }
        \\
        \\    parse_line("12,34 -> 56") == Ok(((12, 34), 56))
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Json number decoding rejects Roc-only numeric continuations",
        .source =
        \\{
        \\    i : Str -> Try(List(I64), _)
        \\    i = |s| Json.parse(s)
        \\    u : Str -> Try(U8, _)
        \\    u = |s| Json.parse(s)
        \\    f : Str -> Try(F64, _)
        \\    f = |s| Json.parse(s)
        \\    ok = i("[ 1 , -2,0,12 ]") == Ok([1, -2, 0, 12]) and u(" 255 ") == Ok(255) and f("-0.5E+1") == Ok(-5.0) and f("1e2") == Ok(100.0)
        \\    bad_ints = ["[1_0]", "[0x1]", "[1e5]", "[01]", "[+1]", "[1.5]", "[1a]", "[1:]", "[-]", "[1e-0]"].all(|s| i(s).is_err())
        \\    bad_u8 = ["256", "-1", "0b1", "1 x"].all(|s| u(s).is_err())
        \\    bad_f = ["inf", "-infinity", "nan", "1.", ".5", "1_0.0", "0x1p3", "1e", "+1.0", "1.0f"].all(|s| f(s).is_err())
        \\    ok and bad_ints and bad_u8 and bad_f
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // RFC 8259 `ws` is space, tab, LF and CR only; a vertical tab, form
        // feed, no-break space or line separator is not JSON whitespace
        // anywhere around a tag object, including after an empty payload.
        .name = "low_level - Json tag objects reject non-JSON whitespace around an empty payload",
        .source =
        \\{
        \\    p : Str -> Try([Empty, One(Str)], [InvalidJson(Str)])
        \\    p = |s| Json.parse(s)
        \\    ok = p("{\"Empty\":{}}") == Ok(Empty) and p(" \t\r\n{ \"Empty\" : { \t\r\n} \t\r\n} \t\r\n") == Ok(Empty) and p("{\"One\":\"x\" \t\r\n}") == Ok(One("x"))
        \\    rejected = ["\u(0B)", "\u(0C)", "\u(A0)", "\u(2028)"].map(|ws| [
        \\        p("{\"Empty\":{}${ws}}").is_err(),
        \\        p("{\"Empty\":{} ${ws} }").is_err(),
        \\        p("{\"Empty\":{${ws}}}").is_err(),
        \\        p("{\"Empty\":${ws}{}}").is_err(),
        \\        p("{\"Empty\":{}}${ws}").is_err(),
        \\        p("{\"One\":\"x\"${ws}}").is_err(),
        \\    ])
        \\    (ok, rejected)
        \\}
        ,
        .expected = .{ .inspect_str = "(True, [[True, True, True, True, True, True], [True, True, True, True, True, True], [True, True, True, True, True, True], [True, True, True, True, True, True]])" },
    },
    .{
        // Header values drop surrounding optional whitespace (RFC 9110 OWS:
        // spaces and horizontal tabs) and keep every other character.
        .name = "low_level - HttpHeader values trim only spaces and tabs",
        .source =
        \\{
        \\    h : Str -> Try({ content_length : U64, host : Str }, [BadHeader, MissingHeader(Str)])
        \\    h = |s| Encoding.HttpHeader.parse(s)
        \\    line : Str -> Try(Str, [BadHeader, MissingHeader(Str)])
        \\    line = |s| Encoding.HttpHeader.parse(s)
        \\    ok = h("Content-Length: \t 12 \t\r\nHost:\t x y \r\n\r\n") == Ok({ content_length: 12, host: "x y" }) and line(" \t x \t\r\n") == Ok("x")
        \\    kept = ["\u(0B)", "\u(0C)", "\u(A0)", "\u(2028)"].map(|ws| [
        \\        h("Content-Length: 1\r\nHost: ${ws}x\r\n") == Ok({ content_length: 1, host: "${ws}x" }),
        \\        h("Content-Length: 1\r\nHost: x${ws} \r\n") == Ok({ content_length: 1, host: "x${ws}" }),
        \\        h("Content-Length: ${ws}1\r\nHost: x\r\n") == Err(BadHeader),
        \\        h("Content-Length: 1${ws}\r\nHost: x\r\n") == Err(BadHeader),
        \\        line(" ${ws}x${ws} ") == Ok("${ws}x${ws}"),
        \\    ])
        \\    (ok, kept)
        \\}
        ,
        .expected = .{ .inspect_str = "(True, [[True, True, True, True, True], [True, True, True, True, True], [True, True, True, True, True], [True, True, True, True, True]])" },
    },
    .{
        // RFC 9110 header integers (`1*DIGIT`) accept only non-empty ASCII
        // decimal digits within U64, rejecting Roc integer literal syntax
        // such as underscores, signs, radix prefixes, and exponents.
        .name = "low_level - HttpHeader U64 decoding accepts only ASCII decimal digits",
        .source =
        \\{
        \\    h : Str -> Try({ content_length : U64, host : Str }, [BadHeader, MissingHeader(Str)])
        \\    h = |s| Encoding.HttpHeader.parse(s)
        \\    u : Str -> Try(U64, [BadHeader, MissingHeader(Str)])
        \\    u = |s| Encoding.HttpHeader.parse(s)
        \\    ok = h("Content-Length: 0007\r\nHost: x\r\n") == Ok({ content_length: 7, host: "x" })
        \\        and h("Content-Length: \t0 \r\nHost: x\r\n") == Ok({ content_length: 0, host: "x" })
        \\        and u("000") == Ok(0)
        \\        and u(" \t18446744073709551615\t \r\n") == Ok(18446744073709551615)
        \\    bad_tokens = [
        \\        "2_7",
        \\        "+1",
        \\        "-0",
        \\        "-1",
        \\        "0x1",
        \\        "0X1",
        \\        "0b1",
        \\        "0B1",
        \\        "0o1",
        \\        "0O1",
        \\        "1e2",
        \\        "1E2",
        \\        "1e+2",
        \\        "1e-0",
        \\        "0e-5",
        \\        "",
        \\        " \t ",
        \\        "1 2",
        \\        "12x",
        \\        "18446744073709551616",
        \\    ]
        \\    repro = h("COnTENt-LEnGTH:2_7") == Err(BadHeader)
        \\    bad_u = bad_tokens.all(|tok| u(tok) == Err(BadHeader))
        \\    bad_rec = bad_tokens.all(|tok| h("Content-Length: ${tok}\r\nHost: x\r\n") == Err(BadHeader))
        \\    bad_rec_missing_other = bad_tokens.all(|tok| h("Content-Length: ${tok}") == Err(BadHeader))
        \\    ok and repro and bad_u and bad_rec and bad_rec_missing_other
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - from_str_prefix issue 7010 expects",
        .source =
        \\{
        \\    a = I64.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
        \\    b = F64.from_str_prefix("1.5e3]") == Ok({ value: 1500.0, rest: "]" })
        \\    c = U8.from_str_prefix("300,") == Err(OutOfRange)
        \\    d = U8.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
        \\    e = U8.from_str_prefix("abc") == Err(NotANumber)
        \\    f = U8.from_utf8_prefix([]) == Err(NotANumber)
        \\    [a, b, c, d, e, f]
        \\}
        ,
        .expected = .{ .inspect_str = "[True, True, True, True, True, True]" },
    },
    .{
        .name = "low_level - U8.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : U8, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => U8.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(U8.from_str_prefix("255x")), show(U8.from_str_prefix("256x")), show(U8.from_str_prefix("-0,")), show(U8.from_str_prefix("-5"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"255|x,OutOfRange,0|,,OutOfRange\"" },
    },
    .{
        .name = "low_level - U8.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match U8.from_utf8_prefix([0x32, 0x35, 0x35, 0x78]) {
        \\        Ok({ value, rest }) => U8.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"255|x\"" },
    },
    .{
        .name = "low_level - I8.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : I8, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => I8.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(I8.from_str_prefix("127 ")), show(I8.from_str_prefix("-128)")), show(I8.from_str_prefix("128")), show(I8.from_str_prefix("-129"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"127| ,-128|),OutOfRange,OutOfRange\"" },
    },
    .{
        .name = "low_level - I8.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match I8.from_utf8_prefix([0x31, 0x32, 0x37, 0x20]) {
        \\        Ok({ value, rest }) => I8.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"127| \"" },
    },
    .{
        .name = "low_level - U16.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : U16, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => U16.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(U16.from_str_prefix("65535;")), show(U16.from_str_prefix("65536")), show(U16.from_str_prefix("0x1Fz"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"65535|;,OutOfRange,31|z\"" },
    },
    .{
        .name = "low_level - U16.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match U16.from_utf8_prefix([0x36, 0x35, 0x35, 0x33, 0x35, 0x3B]) {
        \\        Ok({ value, rest }) => U16.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"65535|;\"" },
    },
    .{
        .name = "low_level - I16.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : I16, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => I16.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(I16.from_str_prefix("32767.5")), show(I16.from_str_prefix("-32768")), show(I16.from_str_prefix("-32769"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"32767|.5,-32768|,OutOfRange\"" },
    },
    .{
        .name = "low_level - I16.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match I16.from_utf8_prefix([0x33, 0x32, 0x37, 0x36, 0x37, 0x2E, 0x35]) {
        \\        Ok({ value, rest }) => I16.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"32767|.5\"" },
    },
    .{
        .name = "low_level - U32.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : U32, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => U32.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(U32.from_str_prefix("4294967295]")), show(U32.from_str_prefix("4294967296")), show(U32.from_str_prefix("0b12"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"4294967295|],OutOfRange,1|2\"" },
    },
    .{
        .name = "low_level - U32.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match U32.from_utf8_prefix([0x34, 0x32, 0x39, 0x34, 0x39, 0x36, 0x37, 0x32, 0x39, 0x35, 0x5D]) {
        \\        Ok({ value, rest }) => U32.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"4294967295|]\"" },
    },
    .{
        .name = "low_level - I32.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : I32, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => I32.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(I32.from_str_prefix("2147483647,")), show(I32.from_str_prefix("-2147483648")), show(I32.from_str_prefix("2147483648"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"2147483647|,,-2147483648|,OutOfRange\"" },
    },
    .{
        .name = "low_level - I32.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match I32.from_utf8_prefix([0x32, 0x31, 0x34, 0x37, 0x34, 0x38, 0x33, 0x36, 0x34, 0x37, 0x2C]) {
        \\        Ok({ value, rest }) => I32.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"2147483647|,\"" },
    },
    .{
        .name = "low_level - U64.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : U64, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => U64.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(U64.from_str_prefix("18446744073709551615 ")), show(U64.from_str_prefix("18446744073709551616")), show(U64.from_str_prefix("2e5ast")), show(U64.from_str_prefix("1.2.3"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"18446744073709551615| ,OutOfRange,200000|ast,1|.2.3\"" },
    },
    .{
        .name = "low_level - U64.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match U64.from_utf8_prefix([0x31, 0x38, 0x34, 0x34, 0x36, 0x37, 0x34, 0x34, 0x30, 0x37, 0x33, 0x37, 0x30, 0x39, 0x35, 0x35, 0x31, 0x36, 0x31, 0x35, 0x20]) {
        \\        Ok({ value, rest }) => U64.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"18446744073709551615| \"" },
    },
    .{
        .name = "low_level - I64.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : I64, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => I64.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(I64.from_str_prefix("9223372036854775807x")), show(I64.from_str_prefix("-9223372036854775808x")), show(I64.from_str_prefix("9223372036854775808")), show(I64.from_str_prefix("-"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"9223372036854775807|x,-9223372036854775808|x,OutOfRange,NotANumber\"" },
    },
    .{
        .name = "low_level - I64.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match I64.from_utf8_prefix([0x39, 0x32, 0x32, 0x33, 0x33, 0x37, 0x32, 0x30, 0x33, 0x36, 0x38, 0x35, 0x34, 0x37, 0x37, 0x35, 0x38, 0x30, 0x37, 0x78]) {
        \\        Ok({ value, rest }) => I64.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"9223372036854775807|x\"" },
    },
    .{
        .name = "low_level - U128.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : U128, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => U128.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(U128.from_str_prefix("340282366920938463463374607431768211455!")), show(U128.from_str_prefix("340282366920938463463374607431768211456")), show(U128.from_str_prefix("1_000_"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"340282366920938463463374607431768211455|!,OutOfRange,1000|_\"" },
    },
    .{
        .name = "low_level - U128.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match U128.from_utf8_prefix([0x33, 0x34, 0x30, 0x32, 0x38, 0x32, 0x33, 0x36, 0x36, 0x39, 0x32, 0x30, 0x39, 0x33, 0x38, 0x34, 0x36, 0x33, 0x34, 0x36, 0x33, 0x33, 0x37, 0x34, 0x36, 0x30, 0x37, 0x34, 0x33, 0x31, 0x37, 0x36, 0x38, 0x32, 0x31, 0x31, 0x34, 0x35, 0x35, 0x21]) {
        \\        Ok({ value, rest }) => U128.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"340282366920938463463374607431768211455|!\"" },
    },
    .{
        .name = "low_level - I128.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : I128, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => I128.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(I128.from_str_prefix("170141183460469231731687303715884105727?")), show(I128.from_str_prefix("-170141183460469231731687303715884105728?")), show(I128.from_str_prefix("170141183460469231731687303715884105728")), show(I128.from_str_prefix("2e-1"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"170141183460469231731687303715884105727|?,-170141183460469231731687303715884105728|?,OutOfRange,OutOfRange\"" },
    },
    .{
        .name = "low_level - I128.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match I128.from_utf8_prefix([0x31, 0x37, 0x30, 0x31, 0x34, 0x31, 0x31, 0x38, 0x33, 0x34, 0x36, 0x30, 0x34, 0x36, 0x39, 0x32, 0x33, 0x31, 0x37, 0x33, 0x31, 0x36, 0x38, 0x37, 0x33, 0x30, 0x33, 0x37, 0x31, 0x35, 0x38, 0x38, 0x34, 0x31, 0x30, 0x35, 0x37, 0x32, 0x37, 0x3F]) {
        \\        Ok({ value, rest }) => I128.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"170141183460469231731687303715884105727|?\"" },
    },
    .{
        .name = "low_level - Dec.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : Dec, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => Dec.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(Dec.from_str_prefix("1.5]")), show(Dec.from_str_prefix("-.5x")), show(Dec.from_str_prefix("1e-19")), show(Dec.from_str_prefix("inf"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"1.5|],-0.5|x,OutOfRange,NotANumber\"" },
    },
    .{
        .name = "low_level - Dec.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match Dec.from_utf8_prefix([0x31, 0x2E, 0x35, 0x5D]) {
        \\        Ok({ value, rest }) => Dec.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"1.5|]\"" },
    },
    .{
        .name = "low_level - F32.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : F32, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => F32.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(F32.from_str_prefix("3.5,")), show(F32.from_str_prefix(".5x")), show(F32.from_str_prefix("1e400")), show(F32.from_str_prefix("nan?"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"3.5|,,0.5|x,OutOfRange,nan|?\"" },
    },
    .{
        .name = "low_level - F32.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match F32.from_utf8_prefix([0x33, 0x2E, 0x35, 0x2C]) {
        \\        Ok({ value, rest }) => F32.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"3.5|,\"" },
    },
    .{
        .name = "low_level - F64.from_str_prefix boundaries",
        .source =
        \\{
        \\    show : Try({ value : F64, rest : Str }, [OutOfRange, NotANumber]) -> Str
        \\    show = |r| match r {
        \\        Ok({ value, rest }) => F64.to_str(value).concat("|").concat(rest)
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    Str.join_with([show(F64.from_str_prefix("1.5e3]")), show(F64.from_str_prefix("0x1p3 ")), show(F64.from_str_prefix("1e-400;")), show(F64.from_str_prefix("1e400")), show(F64.from_str_prefix("+inf!"))], ",")
        \\}
        ,
        .expected = .{ .inspect_str = "\"1500|],8| ,0|;,OutOfRange,inf|!\"" },
    },
    .{
        .name = "low_level - F64.from_utf8_prefix matches from_str_prefix",
        .source =
        \\{
        \\    match F64.from_utf8_prefix([0x31, 0x2E, 0x35, 0x65, 0x33, 0x5D]) {
        \\        Ok({ value, rest }) => F64.to_str(value).concat("|").concat(Str.from_utf8_lossy(rest))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"1500|]\"" },
    },
    .{
        .name = "low_level - from_utf8_prefix keeps a non-UTF-8 payload in rest",
        .source =
        \\{
        \\    bytes = [0x24, 0x31, 0x32, 0x0D, 0x0A, 0xFF, 0xFE, 0x00, 0xC3]
        \\    match U32.from_utf8_prefix(List.drop_first(bytes, 1)) {
        \\        Ok({ value, rest }) => (value, rest, List.len(bytes))
        \\        Err(_) => (0, [], 0)
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "(12, [13, 10, 255, 254, 0, 195], 9)" },
    },
    .{
        .name = "low_level - from_str_prefix small rest reused after",
        .source =
        \\{
        \\    source = "42,xy"
        \\    match U8.from_str_prefix(source) {
        \\        Ok({ value, rest }) => Str.join_with([rest, rest, source, U8.to_str(value)], "/")
        \\        Err(_) => "bad"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\",xy/,xy/42,xy/42\"" },
    },
    .{
        .name = "low_level - from_str_prefix heap rest reused after",
        .source =
        \\{
        \\    source = Str.concat("-1234", " is followed by a tail long enough to live on the heap")
        \\    match I32.from_str_prefix(source) {
        \\        Ok({ value, rest }) => {
        \\            again = Str.concat(rest, rest)
        \\            Str.join_with([I32.to_str(value), U64.to_str(Str.count_utf8_bytes(again)), U64.to_str(Str.count_utf8_bytes(source)), Str.drop_prefix(rest, " is")], "|")
        \\        }
        \\        Err(_) => "bad"
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "\"-1234|108|59| followed by a tail long enough to live on the heap\"" },
    },
    .{
        .name = "low_level - from_utf8_prefix heap rest reused after",
        .source =
        \\{
        \\    source = Str.to_utf8("77 is followed by a tail long enough to live on the heap")
        \\    match U16.from_utf8_prefix(source) {
        \\        Ok({ value, rest }) => {
        \\            again = List.concat(rest, rest)
        \\            (value, List.len(rest), List.len(again), List.len(source), Str.from_utf8_lossy(rest) == " is followed by a tail long enough to live on the heap")
        \\        }
        \\        Err(_) => (0, 0, 0, 0, False)
        \\    }
        \\}
        ,
        .expected = .{ .inspect_str = "(77, 54, 108, 56, True)" },
    },
    .{
        .name = "low_level - from_str_prefix error leaves rest empty and source intact",
        .source =
        \\{
        \\    source = Str.concat("99999999999", " is followed by a tail long enough to live on the heap")
        \\    r = U32.from_str_prefix(source)
        \\    (r == Err(OutOfRange), Str.count_utf8_bytes(source))
        \\}
        ,
        .expected = .{ .inspect_str = "(True, 65)" },
    },
    .{
        .name = "low_level - from_str_prefix on runtime-built small and heap strings",
        .source =
        \\{
        \\    tail = Str.repeat("z", 30)
        \\    run = |s| match U32.from_str_prefix(s) {
        \\        Ok({ value, rest }) => U32.to_str(value).concat("|").concat(U64.to_str(Str.count_utf8_bytes(Str.concat(rest, rest))))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    small = List.map(["7", "4294967296", "x", "12"], |p| Str.concat(p, ","))
        \\    heap = List.map(["88", "abc", "99999999999"], |p| Str.concat(p, tail))
        \\    Str.join_with(List.map(List.concat(small, heap), run), ";")
        \\}
        ,
        .expected = .{ .inspect_str = "\"7|2;OutOfRange;NotANumber;12|2;88|60;NotANumber;OutOfRange\"" },
    },
    .{
        .name = "low_level - from_utf8_prefix on runtime-built small and heap lists",
        .source =
        \\{
        \\    tail = List.repeat(0xFF, 30)
        \\    run = |bytes| match I16.from_utf8_prefix(bytes) {
        \\        Ok({ value, rest }) => I16.to_str(value).concat("|").concat(U64.to_str(List.len(List.concat(rest, rest))))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    small = List.map(["-5", "40000", "-"], |p| List.append(Str.to_utf8(p), 0xC3))
        \\    heap = List.map(["321", "q"], |p| List.concat(Str.to_utf8(p), tail))
        \\    Str.join_with(List.map(List.concat(small, heap), run), ";")
        \\}
        ,
        .expected = .{ .inspect_str = "\"-5|2;OutOfRange;NotANumber;321|60;NotANumber\"" },
    },
    .{
        .name = "low_level - F64 and Dec prefix parse on runtime-built heap inputs",
        .source =
        \\{
        \\    tail = Str.repeat(" tail", 8)
        \\    f = |s| match F64.from_str_prefix(s) {
        \\        Ok({ value, rest }) => F64.to_str(value).concat("|").concat(U64.to_str(Str.count_utf8_bytes(rest)))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    d = |s| match Dec.from_utf8_prefix(Str.to_utf8(s)) {
        \\        Ok({ value, rest }) => Dec.to_str(value).concat("|").concat(U64.to_str(List.len(rest)))
        \\        Err(OutOfRange) => "OutOfRange"
        \\        Err(NotANumber) => "NotANumber"
        \\    }
        \\    inputs = List.map(["2.5", "1e400", "nope"], |p| Str.concat(p, tail))
        \\    Str.join_with(List.concat(List.map(inputs, f), List.map(inputs, d)), ";")
        \\}
        ,
        .expected = .{ .inspect_str = "\"2.5|40;OutOfRange;NotANumber;2.5|40;OutOfRange;NotANumber\"" },
    },
    .{
        .name = "low_level - exact from_str accepts exponent notation issue 10550",
        .source =
        \\{
        \\u32 = match U32.from_str("2e5") {
        \\    Ok(value) => U32.to_str(value)
        \\    Err(_) => "bad int"
        \\}
        \\dec = match Dec.from_str("2e5") {
        \\    Ok(value) => Dec.to_str(value)
        \\    Err(_) => "bad dec"
        \\}
        \\"${u32}:${dec}"
        \\}
        ,
        .expected = .{ .inspect_str = "\"200000:200000.0\"" },
    },
    .{
        .name = "low_level - I64.from_str preserves explicit error path",
        .source =
        \\{
        \\match I64.from_str("nope") {
        \\    Ok(_) => "wrong"
        \\    Err(_) => "err"
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "\"err\"" },
    },
    .{
        .name = "low_level - Dec.to_str returns string representation of decimal",
        .source =
        \\{
        \\a : Dec
        \\a = 123.45.Dec
        \\x = Dec.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"123.45\"" },
    },
    .{
        .name = "low_level - Dec.to_str with negative decimal",
        .source =
        \\{
        \\a : Dec
        \\a = -456.78.Dec
        \\x = Dec.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-456.78\"" },
    },
    .{
        .name = "low_level - Dec.to_str with zero",
        .source =
        \\{
        \\a : Dec
        \\a = 0.0.Dec
        \\x = Dec.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"0.0\"" },
    },
    .{
        .name = "low_level - U8.to_str",
        .source =
        \\{
        \\a : U8
        \\a = 42.U8
        \\x = U8.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"42\"" },
    },
    .{
        .name = "low_level - I8.to_str with negative",
        .source =
        \\{
        \\a : I8
        \\a = -42.I8
        \\x = I8.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-42\"" },
    },
    .{
        .name = "low_level - I8.abs_diff uses signed operand layout",
        .source =
        \\{
        \\a : I8
        \\a = 120.I8
        \\b : I8
        \\b = -120.I8
        \\x = I8.abs_diff(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "240" },
    },
    .{
        .name = "low_level - I128.abs_diff spans the whole I128 range",
        .source =
        \\{
        \\a : I128
        \\a = I128.highest
        \\b : I128
        \\b = I128.lowest
        \\x = I128.abs_diff(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "340282366920938463463374607431768211455" },
    },
    .{
        .name = "low_level - F64.abs_diff keeps the fractional part",
        .source =
        \\{
        \\a : F64
        \\a = 7.5
        \\b : F64
        \\b = 2.25
        \\x = F64.abs_diff(b, a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "5.25" },
    },
    .{
        .name = "low_level - F32.abs_diff keeps the fractional part",
        .source =
        \\{
        \\a : F32
        \\a = -0.5
        \\b : F32
        \\b = 2.25
        \\x = F32.abs_diff(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2.75" },
    },
    .{
        .name = "low_level - F64.abs of negative zero is positive zero",
        .source =
        \\{
        \\a : F64
        \\a = -0.0
        \\x = F64.abs(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.to_str",
        .source =
        \\{
        \\a : U16
        \\a = 1000.U16
        \\x = U16.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"1000\"" },
    },
    .{
        .name = "low_level - I16.to_str with negative",
        .source =
        \\{
        \\a : I16
        \\a = -500.I16
        \\x = I16.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-500\"" },
    },
    .{
        .name = "regression: signed narrow formatting and 128-bit limb extraction",
        .source =
        \\{
        \\signed_16 = I16.to_str(-32768.I16)
        \\signed_32 = I32.to_str(-2147483648.I32)
        \\signed_128 = I128.to_str(-18446744073709551617.I128)
        \\unsigned_128 = U128.to_str(18446744073709551617.U128)
        \\"${signed_16}|${signed_32}|${signed_128}|${unsigned_128}"
        \\}
        ,
        .expected = .{ .inspect_str = "\"-32768|-2147483648|-18446744073709551617|18446744073709551617\"" },
    },
    .{
        .name = "low_level - U32.to_str",
        .source =
        \\{
        \\a : U32
        \\a = 100000.U32
        \\x = U32.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"100000\"" },
    },
    .{
        .name = "low_level - I32.to_str with negative",
        .source =
        \\{
        \\a : I32
        \\a = -12345.I32
        \\x = I32.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-12345\"" },
    },
    .{
        .name = "low_level - U64.to_str",
        .source =
        \\{
        \\a : U64
        \\a = 9876543210.U64
        \\x = U64.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"9876543210\"" },
    },
    .{
        .name = "low_level - I64.to_str with negative",
        .source =
        \\{
        \\a : I64
        \\a = -9876543210.I64
        \\x = I64.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-9876543210\"" },
    },
    .{
        .name = "low_level - U128.to_str",
        .source =
        \\{
        \\a : U128
        \\a = 12345678901234567890.U128
        \\x = U128.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"12345678901234567890\"" },
    },
    .{
        .name = "low_level - I128.to_str with negative",
        .source =
        \\{
        \\a : I128
        \\a = -12345678901234567890.I128
        \\x = I128.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-12345678901234567890\"" },
    },
    .{
        .name = "low_level - F32.to_str",
        .source =
        \\{
        \\a : F32
        \\a = 3.14.F32
        \\x = F32.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"3.14\"" },
    },
    .{
        .name = "low_level - F64.to_str",
        .source =
        \\{
        \\a : F64
        \\a = 3.14159265359.F64
        \\x = F64.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"3.14159265359\"" },
    },
    .{
        .name = "low_level - F32.to_str with negative",
        .source =
        \\{
        \\a : F32
        \\a = -2.5.F32
        \\x = F32.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-2.5\"" },
    },
    .{
        .name = "low_level - F64.to_str with negative",
        .source =
        \\{
        \\a : F64
        \\a = -123.456.F64
        \\x = F64.to_str(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"-123.456\"" },
    },
    .{
        .name = "low_level - Str.starts_with returns True for matching prefix",
        .source =
        \\{
        \\x = Str.starts_with("hello world", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.starts_with returns False for non-matching prefix",
        .source =
        \\{
        \\x = Str.starts_with("hello world", "world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.starts_with with empty prefix",
        .source =
        \\{
        \\x = Str.starts_with("hello", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.starts_with with empty string and empty prefix",
        .source =
        \\{
        \\x = Str.starts_with("", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.starts_with with prefix longer than string",
        .source =
        \\{
        \\x = Str.starts_with("hi", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.ends_with returns True for matching suffix",
        .source =
        \\{
        \\x = Str.ends_with("hello world", "world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.ends_with returns False for non-matching suffix",
        .source =
        \\{
        \\x = Str.ends_with("hello world", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.ends_with with empty suffix",
        .source =
        \\{
        \\x = Str.ends_with("hello", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.ends_with with empty string and empty suffix",
        .source =
        \\{
        \\x = Str.ends_with("", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.ends_with with suffix longer than string",
        .source =
        \\{
        \\x = Str.ends_with("hi", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "False" },
    },
    .{
        .name = "low_level - Str.repeat basic repetition",
        .source =
        \\{
        \\x = Str.repeat("ab", 3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"ababab\"" },
    },
    .{
        .name = "low_level - Str.repeat with zero count",
        .source =
        \\{
        \\x = Str.repeat("hello", 0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.repeat with one count",
        .source =
        \\{
        \\x = Str.repeat("hello", 1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.repeat empty string",
        .source =
        \\{
        \\x = Str.repeat("", 5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.with_prefix basic",
        .source =
        \\{
        \\x = Str.with_prefix("world", "hello ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world\"" },
    },
    .{
        .name = "low_level - Str.with_prefix empty prefix",
        .source =
        \\{
        \\x = Str.with_prefix("hello", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.with_prefix empty string",
        .source =
        \\{
        \\x = Str.with_prefix("", "prefix")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"prefix\"" },
    },
    .{
        .name = "low_level - Str.with_prefix both empty",
        .source =
        \\{
        \\x = Str.with_prefix("", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix removes matching prefix",
        .source =
        \\{
        \\x = Str.drop_prefix("hello world", "hello ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"world\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix returns original when no match",
        .source =
        \\{
        \\x = Str.drop_prefix("hello world", "goodbye ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix with empty prefix",
        .source =
        \\{
        \\x = Str.drop_prefix("hello", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix removes entire string",
        .source =
        \\{
        \\x = Str.drop_prefix("hello", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.drop_prefix prefix longer than string",
        .source =
        \\{
        \\x = Str.drop_prefix("hi", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hi\"" },
    },
    .{
        .name = "low_level - Str.drop_suffix removes matching suffix",
        .source =
        \\{
        \\x = Str.drop_suffix("hello world", " world")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.drop_suffix returns original when no match",
        .source =
        \\{
        \\x = Str.drop_suffix("hello world", " goodbye")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world\"" },
    },
    .{
        .name = "low_level - Str.drop_suffix with empty suffix",
        .source =
        \\{
        \\x = Str.drop_suffix("hello", "")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.drop_suffix removes entire string",
        .source =
        \\{
        \\x = Str.drop_suffix("hello", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.drop_suffix suffix longer than string",
        .source =
        \\{
        \\x = Str.drop_suffix("hi", "hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hi\"" },
    },
    .{
        .name = "low_level - Str.split_first returns seamless before and after slices",
        .source =
        \\{
        \\x = match Str.split_first("alpha:beta", ":") {
        \\    Ok(parts) => Str.count_utf8_bytes(parts.before) * 100 + Str.count_utf8_bytes(parts.after)
        \\    Err(_) => 0
        \\}
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "504" },
    },
    .{
        .name = "low_level - Str.split_last returns seamless before and after slices",
        .source =
        \\{
        \\x = match Str.split_last("alpha:beta:gamma", ":") {
        \\    Ok(parts) => Str.count_utf8_bytes(parts.before) * 100 + Str.count_utf8_bytes(parts.after)
        \\    Err(_) => 0
        \\}
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1005" },
    },
    .{
        .name = "low_level - U8.to_i16 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 200.U8
        \\x = U8.to_i16(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "200" },
    },
    .{
        .name = "low_level - U8.to_i32 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 255.U8
        \\x = U8.to_i32(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - U8.to_i64 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 128.U8
        \\x = U8.to_i64(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U8.to_i128 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 100.U8
        \\x = U8.to_i128(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "100" },
    },
    .{
        .name = "low_level - U8.to_u16 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 200.U8
        \\x = U8.to_u16(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "200" },
    },
    .{
        .name = "low_level - U8.to_u32 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 255.U8
        \\x = U8.to_u32(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - U8.to_u64 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 128.U8
        \\x = U8.to_u64(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U8.to_u128 safe widening",
        .source =
        \\{
        \\a : U8
        \\a = 50.U8
        \\x = U8.to_u128(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "50" },
    },
    .{
        .name = "low_level - U8.to_i8_wrap in range",
        .source =
        \\{
        \\a : U8
        \\a = 100.U8
        \\x = U8.to_i8_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "100" },
    },
    .{
        .name = "low_level - U8.to_i8_wrap out of range wraps",
        .source =
        \\{
        \\a : U8
        \\a = 200.U8
        \\x = U8.to_i8_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-56" },
    },
    .{
        .name = "low_level - U8.to_i8_try in range returns Ok",
        .source =
        \\{
        \\a : U8
        \\a = 100.U8
        \\x = U8.to_i8_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(100)" },
    },
    .{
        .name = "low_level - U8.to_i8_try out of range returns Err",
        .source =
        \\{
        \\a : U8
        \\a = 200.U8
        \\x = U8.to_i8_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - U128.to_i64_try at I64.highest returns Ok",
        .source =
        \\{
        \\a : U128
        \\a = 9223372036854775807.U128
        \\x = U128.to_i64_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(9223372036854775807)" },
    },
    .{
        .name = "low_level - U128.to_i64_try one past I64.highest returns Err",
        .source =
        \\{
        \\a : U128
        \\a = 9223372036854775808.U128
        \\x = U128.to_i64_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - U8.to_f32",
        .source =
        \\{
        \\a : U8
        \\a = 42.U8
        \\x = U8.to_f32(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "low_level - U8.to_f64",
        .source =
        \\{
        \\a : U8
        \\a = 255.U8
        \\x = U8.to_f64(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - I64.to_f32 rounds directly without an F64 intermediate",
        .source = "F32.to_bits(I64.to_f32(4611686293305294849))",
        .expected = .{ .inspect_str = "1585446913" },
    },
    .{
        .name = "low_level - U64.to_f32 rounds directly without an F64 intermediate",
        .source = "F32.to_bits(U64.to_f32(4611686293305294849))",
        .expected = .{ .inspect_str = "1585446913" },
    },
    .{
        .name = "low_level - I128.to_f32 rounds directly without an F64 intermediate",
        .source = "F32.to_bits(I128.to_f32(1267650675786093127411026624513))",
        .expected = .{ .inspect_str = "1904214017" },
    },
    .{
        .name = "low_level - U128.to_f32 rounds directly without an F64 intermediate",
        .source = "F32.to_bits(U128.to_f32(1267650675786093127411026624513))",
        .expected = .{ .inspect_str = "1904214017" },
    },
    .{
        .name = "low_level - U128.to_f64 reconstructs all bits before rounding",
        .source = "F64.to_bits(U128.to_f64(175041171847383136912074030835181917))",
        .expected = .{ .inspect_str = "5134344476044778477" },
    },
    .{
        .name = "low_level - negative I128.to_f64 reconstructs all bits before rounding",
        .source = "F64.to_bits(I128.to_f64(-1895924119892032041906877393309381507))",
        .expected = .{ .inspect_str = "14372906452092052893" },
    },
    .{
        .name = "low_level - Dec.to_f64 reads the full 128-bit representation",
        .source = "F64.to_bits(Dec.to_f64(10000000000000000000))",
        .expected = .{ .inspect_str = "4891288408196988160" },
    },
    .{
        .name = "low_level - Dec.to_f32 rounds directly without an F64 intermediate",
        .source = "F32.to_bits(Dec.to_f32_wrap(0.000000145576585453))",
        .expected = .{ .inspect_str = "874270665" },
    },
    .{
        .name = "low_level - Dec.to_f32_try rounds directly without an F64 intermediate",
        .source = "F32.to_bits(Dec.to_f32_try(0.000000145576585453).ok_or(0.0))",
        .expected = .{ .inspect_str = "874270665" },
    },
    .{
        .name = "low_level - U8.to_dec",
        .source =
        \\{
        \\a : U8
        \\a = 123.U8
        \\x = U8.to_dec(a)
        \\y = Dec.to_str(x)
        \\y
        \\}
        ,
        .expected = .{ .inspect_str = "\"123.0\"" },
    },
    .{
        .name = "low_level - F32.to_i8_try truncates fractional part",
        .source =
        \\{
        \\x = F32.to_i8_try(42.7)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(42)" },
    },
    .{
        .name = "low_level - F64.to_u64_try truncates fractional part",
        .source =
        \\{
        \\x = F64.to_u64_try(42.5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(42)" },
    },
    .{
        .name = "low_level - F64.to_u32_try accepts values above I32 max",
        .source =
        \\{
        \\x = F64.to_u32_try(3000000000.0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(3000000000)" },
    },
    .{
        .name = "low_level - F64.to_i64_try rejects exclusive upper bound",
        .source =
        \\{
        \\x = F64.to_i64_try(9223372036854775808.0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - F64.to_i64_try accepts inclusive lower bound",
        .source =
        \\{
        \\x = F64.to_i64_try(-9223372036854775808.0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(-9223372036854775808)" },
    },
    .{
        .name = "low_level - F64.to_i128_try truncates negative fractional part",
        .source =
        \\{
        \\x = F64.to_i128_try(-42.5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(-42)" },
    },
    .{
        .name = "low_level - F64.to_u64_try rejects out-of-range without trapping",
        .source =
        \\{
        \\x = F64.to_u64_try(F64.highest)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - F64.to_u128_try rejects out-of-range without trapping",
        .source =
        \\{
        \\x = F64.to_u128_try(F64.highest)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - F32 wrapping float-to-int conversions define non-finite and negative inputs",
        .source =
        \\{
        \\F32.to_i8_wrap(F32.nan) == 0
        \\    and F32.to_i64_wrap(F32.infinity) == 0
        \\    and F32.to_u32_wrap(F32.negate(F32.infinity)) == 0
        \\    and F32.to_u8_wrap(-1.0) == 255
        \\    and F32.to_u32_wrap(-1.0) == 4294967295
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{ .name = "low_level - F32 wrap NaN to I8 is zero", .source = "F32.to_i8_wrap(F32.nan)", .expected = .{ .inspect_str = "0" } },
    .{ .name = "low_level - F32 wrap positive infinity to I64 is zero", .source = "F32.to_i64_wrap(F32.infinity)", .expected = .{ .inspect_str = "0" } },
    .{ .name = "low_level - F32 wrap negative infinity to U32 is zero", .source = "F32.to_u32_wrap(F32.negate(F32.infinity))", .expected = .{ .inspect_str = "0" } },
    .{ .name = "low_level - F32 wrap negative one to U8", .source = "F32.to_u8_wrap(-1.0)", .expected = .{ .inspect_str = "255" } },
    .{ .name = "low_level - F32 wrap negative one to U32", .source = "F32.to_u32_wrap(-1.0)", .expected = .{ .inspect_str = "4294967295" } },
    .{
        .name = "low_level - F64 wrapping float-to-int conversions define non-finite and out-of-range inputs",
        .source =
        \\{
        \\F64.to_i8_wrap(F64.nan) == 0
        \\    and F64.to_i64_wrap(F64.infinity) == 0
        \\    and F64.to_u64_wrap(F64.negate(F64.infinity)) == 0
        \\    and F64.to_i128_wrap(F64.nan) == 0
        \\    and F64.to_u128_wrap(F64.highest) == 0
        \\    and F64.to_u64_wrap(-1.0) == 18446744073709551615
        \\    and F64.to_u128_wrap(-1.0) == 340282366920938463463374607431768211455
        \\    and F64.to_i128_wrap(170141183460469231731687303715884105728.0) == -170141183460469231731687303715884105728
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 wrapping float-to-int conversions use exact modulo boundaries",
        .source =
        \\F32.to_u8_wrap(257.75) == 1
        \\    and F32.to_u8_wrap(-257.75) == 255
        \\    and F32.to_u32_wrap(4294967808.0) == 512
        \\    and F32.to_u64_wrap(18446744073709551616.0) == 0
        \\    and F32.to_u128_wrap(1267650600228229401496703205376.0) == 1267650600228229401496703205376
        \\    and F32.to_u128_wrap(-0.75) == 0
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 wrapping float-to-int conversions use exact modulo boundaries",
        .source =
        \\F64.to_u8_wrap(257.75) == 1
        \\    and F64.to_u8_wrap(-257.75) == 255
        \\    and F64.to_u64_wrap(18446744073709555712.0) == 4096
        \\    and F64.to_u64_wrap(-18446744073709555712.0) == 18446744073709547520
        \\    and F64.to_u128_wrap(1267650600228229682971679916032.0) == 1267650600228229682971679916032
        \\    and F64.to_u128_wrap(-1267650600228229682971679916032.0) == 340282365653287863235144924460088295424
        \\    and F64.to_u128_wrap(340282366920938463463374607431768211456.0) == 0
        \\    and F64.to_u128_wrap(-0.75) == 0
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F32 fallible float-to-int conversions reject every non-finite class",
        .source =
        \\F32.to_i32_try(F32.nan) == Err(OutOfRange)
        \\    and F32.to_i32_try(F32.infinity) == Err(OutOfRange)
        \\    and F32.to_i32_try(F32.negate(F32.infinity)) == Err(OutOfRange)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64 fallible float-to-int conversions reject every non-finite class",
        .source =
        \\F64.to_u128_try(F64.nan) == Err(OutOfRange)
        \\    and F64.to_u128_try(F64.infinity) == Err(OutOfRange)
        \\    and F64.to_u128_try(F64.negate(F64.infinity)) == Err(OutOfRange)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64.to_f32_try rejects NaN infinities and finite overflow",
        .source =
        \\F64.to_f32_try(F64.nan) == Err(OutOfRange)
        \\    and F64.to_f32_try(F64.infinity) == Err(OutOfRange)
        \\    and F64.to_f32_try(F64.negate(F64.infinity)) == Err(OutOfRange)
        \\    and F64.to_f32_try(F64.highest) == Err(OutOfRange)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - F64.to_f32_try checks the exact source boundary",
        .source =
        \\{
        \\max = F64.from_bits(5183643170566569984)
        \\above_max = F64.from_bits(5183643170566569985)
        \\F64.to_f32_try(max) == Ok(F32.highest)
        \\    and F64.to_f32_try(F64.negate(max)) == Ok(F32.lowest)
        \\    and F64.to_f32_try(above_max) == Err(OutOfRange)
        \\    and F64.to_f32_try(F64.negate(above_max)) == Err(OutOfRange)
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec.to_i8_try truncates fractional part",
        .source =
        \\{
        \\x = Dec.to_i8_try(42.7)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(42)" },
    },
    .{
        .name = "low_level - Dec.to_u64_try accepts full U64 range after truncation",
        .source =
        \\{
        \\x = Dec.to_u64_try(18446744073709551615.9)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(18446744073709551615)" },
    },
    .{
        .name = "low_level - Dec.to_u64_try rejects exclusive upper bound",
        .source =
        \\{
        \\x = Dec.to_u64_try(18446744073709551616.0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - I8.to_i16 safe widening positive",
        .source =
        \\{
        \\a : I8
        \\a = 100.I8
        \\x = I8.to_i16(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "100" },
    },
    .{
        .name = "low_level - I8.to_i16 safe widening negative",
        .source =
        \\{
        \\a : I8
        \\a = -50.I8
        \\x = I8.to_i16(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-50" },
    },
    .{
        .name = "low_level - I8.to_i32 safe widening",
        .source =
        \\{
        \\a : I8
        \\a = -128.I8
        \\x = I8.to_i32(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-128" },
    },
    .{
        .name = "low_level - I8.to_i64 safe widening",
        .source =
        \\{
        \\a : I8
        \\a = 127.I8
        \\x = I8.to_i64(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - I8.to_i128 safe widening",
        .source =
        \\{
        \\a : I8
        \\a = -1.I8
        \\x = I8.to_i128(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - I8.to_u8_wrap in range",
        .source =
        \\{
        \\a : I8
        \\a = 50.I8
        \\x = I8.to_u8_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "50" },
    },
    .{
        .name = "low_level - I8.to_u8_wrap negative wraps",
        .source =
        \\{
        \\a : I8
        \\a = -1.I8
        \\x = I8.to_u8_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - I8.to_u8_try in range returns Ok",
        .source =
        \\{
        \\a : I8
        \\a = 100.I8
        \\x = I8.to_u8_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(100)" },
    },
    .{
        .name = "low_level - I8.to_u8_try negative returns Err",
        .source =
        \\{
        \\a : I8
        \\a = -10.I8
        \\x = I8.to_u8_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - I8.to_u16_wrap positive",
        .source =
        \\{
        \\a : I8
        \\a = 100.I8
        \\x = I8.to_u16_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "100" },
    },
    .{
        .name = "low_level - I8.to_u16_wrap negative wraps",
        .source =
        \\{
        \\a : I8
        \\a = -1.I8
        \\x = I8.to_u16_wrap(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "65535" },
    },
    .{
        .name = "low_level - I8.to_u16_try in range returns Ok",
        .source =
        \\{
        \\a : I8
        \\a = 50.I8
        \\x = I8.to_u16_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(50)" },
    },
    .{
        .name = "low_level - I8.to_u16_try negative returns Err",
        .source =
        \\{
        \\a : I8
        \\a = -5.I8
        \\x = I8.to_u16_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - I8.to_u32_try negative returns Err",
        .source =
        \\{
        \\a : I8
        \\a = -100.I8
        \\x = I8.to_u32_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Err(OutOfRange)" },
    },
    .{
        .name = "low_level - I8.to_u64_try positive returns Ok",
        .source =
        \\{
        \\a : I8
        \\a = 127.I8
        \\x = I8.to_u64_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(127)" },
    },
    .{
        .name = "low_level - I8.to_u128_try zero returns Ok",
        .source =
        \\{
        \\a : I8
        \\a = 0.I8
        \\x = I8.to_u128_try(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(0)" },
    },
    .{
        .name = "low_level - I8.to_f32 positive",
        .source =
        \\{
        \\a : I8
        \\a = 42.I8
        \\x = I8.to_f32(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "low_level - I8.to_f64 negative",
        .source =
        \\{
        \\a : I8
        \\a = -100.I8
        \\x = I8.to_f64(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-100" },
    },
    .{
        .name = "low_level - I8.to_dec positive",
        .source =
        \\{
        \\a : I8
        \\a = 50.I8
        \\x = I8.to_dec(a)
        \\y = Dec.to_str(x)
        \\y
        \\}
        ,
        .expected = .{ .inspect_str = "\"50.0\"" },
    },
    .{
        .name = "low_level - I8.to_dec negative",
        .source =
        \\{
        \\a : I8
        \\a = -25.I8
        \\x = I8.to_dec(a)
        \\y = Dec.to_str(x)
        \\y
        \\}
        ,
        .expected = .{ .inspect_str = "\"-25.0\"" },
    },
    .{
        .name = "low_level - Str.count_utf8_bytes empty string",
        .source =
        \\{
        \\x = Str.count_utf8_bytes("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - Str.count_utf8_bytes ASCII string",
        .source =
        \\{
        \\x = Str.count_utf8_bytes("hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - Str.count_utf8_bytes multi-byte UTF-8",
        .source =
        \\{
        \\x = Str.count_utf8_bytes("é")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - Str.count_utf8_bytes emoji",
        .source =
        \\{
        \\x = Str.count_utf8_bytes("🎉")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - Str.iter_utf8 exact bytes and known length",
        .source =
        \\{
        \\iter = Str.iter_utf8("A\u(0000)é🎉")
        \\bytes = Iter.fold(iter, [], |list, byte| List.append(list, byte))
        \\{ bytes, size: Iter.len_if_known(Str.iter_utf8("A\u(0000)é🎉")) }
        \\}
        ,
        .expected = .{ .inspect_str = "{ bytes: [65, 0, 195, 169, 240, 159, 142, 137], size: Ok(8) }" },
    },
    .{
        .name = "low_level - Str.iter_utf8 empty SSO and heap strings",
        .source =
        \\{
        \\small = Iter.fold(Str.iter_utf8("Roc"), 0, |sum, byte| sum + U8.to_u64(byte))
        \\large = Iter.fold(Str.iter_utf8("abcdefghijklmnopqrstuvwxyz0123456789"), 0, |sum, byte| sum + U8.to_u64(byte))
        \\{ empty: Iter.len_if_known(Str.iter_utf8("")), small, large }
        \\}
        ,
        .expected = .{ .inspect_str = "{ empty: Ok(0), large: 3372, small: 292 }" },
    },
    .{
        .name = "low_level - Str.iter_utf8 repeated next and for consumption",
        .source =
        \\{
        \\iter = Str.iter_utf8("AéZ")
        \\first = Iter.next(iter)
        \\{ first_byte, rest } = match first {
        \\    One({ item, rest }) => { first_byte: item, rest }
        \\    _ => { first_byte: 0, rest: Str.iter_utf8("") }
        \\}
        \\second = Iter.next(rest)
        \\{ second_byte, tail } = match second {
        \\    One({ item, rest: next }) => { second_byte: item, tail: next }
        \\    _ => { second_byte: 0, tail: Str.iter_utf8("") }
        \\}
        \\var $sum = 0
        \\for byte in tail { $sum = $sum + byte.to_u64() }
        \\{ first_byte, second_byte, tail_sum: $sum }
        \\}
        ,
        .expected = .{ .inspect_str = "{ first_byte: 65, second_byte: 195, tail_sum: 259 }" },
    },
    .{
        .name = "low_level - Str byte drops preserve source and slice at boundaries",
        .source =
        \\{
        \\source = "aé🎉z"
        \\first = Str.drop_first_bytes(source, 3)
        \\last = Str.drop_last_bytes(source, 5)
        \\whole = Str.drop_first_bytes(source, 8)
        \\beyond = Str.drop_last_bytes(source, 100)
        \\zero = Str.drop_last_bytes(source, 0)
        \\{ source, first, last, whole, beyond, zero }
        \\}
        ,
        .expected = .{ .inspect_str = "{ beyond: Ok(\"\"), first: Ok(\"🎉z\"), last: Ok(\"aé\"), source: \"aé🎉z\", whole: Ok(\"\"), zero: Ok(\"aé🎉z\") }" },
    },
    .{
        .name = "low_level - Str byte drops reject cuts inside UTF-8 sequences",
        .source =
        \\{
        \\is_bad = |result| match result { Err(BadUtf8) => True, Ok(_) => False }
        \\is_bad(Str.drop_first_bytes("é", 1))
        \\    and is_bad(Str.drop_first_bytes("€", 1))
        \\    and is_bad(Str.drop_first_bytes("🎉", 2))
        \\    and is_bad(Str.drop_last_bytes("é", 1))
        \\    and is_bad(Str.drop_last_bytes("€", 2))
        \\    and is_bad(Str.drop_last_bytes("🎉", 3))
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Str.with_capacity returns empty string",
        .source =
        \\{
        \\x = Str.with_capacity(0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.with_capacity with capacity returns empty string",
        .source =
        \\{
        \\x = Str.with_capacity(100)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.reserve preserves content",
        .source =
        \\{
        \\x = Str.reserve("hello", 100)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.reserve empty string",
        .source =
        \\{
        \\x = Str.reserve("", 50)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        // A wrapped `len + spare` would make the reserve a silent no-op.
        .name = "low_level - Str.reserve rejects a spare that overflows its length",
        .source =
        \\{
        \\big = Str.reserve("hello", 18446744073709551615)
        \\big
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "low_level - Str.release_excess_capacity preserves content",
        .source =
        \\{
        \\x = Str.release_excess_capacity("hello")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.release_excess_capacity empty string",
        .source =
        \\{
        \\x = Str.release_excess_capacity("")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.to_utf8 empty string",
        .source =
        \\{
        \\x = List.len(Str.to_utf8(""))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - Str.to_utf8 ASCII string",
        .source =
        \\{
        \\x = List.len(Str.to_utf8("hello"))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - Str.to_utf8 multi-byte UTF-8",
        .source =
        \\{
        \\x = List.len(Str.to_utf8("é"))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict valid LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([82, 111, 99, 0xD83D, 0xDC26])) == Ok("Roc🐦")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 lossy valid LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le_lossy(utf16_bytes([82, 111, 99, 0xD83D, 0xDC26])) == "Roc🐦"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 empty LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([])) == Ok("") and Str.from_utf16_le_lossy(utf16_bytes([])) == ""
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 0 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([65, 0xD800, 66])) == Err(BadUtf16({ index: (1) * 2, problem: UnpairedHighSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 1 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([0xD83D, 0xDC26, 0xDFFF])) == Err(BadUtf16({ index: (2) * 2, problem: UnpairedLowSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 2 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([65, 0xDBFF])) == Err(BadUtf16({ index: (1) * 2, problem: UnpairedHighSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 shared input and heap result LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\    units = List.repeat(65.U16, 64)
            \\    strict = Str.from_utf16_le(utf16_bytes(units))
            \\    lossy = Str.from_utf16_le_lossy(utf16_bytes(units))
            \\    strict == Ok(Str.repeat("A", 64)) and lossy == Str.repeat("A", 64) and units == List.repeat(65.U16, 64)
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // Boxy's Try equality defers a pair of heap strings. On wasm32 the
        // pending cell must include the target's complete inline storage and
        // header, including the fields that retain spare heap packets.
        .name = "pending calls - inline packet preserves unrelated live list",
        .source =
        \\{
        \\    units = List.repeat(65.U16, 64)
        \\    first : Try(Str, U64)
        \\    first = Ok(Str.repeat("A", 64))
        \\    second : Try(Str, U64)
        \\    second = Ok(Str.repeat("A", 64))
        \\    equal = first == second
        \\    (equal, units.get(0))
        \\}
        ,
        .expected = .{ .inspect_str = "(True, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 60 bytes",
        .source = pendingPacketBoundarySource(15, .u16),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 64 bytes",
        .source = pendingPacketBoundarySource(16, .u16),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 68 bytes",
        .source = pendingPacketBoundarySource(17, .u16),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 120 bytes",
        .source = pendingPacketBoundarySource(15, .u32),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 128 bytes",
        .source = pendingPacketBoundarySource(16, .u32),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "pending calls - target-width boundary 136 bytes",
        .source = pendingPacketBoundarySource(17, .u32),
        .expected = .{ .inspect_str = "(True, False, Ok(65))" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 sliced input LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes(List.drop_first([99.U16, 65, 66, 67], 1))) == Ok("ABC")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict valid LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes([82, 111, 99, 0x1F426])) == Ok("Roc🐦")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 lossy valid LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le_lossy(utf32_bytes([82, 111, 99, 0x1F426])) == "Roc🐦"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 empty LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes([])) == Ok("") and Str.from_utf32_le_lossy(utf32_bytes([])) == ""
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 0 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes([65, 0xD800])) == Err(BadUtf32({ index: (1) * 4, problem: SurrogateCodePoint }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 1 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes([65, 0x110000])) == Err(BadUtf32({ index: (1) * 4, problem: CodePointTooLarge }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 2 LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes([0xFFFFFFFF])) == Err(BadUtf32({ index: (0) * 4, problem: CodePointTooLarge }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 shared input and heap result LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\    units = List.repeat(65.U32, 64)
            \\    strict = Str.from_utf32_le(utf32_bytes(units))
            \\    lossy = Str.from_utf32_le_lossy(utf32_bytes(units))
            \\    strict == Ok(Str.repeat("A", 64)) and lossy == Str.repeat("A", 64) and units == List.repeat(65.U32, 64)
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 sliced input LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le(utf32_bytes(List.drop_first([99.U32, 65, 66, 67], 1))) == Ok("ABC")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 lossy resynchronization LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le_lossy(utf16_bytes([0xD800, 0xD83D, 0xDC26, 0xDC00, 65, 0xDBFF])) == "�🐦�A�"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 lossy invalid units LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf32_le_lossy(utf32_bytes([0xD83D, 0xDC26, 65, 0x110000, 0xFFFFFFFF])) == "��A��"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 all scalar boundaries LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\Str.from_utf16_le(utf16_bytes([0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFEFF, 0xFFFF, 0xD800, 0xDC00, 0xDBFF, 0xDFFF])).ok_or("").to_utf8() == [0, 127, 194, 128, 223, 191, 224, 160, 128, 237, 159, 191, 238, 128, 128, 239, 187, 191, 239, 191, 191, 240, 144, 128, 128, 244, 143, 191, 191] and Str.from_utf32_le(utf32_bytes([0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFEFF, 0xFFFF, 0x10000, 0x10FFFF])).ok_or("").to_utf8() == [0, 127, 194, 128, 223, 191, 224, 160, 128, 237, 159, 191, 238, 128, 128, 239, 187, 191, 239, 191, 191, 240, 144, 128, 128, 244, 143, 191, 191]
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 SIMD lengths and lanes LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $len = 0.U64
            \\while $len <= 65 {
            \\    units = List.repeat(65.U16, $len)
            \\    expected = Str.repeat("A", $len)
            \\    $ok = $ok and Str.from_utf16_le(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_le_lossy(utf16_bytes(units)) == expected
            \\    $len = $len + 1
            \\}
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U16, $lane).concat([0x100]).concat(List.repeat(66.U16, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("Ā").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf16_le(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_le_lossy(utf16_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 SIMD invalid lanes and shared slices LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U16, $lane).concat([0xD800]).concat(List.repeat(66.U16, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf16_le(utf16_bytes(units)) == Err(BadUtf16({ index: ($lane) * 2, problem: UnpairedHighSurrogate })) and Str.from_utf16_le_lossy(utf16_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\shared = [99.U16].concat(List.repeat(65.U16, 65)).concat([100])
            \\slice = shared.drop_first(1).drop_last(1)
            \\$ok and Str.from_utf16_le(utf16_bytes(slice)) == Ok(Str.repeat("A", 65)) and List.len(shared) == 67
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 SIMD lengths and lanes LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $len = 0.U64
            \\while $len <= 65 {
            \\    units = List.repeat(65.U32, $len)
            \\    expected = Str.repeat("A", $len)
            \\    $ok = $ok and Str.from_utf32_le(utf32_bytes(units)) == Ok(expected) and Str.from_utf32_le_lossy(utf32_bytes(units)) == expected
            \\    $len = $len + 1
            \\}
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U32, $lane).concat([0x100]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("Ā").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_le(utf32_bytes(units)) == Ok(expected) and Str.from_utf32_le_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 SIMD invalid lanes and shared slices LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U32, $lane).concat([0xD800]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_le(utf32_bytes(units)) == Err(BadUtf32({ index: ($lane) * 4, problem: SurrogateCodePoint })) and Str.from_utf32_le_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\shared = [99.U32].concat(List.repeat(65.U32, 65)).concat([100])
            \\slice = shared.drop_first(1).drop_last(1)
            \\$ok and Str.from_utf32_le(utf32_bytes(slice)) == Ok(Str.repeat("A", 65)) and List.len(shared) == 67
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 surrogate pair across SIMD chunks LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $prefix = 0.U64
            \\while $prefix < 33 {
            \\    units = List.repeat(65.U16, $prefix).concat([0xD83D, 0xDC26]).concat(List.repeat(66.U16, 33))
            \\    expected = Str.repeat("A", $prefix).concat("🐦").concat(Str.repeat("B", 33))
            \\    $ok = $ok and Str.from_utf16_le(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_le_lossy(utf16_bytes(units)) == expected
            \\    $prefix = $prefix + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 high-bit SIMD lanes LE",
        .source = wide_utf_le_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 16 {
            \\    units = List.repeat(65.U32, $lane).concat([0x80000000]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_le(utf32_bytes(units)) == Err(BadUtf32({ index: ($lane) * 4, problem: CodePointTooLarge })) and Str.from_utf32_le_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict valid BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([82, 111, 99, 0xD83D, 0xDC26])) == Ok("Roc🐦")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 lossy valid BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be_lossy(utf16_bytes([82, 111, 99, 0xD83D, 0xDC26])) == "Roc🐦"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 empty BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([])) == Ok("") and Str.from_utf16_be_lossy(utf16_bytes([])) == ""
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 0 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([65, 0xD800, 66])) == Err(BadUtf16({ index: (1) * 2, problem: UnpairedHighSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 1 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([0xD83D, 0xDC26, 0xDFFF])) == Err(BadUtf16({ index: (2) * 2, problem: UnpairedLowSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 strict error 2 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([65, 0xDBFF])) == Err(BadUtf16({ index: (1) * 2, problem: UnpairedHighSurrogate }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 shared input and heap result BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\    units = List.repeat(65.U16, 64)
            \\    strict = Str.from_utf16_be(utf16_bytes(units))
            \\    lossy = Str.from_utf16_be_lossy(utf16_bytes(units))
            \\    strict == Ok(Str.repeat("A", 64)) and lossy == Str.repeat("A", 64) and units == List.repeat(65.U16, 64)
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 sliced input BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes(List.drop_first([99.U16, 65, 66, 67], 1))) == Ok("ABC")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict valid BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes([82, 111, 99, 0x1F426])) == Ok("Roc🐦")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 lossy valid BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be_lossy(utf32_bytes([82, 111, 99, 0x1F426])) == "Roc🐦"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 empty BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes([])) == Ok("") and Str.from_utf32_be_lossy(utf32_bytes([])) == ""
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 0 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes([65, 0xD800])) == Err(BadUtf32({ index: (1) * 4, problem: SurrogateCodePoint }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 1 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes([65, 0x110000])) == Err(BadUtf32({ index: (1) * 4, problem: CodePointTooLarge }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 strict error 2 BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes([0xFFFFFFFF])) == Err(BadUtf32({ index: (0) * 4, problem: CodePointTooLarge }))
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 shared input and heap result BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\    units = List.repeat(65.U32, 64)
            \\    strict = Str.from_utf32_be(utf32_bytes(units))
            \\    lossy = Str.from_utf32_be_lossy(utf32_bytes(units))
            \\    strict == Ok(Str.repeat("A", 64)) and lossy == Str.repeat("A", 64) and units == List.repeat(65.U32, 64)
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 sliced input BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be(utf32_bytes(List.drop_first([99.U32, 65, 66, 67], 1))) == Ok("ABC")
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 lossy resynchronization BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be_lossy(utf16_bytes([0xD800, 0xD83D, 0xDC26, 0xDC00, 65, 0xDBFF])) == "�🐦�A�"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 lossy invalid units BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf32_be_lossy(utf32_bytes([0xD83D, 0xDC26, 65, 0x110000, 0xFFFFFFFF])) == "��A��"
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 all scalar boundaries BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\Str.from_utf16_be(utf16_bytes([0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFEFF, 0xFFFF, 0xD800, 0xDC00, 0xDBFF, 0xDFFF])).ok_or("").to_utf8() == [0, 127, 194, 128, 223, 191, 224, 160, 128, 237, 159, 191, 238, 128, 128, 239, 187, 191, 239, 191, 191, 240, 144, 128, 128, 244, 143, 191, 191] and Str.from_utf32_be(utf32_bytes([0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFEFF, 0xFFFF, 0x10000, 0x10FFFF])).ok_or("").to_utf8() == [0, 127, 194, 128, 223, 191, 224, 160, 128, 237, 159, 191, 238, 128, 128, 239, 187, 191, 239, 191, 191, 240, 144, 128, 128, 244, 143, 191, 191]
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 SIMD lengths and lanes BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $len = 0.U64
            \\while $len <= 65 {
            \\    units = List.repeat(65.U16, $len)
            \\    expected = Str.repeat("A", $len)
            \\    $ok = $ok and Str.from_utf16_be(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_be_lossy(utf16_bytes(units)) == expected
            \\    $len = $len + 1
            \\}
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U16, $lane).concat([0x100]).concat(List.repeat(66.U16, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("Ā").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf16_be(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_be_lossy(utf16_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 SIMD invalid lanes and shared slices BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U16, $lane).concat([0xD800]).concat(List.repeat(66.U16, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf16_be(utf16_bytes(units)) == Err(BadUtf16({ index: ($lane) * 2, problem: UnpairedHighSurrogate })) and Str.from_utf16_be_lossy(utf16_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\shared = [99.U16].concat(List.repeat(65.U16, 65)).concat([100])
            \\slice = shared.drop_first(1).drop_last(1)
            \\$ok and Str.from_utf16_be(utf16_bytes(slice)) == Ok(Str.repeat("A", 65)) and List.len(shared) == 67
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 SIMD lengths and lanes BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $len = 0.U64
            \\while $len <= 65 {
            \\    units = List.repeat(65.U32, $len)
            \\    expected = Str.repeat("A", $len)
            \\    $ok = $ok and Str.from_utf32_be(utf32_bytes(units)) == Ok(expected) and Str.from_utf32_be_lossy(utf32_bytes(units)) == expected
            \\    $len = $len + 1
            \\}
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U32, $lane).concat([0x100]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("Ā").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_be(utf32_bytes(units)) == Ok(expected) and Str.from_utf32_be_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 SIMD invalid lanes and shared slices BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 32 {
            \\    units = List.repeat(65.U32, $lane).concat([0xD800]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_be(utf32_bytes(units)) == Err(BadUtf32({ index: ($lane) * 4, problem: SurrogateCodePoint })) and Str.from_utf32_be_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\shared = [99.U32].concat(List.repeat(65.U32, 65)).concat([100])
            \\slice = shared.drop_first(1).drop_last(1)
            \\$ok and Str.from_utf32_be(utf32_bytes(slice)) == Ok(Str.repeat("A", 65)) and List.len(shared) == 67
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-16 surrogate pair across SIMD chunks BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $prefix = 0.U64
            \\while $prefix < 33 {
            \\    units = List.repeat(65.U16, $prefix).concat([0xD83D, 0xDC26]).concat(List.repeat(66.U16, 33))
            \\    expected = Str.repeat("A", $prefix).concat("🐦").concat(Str.repeat("B", 33))
            \\    $ok = $ok and Str.from_utf16_be(utf16_bytes(units)) == Ok(expected) and Str.from_utf16_be_lossy(utf16_bytes(units)) == expected
            \\    $prefix = $prefix + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF decoding - UTF-32 high-bit SIMD lanes BE",
        .source = wide_utf_be_test_prefix ++ "\n" ++
            \\{
            \\var $ok = True
            \\var $lane = 0.U64
            \\while $lane < 16 {
            \\    units = List.repeat(65.U32, $lane).concat([0x80000000]).concat(List.repeat(66.U32, 32 - $lane))
            \\    expected = Str.repeat("A", $lane).concat("�").concat(Str.repeat("B", 32 - $lane))
            \\    $ok = $ok and Str.from_utf32_be(utf32_bytes(units)) == Err(BadUtf32({ index: ($lane) * 4, problem: CodePointTooLarge })) and Str.from_utf32_be_lossy(utf32_bytes(units)) == expected
            \\    $lane = $lane + 1
            \\}
            \\$ok
            \\}
        ++ "\n}",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 le BOM and explicit order",
        .source =
        \\Str.from_utf16_le([255, 254]) == Ok("\u(FEFF)") and Str.from_utf16_le_lossy([255, 254]) == "\u(FEFF)" and Str.from_utf16_bom([255, 254]) == Ok("") and Str.from_utf16_bom_lossy([255, 254]) == Ok("") and Str.from_utf16_bom([255, 254, 65, 0, 61, 216, 38, 220, 255, 254]) == Ok("A🐦\u(FEFF)") and Str.from_utf16_bom_lossy([255, 254, 65, 0, 61, 216, 38, 220, 255, 254]) == Ok("A🐦\u(FEFF)") and Str.from_utf16_bom([255, 254, 255, 254]) == Ok("\u(FEFF)")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 le trailing 1 bytes",
        .source =
        \\Str.from_utf16_le([65]) == Err(BadUtf16({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf16_le_lossy([65]) == "�" and Str.from_utf16_le([65, 0, 65]) == Err(BadUtf16({ index: 2, problem: UnexpectedEndOfSequence })) and Str.from_utf16_le([0, 216, 65]) == Err(BadUtf16({ index: 0, problem: UnpairedHighSurrogate })) and Str.from_utf16_le_lossy([0, 216, 65]) == "��" and Str.from_utf16_bom([255, 254, 65]) == Err(BadUtf16({ index: 2, problem: UnexpectedEndOfSequence })) and Str.from_utf16_bom_lossy([255, 254, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 le BOM error offset",
        .source =
        \\Str.from_utf16_bom([255, 254, 65, 0, 0, 216]) == Err(BadUtf16({ index: 4, problem: UnpairedHighSurrogate })) and Str.from_utf16_bom_lossy([255, 254, 65, 0, 0, 216]) == Ok("A�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 le unaligned shared bytes",
        .source =
        \\{
        \\    shared = [99.U8].concat([65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0]).concat([100])
        \\    slice = shared.drop_first(1).drop_last(1)
        \\    small_shared = [99.U8].concat([172, 32]).concat([100])
        \\    small_slice = small_shared.drop_first(1).drop_last(1)
        \\    strict = Str.from_utf16_le(slice)
        \\    lossy = Str.from_utf16_le_lossy(slice)
        \\    strict == Ok(Str.repeat("A", 40)) and lossy == Str.repeat("A", 40) and Str.from_utf16_le(small_slice) == Ok("€") and shared == [99.U8].concat([65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0]).concat([100]) and small_shared == [99.U8].concat([172, 32]).concat([100])
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 be BOM and explicit order",
        .source =
        \\Str.from_utf16_be([254, 255]) == Ok("\u(FEFF)") and Str.from_utf16_be_lossy([254, 255]) == "\u(FEFF)" and Str.from_utf16_bom([254, 255]) == Ok("") and Str.from_utf16_bom_lossy([254, 255]) == Ok("") and Str.from_utf16_bom([254, 255, 0, 65, 216, 61, 220, 38, 254, 255]) == Ok("A🐦\u(FEFF)") and Str.from_utf16_bom_lossy([254, 255, 0, 65, 216, 61, 220, 38, 254, 255]) == Ok("A🐦\u(FEFF)") and Str.from_utf16_bom([254, 255, 254, 255]) == Ok("\u(FEFF)")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 be trailing 1 bytes",
        .source =
        \\Str.from_utf16_be([65]) == Err(BadUtf16({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf16_be_lossy([65]) == "�" and Str.from_utf16_be([0, 65, 65]) == Err(BadUtf16({ index: 2, problem: UnexpectedEndOfSequence })) and Str.from_utf16_be([216, 0, 65]) == Err(BadUtf16({ index: 0, problem: UnpairedHighSurrogate })) and Str.from_utf16_be_lossy([216, 0, 65]) == "��" and Str.from_utf16_bom([254, 255, 65]) == Err(BadUtf16({ index: 2, problem: UnexpectedEndOfSequence })) and Str.from_utf16_bom_lossy([254, 255, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 be BOM error offset",
        .source =
        \\Str.from_utf16_bom([254, 255, 0, 65, 216, 0]) == Err(BadUtf16({ index: 4, problem: UnpairedHighSurrogate })) and Str.from_utf16_bom_lossy([254, 255, 0, 65, 216, 0]) == Ok("A�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 be unaligned shared bytes",
        .source =
        \\{
        \\    shared = [99.U8].concat([0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65]).concat([100])
        \\    slice = shared.drop_first(1).drop_last(1)
        \\    small_shared = [99.U8].concat([32, 172]).concat([100])
        \\    small_slice = small_shared.drop_first(1).drop_last(1)
        \\    strict = Str.from_utf16_be(slice)
        \\    lossy = Str.from_utf16_be_lossy(slice)
        \\    strict == Ok(Str.repeat("A", 40)) and lossy == Str.repeat("A", 40) and Str.from_utf16_be(small_slice) == Ok("€") and shared == [99.U8].concat([0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65, 0, 65]).concat([100]) and small_shared == [99.U8].concat([32, 172]).concat([100])
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-16 missing BOM",
        .source =
        \\Str.from_utf16_bom([]) == Err(MissingByteOrderMark) and Str.from_utf16_bom_lossy([]) == Err(MissingByteOrderMark) and Str.from_utf16_bom([255]) == Err(MissingByteOrderMark) and Str.from_utf16_bom_lossy([255]) == Err(MissingByteOrderMark) and Str.from_utf16_bom([254]) == Err(MissingByteOrderMark) and Str.from_utf16_bom_lossy([254]) == Err(MissingByteOrderMark) and Str.from_utf16_bom([0, 0]) == Err(MissingByteOrderMark) and Str.from_utf16_bom_lossy([0, 0]) == Err(MissingByteOrderMark) and Str.from_utf16_bom([239, 187, 191]) == Err(MissingByteOrderMark) and Str.from_utf16_bom_lossy([239, 187, 191]) == Err(MissingByteOrderMark)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le BOM and explicit order",
        .source =
        \\Str.from_utf32_le([255, 254, 0, 0]) == Ok("\u(FEFF)") and Str.from_utf32_le_lossy([255, 254, 0, 0]) == "\u(FEFF)" and Str.from_utf32_bom([255, 254, 0, 0]) == Ok("") and Str.from_utf32_bom_lossy([255, 254, 0, 0]) == Ok("") and Str.from_utf32_bom([255, 254, 0, 0, 65, 0, 0, 0, 38, 244, 1, 0, 255, 254, 0, 0]) == Ok("A🐦\u(FEFF)") and Str.from_utf32_bom_lossy([255, 254, 0, 0, 65, 0, 0, 0, 38, 244, 1, 0, 255, 254, 0, 0]) == Ok("A🐦\u(FEFF)") and Str.from_utf32_bom([255, 254, 0, 0, 255, 254, 0, 0]) == Ok("\u(FEFF)")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le trailing 1 bytes",
        .source =
        \\Str.from_utf32_le([65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le_lossy([65]) == "�" and Str.from_utf32_le([65, 0, 0, 0, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le([0, 216, 0, 0, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_le_lossy([0, 216, 0, 0, 65]) == "��" and Str.from_utf32_bom([255, 254, 0, 0, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([255, 254, 0, 0, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le trailing 2 bytes",
        .source =
        \\Str.from_utf32_le([65, 65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le_lossy([65, 65]) == "�" and Str.from_utf32_le([65, 0, 0, 0, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le([0, 216, 0, 0, 65, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_le_lossy([0, 216, 0, 0, 65, 65]) == "��" and Str.from_utf32_bom([255, 254, 0, 0, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([255, 254, 0, 0, 65, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le trailing 3 bytes",
        .source =
        \\Str.from_utf32_le([65, 65, 65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le_lossy([65, 65, 65]) == "�" and Str.from_utf32_le([65, 0, 0, 0, 65, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_le([0, 216, 0, 0, 65, 65, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_le_lossy([0, 216, 0, 0, 65, 65, 65]) == "��" and Str.from_utf32_bom([255, 254, 0, 0, 65, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([255, 254, 0, 0, 65, 65, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le BOM error offset",
        .source =
        \\Str.from_utf32_bom([255, 254, 0, 0, 65, 0, 0, 0, 0, 216, 0, 0]) == Err(BadUtf32({ index: 8, problem: SurrogateCodePoint })) and Str.from_utf32_bom_lossy([255, 254, 0, 0, 65, 0, 0, 0, 0, 216, 0, 0]) == Ok("A�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 le unaligned shared bytes",
        .source =
        \\{
        \\    shared = [99.U8].concat([65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0]).concat([100])
        \\    slice = shared.drop_first(1).drop_last(1)
        \\    small_shared = [99.U8].concat([172, 32, 0, 0]).concat([100])
        \\    small_slice = small_shared.drop_first(1).drop_last(1)
        \\    strict = Str.from_utf32_le(slice)
        \\    lossy = Str.from_utf32_le_lossy(slice)
        \\    strict == Ok(Str.repeat("A", 40)) and lossy == Str.repeat("A", 40) and Str.from_utf32_le(small_slice) == Ok("€") and shared == [99.U8].concat([65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0]).concat([100]) and small_shared == [99.U8].concat([172, 32, 0, 0]).concat([100])
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be BOM and explicit order",
        .source =
        \\Str.from_utf32_be([0, 0, 254, 255]) == Ok("\u(FEFF)") and Str.from_utf32_be_lossy([0, 0, 254, 255]) == "\u(FEFF)" and Str.from_utf32_bom([0, 0, 254, 255]) == Ok("") and Str.from_utf32_bom_lossy([0, 0, 254, 255]) == Ok("") and Str.from_utf32_bom([0, 0, 254, 255, 0, 0, 0, 65, 0, 1, 244, 38, 0, 0, 254, 255]) == Ok("A🐦\u(FEFF)") and Str.from_utf32_bom_lossy([0, 0, 254, 255, 0, 0, 0, 65, 0, 1, 244, 38, 0, 0, 254, 255]) == Ok("A🐦\u(FEFF)") and Str.from_utf32_bom([0, 0, 254, 255, 0, 0, 254, 255]) == Ok("\u(FEFF)")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be trailing 1 bytes",
        .source =
        \\Str.from_utf32_be([65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be_lossy([65]) == "�" and Str.from_utf32_be([0, 0, 0, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be([0, 0, 216, 0, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_be_lossy([0, 0, 216, 0, 65]) == "��" and Str.from_utf32_bom([0, 0, 254, 255, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([0, 0, 254, 255, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be trailing 2 bytes",
        .source =
        \\Str.from_utf32_be([65, 65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be_lossy([65, 65]) == "�" and Str.from_utf32_be([0, 0, 0, 65, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be([0, 0, 216, 0, 65, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_be_lossy([0, 0, 216, 0, 65, 65]) == "��" and Str.from_utf32_bom([0, 0, 254, 255, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([0, 0, 254, 255, 65, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be trailing 3 bytes",
        .source =
        \\Str.from_utf32_be([65, 65, 65]) == Err(BadUtf32({ index: 0, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be_lossy([65, 65, 65]) == "�" and Str.from_utf32_be([0, 0, 0, 65, 65, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_be([0, 0, 216, 0, 65, 65, 65]) == Err(BadUtf32({ index: 0, problem: SurrogateCodePoint })) and Str.from_utf32_be_lossy([0, 0, 216, 0, 65, 65, 65]) == "��" and Str.from_utf32_bom([0, 0, 254, 255, 65, 65, 65]) == Err(BadUtf32({ index: 4, problem: UnexpectedEndOfSequence })) and Str.from_utf32_bom_lossy([0, 0, 254, 255, 65, 65, 65]) == Ok("�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be BOM error offset",
        .source =
        \\Str.from_utf32_bom([0, 0, 254, 255, 0, 0, 0, 65, 0, 0, 216, 0]) == Err(BadUtf32({ index: 8, problem: SurrogateCodePoint })) and Str.from_utf32_bom_lossy([0, 0, 254, 255, 0, 0, 0, 65, 0, 0, 216, 0]) == Ok("A�")
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 be unaligned shared bytes",
        .source =
        \\{
        \\    shared = [99.U8].concat([0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65]).concat([100])
        \\    slice = shared.drop_first(1).drop_last(1)
        \\    small_shared = [99.U8].concat([0, 0, 32, 172]).concat([100])
        \\    small_slice = small_shared.drop_first(1).drop_last(1)
        \\    strict = Str.from_utf32_be(slice)
        \\    lossy = Str.from_utf32_be_lossy(slice)
        \\    strict == Ok(Str.repeat("A", 40)) and lossy == Str.repeat("A", 40) and Str.from_utf32_be(small_slice) == Ok("€") and shared == [99.U8].concat([0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65, 0, 0, 0, 65]).concat([100]) and small_shared == [99.U8].concat([0, 0, 32, 172]).concat([100])
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF bytes - UTF-32 missing BOM",
        .source =
        \\Str.from_utf32_bom([]) == Err(MissingByteOrderMark) and Str.from_utf32_bom_lossy([]) == Err(MissingByteOrderMark) and Str.from_utf32_bom([255]) == Err(MissingByteOrderMark) and Str.from_utf32_bom_lossy([255]) == Err(MissingByteOrderMark) and Str.from_utf32_bom([0, 0, 0, 0]) == Err(MissingByteOrderMark) and Str.from_utf32_bom_lossy([0, 0, 0, 0]) == Err(MissingByteOrderMark) and Str.from_utf32_bom([239, 187, 191]) == Err(MissingByteOrderMark) and Str.from_utf32_bom_lossy([239, 187, 191]) == Err(MissingByteOrderMark) and Str.from_utf32_bom([255, 254, 0]) == Err(MissingByteOrderMark) and Str.from_utf32_bom_lossy([255, 254, 0]) == Err(MissingByteOrderMark)
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "wide UTF allocations - input construction canary",
        .source =
        \\if List.len(List.repeat(0.U8, 128)) == 128 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le strict failure",
        .source =
        \\if Str.from_utf16_le(List.repeat(0xD8.U8, 128)).is_err() { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le output 7",
        .source =
        \\if Str.from_utf16_le(List.repeat(0.U8, 14)).ok_or("bad").count_utf8_bytes() == 7 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le output 8",
        .source =
        \\if Str.from_utf16_le(List.repeat(0.U8, 16)).ok_or("bad").count_utf8_bytes() == 8 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le output 23",
        .source =
        \\if Str.from_utf16_le(List.repeat(0.U8, 46)).ok_or("bad").count_utf8_bytes() == 23 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le output 24",
        .source =
        \\if Str.from_utf16_le(List.repeat(0.U8, 48)).ok_or("bad").count_utf8_bytes() == 24 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le output 65",
        .source =
        \\if Str.from_utf16_le(List.repeat(0.U8, 130)).ok_or("bad").count_utf8_bytes() == 65 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 le lossy heap",
        .source =
        \\if Str.from_utf16_le_lossy(List.repeat(0xD8.U8, 64)).count_utf8_bytes() == 96 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be strict failure",
        .source =
        \\if Str.from_utf16_be(List.repeat(0xD8.U8, 128)).is_err() { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be output 7",
        .source =
        \\if Str.from_utf16_be(List.repeat(0.U8, 14)).ok_or("bad").count_utf8_bytes() == 7 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be output 8",
        .source =
        \\if Str.from_utf16_be(List.repeat(0.U8, 16)).ok_or("bad").count_utf8_bytes() == 8 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be output 23",
        .source =
        \\if Str.from_utf16_be(List.repeat(0.U8, 46)).ok_or("bad").count_utf8_bytes() == 23 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be output 24",
        .source =
        \\if Str.from_utf16_be(List.repeat(0.U8, 48)).ok_or("bad").count_utf8_bytes() == 24 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be output 65",
        .source =
        \\if Str.from_utf16_be(List.repeat(0.U8, 130)).ok_or("bad").count_utf8_bytes() == 65 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-16 be lossy heap",
        .source =
        \\if Str.from_utf16_be_lossy(List.repeat(0xD8.U8, 64)).count_utf8_bytes() == 96 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le strict failure",
        .source =
        \\if Str.from_utf32_le(List.repeat(0xD8.U8, 128)).is_err() { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le output 7",
        .source =
        \\if Str.from_utf32_le(List.repeat(0.U8, 28)).ok_or("bad").count_utf8_bytes() == 7 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le output 8",
        .source =
        \\if Str.from_utf32_le(List.repeat(0.U8, 32)).ok_or("bad").count_utf8_bytes() == 8 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le output 23",
        .source =
        \\if Str.from_utf32_le(List.repeat(0.U8, 92)).ok_or("bad").count_utf8_bytes() == 23 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le output 24",
        .source =
        \\if Str.from_utf32_le(List.repeat(0.U8, 96)).ok_or("bad").count_utf8_bytes() == 24 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le output 65",
        .source =
        \\if Str.from_utf32_le(List.repeat(0.U8, 260)).ok_or("bad").count_utf8_bytes() == 65 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 le lossy heap",
        .source =
        \\if Str.from_utf32_le_lossy(List.repeat(0xD8.U8, 128)).count_utf8_bytes() == 96 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be strict failure",
        .source =
        \\if Str.from_utf32_be(List.repeat(0xD8.U8, 128)).is_err() { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be output 7",
        .source =
        \\if Str.from_utf32_be(List.repeat(0.U8, 28)).ok_or("bad").count_utf8_bytes() == 7 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be output 8",
        .source =
        \\if Str.from_utf32_be(List.repeat(0.U8, 32)).ok_or("bad").count_utf8_bytes() == 8 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 1 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be output 23",
        .source =
        \\if Str.from_utf32_be(List.repeat(0.U8, 92)).ok_or("bad").count_utf8_bytes() == 23 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be output 24",
        .source =
        \\if Str.from_utf32_be(List.repeat(0.U8, 96)).ok_or("bad").count_utf8_bytes() == 24 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be output 65",
        .source =
        \\if Str.from_utf32_be(List.repeat(0.U8, 260)).ok_or("bad").count_utf8_bytes() == 65 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "wide UTF allocations - UTF-32 be lossy heap",
        .source =
        \\if Str.from_utf32_be_lossy(List.repeat(0xD8.U8, 128)).count_utf8_bytes() == 96 { "ok" } else { "bad" }
        ,
        .expected = .{ .allocations_at_most = .{ .output = "ok", .max_allocations = 2 } },
    },
    .{
        .name = "low_level - Str.from_utf8_lossy roundtrip ASCII",
        .source =
        \\{
        \\x = Str.from_utf8_lossy(Str.to_utf8("hello"))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.from_utf8_lossy roundtrip empty",
        .source =
        \\{
        \\x = Str.from_utf8_lossy(Str.to_utf8(""))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.from_utf8_lossy roundtrip UTF-8",
        .source =
        \\{
        \\x = Str.from_utf8_lossy(Str.to_utf8("hello 🎉 world"))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello 🎉 world\"" },
    },
    .{
        .name = "low_level - Str.split_on basic split count",
        .source =
        \\{
        \\x = List.len(Str.split_on("hello world", " "))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - Str.split_on basic split first element",
        .source =
        \\{
        \\parts = Str.split_on("hello world", " ")
        \\first = List.first(parts)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(\"hello\")" },
    },
    .{
        .name = "low_level - Str.split_on multiple delimiters count",
        .source =
        \\{
        \\x = List.len(Str.split_on("a,b,c,d", ","))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - Str.split_on multiple delimiters first element",
        .source =
        \\{
        \\parts = Str.split_on("a,b,c,d", ",")
        \\first = List.first(parts)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(\"a\")" },
    },
    .{
        .name = "low_level - Str.split_on no match",
        .source =
        \\{
        \\parts = Str.split_on("hello", "x")
        \\first = List.first(parts)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(\"hello\")" },
    },
    .{
        .name = "low_level - Str.split_on empty string",
        .source =
        \\{
        \\x = List.len(Str.split_on("", ","))
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - Str.join_with basic join",
        .source =
        \\{
        \\x = Str.join_with(["hello", "world"], " ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world\"" },
    },
    .{
        .name = "low_level - Str.join_with multiple elements",
        .source =
        \\{
        \\x = Str.join_with(["a", "b", "c", "d"], ",")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"a,b,c,d\"" },
    },
    .{
        .name = "low_level - Str.join_with single element",
        .source =
        \\{
        \\x = Str.join_with(["hello"], "-")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello\"" },
    },
    .{
        .name = "low_level - Str.join_with empty list",
        .source =
        \\{
        \\x = Str.join_with([], ",")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"\"" },
    },
    .{
        .name = "low_level - Str.join_with roundtrip with split_on",
        .source =
        \\{
        \\x = Str.join_with(Str.split_on("hello world", " "), " ")
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "\"hello world\"" },
    },
    .{
        .name = "low_level - U8.plus basic",
        .source =
        \\{
        \\a : U8
        \\a = 5
        \\b : U8
        \\b = 3
        \\x : U8
        \\x = U8.plus(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.plus method call syntax",
        .source =
        \\{
        \\a : U8
        \\a = 5
        \\b : U8
        \\b = 3
        \\x : U8
        \\x = a.plus(b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.shl_wrap basic",
        .source =
        \\{
        \\a : U8
        \\a = 5
        \\x = a.shl_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "20" },
    },
    .{
        .name = "low_level - U8.shr_wrap basic",
        .source =
        \\{
        \\a : U8
        \\a = 20
        \\x = a.shr_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - U8.shr_zf_wrap basic",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.shr_zf_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "32" },
    },
    .{
        .name = "low_level - I8.shl_wrap positive",
        .source =
        \\{
        \\a : I8
        \\a = 3
        \\x = a.shl_wrap(3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "24" },
    },
    .{
        .name = "low_level - I8.shr_wrap negative arithmetic",
        .source =
        \\{
        \\a : I8
        \\a = -8
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-4" },
    },
    .{
        .name = "low_level - I8.shr_zf_wrap negative zero_fill",
        .source =
        \\{
        \\a : I8
        \\a = -8
        \\x = a.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "124" },
    },
    .{
        .name = "low_level - U16.shl_wrap",
        .source =
        \\{
        \\a : U16
        \\a = 1
        \\x = a.shl_wrap(4)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "16" },
    },
    .{
        .name = "low_level - I16.shr_wrap positive",
        .source =
        \\{
        \\a : I16
        \\a = 64
        \\x = a.shr_wrap(3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - I16.shr_wrap negative",
        .source =
        \\{
        \\a : I16
        \\a = -16
        \\x = a.shr_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-4" },
    },
    .{
        .name = "low_level - U32.shl_wrap",
        .source =
        \\{
        \\a : U32
        \\a = 16
        \\x = a.shl_wrap(3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - I32.shr_wrap negative",
        .source =
        \\{
        \\a : I32
        \\a = -32
        \\x = a.shr_wrap(3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-4" },
    },
    .{
        .name = "low_level - U64.shl_wrap",
        .source =
        \\{
        \\a : U64
        \\a = 255
        \\x = a.shl_wrap(8)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "65280" },
    },
    .{
        .name = "low_level - I64.shr_wrap negative",
        .source =
        \\{
        \\a : I64
        \\a = -1024
        \\x = a.shr_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-256" },
    },
    .{
        .name = "low_level - U128.shl_wrap",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(10)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1024" },
    },
    .{
        .name = "low_level - I128.shr_wrap negative",
        .source =
        \\{
        \\a : I128
        \\a = -256
        \\x = a.shr_wrap(4)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-16" },
    },
    .{
        .name = "low_level - shl_wrap with zero shift",
        .source =
        \\{
        \\a : U8
        \\a = 42
        \\x = a.shl_wrap(0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "low_level - shr_wrap with zero shift",
        .source =
        \\{
        \\a : I8
        \\a = -42
        \\x = a.shr_wrap(0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-42" },
    },
    .{
        .name = "low_level - shift operations preserve type",
        .source =
        \\{
        \\a : U32
        \\a = 100
        \\b = a.shl_wrap(2)
        \\c = b.shr_wrap(1)
        \\x = c.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "100" },
    },
    .{
        .name = "low_level - I8.shr_zf_wrap with -1",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.shr_zf_wrap(4)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "15" },
    },
    .{
        .name = "low_level - U16.shr_zf_wrap equals shr_wrap for unsigned",
        .source =
        \\{
        \\a : U16
        \\a = 256
        \\b = a.shr_wrap(4)
        \\c = a.shr_zf_wrap(4)
        \\x = U16.is_eq(b, c)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - U8.shl_wrap overflow wraps",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.shl_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.shl_wrap overflow wraps",
        .source =
        \\{
        \\a : I8
        \\a = 64
        \\x = a.shl_wrap(2)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.shl_wrap max value overflow",
        .source =
        \\{
        \\a : I8
        \\a = 127
        \\x = a.shl_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        .name = "low_level - U8.shr_wrap max value",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - I8.shr_wrap min value",
        .source =
        \\{
        \\a : I8
        \\a = -128
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-64" },
    },
    .{
        .name = "low_level - I8.shr_zf_wrap min value",
        .source =
        \\{
        \\a : I8
        \\a = -128
        \\x = a.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - shl_wrap amount at bit width boundary",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.shl_wrap(7)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - shr_wrap amount at bit width boundary",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.shr_wrap(7)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I8.shr_wrap negative all ones preserves",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.shr_wrap(7)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - I8.shr_wrap negative rounds toward negative infinity",
        .source =
        \\{
        \\a : I8
        \\a = -3
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        .name = "low_level - U8.shr_zf_wrap all ones pattern",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - I8.shr_zf_wrap all ones from negative",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - shl_wrap with zero value",
        .source =
        \\{
        \\a : U8
        \\a = 0
        \\x = a.shl_wrap(5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - shr_zf_wrap with zero value",
        .source =
        \\{
        \\a : I8
        \\a = 0
        \\x = a.shr_zf_wrap(3)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - shl_wrap large shift amount modulo U8",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.shl_wrap(200)
        \\x
        \\}
        ,
        // 200 mod 8 = 0, so the value is unchanged.
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - shr_wrap large shift amount modulo",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.shr_wrap(200)
        \\x
        \\}
        ,
        // 200 mod 8 = 0, so the value is unchanged.
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - U16.shl_wrap to max representable",
        .source =
        \\{
        \\a : U16
        \\a = 1
        \\x = a.shl_wrap(15)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "32768" },
    },
    .{
        .name = "low_level - U32.shl_wrap power of 2",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.shl_wrap(20)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1048576" },
    },
    .{
        .name = "low_level - U64.shl_wrap large power",
        .source =
        \\{
        \\a : U64
        \\a = 1
        \\x = a.shl_wrap(40)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1099511627776" },
    },
    .{
        .name = "low_level - U128.shl_wrap near max",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(100)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1267650600228229401496703205376" },
    },
    .{
        .name = "low_level - I16.shr_wrap negative large magnitude",
        .source =
        \\{
        \\a : I16
        \\a = -1024
        \\x = a.shr_wrap(5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-32" },
    },
    .{
        .name = "low_level - I32.shr_wrap min value",
        .source =
        \\{
        \\a : I32
        \\a = -2147483648
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1073741824" },
    },
    .{
        .name = "low_level - I32.shr_zf_wrap min value",
        .source =
        \\{
        \\a : I32
        \\a = -2147483648
        \\x = a.shr_zf_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1073741824" },
    },
    .{
        .name = "low_level - shift single bit round trip",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\b = a.shl_wrap(5)
        \\x = b.shr_wrap(5)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I64.shr_wrap negative two",
        .source =
        \\{
        \\a : I64
        \\a = -2
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - U32.shl_wrap shift amount exactly at width",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.shl_wrap(32)
        \\x
        \\}
        ,
        // 32 mod 32 = 0, so the value is unchanged.
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I8.shr_wrap negative by 7 bits",
        .source =
        \\{
        \\a : I8
        \\a = -127
        \\x = a.shr_wrap(6)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        .name = "low_level - U64.shr_zf_wrap max value by half",
        .source =
        \\{
        \\a : U64
        \\a = 18446744073709551615
        \\x = a.shr_zf_wrap(32)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4294967295" },
    },
    .{
        .name = "low_level - U8.shl_wrap modulo 9",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.shl_wrap(9)
        \\x
        \\}
        ,
        // 9 mod 8 = 1.
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U8.shl_wrap modulo 255",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.shl_wrap(255)
        \\x
        \\}
        ,
        // 255 mod 8 = 7.
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U8.shr_wrap modulo 9 is logical",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.shr_wrap(9)
        \\x
        \\}
        ,
        // 9 mod 8 = 1; unsigned shift is logical.
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - U32.shl_wrap modulo 33",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.shl_wrap(33)
        \\x
        \\}
        ,
        // 33 mod 32 = 1.
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U32.shr_wrap top bit is logical",
        .source =
        \\{
        \\a : U32
        \\a = 2147483648
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        // Unsigned right shift must be logical, not arithmetic.
        .expected = .{ .inspect_str = "1073741824" },
    },
    .{
        .name = "low_level - U64.shl_wrap modulo 65",
        .source =
        \\{
        \\a : U64
        \\a = 1
        \\x = a.shl_wrap(65)
        \\x
        \\}
        ,
        // 65 mod 64 = 1.
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U64.shr_wrap top bit is logical",
        .source =
        \\{
        \\a : U64
        \\a = 9223372036854775808
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        // Unsigned right shift must be logical, not arithmetic.
        .expected = .{ .inspect_str = "4611686018427387904" },
    },
    .{
        .name = "low_level - U128.shl_wrap modulo 128 is identity",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(128)
        \\x
        \\}
        ,
        // 128 mod 128 = 0.
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U128.shl_wrap modulo 129",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(129)
        \\x
        \\}
        ,
        // 129 mod 128 = 1.
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U128.shl_wrap modulo 127",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(127)
        \\x
        \\}
        ,
        // 1 << 127.
        .expected = .{ .inspect_str = "170141183460469231731687303715884105728" },
    },
    .{
        .name = "low_level - U128.shl_wrap modulo 255",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.shl_wrap(255)
        \\x
        \\}
        ,
        // 255 mod 128 = 127.
        .expected = .{ .inspect_str = "170141183460469231731687303715884105728" },
    },
    .{
        .name = "low_level - U128.shr_wrap top bit is logical",
        .source =
        \\{
        \\a : U128
        \\a = 170141183460469231731687303715884105728
        \\x = a.shr_wrap(1)
        \\x
        \\}
        ,
        // 2^127 >> 1, logical.
        .expected = .{ .inspect_str = "85070591730234615865843651857942052864" },
    },
    .{
        .name = "low_level - U128.shr_zf_wrap modulo 128 is identity",
        .source =
        \\{
        \\a : U128
        \\a = 170141183460469231731687303715884105728
        \\x = a.shr_zf_wrap(128)
        \\x
        \\}
        ,
        // 128 mod 128 = 0.
        .expected = .{ .inspect_str = "170141183460469231731687303715884105728" },
    },
    .{
        .name = "low_level - I128.shl_wrap modulo 127 sets sign bit",
        .source =
        \\{
        \\a : I128
        \\a = 1
        \\x = a.shl_wrap(127)
        \\x
        \\}
        ,
        // 1 << 127 sets the sign bit.
        .expected = .{ .inspect_str = "-170141183460469231731687303715884105728" },
    },
    .{
        .name = "low_level - I128.shr_wrap modulo 129 is arithmetic",
        .source =
        \\{
        \\a : I128
        \\a = -1
        \\x = a.shr_wrap(129)
        \\x
        \\}
        ,
        // 129 mod 128 = 1; arithmetic shift keeps sign.
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - I128.shr_wrap min value modulo 127",
        .source =
        \\{
        \\a : I128
        \\a = -170141183460469231731687303715884105728
        \\x = a.shr_wrap(127)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - I128.shr_wrap min value modulo 255",
        .source =
        \\{
        \\a : I128
        \\a = -170141183460469231731687303715884105728
        \\x = a.shr_wrap(255)
        \\x
        \\}
        ,
        // 255 mod 128 = 127.
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - U8.bitwise_and basic",
        .source =
        \\{
        \\a : U8
        \\a = 0b1100
        \\x = a.bitwise_and(0b1010)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.bitwise_or basic",
        .source =
        \\{
        \\a : U8
        \\a = 0b1100
        \\x = a.bitwise_or(0b1010)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "14" },
    },
    .{
        .name = "low_level - U8.bitwise_xor basic",
        .source =
        \\{
        \\a : U8
        \\a = 0b1100
        \\x = a.bitwise_xor(0b1010)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "6" },
    },
    .{
        .name = "low_level - U8.bitwise_not basic",
        .source =
        \\{
        \\a : U8
        \\a = 0
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - U8.bitwise_not high bits",
        .source =
        \\{
        \\a : U8
        \\a = 0b0000_1111
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "240" },
    },
    .{
        .name = "low_level - I8.bitwise_and basic",
        .source =
        \\{
        \\a : I8
        \\a = 0b0110
        \\x = a.bitwise_and(0b0011)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - I8.bitwise_xor with negative one inverts",
        .source =
        \\{
        \\a : I8
        \\a = 5
        \\x = a.bitwise_xor(-1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-6" },
    },
    .{
        .name = "low_level - I8.bitwise_not equals negate minus one",
        .source =
        \\{
        \\a : I8
        \\a = 5
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-6" },
    },
    .{
        .name = "low_level - I8.bitwise_not of negative one is zero",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.bitwise_or sets high byte",
        .source =
        \\{
        \\a : U16
        \\a = 0x00FF
        \\x = a.bitwise_or(0xFF00)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "65535" },
    },
    .{
        .name = "low_level - U16.bitwise_not basic",
        .source =
        \\{
        \\a : U16
        \\a = 0
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "65535" },
    },
    .{
        .name = "low_level - I16.bitwise_xor self is zero",
        .source =
        \\{
        \\a : I16
        \\a = 12345
        \\x = a.bitwise_xor(a)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U32.bitwise_xor swaps nibbles",
        .source =
        \\{
        \\a : U32
        \\a = 0xFFFF
        \\x = a.bitwise_xor(0x0F0F)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "61680" },
    },
    .{
        .name = "low_level - U32.bitwise_not basic",
        .source =
        \\{
        \\a : U32
        \\a = 0
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4294967295" },
    },
    .{
        .name = "low_level - I32.bitwise_and masks low bits",
        .source =
        \\{
        \\a : I32
        \\a = -1
        \\x = a.bitwise_and(0xFF)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "255" },
    },
    .{
        .name = "low_level - U64.bitwise_and overlap",
        .source =
        \\{
        \\a : U64
        \\a = 0xFF00
        \\x = a.bitwise_and(0x0FF0)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "3840" },
    },
    .{
        .name = "low_level - U64.bitwise_not basic",
        .source =
        \\{
        \\a : U64
        \\a = 0
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "18446744073709551615" },
    },
    .{
        .name = "low_level - I64.bitwise_not basic",
        .source =
        \\{
        \\a : I64
        \\a = 5
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-6" },
    },
    .{
        .name = "low_level - U128.bitwise_and high word",
        .source =
        \\{
        \\a : U128
        \\a = 0xFFFF_FFFF_FFFF_FFFF_0000_0000_0000_0000
        \\x = a.bitwise_and(0xFFFF_0000_0000_0000_0000_0000_0000_0000)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "340277174624079928635746076935438991360" },
    },
    .{
        .name = "low_level - U128.bitwise_xor basic",
        .source =
        \\{
        \\a : U128
        \\a = 0b1100
        \\x = a.bitwise_xor(0b1010)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "6" },
    },
    .{
        .name = "low_level - U128.bitwise_not basic",
        .source =
        \\{
        \\a : U128
        \\a = 0
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "340282366920938463463374607431768211455" },
    },
    .{
        .name = "low_level - I128.bitwise_not basic",
        .source =
        \\{
        \\a : I128
        \\a = 5
        \\x = a.bitwise_not()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-6" },
    },
    .{
        .name = "low_level - I128.bitwise_and with negative one is identity",
        .source =
        \\{
        \\a : I128
        \\a = 1234567890123456789
        \\x = a.bitwise_and(-1)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1234567890123456789" },
    },
    .{
        .name = "low_level - U64.bitwise ops combine",
        .source =
        \\{
        \\a : U64
        \\a = 0b1010
        \\b = a.bitwise_or(0b0101)
        \\c = b.bitwise_and(0b1100)
        \\x = c.bitwise_xor(0b0001)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "13" },
    },
    .{
        .name = "low_level - List.sort_with basic ascending sort",
        .source =
        \\{
        \\x = List.sort_with([3, 1, 2], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1.0)" },
    },
    .{
        .name = "low_level - List.sort_with preserves length",
        .source =
        \\{
        \\x = List.sort_with([5, 2, 8, 1, 9], |a, b| if a < b Before else if a > b After else Same)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - List.sort_with nested in len defaults literal item type",
        .source =
        \\{
        \\List.len(List.sort_with([3, 1, 2], |a, b| if a < b Before else if a > b After else Same))
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - List.sort_with with larger list",
        .source =
        \\{
        \\x = List.sort_with([5, 2, 8, 1, 9, 3, 7, 4, 6], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1.0)" },
    },
    .{
        .name = "low_level - List.sort_with with two elements",
        .source =
        \\{
        \\x = List.sort_with([2, 1], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1.0)" },
    },
    .{
        .name = "low_level - List.sort_with descending order",
        .source =
        \\{
        \\x = List.sort_with([1, 3, 2], |a, b| if a > b Before else if a < b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(3.0)" },
    },
    .{
        .name = "low_level - List.sort_with empty list",
        .source =
        \\{
        \\x : List(U64)
        \\x = List.sort_with([], |a, b| if a < b Before else if a > b After else Same)
        \\len = List.len(x)
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - List.sort_with single element",
        .source =
        \\{
        \\x = List.sort_with([42], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(42.0)" },
    },
    .{
        .name = "low_level - List.sort_with already sorted",
        .source =
        \\{
        \\x = List.sort_with([1, 2, 3, 4, 5], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1.0)" },
    },
    .{
        .name = "low_level - List.sort_with reverse sorted",
        .source =
        \\{
        \\x = List.sort_with([5, 4, 3, 2, 1], |a, b| if a < b Before else if a > b After else Same)
        \\first = List.first(x)
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(1.0)" },
    },
    .{
        .name = "low_level - List.sort uses the item comparison method",
        .source =
        \\List.sort([3, 1, 2])
        ,
        .expected = .{ .inspect_str = "[1.0, 2.0, 3.0]" },
    },
    .{
        .name = "low_level - List.sort_reversed reverses only the ordering",
        .source =
        \\List.sort_reversed([3, 1, 2])
        ,
        .expected = .{ .inspect_str = "[3.0, 2.0, 1.0]" },
    },
    .{
        .name = "low_level - List.sort_by is stable",
        .source =
        \\{
        \\items = [
        \\    { key: 2.U64, input_index: 0.U64 },
        \\    { key: 1, input_index: 1 },
        \\    { key: 2, input_index: 2 },
        \\    { key: 1, input_index: 3 },
        \\]
        \\List.map(List.sort_by(items, |item| item.key), |item| item.input_index)
        \\}
        ,
        .expected = .{ .inspect_str = "[1, 3, 0, 2]" },
    },
    .{
        .name = "low_level - List.sort_by_reversed is stable",
        .source =
        \\{
        \\items = [
        \\    { key: 2.U64, input_index: 0.U64 },
        \\    { key: 1, input_index: 1 },
        \\    { key: 2, input_index: 2 },
        \\    { key: 1, input_index: 3 },
        \\]
        \\List.map(List.sort_by_reversed(items, |item| item.key), |item| item.input_index)
        \\}
        ,
        .expected = .{ .inspect_str = "[0, 2, 1, 3]" },
    },
    .{
        .name = "low_level - List.sort_with_reversed reverses a custom comparator",
        .source =
        \\List.sort_with_reversed([3, 1, 2], |a, b| a.order_relative_to(b))
        ,
        .expected = .{ .inspect_str = "[3.0, 2.0, 1.0]" },
    },
    .{
        .name = "low_level - List.sort_with comparator captures",
        .source =
        \\{
        \\descending = True
        \\cmp = |a, b| if descending { if a > b Before else if a < b After else Same } else { a.order_relative_to(b) }
        \\List.sort_with([1, 3, 2], cmp)
        \\}
        ,
        .expected = .{ .inspect_str = "[3.0, 2.0, 1.0]" },
    },
    .{
        .name = "low_level - List.sort_with preserves refcounted elements",
        .source =
        \\{
        \\items = ["pear", "apple", "banana", "apple"]
        \\List.sort_with(items, |a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
        \\}
        ,
        .expected = .{ .inspect_str = "[\"pear\", \"apple\", \"apple\", \"banana\"]" },
    },
    .{
        .name = "low_level - List.sort_with indirect wide elements is stable",
        .source =
        \\{
        \\items = [
        \\    { key: 2.U64, index: 0.U64, a: "a", b: "b", c: "c", d: "d", e: "e", f: "f", g: "g" },
        \\    { key: 1.U64, index: 1.U64, a: "a", b: "b", c: "c", d: "d", e: "e", f: "f", g: "g" },
        \\    { key: 2.U64, index: 2.U64, a: "a", b: "b", c: "c", d: "d", e: "e", f: "f", g: "g" },
        \\]
        \\sorted = List.sort_with(items, |a, b| a.key.order_relative_to(b.key))
        \\List.map(sorted, |item| item.index)
        \\}
        ,
        .expected = .{ .inspect_str = "[1, 0, 2]" },
    },
    .{
        .name = "low_level - List.sort_with exercises Fluxsort partition path",
        .source =
        \\{
        \\items = List.repeat(1.U64, 140)
        \\List.len(List.sort_with(items, |a, b| a.order_relative_to(b)))
        \\}
        ,
        .expected = .{ .inspect_str = "140" },
    },
    .{
        .name = "low_level - List.sort_with crosses a generic module boundary",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Sorter",
            .source =
            \\Sorter := [].{
            \\    sort : List(a), (a, a -> [Before, Same, After]) -> List(a)
            \\    sort = |items, cmp| List.sort_with(items, cmp)
            \\}
            \\
            ,
        }},
        .source =
        \\import Sorter
        \\
        \\main = Sorter.sort(["pear", "a", "banana"], |a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
        ,
        .expected = .{ .inspect_str = "[\"a\", \"pear\", \"banana\"]" },
    },
    .{
        .name = "low_level - U8.mod_by basic",
        .source =
        \\{
        \\a : U8
        \\a = 10
        \\b : U8
        \\b = 3
        \\x : U8
        \\x = U8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U8.mod_by zero remainder",
        .source =
        \\{
        \\a : U8
        \\a = 10
        \\b : U8
        \\b = 5
        \\x : U8
        \\x = U8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.mod_by positive positive",
        .source =
        \\{
        \\a : I8
        \\a = 10
        \\b : I8
        \\b = 3
        \\x : I8
        \\x = I8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I8.mod_by negative positive",
        .source =
        \\{
        \\a : I8
        \\a = -10
        \\b : I8
        \\b = 3
        \\x : I8
        \\x = I8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - I8.mod_by positive negative",
        .source =
        \\{
        \\a : I8
        \\a = 10
        \\b : I8
        \\b = -3
        \\x : I8
        \\x = I8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-2" },
    },
    .{
        .name = "low_level - I8.mod_by negative negative",
        .source =
        \\{
        \\a : I8
        \\a = -10
        \\b : I8
        \\b = -3
        \\x : I8
        \\x = I8.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "low_level - U64.mod_by large numbers",
        .source =
        \\{
        \\a : U64
        \\a = 1000000
        \\b : U64
        \\b = 7
        \\x : U64
        \\x = U64.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I64.mod_by with zero result",
        .source =
        \\{
        \\a : I64
        \\a = 100
        \\b : I64
        \\b = 10
        \\x : I64
        \\x = I64.mod_by(a, b)
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "issue 8750: dbg in polymorphic debug function with List.len",
        .source =
        \\{
        \\debug = |v| {
        \\    dbg v
        \\    v
        \\}
        \\xs = [1, 2, 3]
        \\len = xs |> debug() |> List.len()
        \\len
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "issue 8750: dbg in polymorphic debug function with List.first",
        .source =
        \\{
        \\debug = |v| {
        \\    dbg v
        \\    v
        \\}
        \\xs = [10, 20, 30]
        \\first = xs |> debug() |> List.first()
        \\first
        \\}
        ,
        .expected = .{ .inspect_str = "Ok(10.0)" },
    },
    .{
        .name = "issue 8750: dbg in polymorphic debug function chained multiple times",
        .source =
        \\{
        \\debug = |v| {
        \\    dbg v
        \\    v
        \\}
        \\xs = [1, 2, 3, 4, 5]
        \\result = xs |> debug() |> debug() |> List.len()
        \\result
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "issue 8750: dbg in polymorphic function with List.fold",
        .source =
        \\{
        \\debug = |v| {
        \\    dbg v
        \\    v
        \\}
        \\xs = [1, 2, 3]
        \\sum = xs |> debug() |> List.fold(0, |acc, x| acc + x)
        \\sum
        \\}
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        .name = "issue 8750: identity function (no dbg) with List.fold",
        .source =
        \\{
        \\identity = |v| v
        \\xs = [1, 2, 3]
        \\sum = xs |> identity() |> List.fold(0, |acc, x| acc + x)
        \\sum
        \\}
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        .name = "issue 8750: direct List.fold without wrapper",
        .source =
        \\{
        \\xs = [1, 2, 3]
        \\sum = xs |> List.fold(0, |acc, x| acc + x)
        \\sum
        \\}
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        .name = "issue 8750: block without dbg before List.fold",
        .source =
        \\{
        \\wrap = |v| { v }
        \\xs = [1, 2, 3]
        \\sum = xs |> wrap() |> List.fold(0, |acc, x| acc + x)
        \\sum
        \\}
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        .name = "issue 8750: dbg of constant before returning v with List.fold",
        .source =
        \\{
        \\debug = |v| {
        \\    dbg 42
        \\    v
        \\}
        \\xs = [1, 2, 3]
        \\sum = xs |> debug() |> List.fold(0, |acc, x| acc + x)
        \\sum
        \\}
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        .name = "issue 8765: Box.unbox with record containing numeric literal",
        .source =
        \\{
        \\update = |boxed| {
        \\    { count } = Box.unbox(boxed)
        \\    count + 1
        \\}
        \\initial = Box.box({ count: 0 })
        \\result = update(initial)
        \\result
        \\}
        ,
        .expected = .{ .inspect_str = "1.0" },
    },
    .{
        .name = "boxed lambda round trip: non-capturing lambda called multiple times",
        .source =
        \\{
        \\f = Box.unbox(Box.box(|x| x + 1))
        \\f(1) + f(2) + f(3)
        \\}
        ,
        .expected = .{ .inspect_str = "9.0" },
    },
    .{
        .name = "boxed lambda round trip: capturing lambda called multiple times",
        .source =
        \\{
        \\capture1 = 10
        \\capture2 = 20
        \\boxed = Box.box(|a, b| a + b + capture1 + capture2)
        \\f = Box.unbox(boxed)
        \\f(1, 2) + f(3, 4)
        \\}
        ,
        .expected = .{ .inspect_str = "70.0" },
    },
    .{
        .name = "boxed lambda round trip: unboxed callable joins with original callable",
        .source =
        \\{
        \\x = 3
        \\id = |z| x + z
        \\g = |y| id(x + y)
        \\g_boxed = Box.box(g)
        \\g_unboxed = Box.unbox(g_boxed)
        \\choice = if Bool.True A else B
        \\match choice {
        \\    A => g_unboxed(2)
        \\    B => g(2)
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "8.0" },
    },
    .{
        .name = "boxed lambda round trip: promoted callable from interpreted erased value",
        .source =
        \\{
        \\make_boxed = |_| Box.box(|x| x + 1)
        \\add1 = Box.unbox(make_boxed({}))
        \\add1(41)
        \\}
        ,
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "boxed lambda round trip: branch-selected interpreted erased value",
        .source =
        \\{
        \\choose_boxed = |pick|
        \\    if pick {
        \\        Box.box(|x| x + 1)
        \\    } else {
        \\        Box.box(|x| x + 10)
        \\    }
        \\add = Box.unbox(choose_boxed(Bool.True))
        \\add(41)
        \\}
        ,
        .expected = .{ .inspect_str = "42.0" },
    },
    .{
        .name = "boxed lambda round trip: pass boxed lambda through helpers",
        .source =
        \\{
        \\make = |n| |x| x + n
        \\wrap = |boxed| { value: boxed }
        \\unwrap = |record| record.value
        \\f = Box.unbox(unwrap(wrap(Box.box(make(5)))))
        \\f(1) + f(2)
        \\}
        ,
        .expected = .{ .inspect_str = "13.0" },
    },
    .{
        .name = "boxed lambda round trip: rebox after helper chain",
        .source =
        \\{
        \\make = |n| |x| x + n
        \\wrap = |boxed| { value: boxed }
        \\unwrap = |record| record.value
        \\boxed = wrap(Box.box(make(3)))
        \\reboxed = Box.box(Box.unbox(unwrap(boxed)))
        \\f = Box.unbox(reboxed)
        \\f(1) + f(2)
        \\}
        ,
        .expected = .{ .inspect_str = "9.0" },
    },
    .{
        .name = "boxed lambda round trip: stored in record",
        .source =
        \\{
        \\make = |n| |x| x + n
        \\holder = { boxed: Box.box(make(4)) }
        \\f = Box.unbox(holder.boxed)
        \\f(2) + f(3)
        \\}
        ,
        .expected = .{ .inspect_str = "13.0" },
    },
    .{
        .name = "boxed lambda round trip: stored in tag union",
        .source =
        \\{
        \\make = |n| |x| x + n
        \\boxed = Box.box(make(6))
        \\tagged = if Bool.True Ok(boxed) else Err(boxed)
        \\f = Box.unbox(match tagged {
        \\    Ok(value) => value
        \\    Err(value) => value
        \\})
        \\f(1) + f(2)
        \\}
        ,
        .expected = .{ .inspect_str = "15.0" },
    },
    .{
        .name = "boxed lambda round trip: polymorphic identity specialized after unboxing",
        .source =
        \\{
        \\identity = |x| x
        \\id_num = Box.unbox(Box.box(identity))
        \\id_str = Box.unbox(Box.box(identity))
        \\{ n: id_num(41), s: id_str("ok") }
        \\}
        ,
        .expected = .{ .inspect_str = "{ n: 41.0, s: \"ok\" }" },
    },
    .{
        .name = "boxed lambda round trip: closes over polymorphic value",
        .source =
        \\{
        \\make_const = |value| |_| value
        \\num_f = Box.unbox(Box.box(make_const(41)))
        \\str_f = Box.unbox(Box.box(make_const("ok")))
        \\{ n: num_f({}), s: str_f({}) }
        \\}
        ,
        .expected = .{ .inspect_str = "{ n: 41.0, s: \"ok\" }" },
    },
    .{
        .name = "boxed lambda round trip: direct proc-value capture transform",
        .source_kind = .module,
        .source =
        \\make_boxed_runner : (I64 -> I64) -> Box((I64 -> I64))
        \\make_boxed_runner = |f| Box.box(|x| {
        \\        boxed = Box.box(f)
        \\        run = Box.unbox(boxed)
        \\        run(x)
        \\})
        \\
        \\main : I64
        \\main = {
        \\    boxed = make_boxed_runner(|n| n + 1)
        \\    run = Box.unbox(boxed)
        \\    run(41)
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "boxed lambda round trip: proc value captures erased callable",
        .source_kind = .module,
        .source =
        \\make_runner : (I64 -> I64) -> (I64 -> I64)
        \\make_runner = |f| |x| {
        \\        boxed = Box.box(f)
        \\        run = Box.unbox(boxed)
        \\        run(x)
        \\}
        \\
        \\main : I64
        \\main = {
        \\    runner = make_runner(|n| n + 1)
        \\    runner(41)
        \\}
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "boxed lambda round trip: branch join packs finite closure into erased result",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box((I64 -> I64))
        \\make_boxed = |_| Box.box(|x| x + 1)
        \\
        \\choose : Bool -> (I64 -> I64)
        \\choose = |use_box| {
        \\    boxed = make_boxed({})
        \\    if use_box {
        \\        Box.unbox(boxed)
        \\    } else {
        \\        |n| n + 10
        \\    }
        \\}
        \\
        \\main : I64
        \\main = choose(Bool.True)(41) + choose(Bool.False)(41)
        ,
        .expected = .{ .inspect_str = "93" },
    },
    .{
        .name = "boxed lambda round trip: erased function argument transform",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box(((I64 -> I64) -> I64))
        \\make_boxed = |_| Box.box(|f| f(41))
        \\
        \\apply_boxed : (I64 -> I64) -> I64
        \\apply_boxed = Box.unbox(make_boxed({}))
        \\
        \\main : I64
        \\main = apply_boxed(|x| x + 1)
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "boxed lambda round trip: erased function result transform",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box((I64 -> (I64 -> I64)))
        \\make_boxed = |_| Box.box(|n| |x| x + n)
        \\
        \\make_adder : I64 -> (I64 -> I64)
        \\make_adder = Box.unbox(make_boxed({}))
        \\
        \\main : I64
        \\main = make_adder(5)(10)
        ,
        .expected = .{ .inspect_str = "15" },
    },
    .{
        .name = "boxed lambda round trip: same-shape refcounted erased result is correct across backends",
        .source = erased_callable_same_capture_reuse_source,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "boxed lambda round trip: same-shape refcounted erased result reuses allocation",
        .source = erased_callable_same_capture_reuse_source,
        .expected = .{ .allocations_at_most = .{
            .output = "ok",
            .max_allocations = 2,
        } },
    },
    .{
        .name = "boxed lambda round trip: long explicit owner chain reuses allocation",
        .source = erased_callable_long_owner_chain_source,
        .expected = .{ .allocations_at_most = .{
            .output = "ok",
            .max_allocations = 2,
        } },
    },
    .{
        .name = "boxed lambda round trip: aggregate erased callable result preserves sibling capture reads",
        .source = erased_callable_aggregate_result_reuse_source,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "boxed lambda round trip: aggregate erased callable result reuses allocation",
        .source = erased_callable_aggregate_result_reuse_source,
        .expected = .{ .allocations_at_most = .{
            .output = "ok",
            .max_allocations = 3,
        } },
    },
    .{
        .name = "boxed lambda round trip: shared aggregate erased callable takes the correct copy fallback",
        .source = erased_callable_aggregate_shared_source,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "boxed lambda round trip: distinct successors from a shared erased capture",
        .source_kind = .module,
        .source =
        \\Machine := [Step(Box((U64 -> (Machine, U64)))), End]
        \\
        \\machine : List(U64) -> Machine
        \\machine = |items| Step(Box.box(|x| {
        \\    last = items.last() ?? 0
        \\    if x == 0 (End, last) else (machine(items.append(x)), last)
        \\}))
        \\
        \\step : Machine, U64 -> (Machine, U64)
        \\step = |m, x| match m {
        \\    Step(f) => Box.unbox(f)(x)
        \\    End => crash "machine already closed"
        \\}
        \\
        \\main = {
        \\    siblings = List.repeat(machine([7]), 2)
        \\    { list, prev } = siblings.replace(0, End) ?? crash "missing"
        \\    (a, old_a) = step(prev, 17)
        \\    (b, old_b) = step(list.get(1) ?? crash "missing", 27)
        \\    (_, last_a) = step(a, 0)
        \\    (_, last_b) = step(b, 0)
        \\    (old_a, old_b, last_a, last_b)
        \\}
        ,
        .expected = .{ .inspect_str = "(7, 7, 17, 27)" },
    },
    .{
        .name = "boxed lambda round trip: tagged aggregate erased callable result is correct",
        .source_kind = .module,
        .source = erased_callable_tagged_aggregate_reuse_source,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "boxed lambda round trip: mixed-demand tag declines erased callable reuse",
        .source_kind = .module,
        .source = erased_callable_mixed_demand_tag_source,
        .expected = .{ .inspect_str = "\"ok\"" },
    },
    .{
        .name = "boxed lambda round trip: erased record callable field transform",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box(({ f : (I64 -> I64) } -> I64))
        \\make_boxed = |_| Box.box(|r| (r.f)(1))
        \\
        \\apply_record : { f : (I64 -> I64) } -> I64
        \\apply_record = Box.unbox(make_boxed({}))
        \\
        \\main : I64
        \\main = apply_record({ f: |x| x + 1 })
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "boxed lambda round trip: erased list callable element transform",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box((List((I64 -> I64)) -> U64))
        \\make_boxed = |_| Box.box(|fs| List.len(fs))
        \\
        \\apply_list : List((I64 -> I64)) -> U64
        \\apply_list = Box.unbox(make_boxed({}))
        \\
        \\main : U64
        \\main = apply_list([|x| x + 1, |x| x + 10])
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "boxed lambda round trip: erased tag payload callable transform",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box(([Apply((I64 -> I64)), Keep(I64)] -> I64))
        \\make_boxed = |_| Box.box(|value| {
        \\    match value {
        \\        Apply(f) => f(1)
        \\        Keep(n) => n
        \\    }
        \\})
        \\
        \\apply_tag : [Apply((I64 -> I64)), Keep(I64)] -> I64
        \\apply_tag = Box.unbox(make_boxed({}))
        \\
        \\main : I64
        \\main = apply_tag(Apply(|x| x + 1)) + apply_tag(Keep(7))
        ,
        .expected = .{ .inspect_str = "9" },
    },
    .{
        .name = "boxed lambda round trip: boxed callable captures boxed callable",
        .source_kind = .module,
        .source =
        \\make_outer : {} -> Box((I64 -> I64))
        \\make_outer = |_| {
        \\    inner = Box.box(|x| x + 1)
        \\
        \\    Box.box(|x| Box.unbox(inner)(x) + 1)
        \\}
        \\
        \\main : I64
        \\main = Box.unbox(make_outer({}))(40)
        ,
        .expected = .{ .inspect_str = "42" },
    },
    .{
        .name = "boxed lambda round trip: nested box does not authorize unrelated erasure",
        .source_kind = .module,
        .source =
        \\make_boxed : {} -> Box(({ inner : Box((I64 -> I64)) } -> I64))
        \\make_boxed = |_| Box.box(|record| Box.unbox(record.inner)(1))
        \\
        \\apply_record : { inner : Box((I64 -> I64)) } -> I64
        \\apply_record = Box.unbox(make_boxed({}))
        \\
        \\main : I64
        \\main = apply_record({ inner: Box.box(|x| x + 1) })
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "non-boxed function containers stay finite callable values",
        .source =
        \\{
        \\record = { f: |x| x + 1 }
        \\tagged = if Bool.True Apply(record.f) else Keep(|x| x + 10)
        \\list = [record.f, |x| x + 100]
        \\first = match List.first(list) {
        \\    Ok(f) => f
        \\    Err(_) => |x| x
        \\}
        \\match tagged {
        \\    Apply(f) => f(1) + first(1)
        \\    Keep(f) => f(1)
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "4.0" },
    },
    .{
        .name = "host boundary: unboxed lambda is rejected",
        .source_kind = .module,
        .source =
        \\import Platform
        \\
        \\main = Platform.apply!(|x: I64| x)
        ,
        .imports = &.{.{
            .name = "Platform",
            .source =
            \\apply! : (I64 -> I64) -> I64 => {}
            ,
        }},
        .expected = .{ .problem = {} },
    },
    .{
        .name = "issue 8555: method call syntax list.first() with match on Result",
        .source =
        \\{
        \\list : List(U8)
        \\list = [8.U8, 7.U8]
        \\val = match list.first() {
        \\    Err(_) => 0.U8
        \\    Ok(first) => first
        \\}
        \\val
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - polymorphic Try callback keeps inactive Err branch",
        .source =
        \\{
        \\keep_oks : List(a), (a -> Try(ok, _err)) -> List(ok)
        \\keep_oks = |list, fun| {
        \\    list.fold(
        \\        [],
        \\        |out_list, elem| {
        \\            match fun(elem) {
        \\                Ok(result) => out_list.append(result)
        \\                Err(_) => out_list
        \\            }
        \\        },
        \\    )
        \\}
        \\
        \\always_ok_n = |_| Ok(1)
        \\keep_oks([10], always_ok_n)
        \\}
        ,
        .expected = .{ .inspect_str = "[1.0]" },
    },
    .{
        .name = "low_level - polymorphic Try callback keeps active Err payload",
        .source =
        \\{
        \\keep_oks : List(a), (a -> Try(ok, _err)) -> List(ok)
        \\keep_oks = |list, fun| {
        \\    list.fold(
        \\        [],
        \\        |out_list, elem| {
        \\            match fun(elem) {
        \\                Ok(result) => out_list.append(result)
        \\                Err(_) => out_list
        \\            }
        \\        },
        \\    )
        \\}
        \\
        \\always_err = |_| Err("bad")
        \\keep_oks([10], always_err)
        \\}
        ,
        .expected = .{ .inspect_str = "[]" },
    },
    .{
        .name = "low_level - List.set replaces element at index",
        .source =
        \\{
        \\list = Try.ok_or(List.set([1, 2, 3], 1, 9), [])
        \\Try.ok_or(List.get(list, 1), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "9.0" },
    },
    .{
        .name = "low_level - List.set preserves untouched elements",
        .source =
        \\{
        \\list = Try.ok_or(List.set([1, 2, 3], 1, 9), [])
        \\Try.ok_or(List.get(list, 2), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "3.0" },
    },
    .{
        .name = "low_level - List.set on refcounted List(Str)",
        .source =
        \\{
        \\list = Try.ok_or(List.set(["cat", "chases", "rat"], 1, "loves"), [])
        \\Try.ok_or(List.get(list, 1), "")
        \\}
        ,
        .expected = .{ .inspect_str = "\"loves\"" },
    },
    .{
        .name = "low_level - List.set out of bounds returns Err",
        .source =
        \\{
        \\match List.set([1, 2, 3], 9, 0) {
        \\    Ok(_) => "ok"
        \\    Err(_) => "err"
        \\}
        \\}
        ,
        .expected = .{ .inspect_str = "\"err\"" },
    },
    .{
        .name = "low_level - List.replace returns updated list and prev",
        .source =
        \\{
        \\result = Try.ok_or(List.replace([10, 20, 30], 1, 99), { list: [], prev: 0 })
        \\result.prev
        \\}
        ,
        .expected = .{ .inspect_str = "20.0" },
    },
    .{
        .name = "low_level - List.replace updated list element",
        .source =
        \\{
        \\result = Try.ok_or(List.replace([10, 20, 30], 1, 99), { list: [], prev: 0 })
        \\Try.ok_or(List.get(result.list, 1), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "99.0" },
    },
    .{
        .name = "low_level - List.replace on refcounted List(Str)",
        .source =
        \\{
        \\result = Try.ok_or(List.replace(["a", "b", "c"], 0, "z"), { list: [], prev: "" })
        \\result.prev
        \\}
        ,
        .expected = .{ .inspect_str = "\"a\"" },
    },
    .{
        .name = "low_level - List.update applies function at index",
        .source =
        \\{
        \\list = Try.ok_or(List.update([10, 20, 30], 1, |x| x + 5), [])
        \\Try.ok_or(List.get(list, 1), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "25.0" },
    },
    .{
        .name = "low_level - List.swap exchanges two elements",
        .source =
        \\{
        \\list = Try.ok_or(List.swap([1, 2, 3, 4], 0, 3), [])
        \\Try.ok_or(List.get(list, 0), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "4.0" },
    },
    .{
        .name = "low_level - List.swap preserves the other swapped index",
        .source =
        \\{
        \\list = Try.ok_or(List.swap([1, 2, 3, 4], 0, 3), [])
        \\Try.ok_or(List.get(list, 3), 0)
        \\}
        ,
        .expected = .{ .inspect_str = "1.0" },
    },
    .{
        .name = "low_level - List.swap on refcounted List(Str)",
        .source =
        \\{
        \\list = Try.ok_or(List.swap(["cat", "chases", "rat"], 0, 2), [])
        \\Try.ok_or(List.get(list, 0), "")
        \\}
        ,
        .expected = .{ .inspect_str = "\"rat\"" },
    },
    .{
        .name = "low_level - U8.count_one_bits zero",
        .source =
        \\{
        \\a : U8
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U8.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : U8
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : U8
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.count_one_bits all_ones",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U8.count_leading_zero_bits all_ones",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U8.count_trailing_zero_bits all_ones",
        .source =
        \\{
        \\a : U8
        \\a = 255
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U8.count_one_bits one",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U8.count_leading_zero_bits one",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        .name = "low_level - U8.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : U8
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U8.count_one_bits top_bit",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U8.count_leading_zero_bits top_bit",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U8.count_trailing_zero_bits top_bit",
        .source =
        \\{
        \\a : U8
        \\a = 128
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        .name = "low_level - U8.count_one_bits mixed",
        .source =
        \\{
        \\a : U8
        \\a = 44
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - U8.count_leading_zero_bits mixed",
        .source =
        \\{
        \\a : U8
        \\a = 44
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U8.count_trailing_zero_bits mixed",
        .source =
        \\{
        \\a : U8
        \\a = 44
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U16.count_one_bits zero",
        .source =
        \\{
        \\a : U16
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : U16
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "16" },
    },
    .{
        .name = "low_level - U16.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : U16
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "16" },
    },
    .{
        .name = "low_level - U16.count_one_bits all_ones",
        .source =
        \\{
        \\a : U16
        \\a = 65535
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "16" },
    },
    .{
        .name = "low_level - U16.count_leading_zero_bits all_ones",
        .source =
        \\{
        \\a : U16
        \\a = 65535
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.count_trailing_zero_bits all_ones",
        .source =
        \\{
        \\a : U16
        \\a = 65535
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.count_one_bits one",
        .source =
        \\{
        \\a : U16
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U16.count_leading_zero_bits one",
        .source =
        \\{
        \\a : U16
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "15" },
    },
    .{
        .name = "low_level - U16.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : U16
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.count_one_bits top_bit",
        .source =
        \\{
        \\a : U16
        \\a = 32768
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U16.count_leading_zero_bits top_bit",
        .source =
        \\{
        \\a : U16
        \\a = 32768
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U16.count_trailing_zero_bits top_bit",
        .source =
        \\{
        \\a : U16
        \\a = 32768
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "15" },
    },
    .{
        .name = "low_level - U16.count_one_bits mixed",
        .source =
        \\{
        \\a : U16
        \\a = 3840
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - U16.count_leading_zero_bits mixed",
        .source =
        \\{
        \\a : U16
        \\a = 3840
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "4" },
    },
    .{
        .name = "low_level - U16.count_trailing_zero_bits mixed",
        .source =
        \\{
        \\a : U16
        \\a = 3840
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U32.count_one_bits zero",
        .source =
        \\{
        \\a : U32
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U32.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : U32
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "32" },
    },
    .{
        .name = "low_level - U32.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : U32
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "32" },
    },
    .{
        .name = "low_level - U32.count_one_bits one",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U32.count_leading_zero_bits one",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "31" },
    },
    .{
        .name = "low_level - U32.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : U32
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U32.count_one_bits top_bit",
        .source =
        \\{
        \\a : U32
        \\a = 2147483648
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U32.count_leading_zero_bits top_bit",
        .source =
        \\{
        \\a : U32
        \\a = 2147483648
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U32.count_trailing_zero_bits top_bit",
        .source =
        \\{
        \\a : U32
        \\a = 2147483648
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "31" },
    },
    .{
        .name = "low_level - U32.count_one_bits mixed",
        .source =
        \\{
        \\a : U32
        \\a = 255
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U32.count_leading_zero_bits mixed",
        .source =
        \\{
        \\a : U32
        \\a = 255
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "24" },
    },
    .{
        .name = "low_level - U32.count_trailing_zero_bits mixed",
        .source =
        \\{
        \\a : U32
        \\a = 255
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_one_bits zero",
        .source =
        \\{
        \\a : U64
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : U64
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - U64.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : U64
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - U64.count_one_bits all_ones",
        .source =
        \\{
        \\a : U64
        \\a = 18446744073709551615
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - U64.count_leading_zero_bits all_ones",
        .source =
        \\{
        \\a : U64
        \\a = 18446744073709551615
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_trailing_zero_bits all_ones",
        .source =
        \\{
        \\a : U64
        \\a = 18446744073709551615
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_one_bits one",
        .source =
        \\{
        \\a : U64
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U64.count_leading_zero_bits one",
        .source =
        \\{
        \\a : U64
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "63" },
    },
    .{
        .name = "low_level - U64.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : U64
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_one_bits top_bit",
        .source =
        \\{
        \\a : U64
        \\a = 9223372036854775808
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U64.count_leading_zero_bits top_bit",
        .source =
        \\{
        \\a : U64
        \\a = 9223372036854775808
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U64.count_trailing_zero_bits top_bit",
        .source =
        \\{
        \\a : U64
        \\a = 9223372036854775808
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "63" },
    },
    .{
        .name = "low_level - I8.count_one_bits zero",
        .source =
        \\{
        \\a : I8
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : I8
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - I8.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : I8
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - I8.count_one_bits neg_one",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - I8.count_leading_zero_bits neg_one",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_trailing_zero_bits neg_one",
        .source =
        \\{
        \\a : I8
        \\a = -1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_one_bits min",
        .source =
        \\{
        \\a : I8
        \\a = -128
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I8.count_leading_zero_bits min",
        .source =
        \\{
        \\a : I8
        \\a = -128
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_trailing_zero_bits min",
        .source =
        \\{
        \\a : I8
        \\a = -128
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        .name = "low_level - I8.count_one_bits one",
        .source =
        \\{
        \\a : I8
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I8.count_leading_zero_bits one",
        .source =
        \\{
        \\a : I8
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        .name = "low_level - I8.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : I8
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_one_bits mixed_neg",
        .source =
        \\{
        \\a : I8
        \\a = -8
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "low_level - I8.count_leading_zero_bits mixed_neg",
        .source =
        \\{
        \\a : I8
        \\a = -8
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I8.count_trailing_zero_bits mixed_neg",
        .source =
        \\{
        \\a : I8
        \\a = -8
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "low_level - I64.count_one_bits zero",
        .source =
        \\{
        \\a : I64
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I64.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : I64
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - I64.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : I64
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - I64.count_one_bits neg_one",
        .source =
        \\{
        \\a : I64
        \\a = -1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "64" },
    },
    .{
        .name = "low_level - I64.count_leading_zero_bits neg_one",
        .source =
        \\{
        \\a : I64
        \\a = -1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I64.count_trailing_zero_bits neg_one",
        .source =
        \\{
        \\a : I64
        \\a = -1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I64.count_one_bits mixed_neg",
        .source =
        \\{
        \\a : I64
        \\a = -2
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "63" },
    },
    .{
        .name = "low_level - I64.count_leading_zero_bits mixed_neg",
        .source =
        \\{
        \\a : I64
        \\a = -2
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I64.count_trailing_zero_bits mixed_neg",
        .source =
        \\{
        \\a : I64
        \\a = -2
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U128.count_one_bits zero",
        .source =
        \\{
        \\a : U128
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : U128
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : U128
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U128.count_one_bits all_ones",
        .source =
        \\{
        \\a : U128
        \\a = 340282366920938463463374607431768211455
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits all_ones",
        .source =
        \\{
        \\a : U128
        \\a = 340282366920938463463374607431768211455
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits all_ones",
        .source =
        \\{
        \\a : U128
        \\a = 340282366920938463463374607431768211455
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_one_bits one",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits one",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits one",
        .source =
        \\{
        \\a : U128
        \\a = 1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_one_bits top_bit",
        .source =
        \\{
        \\a : U128
        \\a = 170141183460469231731687303715884105728
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits top_bit",
        .source =
        \\{
        \\a : U128
        \\a = 170141183460469231731687303715884105728
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits top_bit",
        .source =
        \\{
        \\a : U128
        \\a = 170141183460469231731687303715884105728
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "127" },
    },
    .{
        .name = "low_level - U128.count_one_bits low_half_only",
        .source =
        \\{
        \\a : U128
        \\a = 255
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits low_half_only",
        .source =
        \\{
        \\a : U128
        \\a = 255
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "120" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits low_half_only",
        .source =
        \\{
        \\a : U128
        \\a = 255
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - U128.count_one_bits spans_halves",
        .source =
        \\{
        \\a : U128
        \\a = 18446744073709551617
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "low_level - U128.count_leading_zero_bits spans_halves",
        .source =
        \\{
        \\a : U128
        \\a = 18446744073709551617
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "63" },
    },
    .{
        .name = "low_level - U128.count_trailing_zero_bits spans_halves",
        .source =
        \\{
        \\a : U128
        \\a = 18446744073709551617
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I128.count_one_bits zero",
        .source =
        \\{
        \\a : I128
        \\a = 0
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I128.count_leading_zero_bits zero",
        .source =
        \\{
        \\a : I128
        \\a = 0
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - I128.count_trailing_zero_bits zero",
        .source =
        \\{
        \\a : I128
        \\a = 0
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - I128.count_one_bits neg_one",
        .source =
        \\{
        \\a : I128
        \\a = -1
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        .name = "low_level - I128.count_leading_zero_bits neg_one",
        .source =
        \\{
        \\a : I128
        \\a = -1
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I128.count_trailing_zero_bits neg_one",
        .source =
        \\{
        \\a : I128
        \\a = -1
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "low_level - I128.count_one_bits low_half_only",
        .source =
        \\{
        \\a : I128
        \\a = 256
        \\x = a.count_one_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "low_level - I128.count_leading_zero_bits low_half_only",
        .source =
        \\{
        \\a : I128
        \\a = 256
        \\x = a.count_leading_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "119" },
    },
    .{
        .name = "low_level - I128.count_trailing_zero_bits low_half_only",
        .source =
        \\{
        \\a : I128
        \\a = 256
        \\x = a.count_trailing_zero_bits()
        \\x
        \\}
        ,
        .expected = .{ .inspect_str = "8" },
    },
    .{
        // The destination is uniquely owned and full, so the append reserves
        // (moving the allocation) while the source argument still names it.
        .name = "low_level - List.append_sublist with the list as its own source",
        .source =
        \\{
        \\base : List(U8)
        \\base = List.concat([1, 2, 3, 4, 5, 6, 7, 8], [9, 10, 11, 12])
        \\base.append_sublist(base, { start: 0, len: 12 })
        \\}
        ,
        .expected = .{ .inspect_str = "[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12]" },
    },
    .{
        .name = "low_level - Dec.to_attos reads the stored i128",
        .source =
        \\{
        \\x : Dec
        \\x = 1.5
        \\x.to_attos()
        \\}
        ,
        .expected = .{ .inspect_str = "1500000000000000000" },
    },
    .{
        .name = "low_level - Dec.from_attos reinterprets rather than converts",
        .source =
        \\{
        \\Dec.from_attos(1500000000000000000).to_str()
        \\}
        ,
        .expected = .{ .inspect_str = "\"1.5\"" },
    },
    .{
        .name = "low_level - Dec atto roundtrip preserves a negative value",
        .source =
        \\{
        \\x : Dec
        \\x = -0.25
        \\Dec.from_attos(x.to_attos()) == x
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec and I128 meet at both extremes",
        .source =
        \\{
        \\Dec.to_attos(Dec.highest) == I128.highest
        \\    and Dec.to_attos(Dec.lowest) == I128.lowest
        \\    and Dec.from_attos(I128.highest) == Dec.highest
        \\    and Dec.from_attos(I128.lowest) == Dec.lowest
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - one atto is Dec's smallest step",
        .source =
        \\{
        \\Dec.to_attos(0.000000000000000001) == 1
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // Dec's wrapping integer conversions at widths up to 64 bits.
    .{
        .name = "low_level - Dec truncates to every integer width up to 64 bits",
        .source =
        \\{
        \\Dec.to_i8_wrap(42.5) == 42
        \\    and Dec.to_i16_wrap(42.5) == 42
        \\    and Dec.to_i32_wrap(42.5) == 42
        \\    and Dec.to_i64_wrap(42.5) == 42
        \\    and Dec.to_u8_wrap(42.5) == 42
        \\    and Dec.to_u16_wrap(42.5) == 42
        \\    and Dec.to_u32_wrap(42.5) == 42
        \\    and Dec.to_u64_wrap(42.5) == 42
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec truncation wraps at narrow widths",
        .source =
        \\{
        \\Dec.to_i8_wrap(200.0) == -56
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec truncation keeps the sign",
        .source =
        \\{
        \\Dec.to_i32_wrap(-42.5) == -42 and Dec.to_i64_wrap(-42.5) == -42
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // Dec's wrapping conversions to the 128-bit widths, including an integer
    // part past the I64 range.
    .{
        .name = "low_level - Dec truncates to an I128 past the I64 range",
        .source =
        \\{
        \\big : Dec
        \\big = 170141183460469231731.0
        \\Dec.to_i128(big) == 170141183460469231731
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec truncates to the 128-bit widths",
        .source =
        \\{
        \\Dec.to_i128(42.5) == 42
        \\    and Dec.to_i128(-42.5) == -42
        \\    and Dec.to_u128_wrap(42.5) == 42
        \\    and Dec.to_u128_wrap(-42.5) == 340282366920938463463374607431768211414
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // Every width wraps from the 128-bit quotient, so a Dec whose integer part
    // is past the I64 range still converts.
    .{
        .name = "low_level - Dec wraps to a U64 from past the I64 range",
        .source =
        \\{
        \\big : Dec
        \\big = 12345678901234567890.0
        \\Dec.to_u64_wrap(big) == 12345678901234567890
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec wraps to every width up to 64 bits from past the I64 range",
        .source =
        \\{
        \\big : Dec
        \\big = 12345678901234567890.0
        \\Dec.to_i8_wrap(big) == -46
        \\    and Dec.to_u8_wrap(big) == 210
        \\    and Dec.to_i16_wrap(big) == 2770
        \\    and Dec.to_u16_wrap(big) == 2770
        \\    and Dec.to_i32_wrap(big) == -350287150
        \\    and Dec.to_u32_wrap(big) == 3944680146
        \\    and Dec.to_i64_wrap(big) == -6101065172474983726
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // A negative Dec converted to an unsigned width, where the result's high bits
    // come from the sign.
    .{
        .name = "low_level - Dec wraps a negative value to every unsigned width",
        .source =
        \\{
        \\Dec.to_u8_wrap(-42.5) == 214
        \\    and Dec.to_u16_wrap(-42.5) == 65494
        \\    and Dec.to_u32_wrap(-42.5) == 4294967254
        \\    and Dec.to_u64_wrap(-42.5) == 18446744073709551574
        \\    and Dec.to_i8_wrap(-42.5) == -42
        \\    and Dec.to_i16_wrap(-42.5) == -42
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec wraps to every width from past the I64 range, negative",
        .source =
        \\{
        \\big : Dec
        \\big = -12345678901234567890.0
        \\Dec.to_i8_wrap(big) == 46
        \\    and Dec.to_u8_wrap(big) == 46
        \\    and Dec.to_i16_wrap(big) == -2770
        \\    and Dec.to_u16_wrap(big) == 62766
        \\    and Dec.to_i32_wrap(big) == 350287150
        \\    and Dec.to_u32_wrap(big) == 350287150
        \\    and Dec.to_i64_wrap(big) == 6101065172474983726
        \\    and Dec.to_i128(big) == -12345678901234567890
        \\    and Dec.to_u128_wrap(big) == 340282366920938463451028928530533643566
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "low_level - Dec wraps its lowest value to the widest widths",
        .source =
        \\{
        \\Dec.to_i64_wrap(Dec.lowest) == -4120486797083267187
        \\    and Dec.to_u64_wrap(Dec.lowest) == 14326257276626284429
        \\    and Dec.to_i128(Dec.lowest) == -170141183460469231731
        \\    and Dec.to_u128_wrap(Dec.lowest) == 340282366920938463293233423971298979725
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    // Conversions between the float widths, and from the integer widths into
    // them. These share the coercion path with the integer-to-integer conversions.
    .{
        .name = "low_level - F32.to_f64 widens to the exact same value",
        .source = "F64.to_bits(F32.to_f64(F32.from_bits(1036831949)))",
        .expected = .{ .inspect_str = "4591870180174331904" },
    },
    .{
        .name = "low_level - F64.to_f32_wrap narrows, and overflows to infinity",
        .source =
        \\{
        \\F32.to_bits(F64.to_f32_wrap(F64.from_bits(4591870180066957722))) == 1036831949
        \\    and F32.to_bits(F64.to_f32_wrap(F64.from_bits(9094988921128908188))) == 2139095040
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
    .{
        // The prefetched list is the list it was given, at an index inside
        // it or far past its end.
        .name = "low_level - prefetched returns its list unchanged",
        .source =
        \\{
        \\x = List.prefetched([1.U8, 2, 3], 1)
        \\y = List.prefetched(x, 1000000)
        \\(List.len(y), List.get(y, 1), y == [1, 2, 3])
        \\}
        ,
        .expected = .{ .inspect_str = "(3, Ok(2), True)" },
    },
    .{
        .name = "low_level - U64.to_f64 reads the source as unsigned",
        .source = "F64.to_bits(U64.to_f64(18446744073709551615))",
        .expected = .{ .inspect_str = "4895412794951729152" },
    },
    .{
        .name = "low_level - integers convert to floats at the 16- and 32-bit widths",
        .source =
        \\{
        \\F64.to_bits(U32.to_f64(4294967295)) == 4751297606873776128
        \\    and F64.to_bits(I32.to_f64(-2147483648)) == 13970166044103278592
        \\    and F32.to_bits(U16.to_f32(65535)) == 1199570688
        \\    and F64.to_bits(I16.to_f64(-32768)) == 13898108450065350656
        \\}
        ,
        .expected = .{ .inspect_str = "True" },
    },
};

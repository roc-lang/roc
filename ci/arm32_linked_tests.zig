//! Run small Roc programs that the arm32 dev backend compiled, under qemu.
//!
//! Each case is a Roc expression. The tool checks it and lowers it for a
//! 4-byte word with the eval helpers, once with each specialization strategy
//! (lambda-set specialization, and Boxy, which `roc build --opt=dev` uses),
//! inspect-wrapped so its main procedure returns a `Str`. It compiles that to
//! an arm32 object through `ObjectFileCompiler` for `arm32musl`, links the
//! object with a C host, the arm32 builtins object and the arm32 Boxy runtime
//! object (the `roc_desc_*` entry points a Boxy program calls) through
//! `zig cc -target arm-linux-musleabihf`, runs the executable under
//! `qemu-arm-static -cpu cortex-a9`, on the arm32 CPU floor, and compares
//! what it prints with the case's expected text.
//!
//! Never a module: compile-time evaluation computes a module's constant
//! `main` on the host, so its arm32 object would only print a stored value.
//! An expression's procedures are compiled for arm32 and run there.
//!
//! Roc source cannot name `u128_mul_high`, the high 128 bits of a 256-bit
//! product, so the multiply-high cases are LIR procedures built by hand, as
//! the backend receives them: two U128 literals, their multiply-high, and its
//! `Str`. Their expected text is the product's high half, worked out on the
//! host in 256 bits.
//!
//! The crash cases link a C++ host instead, through `zig c++`. Its
//! `roc_crashed` throws an exception that its `main` catches, so the case's
//! unwind tables (src/backend/dev/object/arm_exidx.zig) take LLVM's unwinder
//! out of every Roc frame in between, with `main`'s registers as they were.
//!
//! It also runs the executable the arm32 link smoke tool linked
//! (ci/arm32_link_smoke.zig), whatever the filter, and compares what it
//! prints with the smoke's `expected_stdout`.
//!
//! The cases cover what a 4-byte word changes: list and string fields,
//! lengths and copies, small and big strings, three-word arguments and
//! results, heap pointers, integer arithmetic, compares and conversions at
//! each width, 64-bit and 128-bit values, SIMD vectors, switches on wide
//! conditions, tail calls, and closures that capture values, which Boxy may
//! build in the frame of the procedure that packs them. One case pins F32
//! arithmetic on subnormal values, which arm32 hardware must not flush to
//! zero.
//!
//!     zig build run-check-arm32-linked
//!
//! With `--keep` it links every executable and runs none, so they can run on
//! arm32 hardware. It leaves each executable in the work directory with its
//! expected text in `<executable>.stdout`, lists them in `cases.txt`, one
//! `<executable> <label>` line each, and writes `run.sh`, a POSIX shell
//! script that runs each one and compares what it prints with that file. A
//! program passes when it exits 0 and prints exactly its expected text.
//! `zig build build-arm32-linked` installs that directory to
//! `zig-out/arm32-linked`, and on the arm32 machine
//!
//!     sh run.sh [command to run each executable under]
//!
//! runs them, for example under `timeout 600`.
//!
//! Usage: arm32-linked-tests <zig executable> <arm32 builtins object> <arm32 Boxy runtime object> <arm32 link smoke executable> <work directory> [--keep] [filter]

const std = @import("std");
const Allocator = std.mem.Allocator;
const Io = std.Io;
const eval = @import("eval");
const backend = @import("backend");
const base = @import("base");
const layout = @import("layout");
const lir = @import("lir");

const link_smoke = @import("arm32_link_smoke");

const usage = "usage: arm32-linked-tests <zig executable> <arm32 builtins object> <arm32 Boxy runtime object> <arm32 link smoke executable> <work directory> [--keep] [filter]";

const Case = struct {
    name: []const u8,
    source: []const u8,
    /// What `Str.inspect` of the result prints.
    expected: []const u8,
    /// An operation the lowered program must hold, so the case runs the
    /// code it is there for instead of a value the compiler worked out.
    lowers_to: ?base.LowLevel = null,
};

const cases = [_]Case{
    // Integers at each width: arithmetic wraps at the width, and compares
    // and conversions read only its bytes.
    .{ .name = "an integer literal", .source = "42.I64", .expected = "42" },
    .{ .name = "U8 arithmetic wraps", .source = "(250.U8).plus_wrap(10)", .expected = "4" },
    .{ .name = "I8 arithmetic wraps", .source = "(127.I8).plus_wrap(1)", .expected = "-128" },
    .{ .name = "U16 and I16 arithmetic", .source = "((65535.U16).plus_wrap(2), (-32768.I16).minus_wrap(1))", .expected = "(1, 32767)" },
    .{ .name = "I32 compares by sign", .source = "(-1.I32 < 1.I32, 4_000_000_000.U32 > 1.U32)", .expected = "(True, True)" },
    // 64-bit values take two words.
    .{ .name = "U64 arithmetic carries between words", .source = "4_294_967_295.U64 + 1", .expected = "4294967296" },
    .{ .name = "U64 multiply and divide", .source = "(123_456_789.U64 * 1_000_000_007, 10_000_000_000.U64 // 3, 10_000_000_000.U64 % 7)", .expected = "(123456789864197523, 3333333333, 4)" },
    .{ .name = "I64 negative values", .source = "(-5_000_000_000.I64 * 3, -7.I64 // 2)", .expected = "(-15000000000, -3)" },
    .{ .name = "U64 compares the high words", .source = "(4_294_967_296.U64 > 4_294_967_295.U64, 8_589_934_592.U64 == 8_589_934_592.U64)", .expected = "(True, True)" },
    .{ .name = "64-bit conversions", .source = "((5_000_000_001.U64).to_u32_wrap(), (-1.I32).to_i64(), (4_000_000_000.U32).to_u64())", .expected = "(705032705, -1, 4000000000)" },
    // 128-bit values and Dec take four words.
    .{ .name = "U128 arithmetic", .source = "18_446_744_073_709_551_615.U128 * 3 + 1", .expected = "55340232221128654846" },
    .{ .name = "I128 negative values", .source = "-170_141_183_460_469_231_731_687_303_715_884_105_727.I128 + 5", .expected = "-170141183460469231731687303715884105722" },
    .{ .name = "Dec arithmetic", .source = "1.5.Dec * 4 - 0.25", .expected = "5.75" },
    .{ .name = "F64 and F32 arithmetic", .source = "(1.5.F64 * 2.5, 0.5.F32 + 0.25)", .expected = "(3.75, 0.75)" },
    // F32 arithmetic on subnormal values gives its IEEE result, as bits.
    // The CPU floor's scalar VFP keeps subnormals, where its NEON would
    // flush them to zero.
    .{
        .name = "F32 subnormals keep their IEEE results",
        .source =
        \\{
        \\    f = |bits| F32.from_bits(bits)
        \\    b = |x| F32.to_bits(x)
        \\    tiny = f(0x0000_0001)
        \\    (
        \\        (b(tiny + tiny), b(f(0x0080_0000) - tiny), b(f(0x0080_0001) - f(0x0080_0000)), b(0.0 - tiny)),
        \\        (b(f(0x0D80_0000) * f(0x3080_0000)), b(f(0x0000_0003) * 0.5), b(tiny * 16_777_216.0)),
        \\        (b(1.0 / f(0x7F00_0000)), b(f(0x007F_FFFF) / 3.0), b(F32.sqrt(f(0x0000_0002)))),
        \\        (F64.to_bits(F32.to_f64(f(0x007F_FFFF))), b(F64.to_f32_wrap(F64.from_bits(0x36A8_0000_0000_0000))), b(F64.to_f32_wrap(F64.from_bits(0x3734_0000_0000_0000)))),
        \\        tiny > 0.0,
        \\    )
        \\}
        ,
        .expected = "((2, 8388607, 1, 2147483649), (524288, 2, 16777216), (4194304, 2796202, 444596224), (4039728864677593088, 2, 640), True)",
        .lowers_to = .num_sqrt,
    },
    // A switch on a condition wider than the word compares both words.
    .{
        .name = "a switch on a U64 compares both words",
        .source =
        \\{
        \\    pick = |n| match n {
        \\        5_000_000_000.U64 => "big"
        \\        705_032_704 => "low word only"
        \\        _ => "other"
        \\    }
        \\    (pick(5_000_000_000), pick(705_032_704), pick(5))
        \\}
        ,
        .expected = "(\"big\", \"low word only\", \"other\")",
    },
    // Wrapping 128-bit multiplies at the boundaries.
    .{
        .name = "U128 times_wrap at the boundaries",
        .source =
        \\{
        \\    m = |a, b| U128.times_wrap(a, b)
        \\    (m(0.U128, 340_282_366_920_938_463_463_374_607_431_768_211_455), m(340_282_366_920_938_463_463_374_607_431_768_211_455, 340_282_366_920_938_463_463_374_607_431_768_211_455), m(18_446_744_073_709_551_617, 18_446_744_073_709_551_615), m(340_282_366_920_938_463_463_374_607_431_768_211_455, 2))
        \\}
        ,
        .expected = "(0, 1, 340282366920938463463374607431768211455, 340282366920938463463374607431768211454)",
    },
    .{
        .name = "I128 times_wrap at the boundaries",
        .source =
        \\{
        \\    m = |a, b| I128.times_wrap(a, b)
        \\    (m(-170_141_183_460_469_231_731_687_303_715_884_105_728.I128, -1), m(170_141_183_460_469_231_731_687_303_715_884_105_727, 170_141_183_460_469_231_731_687_303_715_884_105_727), m(-3, 170_141_183_460_469_231_731_687_303_715_884_105_727), m(-170_141_183_460_469_231_731_687_303_715_884_105_728, -170_141_183_460_469_231_731_687_303_715_884_105_728))
        \\}
        ,
        .expected = "(-170141183460469231731687303715884105728, 1, -170141183460469231731687303715884105725, 0)",
    },
    // 128-bit shifts take their count modulo 128 and move whole words for
    // its bits 6 and 5.
    .{
        .name = "128-bit shifts at each word boundary",
        .source =
        \\{
        \\    v = -0x0123456789abcdeffedcba9876543211.I128
        \\    u = v.to_u128_wrap()
        \\    counts = [0.U8, 1, 31, 32, 33, 63, 64, 65, 95, 96, 127, 128, 129, 255]
        \\    (List.map(counts, |n| v.shl_wrap(n)), List.map(counts, |n| v.shr_wrap(n)), List.map(counts, |n| v.shr_zf_wrap(n)), List.map(counts, |n| u.shl_wrap(n)), List.map(counts, |n| u.shr_wrap(n)))
        \\}
        ,
        .expected = "([-1512366075204170947332355369683137041, -3024732150408341894664710739366274082, 78643035913609953250963228691020120064, 157286071827219906501926457382040240128, -25710223266498650459521692667687731200, 756183037602085464483798412595036160, 1512366075204170928967596825190072320, 3024732150408341857935193650380144640, -78643035953047971924730365628773302272, -157286071906095943849460731257546604544, -170141183460469231731687303715884105728, -1512366075204170947332355369683137041, -3024732150408341894664710739366274082, -170141183460469231731687303715884105728], [-1512366075204170947332355369683137041, -756183037602085473666177684841568521, -704250333460127444626928945, -352125166730063722313464473, -176062583365031861156732237, -163971058432973792, -81985529216486896, -40992764608243448, -38177488, -19088744, -1, -1512366075204170947332355369683137041, -756183037602085473666177684841568521, -1], [-1512366075204170947332355369683137041, 169385000422867146258021126031042537207, 157752074695068547742460971727, 78876037347534273871230485863, 39438018673767136935615242931, 36729517088986129440, 18364758544493064720, 9182379272246532360, 8551757104, 4275878552, 1, -1512366075204170947332355369683137041, 169385000422867146258021126031042537207, 1], [338770000845734292516042252062085074415, 337257634770530121568709896692401937374, 78643035913609953250963228691020120064, 157286071827219906501926457382040240128, 314572143654439813003852914764080480256, 756183037602085464483798412595036160, 1512366075204170928967596825190072320, 3024732150408341857935193650380144640, 261639330967890491538644241802994909184, 182996295014842519613913876174221606912, 170141183460469231731687303715884105728, 338770000845734292516042252062085074415, 337257634770530121568709896692401937374, 170141183460469231731687303715884105728], [338770000845734292516042252062085074415, 169385000422867146258021126031042537207, 157752074695068547742460971727, 78876037347534273871230485863, 39438018673767136935615242931, 36729517088986129440, 18364758544493064720, 9182379272246532360, 8551757104, 4275878552, 1, 338770000845734292516042252062085074415, 169385000422867146258021126031042537207, 1])",
        .lowers_to = .num_shift_left_by,
    },
    // test/echo/issue_13120_wide_shifts.roc: every U8 amount, folded into
    // the checksums every backend prints.
    .{
        .name = "128-bit shifts by every U8 amount",
        .source =
        \\{
        \\    values = [0x0123456789abcdeffedcba9876543210.I128, -0x0123456789abcdeffedcba9876543211.I128, 1.I128, -1.I128]
        \\    var $shl = 0.I128
        \\    var $shr = 0.I128
        \\    var $shr_zf = 0.I128
        \\    var $u_shl = 0.U128
        \\    var $u_shr = 0.U128
        \\    for v in values {
        \\        u = v.to_u128_wrap()
        \\        for a in (0.U64).until(256) {
        \\            n = a.to_u8_wrap()
        \\            $shl = $shl.times_wrap(31).plus_wrap(v.shl_wrap(n))
        \\            $shr = $shr.times_wrap(31).plus_wrap(v.shr_wrap(n))
        \\            $shr_zf = $shr_zf.times_wrap(31).plus_wrap(v.shr_zf_wrap(n))
        \\            $u_shl = $u_shl.times_wrap(31).plus_wrap(u.shl_wrap(n))
        \\            $u_shr = $u_shr.times_wrap(31).plus_wrap(u.shr_wrap(n))
        \\        }
        \\    }
        \\    ($shl, $shr, $shr_zf, $u_shl, $u_shr)
        \\}
        ,
        .expected = "(-15080426235398308318112750724040316010, -73335779179178426420694955883914311746, 167050049959276225157369503892918882070, 325201940685540155145261856707727895446, 167050049959276225157369503892918882070)",
        .lowers_to = .num_shift_right_zf_by,
    },
    // test/echo/issue_13120_constant_division.roc: a 128-bit division by a
    // constant and a Dec multiplication by a literal become a multiply-high
    // and shifts.
    .{
        .name = "128-bit division by constants and Dec multiplication by literals",
        .source =
        \\{
        \\    var $x = 1311768467463790320.I128
        \\    var $i128_div = 0.I128
        \\    var $i128_rem = 0.I128
        \\    var $i128_mod = 0.I128
        \\    var $u128_div = 0.U128
        \\    var $u128_rem = 0.U128
        \\    var $dec = 0.I128
        \\    for i in (0.U64).until(400) {
        \\        $x = $x.times_wrap(6364136223846793005).plus_wrap(1442695040888963407).times_wrap(-2862933555777941757)
        \\        s = $x.shr_wrap((i % 127).to_u8_wrap())
        \\        u = $x.to_u128_wrap().shr_zf_wrap((i % 128).to_u8_wrap())
        \\        $i128_div = $i128_div.plus_wrap(s // 100).plus_wrap(s // 7).plus_wrap(s // -3).plus_wrap(s // 1_000_000_000_000_000_000).plus_wrap(s // -64).plus_wrap(s // 12345678901234567890123).plus_wrap(s // 170141183460469231731687303715884105727).plus_wrap(s // -170141183460469231731687303715884105728).plus_wrap(s // 1)
        \\        $i128_rem = $i128_rem.plus_wrap(s % 100).plus_wrap(s % 7).plus_wrap(s % -3).plus_wrap(s % 1_000_000_000_000_000_000).plus_wrap(s % -64).plus_wrap(s % 12345678901234567890123)
        \\        $i128_mod = $i128_mod.plus_wrap(s.mod_by(100)).plus_wrap(s.mod_by(-7)).plus_wrap(s.mod_by(1_000_000_000_000_000_000)).plus_wrap(s.mod_by(-64)).plus_wrap(s.mod_by(-12345678901234567890123))
        \\        $u128_div = $u128_div.plus_wrap(u // 100).plus_wrap(u // 3).plus_wrap(u // 10_000_000_000_000_000_000).plus_wrap(u // 170141183460469231731687303715884105729).plus_wrap(u // 340282366920938463463374607431768211455).plus_wrap(u // 4096).plus_wrap(u // 1)
        \\        $u128_rem = $u128_rem.plus_wrap(u % 100).plus_wrap(u % 3).plus_wrap(u % 10_000_000_000_000_000_000).plus_wrap(u % 170141183460469231731687303715884105729).plus_wrap(u.mod_by(340282366920938463463374607431768211455))
        \\        wide = Dec.from_attos($x.shr_wrap((1 + i % 126).to_u8_wrap()))
        \\        narrow = Dec.from_attos($x.shr_wrap((2 + i % 125).to_u8_wrap()))
        \\        small = Dec.from_attos($x.shr_wrap((18 + i % 109).to_u8_wrap()))
        \\        $dec = $dec.plus_wrap((wide * 1.08).to_attos()).plus_wrap((1.08 * wide).to_attos()).plus_wrap((wide * 0.5).to_attos()).plus_wrap((narrow * 3.0).to_attos()).plus_wrap((narrow * -2.5).to_attos()).plus_wrap((small * 0.000001).to_attos()).plus_wrap((small * 123456.789).to_attos())
        \\    }
        \\    ($i128_div, $i128_rem, $i128_mod, $u128_div, $u128_rem, $dec)
        \\}
        ,
        .expected = "(8560023612464098840356332485011982093, -47563564989796574423723, -2467113629631771880881254, 306601077135995524505870214127947545914, 100545767844800574170399395428677235505, -46929946535769473459149627193122369783)",
        .lowers_to = .u128_mul_high,
    },
    // test/echo/issue_13120_dec_literal_bounds.roc: a Dec multiplication by a
    // literal, at the largest operand the scaled product handles and just
    // past it, where the general multiplication takes over.
    .{
        .name = "Dec multiplication by literals at the scaled product's bounds",
        .source =
        \\{
        \\    var $p108 = []
        \\    var $m25 = []
        \\    var $micro = []
        \\    var $p3 = []
        \\    var $big = []
        \\    for a in [3150762656675356143179394513257113069.I128, -3150762656675356143179394513257113069, 3150762656675356143179394513257113070, -3150762656675356143179394513257113070] {
        \\        $p108 = $p108.append((Dec.from_attos(a) * 1.08).to_attos())
        \\    }
        \\    for a in [13611294676837538538534984297270728458.I128, -13611294676837538538534984297270728458, 13611294676837538538534984297270728459, -13611294676837538538534984297270728459] {
        \\        $m25 = $m25.append((Dec.from_attos(a) * -2.5).to_attos())
        \\    }
        \\    for a in [170141183460469231731687303715884105727.I128, -170141183460469231731687303715884105728, 999999, -999999, 1000000] {
        \\        $micro = $micro.append((Dec.from_attos(a) * 0.000001).to_attos())
        \\    }
        \\    for a in [56713727820156410577229101238628035242.I128, -56713727820156410577229101238628035242] {
        \\        $p3 = $p3.append((Dec.from_attos(a) * 3.0).to_attos())
        \\    }
        \\    for a in [2756287197141815048043851257396.I128, -2756287197141815048043851257396, 2756287197141815048043851257397, -2756287197141815048043851257397] {
        \\        $big = $big.append((Dec.from_attos(a) * 123456.789).to_attos())
        \\    }
        \\    ($p108, $m25, $micro, $p3, $big)
        \\}
        ,
        .expected = "([3402823669209384634633746074317682114, -3402823669209384634633746074317682114, 3402823669209384634633746074317682115, -3402823669209384634633746074317682115], [-34028236692093846346337460743176821145, 34028236692093846346337460743176821145, -34028236692093846346337460743176821147, 34028236692093846346337460743176821147], [170141183460469231731687303715884, -170141183460469231731687303715884, 0, 0, 1], [170141183460469231731687303715884105726, -170141183460469231731687303715884105726], [340282366920938463463374607431722661, -340282366920938463463374607431722661, 340282366920938463463374607431846118, -340282366920938463463374607431846118])",
        .lowers_to = .u128_mul_high,
    },
    // A checked negate or abs reads every word of an I128.
    .{
        .name = "I128 negate and abs next to the lowest value",
        .source = "((-170_141_183_460_469_231_731_687_303_715_884_105_727.I128).negate(), (170_141_183_460_469_231_731_687_303_715_884_105_727.I128).negate(), (-170_141_183_460_469_231_713_240_559_642_174_554_112.I128).negate(), (-170_141_183_460_469_231_731_687_303_715_884_105_727.I128).abs(), (-79_228_162_514_264_337_593_543_950_336.I128).abs(), 0.I128.negate())",
        .expected = "(170141183460469231731687303715884105727, -170141183460469231731687303715884105727, 170141183460469231713240559642174554112, 170141183460469231731687303715884105727, 79228162514264337593543950336, 0)",
    },
    // Narrow integers widened to 128 bits, and printed.
    .{
        .name = "narrow integers to I128 at the boundaries",
        .source = "((-128.I8).to_i128(), (255.U8).to_i128(), (-32768.I16).to_i128(), (65535.U16).to_i128(), (-2_147_483_648.I32).to_i128(), (4_294_967_295.U32).to_i128(), 0.I32.to_i128(), (-1.I32).to_i128())",
        .expected = "(-128, 255, -32768, 65535, -2147483648, 4294967295, 0, -1)",
    },
    .{
        .name = "narrow integers to Str at the boundaries",
        .source = "(List.map([-128.I8, 127], |x| x.to_str()), List.map([0.U8, 255], |x| x.to_str()), List.map([-32768.I16, 32767], |x| x.to_str()), List.map([0.U16, 65535], |x| x.to_str()), List.map([-2_147_483_648.I32, 2_147_483_647, 0], |x| x.to_str()), List.map([0.U32, 4_294_967_295], |x| x.to_str()))",
        .expected = "([\"-128\", \"127\"], [\"0\", \"255\"], [\"-32768\", \"32767\"], [\"0\", \"65535\"], [\"-2147483648\", \"2147483647\", \"0\"], [\"0\", \"4294967295\"])",
    },
    // interleave_hi takes the high lanes of both vectors, in turn.
    .{
        .name = "interleave_hi with distinct lanes",
        .source = "(U8x16.interleave_hi(U8x16.from_u128_bits(0x0f0e0d0c0b0a09080706050403020100), U8x16.from_u128_bits(0x737271706f6e6d6c6b6a696867666564)).to_list(), U16x8.interleave_hi(U16x8.from_u128_bits(0x0007_0006_0005_0004_0003_0002_0001_0000), U16x8.from_u128_bits(0x03ef_03ee_03ed_03ec_03eb_03ea_03e9_03e8)).to_list(), U32x4.interleave_hi(U32x4.from_u128_bits(0x00000003_00000002_00000001_00000000), U32x4.from_u128_bits(0xee6b2803_ee6b2802_ee6b2801_ee6b2800)).to_list())",
        .expected = "([8, 108, 9, 109, 10, 110, 11, 111, 12, 112, 13, 113, 14, 114, 15, 115], [4, 1004, 5, 1005, 6, 1006, 7, 1007], [2, 4000000002, 3, 4000000003])",
    },
    // A string pattern on the longest small string and the shortest heap one.
    .{
        .name = "string patterns at the small-string boundary",
        .source =
        \\{
        \\    pick = |s| match s {
        \\        "ab${x}yz" => x
        \\        _ => "miss"
        \\    }
        \\    (pick("ab1234567yz"), pick("ab12345678yz"), pick("ab"))
        \\}
        ,
        .expected = "(\"1234567\", \"12345678\", \"miss\")",
    },
    // A capture of a capture, taken by a helper from a heap string built at
    // run time, outlives that string, and another heap string is built in
    // its place.
    .{
        .name = "a string pattern capture outlives its heap source",
        .source =
        \\{
        \\    left = |s| match s {
        \\        "foo${bar}baz${_qux}etc" => bar
        \\        _ => "miss"
        \\    }
        \\    inner_left = |s| match s {
        \\        "ABCDEFGH${inner}>" => left(inner)
        \\        _ => "miss"
        \\    }
        \\    tail = "right-etc>"
        \\    kept = inner_left(Str.concat("ABCDEFGHfoo-a-much-longer-inner-left-part-baz-", tail))
        \\    other = Str.concat("ZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZ", tail)
        \\    (kept, other)
        \\}
        ,
        .expected = "(\"-a-much-longer-inner-left-part-\", \"ZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZright-etc>\")",
        .lowers_to = .str_concat,
    },
    // Strings: small ones fit three words, bigger ones live on the heap.
    .{ .name = "a small string", .source = "\"hi\"", .expected = "\"hi\"" },
    .{ .name = "the longest small string", .source = "\"elevenchars\"", .expected = "\"elevenchars\"" },
    .{ .name = "a heap string", .source = "\"a string longer than three words\"", .expected = "\"a string longer than three words\"" },
    .{ .name = "Str.concat splits its arguments over registers and the stack", .source = "Str.concat(\"Hello, \", Str.repeat(\"world\", 3))", .expected = "\"Hello, worldworldworld\"" },
    .{ .name = "a string's byte count", .source = "Str.count_utf8_bytes(\"naïve café\")", .expected = "12" },
    // Lists: three words, with the length and capacity a word each.
    .{ .name = "a list length", .source = "List.len([1, 2, 3])", .expected = "3" },
    .{ .name = "a list grows on the heap", .source = "List.append(List.append([1.U8, 2], 3), 4)", .expected = "[1, 2, 3, 4]" },
    .{ .name = "a list of U64s", .source = "List.map([1.U64, 4_294_967_296, 3], |x| x * 2)", .expected = "[2, 8589934592, 6]" },
    .{ .name = "a list of strings", .source = "List.map([\"x\", Str.repeat(\"y\", 20)], |s| Str.concat(s, \"!\"))", .expected = "[\"x!\", \"yyyyyyyyyyyyyyyyyyyy!\"]" },
    // The host gives a block of 64 KiB or more a guard page right after
    // it, so growing a list past that faults if roc_realloc copies the new
    // length instead of only the old block's bytes.
    .{
        .name = "a list grows past 128 KiB",
        .source =
        \\{
        \\    grow = |list, n| if n == 0 list else grow(List.append(list, n), n - 1)
        \\    List.len(grow([], 100_000.U64))
        \\}
        ,
        .expected = "100000",
    },
    .{ .name = "List.get", .source = "(List.get([10.U32, 20, 30], 1), List.get([10.U32], 5))", .expected = "(Ok(20), Err(OutOfBounds))" },
    // keep_oks cuts a unique list's length with a U64 count.
    .{ .name = "List.keep_oks cuts a unique list's length", .source = "List.keep_oks([1.U64, 2, 3, 4, 5, 6, 7], |x| if x % 2 == 1 Ok(x) else Err({}))", .expected = "[1, 3, 5, 7]", .lowers_to = .list_set_len_unsafe },
    // Records, tags, boxes and closures.
    .{ .name = "a record of mixed widths", .source = "{ a: 1.U8, b: 5_000_000_000.U64, c: \"s\" }", .expected = "{ a: 1, b: 5000000000, c: \"s\" }" },
    // A closure that captures a value: under Boxy, a callable that never
    // outlives its call is built in the frame of the procedure that packs
    // it, and its refcount word holds the 4-byte frame marker.
    .{ .name = "a closure captures a U64", .source = "{ n = 5_000_000_000.U64\n List.map([1.U64, 2], |x| x + n) }", .expected = "[5000000001, 5000000002]" },
    .{ .name = "a closure captures a string", .source = "{ suffix = Str.repeat(\"!\", 13)\n List.map([\"a\", \"b\"], |s| Str.concat(s, suffix)) }", .expected = "[\"a!!!!!!!!!!!!!\", \"b!!!!!!!!!!!!!\"]" },
    .{ .name = "a box", .source = "Box.unbox(Box.box(5_000_000_000.U64))", .expected = "5000000000" },
    .{
        .name = "a closure capturing a string and a U64",
        .source =
        \\{
        \\    label = Str.repeat("ab", 10)
        \\    big = 5_000_000_000.U64
        \\    f = |n| (Str.count_utf8_bytes(label) + n, big + n)
        \\    f(2)
        \\}
        ,
        .expected = "(22, 5000000002)",
    },
    // SIMD vectors: a 16-byte vector argument is passed by pointer (the
    // result pointer leaves too few registers) and returned through a result
    // pointer, and a 64-bit lane is a value of two words.
    .{
        .name = "a procedure takes and returns a vector",
        .source =
        \\{
        \\    add_each = |v, n| v.plus_wrap(U8x16.splat(n))
        \\    add_each(U8x16.from_u128_bits(0x0f0e0d0c0b0a09080706050403020100), 250.U8).to_list()
        \\}
        ,
        .expected = "[250, 251, 252, 253, 254, 255, 0, 1, 2, 3, 4, 5, 6, 7, 8, 9]",
    },
    .{
        .name = "a vector of 64-bit lanes",
        .source =
        \\{
        \\    widened_sum = |v| U32x4.to_u64x2_lo(v).plus_wrap(U32x4.to_u64x2_hi(v)).get_lane(1)
        \\    widened_sum(U32x4.from_u128_bits(23_768_448_754_279_301_313_689_798_362_509_551_616))
        \\}
        ,
        .expected = "4300000000",
    },
    // Tail calls replace the caller's frame, so deep recursion runs in
    // constant stack.
    .{
        .name = "tail calls run in constant stack",
        .source =
        \\{
        \\    count_down = |n, acc| if n == 0 acc else count_down(n - 1, acc + n)
        \\    count_down(1_000_000.U64, 0)
        \\}
        ,
        .expected = "500000500000",
    },
};

/// Programs that crash, so `expected` is what the C++ host prints once it has
/// caught the exception its `roc_crashed` throws. Most recurse until a
/// subtraction overflows, which calls `roc_crashed` from the program's own
/// code; they differ in the frames the exception crosses. `crash "text"`
/// calls it through the builtins, whose frames the exception crosses too.
const crash_cases = [_]Case{
    .{
        .name = "an exception crosses a chain of calls",
        .source =
        \\{
        \\    count = |n| 1.U32 + count(n - 1.U32)
        \\    count(20)
        \\}
        ,
        .expected = "caught Integer subtraction overflowed, registers kept",
    },
    .{
        .name = "an exception crosses frames that save many registers",
        .source =
        \\{
        \\    mix = |a, b, c, d, n| a * b // c + mix(b, c, d, a, n - 1.U64) * d
        \\    mix(1.U64, 2, 3, 4, 10)
        \\}
        ,
        .expected = "caught Integer subtraction overflowed, registers kept",
    },
    .{
        .name = "an exception crosses a frame of more than a page",
        .source =
        \\{
        \\    r = { a: 1.U128, b: 2.U128, c: 3.U128, d: 4.U128, e: 5.U128, f: 6.U128, g: 7.U128, h: 8.U128 }
        \\    s = { a: r, b: r, c: r, d: r, e: r, f: r, g: r, h: r }
        \\    wide = |n, t| {
        \\        below = wide(n - 1.U128, { a: t.b, b: t.c, c: t.d, d: t.e, e: t.f, f: t.g, g: t.h, h: { ..t.a, a: n } })
        \\        { ..below, b: t.a, c: { ..below.c, d: n } }
        \\    }
        \\    wide(3, s).h.a
        \\}
        ,
        .expected = "caught Integer subtraction overflowed, registers kept",
    },
    .{
        .name = "an exception crosses the builtins from crash",
        .source =
        \\{
        \\    count = |n| if n == 0.U32 { crash "bottom" } else { 1.U32 + count(n - 1) }
        \\    count(3)
        \\}
        ,
        .expected = "caught bottom, registers kept",
    },
};

/// How long an executable may run under qemu. An unwinder that loops never
/// returns, so a case past this fails instead of stopping the run.
const run_timeout_seconds = 120;

/// Operand pairs for `u128_mul_high`: the extremes, where every UMAAL in the
/// product is at its 64-bit limit or adds nothing, single words, and mixed
/// values.
const mul_high_cases = [_][2]u128{
    .{ std.math.maxInt(u128), std.math.maxInt(u128) },
    .{ 1 << 127, 1 << 127 },
    .{ 1 << 127, std.math.maxInt(u128) },
    .{ std.math.maxInt(u127), std.math.maxInt(u128) },
    .{ 0, std.math.maxInt(u128) },
    .{ 1, std.math.maxInt(u128) },
    .{ 1, 1 },
    .{ 0xFFFF_FFFF, std.math.maxInt(u128) },
    .{ 0xFFFF_FFFF << 96, 0xFFFF_FFFF << 96 },
    .{ 1 << 32, 1 << 96 },
    .{ 0x0123_4567_89AB_CDEF_FEDC_BA98_7654_3210, 0xDEAD_BEEF_0000_0001_FFFF_FFFF_8000_0000 },
    .{ 0xFFFF_FFFF_0000_0000_FFFF_FFFF_0000_0000, 0x0000_0000_FFFF_FFFF_0000_0000_FFFF_FFFF },
    .{ 0x8000_0000_8000_0000_8000_0000_8000_0001, 0x7FFF_FFFF_7FFF_FFFF_7FFF_FFFF_7FFF_FFFF },
};

/// The C host: the allocator and failure functions the builtins call, and a
/// `main` that calls the case and prints the `Str` it returns. The allocator
/// puts a guard page right after each block of 64 KiB or more, so a read
/// past such a block faults. `CRASH_HOST` leaves `roc_crashed` and `main` to
/// `crash_host_cpp`.
const host_c =
    \\#include <stddef.h>
    \\#include <stdint.h>
    \\#include <stdio.h>
    \\#include <stdlib.h>
    \\#include <string.h>
    \\#include <sys/mman.h>
    \\#include <unistd.h>
    \\
    \\typedef struct {
    \\    uint8_t *bytes;
    \\    size_t capacity_or_alloc_ptr;
    \\    size_t length;
    \\} RocStr;
    \\
    \\extern RocStr roc_linked_case(void);
    \\
    \\static uintptr_t align_forward(uintptr_t value, size_t alignment) {
    \\    return (value + alignment - 1u) & ~(uintptr_t)(alignment - 1u);
    \\}
    \\
    \\/* What sits just below each block roc_alloc returns. */
    \\typedef struct {
    \\    void *raw;
    \\    size_t length;
    \\    size_t mapped_size; /* 0 for a malloc block */
    \\} BlockHeader;
    \\
    \\static BlockHeader *block_header(void *ptr) {
    \\    return (BlockHeader *)ptr - 1;
    \\}
    \\
    \\static void allocation_failed(void) {
    \\    fputs("allocation failed\n", stderr);
    \\    exit(3);
    \\}
    \\
    \\/* A block of this many bytes or more gets its own mapping, with a
    \\ * PROT_NONE guard page right after its end. A read past the block then
    \\ * faults instead of reading the next mapping, which qemu-user places
    \\ * right after it. */
    \\#define GUARDED_BLOCK_MIN 65536u
    \\
    \\static void *alloc_guarded(size_t length, size_t alignment) {
    \\    size_t page = (size_t)sysconf(_SC_PAGESIZE);
    \\    size_t data_size = align_forward(sizeof(BlockHeader) + alignment - 1u + length, page);
    \\    size_t mapped_size = data_size + page;
    \\    uint8_t *raw = mmap(NULL, mapped_size, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    \\    if (raw == MAP_FAILED) allocation_failed();
    \\    uint8_t *guard = raw + data_size;
    \\    if (mprotect(guard, page, PROT_NONE) != 0) allocation_failed();
    \\    void *aligned = (void *)((uintptr_t)(guard - length) & ~(uintptr_t)(alignment - 1u));
    \\    *block_header(aligned) = (BlockHeader){ .raw = raw, .length = length, .mapped_size = mapped_size };
    \\    return aligned;
    \\}
    \\
    \\void *roc_alloc(size_t length, size_t alignment) {
    \\    if (alignment < _Alignof(BlockHeader)) alignment = _Alignof(BlockHeader);
    \\    if (length >= GUARDED_BLOCK_MIN) return alloc_guarded(length, alignment);
    \\    uint8_t *raw = malloc(length + alignment - 1u + sizeof(BlockHeader));
    \\    if (raw == NULL) allocation_failed();
    \\    void *aligned = (void *)align_forward((uintptr_t)(raw + sizeof(BlockHeader)), alignment);
    \\    *block_header(aligned) = (BlockHeader){ .raw = raw, .length = length, .mapped_size = 0 };
    \\    return aligned;
    \\}
    \\
    \\void roc_dealloc(void *ptr, size_t alignment) {
    \\    (void)alignment;
    \\    if (ptr == NULL) return;
    \\    BlockHeader header = *block_header(ptr);
    \\    if (header.mapped_size != 0) {
    \\        munmap(header.raw, header.mapped_size);
    \\    } else {
    \\        free(header.raw);
    \\    }
    \\}
    \\
    \\void *roc_realloc(void *ptr, size_t new_length, size_t alignment) {
    \\    void *new_ptr = roc_alloc(new_length, alignment);
    \\    if (ptr != NULL) {
    \\        size_t old_length = block_header(ptr)->length;
    \\        memcpy(new_ptr, ptr, old_length < new_length ? old_length : new_length);
    \\        roc_dealloc(ptr, alignment);
    \\    }
    \\    return new_ptr;
    \\}
    \\
    \\void roc_dbg(const uint8_t *bytes, size_t len) {
    \\    fprintf(stderr, "dbg: %.*s\n", (int)len, (const char *)bytes);
    \\}
    \\
    \\void roc_expect_failed(const uint8_t *bytes, size_t len) {
    \\    fprintf(stderr, "expect failed: %.*s\n", (int)len, (const char *)bytes);
    \\}
    \\
    \\#ifndef CRASH_HOST
    \\void roc_crashed(const uint8_t *bytes, size_t len) {
    \\    fprintf(stderr, "crashed: %.*s\n", (int)len, (const char *)bytes);
    \\    exit(2);
    \\}
    \\
    \\int main(void) {
    \\    RocStr result = roc_linked_case();
    \\    const uint8_t *bytes = result.bytes;
    \\    size_t len = result.length;
    \\    /* A small string keeps its bytes in the struct, and its length in
    \\       the last byte under the flag in the top bit. */
    \\    if ((intptr_t)result.length < 0) {
    \\        bytes = (const uint8_t *)&result;
    \\        len = bytes[sizeof(RocStr) - 1] & 0x7f;
    \\    }
    \\    fwrite(bytes, 1, len, stdout);
    \\    return 0;
    \\}
    \\#endif
    \\
;

/// The rest of the host for a case that crashes. `main` keeps seven values in
/// registers across the call, which the unwinder must put back as it leaves
/// the Roc frames that saved and reused them.
const crash_host_cpp =
    \\#include <stddef.h>
    \\#include <stdint.h>
    \\#include <stdio.h>
    \\
    \\struct RocStr {
    \\    uint8_t *bytes;
    \\    size_t capacity_or_alloc_ptr;
    \\    size_t length;
    \\};
    \\
    \\struct Crash {
    \\    const uint8_t *bytes;
    \\    size_t len;
    \\};
    \\
    \\extern "C" RocStr roc_linked_case(void);
    \\
    \\extern "C" void roc_crashed(const uint8_t *bytes, size_t len) {
    \\    throw Crash{bytes, len};
    \\}
    \\
    \\/* The compiler cannot tell what this returns, so it must keep it. */
    \\static inline uint32_t opaque(uint32_t value) {
    \\    __asm__ volatile("" : "+r"(value));
    \\    return value;
    \\}
    \\
    \\int main(void) {
    \\    uint32_t a = opaque(1), b = opaque(2), c = opaque(3), d = opaque(4), e = opaque(5), f = opaque(6), g = opaque(7);
    \\    try {
    \\        roc_linked_case();
    \\    } catch (const Crash &crash) {
    \\        bool kept = a == 1 && b == 2 && c == 3 && d == 4 && e == 5 && f == 6 && g == 7;
    \\        printf("caught %.*s, registers %s", (int)crash.len, (const char *)crash.bytes, kept ? "kept" : "lost");
    \\        return 0;
    \\    }
    \\    printf("nothing was thrown");
    \\    return 0;
    \\}
    \\
;

/// The script `--keep` writes next to the executables. Its arguments, if
/// any, are a command to run each executable under. It prints a PASS or FAIL
/// line for each, and exits 0 only when at least one ran and every one
/// passed.
const run_sh =
    \\#!/bin/sh
    \\# Run the arm32 linked tests listed in cases.txt, each line
    \\# `<executable> <label>`. A test passes when its executable exits 0 and
    \\# prints exactly the contents of <executable>.stdout. Arguments, if any,
    \\# are a command to run each executable under, such as `timeout 600`.
    \\cd "$(dirname "$0")" || exit 1
    \\passed=0
    \\failed=0
    \\while read -r exe label; do
    \\    "$@" "./$exe" < /dev/null > "$exe.out" 2> "$exe.err"
    \\    status=$?
    \\    if [ "$status" -ne 0 ]; then
    \\        echo "FAIL $exe $label: exit status $status"
    \\        cat "$exe.err"
    \\        failed=$((failed + 1))
    \\    elif ! cmp -s "$exe.out" "$exe.stdout"; then
    \\        echo "FAIL $exe $label:"
    \\        echo "  expected: $(cat "$exe.stdout")"
    \\        echo "  printed:  $(cat "$exe.out")"
    \\        failed=$((failed + 1))
    \\    else
    \\        echo "PASS $exe $label"
    \\        passed=$((passed + 1))
    \\    fi
    \\done < cases.txt
    \\echo "arm32 linked tests: $passed passed, $failed failed"
    \\[ "$failed" -eq 0 ] && [ "$passed" -gt 0 ]
    \\
;

/// What the tool does with each executable it links.
const Mode = union(enum) {
    /// Run it under qemu and compare what it prints with its expected text.
    run,
    /// Keep it with its expected text, and list it in the manifest
    /// (`cases.txt`) this writer collects.
    keep: *Io.Writer,
};

/// A failure the tool reports to the person running it, with the message
/// already written to the output.
const Failure = error{Reported};

const Report = struct {
    writer: *Io.Writer,

    fn fail(self: Report, comptime fmt: []const u8, args: anytype) Failure {
        self.writer.print(fmt ++ "\n", args) catch {};
        return error.Reported;
    }
};

pub fn main(init: std.process.Init) !void {
    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    const io = init.io;
    var buffer: [4096]u8 = undefined;
    var output = Io.File.stderr().writer(io, &buffer);
    const writer = &output.interface;
    const report: Report = .{ .writer = writer };

    run(gpa, io, init, report) catch |err| switch (err) {
        error.Reported => {
            try writer.flush();
            std.process.exit(1);
        },
        else => return err,
    };
    try writer.flush();
}

const Paths = struct {
    zig_exe: []const u8,
    builtins_obj: []const u8,
    boxy_runtime_obj: []const u8,
    work_dir: []const u8,
    host_path: []const u8,
    crash_host_path: []const u8,
};

/// What an executable is linked with besides the case's object.
const Host = enum { c, cpp_catching_crashes };

fn run(gpa: Allocator, io: Io, init: std.process.Init, report: Report) !void {
    var args = try std.process.Args.Iterator.initAllocator(init.minimal.args, gpa);
    defer args.deinit();
    _ = args.next();
    const zig_exe = args.next() orelse return report.fail(usage, .{});
    const builtins_obj = args.next() orelse return report.fail(usage, .{});
    const boxy_runtime_obj = args.next() orelse return report.fail(usage, .{});
    const link_smoke_exe = args.next() orelse return report.fail(usage, .{});
    const work_dir = args.next() orelse return report.fail(usage, .{});
    var filter = args.next();
    const keep = if (filter) |arg| std.mem.eql(u8, arg, "--keep") else false;
    if (keep) filter = args.next();
    var manifest: Io.Writer.Allocating = .init(gpa);
    const mode: Mode = if (keep) .{ .keep = &manifest.writer } else .run;
    if (args.next()) |extra| return report.fail("unexpected argument `{s}`\n" ++ usage, .{extra});

    const cwd = Io.Dir.cwd();
    try cwd.createDirPath(io, work_dir);
    const host_path = try std.fs.path.join(gpa, &.{ work_dir, "host.c" });
    try cwd.writeFile(io, .{ .sub_path = host_path, .data = host_c });
    const crash_host_path = try std.fs.path.join(gpa, &.{ work_dir, "crash_host.cpp" });
    try cwd.writeFile(io, .{ .sub_path = crash_host_path, .data = crash_host_cpp });
    const paths: Paths = .{ .zig_exe = zig_exe, .builtins_obj = builtins_obj, .boxy_runtime_obj = boxy_runtime_obj, .work_dir = work_dir, .host_path = host_path, .crash_host_path = crash_host_path };

    var ran: usize = 0;
    var failed: usize = 0;
    ran += 1;
    switch (mode) {
        .run => {
            try requireQemu(gpa, io, report);
            runLinkSmoke(gpa, io, link_smoke_exe, report) catch |err| switch (err) {
                error.Reported => failed += 1,
                else => return err,
            };
        },
        .keep => |writer| {
            try cwd.copyFile(link_smoke_exe, cwd, try std.fs.path.join(gpa, &.{ work_dir, "link-smoke" }), io, .{});
            try keepExpected(gpa, io, paths, writer, "link smoke", "link-smoke", link_smoke.expected_stdout);
        },
    }
    for ([_]Suite{
        .{ .cases = &cases, .stem = "case", .host = .c },
        .{ .cases = &crash_cases, .stem = "crash", .host = .cpp_catching_crashes },
    }) |suite| {
        for (suite.cases, 0..) |case, index| {
            if (filter) |wanted| if (std.mem.find(u8, case.name, wanted) == null) continue;
            for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
                ran += 1;
                runCase(gpa, io, paths, mode, suite, case, index, strategy, report) catch |err| switch (err) {
                    error.Reported => failed += 1,
                    else => return err,
                };
            }
        }
    }
    for (mul_high_cases, 0..) |operands, index| {
        const label = try std.fmt.allocPrint(gpa, "u128_mul_high 0x{x} 0x{x}", .{ operands[0], operands[1] });
        if (filter) |wanted| if (std.mem.find(u8, label, wanted) == null) continue;
        ran += 1;
        runMulHighCase(gpa, io, paths, mode, label, operands, index, report) catch |err| switch (err) {
            error.Reported => failed += 1,
            else => return err,
        };
    }
    if (failed != 0) return report.fail("arm32 linked tests: {d} of {d} failed", .{ failed, ran });
    switch (mode) {
        .run => try report.writer.print("arm32 linked tests: {d} passed\n", .{ran}),
        .keep => {
            try cwd.writeFile(io, .{ .sub_path = try std.fs.path.join(gpa, &.{ work_dir, "cases.txt" }), .data = manifest.written() });
            try cwd.writeFile(io, .{ .sub_path = try std.fs.path.join(gpa, &.{ work_dir, "run.sh" }), .data = run_sh });
            try report.writer.print("arm32 linked tests: {d} kept in {s}\n", .{ ran, work_dir });
        },
    }
}

/// The executables run under `qemu-arm-static`, so the check needs it.
fn requireQemu(gpa: Allocator, io: Io, report: Report) !void {
    const result = std.process.run(gpa, io, .{ .argv = &.{ "qemu-arm-static", "--version" } }) catch |err| switch (err) {
        error.FileNotFound => return report.fail("arm32 linked tests need qemu-arm-static on PATH (the qemu-user-static package)", .{}),
        else => return err,
    };
    if (result.term != .exited or result.term.exited != 0) return report.fail("qemu-arm-static --version failed:\n{s}", .{result.stderr});
}

/// Run the link smoke executable, which must exit 0 and print exactly
/// `expected_stdout`.
fn runLinkSmoke(gpa: Allocator, io: Io, exe_path: []const u8, report: Report) !void {
    const result = try std.process.run(gpa, io, .{ .argv = &.{ "qemu-arm-static", "-cpu", "cortex-a9", exe_path } });
    if (result.term != .exited or result.term.exited != 0) {
        return report.fail("FAIL link smoke: the program ended with {any}:\n{s}", .{ result.term, result.stderr });
    }
    if (!std.mem.eql(u8, result.stdout, link_smoke.expected_stdout)) {
        return report.fail("FAIL link smoke:\n  expected: {s}\n  printed:  {s}", .{ link_smoke.expected_stdout, result.stdout });
    }
}

/// Cases that share a host, and the start of their executables' names.
const Suite = struct {
    cases: []const Case,
    stem: []const u8,
    host: Host,
};

fn runCase(gpa: Allocator, io: Io, paths: Paths, mode: Mode, suite: Suite, case: Case, index: usize, strategy: base.SpecializationStrategy, report: Report) !void {
    const label = try std.fmt.allocPrint(gpa, "{s} [{t}]", .{ case.name, strategy });
    const object = compileCase(gpa, io, case, strategy) catch |err| switch (err) {
        error.LowLevelMissing => return report.fail("FAIL {s}: the lowered program has no {t}", .{ label, case.lowers_to.? }),
        else => return report.fail("FAIL {s}: compiling failed: {s}", .{ label, @errorName(err) }),
    };

    const stem = try std.fmt.allocPrint(gpa, "{s}{d}-{t}", .{ suite.stem, index, strategy });
    return linkAndRun(gpa, io, paths, mode, suite.host, label, stem, object, case.expected, report);
}

fn runMulHighCase(gpa: Allocator, io: Io, paths: Paths, mode: Mode, label: []const u8, operands: [2]u128, index: usize, report: Report) !void {
    const object = compileMulHighCase(gpa, operands) catch |err| return report.fail("FAIL {s}: compiling failed: {s}", .{ label, @errorName(err) });
    const high: u128 = @truncate(std.math.mulWide(u128, operands[0], operands[1]) >> 128);
    const expected = try std.fmt.allocPrint(gpa, "{d}", .{high});
    const stem = try std.fmt.allocPrint(gpa, "mul-high{d}", .{index});
    return linkAndRun(gpa, io, paths, mode, .c, label, stem, object, expected, report);
}

/// Link `object` with `host`. Then run it under qemu and compare what it
/// prints with `expected`, or keep it for `run.sh` to run.
fn linkAndRun(gpa: Allocator, io: Io, paths: Paths, mode: Mode, host: Host, label: []const u8, stem: []const u8, object: []const u8, expected: []const u8, report: Report) !void {
    const cwd = Io.Dir.cwd();
    const obj_path = try std.fmt.allocPrint(gpa, "{s}/{s}.o", .{ paths.work_dir, stem });
    const exe_path = try std.fmt.allocPrint(gpa, "{s}/{s}", .{ paths.work_dir, stem });
    try cwd.writeFile(io, .{ .sub_path = obj_path, .data = object });

    const target_args = [_][]const u8{ "-target", "arm-linux-musleabihf", "-static" };
    const object_args = [_][]const u8{ obj_path, paths.builtins_obj, paths.boxy_runtime_obj, "-o", exe_path };
    const link = try std.process.run(gpa, io, .{
        .argv = switch (host) {
            .c => &([_][]const u8{ paths.zig_exe, "cc" } ++ target_args ++ [_][]const u8{paths.host_path} ++ object_args),
            // Optimized, so `main` keeps its values in registers.
            .cpp_catching_crashes => &([_][]const u8{ paths.zig_exe, "c++" } ++ target_args ++ [_][]const u8{ "-O1", "-DCRASH_HOST", paths.host_path, paths.crash_host_path } ++ object_args),
        },
    });
    if (link.term != .exited or link.term.exited != 0) return report.fail("FAIL {s}: linking failed:\n{s}", .{ label, link.stderr });
    switch (mode) {
        .run => {},
        .keep => |writer| return keepExpected(gpa, io, paths, writer, label, stem, expected),
    }

    // cortex-a9 sits on the arm32 CPU floor (`CpuLevel`): an instruction
    // above it, such as an integer divide or VFPv4, raises SIGILL.
    const deadline = (Io.Timeout{ .duration = .{ .raw = .fromSeconds(run_timeout_seconds), .clock = .awake } }).toDeadline(io);
    const result = std.process.run(gpa, io, .{ .argv = &.{ "qemu-arm-static", "-cpu", "cortex-a9", exe_path }, .timeout = deadline }) catch |err| switch (err) {
        error.Timeout => return report.fail("FAIL {s}: still running after {d} s, so it was stopped", .{ label, run_timeout_seconds }),
        else => return err,
    };
    if (result.term != .exited or result.term.exited != 0) {
        return report.fail("FAIL {s}: the program ended with {any}:\n{s}", .{ label, result.term, result.stderr });
    }
    if (!std.mem.eql(u8, result.stdout, expected)) {
        return report.fail("FAIL {s}:\n  expected: {s}\n  printed:  {s}", .{ label, expected, result.stdout });
    }
}

/// Write `expected` to `<stem>.stdout` in the work directory, next to the
/// executable `stem`, and list the executable in the manifest.
fn keepExpected(gpa: Allocator, io: Io, paths: Paths, manifest: *Io.Writer, label: []const u8, stem: []const u8, expected: []const u8) !void {
    // `run.sh` reads the manifest a line at a time.
    std.debug.assert(std.mem.findScalar(u8, label, '\n') == null);
    const expected_path = try std.fmt.allocPrint(gpa, "{s}/{s}.stdout", .{ paths.work_dir, stem });
    try Io.Dir.cwd().writeFile(io, .{ .sub_path = expected_path, .data = expected });
    try manifest.print("{s} {s}\n", .{ stem, label });
}

/// The case as an arm32 object whose global `roc_linked_case` returns the
/// inspected result through the C ABI.
fn compileCase(gpa: Allocator, io: Io, case: Case, strategy: base.SpecializationStrategy) ![]const u8 {
    var program = try eval.Inspected.compileInspectedProgramForTargetWithBuiltin(gpa, io, .expr, case.source, &.{}, .u32, null, null, strategy);
    defer program.deinit(gpa);
    const view = &program.lowered.view;
    const main_proc = program.lowered.mainProc();
    const spec = view.store.getProcSpec(main_proc);
    std.debug.assert(view.store.getLocalSpan(spec.args).len == 0);
    if (case.lowers_to) |op| {
        const holds = for (view.store.getCFStmts()) |stmt| {
            if (stmt == .assign_low_level and stmt.assign_low_level.op == op) break true;
        } else false;
        if (!holds) return error.LowLevelMissing;
    }

    var compiler = backend.ObjectFileCompiler.init(gpa);
    var result = try compiler.compileToObjectFile(
        &view.store,
        &view.layouts,
        &.{.{ .symbol_name = "roc_linked_case", .proc = main_proc, .arg_layouts = &.{}, .ret_layout = spec.ret_layout }},
        view.static_data,
        view.store.getProcSpecs(),
        .arm32musl,
    );
    defer result.deinit();
    return try gpa.dupe(u8, result.object_bytes);
}

/// An arm32 object whose global `roc_linked_case` returns the `Str` of
/// `u128_mul_high` of the two operands, written as U128 literals.
fn compileMulHighCase(gpa: Allocator, operands: [2]u128) ![]const u8 {
    var store = lir.LirStore.init(gpa);
    defer store.deinit();
    var layouts = try layout.Store.init(gpa, .u32);
    defer layouts.deinit();
    const lhs = try store.addLocal(.{ .layout_idx = .u128 });
    const rhs = try store.addLocal(.{ .layout_idx = .u128 });
    const high = try store.addLocal(.{ .layout_idx = .u128 });
    const text = try store.addLocal(.{ .layout_idx = .str });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = text } }, .test_fixture);
    const to_str = try store.addLowLevelStmt(text, .u128_to_str, &.{high}, ret, .test_fixture);
    var body = try store.addLowLevelStmt(high, .u128_mul_high, &.{ lhs, rhs }, to_str, .test_fixture);
    for ([_]lir.LIR.LocalId{ rhs, lhs }, [_]u128{ operands[1], operands[0] }) |local, value| {
        const literal = try store.addStmtRow(lir.LIR.I128Literal, .{ .value = @bitCast(value), .layout_idx = .u128 });
        body = try store.addCFStmt(.{ .assign_literal = .{ .target = local, .value = .{ .i128_literal = literal }, .next = body } }, .test_fixture);
    }
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.ProcIdentity.forTest(0),
        .args = .empty(),
        .frame_locals = try store.addLocalSpan(&.{ lhs, rhs, high, text }),
        .body = .some(body),
        .ret_layout = .str,
    }, .none);

    var compiler = backend.ObjectFileCompiler.init(gpa);
    var result = try compiler.compileToObjectFile(
        &store,
        &layouts,
        &.{.{ .symbol_name = "roc_linked_case", .proc = proc, .arg_layouts = &.{}, .ret_layout = .str }},
        &.{},
        store.getProcSpecs(),
        .arm32musl,
    );
    defer result.deinit();
    return try gpa.dupe(u8, result.object_bytes);
}

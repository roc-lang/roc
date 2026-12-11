//! Calls a hosted function using the platform C ABI **without generating code at runtime**.
//!
//! The interpreter knows a hosted function's signature only at runtime, and pure Zig cannot
//! synthesize a call to a runtime-determined signature. Rather than JIT a per-signature stub
//! (which would require mapping memory executable—forbidden in sandboxed embeddings and at
//! odds with the interpreter's "no codegen" property), we use the libffi-style technique: a
//! single fixed assembly stub, compiled into this binary ahead of time, that loads *all*
//! argument registers from caller-prepared "register image" arrays and calls the target.
//!
//! The intelligence stays in Zig: `abi.lower` (the same classifier the compiled backends use)
//! decides which bytes of each argument go in which register or on the stack, and we scatter
//! the interpreter's argument buffer into the images accordingly, call the fixed stub, then
//! gather the result registers back into the return buffer.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const layout = @import("layout");

const Store = layout.Store;
const Idx = layout.Idx;

/// The control block handed to the fixed assembly stub. Every Roc→host call is funneled
/// through a single pointer argument so the stub is free to clobber all argument registers.
const Call = extern struct {
    target: *const anyopaque,
    /// Values for the integer argument registers (x0..x7 / rdi,rsi,rdx,rcx,r8,r9 / r0..r3,
    /// one register's bits in the low bytes of each entry).
    gp: *const [8]u64,
    /// Values for the SSE argument registers (v0..v7 / xmm0..xmm7), 16 bytes each. On 32-bit
    /// Arm the first 64 bytes are s0..s15 in order (d0..d7).
    sse: *const [8]u128,
    /// Bytes to place in the stack argument area (already laid out), or null.
    stack: ?[*]const u8,
    /// Size of the stack argument area in bytes (a multiple of 16; `call` rounds it up, and
    /// the stubs rely on that).
    stack_size: usize,
    /// Indirect-result pointer for an sret return (x8 on aarch64 / first integer reg on x64
    /// and 32-bit Arm, which take it from `gp`), or null when the return is in registers or
    /// void.
    sret: ?*anyopaque,
    /// Captured integer result registers after the call (x0,x1 / rax,rdx / r0,r1).
    res_gp: *[2]u64,
    /// Captured SIMD/FP result registers after the call. AArch64 homogeneous
    /// aggregates can use v0..v3; x86-64 writes the first two entries; 32-bit Arm writes
    /// d0..d3 into the first 32 bytes.
    res_sse: *[max_result_sse]u128,
};

/// Little-endian only: the register images below hold each argument piece in
/// the low-order bytes of its register, which is where a little-endian load
/// of the piece's memory bytes puts it.
const supported = builtin.cpu.arch == .aarch64 or builtin.cpu.arch == .x86_64 or builtin.cpu.arch == .arm;

/// Whether the host trampoline supports the architecture this compiler is running on.
pub const available = supported;

const max_gp = 8;
const max_sse = 8;
const max_result_sse = 4;
/// Error returned when a hosted call cannot be made: this architecture has no trampoline, or
/// `arena` could not hold the call's lowering.
pub const Error = std.mem.Allocator.Error || error{UnsupportedArch};

/// Call hosted function `target` with the platform C ABI. `args_buf` holds the arguments
/// packed in Roc layout order (the interpreter's existing buffer); `ret_buf` receives the
/// return value. Hosted functions take their natural C ABI: no RocOps is passed. The call's
/// lowering and its stack argument area come from `arena`, which must outlive the call.
pub fn call(
    store: *const Store,
    arena: std.mem.Allocator,
    target: *const anyopaque,
    arg_layouts: []const Idx,
    ret_layout: Idx,
    args_buf: [*]const u8,
    arg_offsets: []const u32,
    ret_buf: [*]u8,
) Error!void {
    if (!supported) return Error.UnsupportedArch;

    const target_abi: layout.abi.Target = if (builtin.cpu.arch == .aarch64)
        layout.abi.aarch64Target(builtin.os.tag)
    else if (builtin.cpu.arch == .x86_64)
        if (builtin.os.tag == .windows) .x86_64_windows else .x86_64_sysv
    else if (builtin.cpu.arch == .arm)
        .arm32
    else
        return Error.UnsupportedArch;

    // Hosted functions take their natural C ABI under the symbol ABI: the host
    // reaches its own runtime operations directly, so no leading *RocOps.
    const lowered = try layout.abi.lower(arena, store, target_abi, arg_layouts, ret_layout, false);
    const physical = try layout.abi.assignPhysicalArgs(arena, store, target_abi, lowered, arg_layouts);

    var gp: [max_gp]u64 = @splat(0);
    var sse: [max_sse]u128 = @splat(0);
    // The stub copies the area rounded up to the stack alignment, so the
    // image is that size, with the padding zeroed like the rest.
    const stack_size = std.mem.alignForward(usize, physical.stack_size, 16);
    const stack = try arena.alignedAlloc(u8, .@"16", stack_size);
    @memset(stack, 0);
    var sret: ?*anyopaque = null;

    // Return placement: a memory-class return passes the result buffer as the sret pointer.
    switch (lowered.ret) {
        .none, .registers => {},
        .indirect => sret = @ptrCast(ret_buf),
    }

    // x86_64 and 32-bit Arm pass an indirect result pointer as the first
    // integer argument. AArch64 uses x8, which the assembly stub loads from the
    // `sret` field.
    if (sret) |ret_ptr| {
        if (target_abi == .x86_64_sysv or target_abi == .x86_64_windows or target_abi == .arm32) {
            gp[0] = @intFromPtr(ret_ptr);
        }
    }

    for (physical.args, arg_offsets) |placement, arg_offset| {
        const value = args_buf + arg_offset;
        switch (placement) {
            .none => {},
            .indirect => |location| switch (location) {
                .register => |index| gp[index] = @intFromPtr(value),
                .stack => |offset| {
                    const ptr_value = @intFromPtr(value);
                    @memcpy(stack[offset .. offset + @sizeOf(usize)], std.mem.asBytes(&ptr_value));
                },
            },
            .split => |split| {
                // AAPCS32 C.5: the first words go in the last core registers
                // and the rest starts the stack argument area.
                for (split.registers) |assigned| {
                    const piece = assigned.piece;
                    gp[assigned.register_index] = readUnaligned(u64, value + piece.offset, piece.size);
                }
                const stack_end = @as(usize, split.stack.offset) + split.stack.size;
                const value_end = @as(usize, split.value_offset) + split.stack.size;
                @memcpy(stack[split.stack.offset..stack_end], value[split.value_offset..value_end]);
            },
            .stack_value => |stack_value| {
                if (stack_value.extend != .none) {
                    // The slot carries the promoted C scalar, not the Roc
                    // value's own bytes.
                    const end = @as(usize, stack_value.offset) + promoted_stack_size;
                    const promoted = promote(
                        readUnaligned(u64, value, @intCast(stack_value.size)),
                        @intCast(stack_value.size),
                        stack_value.extend,
                    );
                    @memcpy(stack[stack_value.offset..end], std.mem.asBytes(&promoted)[0..promoted_stack_size]);
                    continue;
                }
                const end = @as(usize, stack_value.offset) + stack_value.size;
                @memcpy(stack[stack_value.offset..end], value[0..stack_value.size]);
            },
            .registers => |pieces| {
                for (pieces) |assigned| {
                    const piece = assigned.piece;
                    switch (piece.class) {
                        .integer => gp[assigned.register_index] = promote(
                            readUnaligned(u64, value + piece.offset, piece.size),
                            piece.size,
                            piece.extend,
                        ),
                        .float, .vector => if (target_abi == .arm32) {
                            // The index is the piece's first S register.
                            const image: *[@sizeOf(@TypeOf(sse))]u8 = @ptrCast(&sse);
                            const start = @as(usize, assigned.register_index) * 4;
                            @memcpy(image[start .. start + piece.size], value[piece.offset .. piece.offset + piece.size]);
                        } else {
                            sse[assigned.register_index] = readUnaligned(u128, value + piece.offset, piece.size);
                        },
                    }
                }
            },
        }
    }

    var res_gp: [2]u64 = @splat(0);
    var res_sse: [max_result_sse]u128 = @splat(0);
    var ctl = Call{
        .target = target,
        .gp = &gp,
        .sse = &sse,
        .stack = if (stack_size == 0) null else stack.ptr,
        .stack_size = stack_size,
        .sret = sret,
        .res_gp = &res_gp,
        .res_sse = &res_sse,
    };
    invoke(&ctl);

    // Gather a register-class return back into the result buffer.
    switch (lowered.ret) {
        .none, .indirect => {},
        .registers => |registers| {
            var gpi: usize = 0;
            var ssei: usize = 0;
            // On 32-bit Arm, float results fill s0, s1, ... (or d0, d1, ...)
            // in order, so each piece starts where the previous one ended.
            var vfp_offset: usize = 0;
            const vfp_image: *const [@sizeOf(@TypeOf(res_sse))]u8 = @ptrCast(&res_sse);
            for (registers.pieces) |piece| {
                switch (piece.class) {
                    .integer => {
                        writeUnaligned(ret_buf + piece.offset, std.mem.asBytes(&res_gp[gpi])[0..piece.size]);
                        gpi += 1;
                    },
                    .float, .vector => if (target_abi == .arm32) {
                        writeUnaligned(ret_buf + piece.offset, vfp_image[vfp_offset .. vfp_offset + piece.size]);
                        vfp_offset += piece.size;
                    } else {
                        writeUnaligned(ret_buf + piece.offset, std.mem.asBytes(&res_sse[ssei])[0..piece.size]);
                        ssei += 1;
                    },
                }
            }
        },
    }
}

/// Bytes a promoted C scalar occupies in an overflow slot: C promotes to `int`.
const promoted_stack_size: usize = 4;

/// Apply the C promotion an argument owes its slot. `bits` already holds the
/// value's own bytes zero-filled, which is what an unpromoted value and a
/// zero-extended scalar both need.
fn promote(bits: u64, size: u8, extend: layout.abi.RegExtension) u64 {
    if (extend != .sign) return bits;
    // C promotes to `int`, so the promotion fills exactly 32 bits, which is
    // also what the compiled backends' sign-extending loads produce.
    const shift: u5 = @intCast(32 - @as(u16, size) * 8);
    const narrowed: i32 = @as(i32, @bitCast(@as(u32, @truncate(bits)) << shift)) >> shift;
    return @as(u32, @bitCast(narrowed));
}

fn readUnaligned(comptime T: type, ptr: [*]const u8, size: u8) T {
    var buf: [@sizeOf(T)]u8 = @splat(0);
    @memcpy(buf[0..size], ptr[0..size]);
    return @as(*align(1) const T, @ptrCast(&buf)).*;
}

fn writeUnaligned(dst: [*]u8, bytes: []const u8) void {
    @memcpy(dst[0..bytes.len], bytes);
}

fn invoke(ctl: *const Call) void {
    if (supported) {
        rocCallTrampoline(ctl);
    } else unreachable; // call returns UnsupportedArch before reaching invoke on every other architecture
}

// The fixed trampoline, defined in `host_trampoline.S`. It saves the control pointer in a
// callee-saved register, copies any stack arguments, loads every argument register from the
// images, calls the target, and captures the result registers. It never generates code—it
// is assembled into this binary's .text ahead of time.
extern fn rocCallTrampoline(ctl: *const Call) callconv(.c) void;

test "host_trampoline available on supported arches" {
    if (builtin.cpu.arch == .aarch64 or builtin.cpu.arch == .x86_64 or builtin.cpu.arch == .arm) {
        try std.testing.expect(available);
    }
}

test "host trampoline result image holds every homogeneous aggregate register" {
    try std.testing.expectEqual(@as(usize, 4), max_result_sse);
    const result_image = @typeInfo(@FieldType(Call, "res_sse")).pointer.child;
    try std.testing.expectEqual(@as(usize, max_result_sse * @sizeOf(u128)), @sizeOf(result_image));
}

/// Packs `args` at their layouts' alignments, calls `target` through the
/// trampoline, and writes its result into `ret`.
fn callForTest(
    store: *const Store,
    target: *const anyopaque,
    arg_layouts: []const Idx,
    ret_layout: Idx,
    args: []const []const u8,
    ret: []u8,
) Error!void {
    var arena_state = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    var buf: [256]u8 align(16) = @splat(0);
    const offsets = try arena.alloc(u32, args.len);
    var end: u32 = 0;
    for (arg_layouts, args, offsets) |arg_layout, bytes, *offset| {
        const size_align = store.layoutSizeAlign(store.getLayout(arg_layout));
        end = std.mem.alignForward(u32, end, @intCast(size_align.alignment.toByteUnits()));
        offset.* = end;
        @memcpy(buf[end .. end + bytes.len], bytes);
        end += size_align.size;
    }
    try call(store, arena, target, arg_layouts, ret_layout, &buf, offsets, ret.ptr);
}

const TestC = struct {
    // Struct fields are declared largest alignment first, the order Roc's
    // layouts store them in.
    const Words4 = extern struct { a: i32, b: i32, c: i32, d: i32 };
    const Floats3 = extern struct { a: f32, b: f32, c: f32 };
    const Doubles3 = extern struct { a: f64, b: f64, c: f64 };
    const Words5 = extern struct { a: i32, b: i32, c: i32, d: i32, e: i32 };
    const WideAndWord = extern struct { a: i64, b: i32 };

    // AAPCS32: a in r0, b in the even pair r2-r3 (r1 is skipped), c on the stack.
    fn intsAndWide(a: i32, b: i64, c: i32) callconv(.c) i64 {
        return @as(i64, a) * 1_000_000 + b * 1000 + c;
    }
    // AAPCS32: a in s0, b in d1 (s2-s3), c back-fills s1.
    fn floatsBackFill(a: f32, b: f64, c: f32) callconv(.c) f64 {
        return @as(f64, a) * 100 + b * 10 + @as(f64, c);
    }
    // AAPCS32 C.5: a in r0, s in r1-r3 and its last word on the stack.
    fn splitStruct(a: i32, s: Words4) callconv(.c) i32 {
        return a * 10_000 + s.a * 1000 + s.b * 100 + s.c * 10 + s.d;
    }
    // AAPCS32 C.3 and C.5: a in r0, s starts at r2 and its last 8 bytes go
    // on the stack.
    fn splitWideStruct(a: i32, s: WideAndWord) callconv(.c) i64 {
        return @as(i64, a) * 1_000_000 + s.a * 1000 + s.b;
    }
    // A homogeneous float aggregate comes back in s0-s2.
    fn floatsResult(x: f32) callconv(.c) Floats3 {
        return .{ .a = x, .b = x * 2, .c = x * 3 };
    }
    // A 20-byte result comes back through a pointer in r0.
    fn wordsResult(x: i32) callconv(.c) Words5 {
        return .{ .a = x, .b = x + 1, .c = x + 2, .d = x + 3, .e = x + 4 };
    }
    // The caller sign-extends a narrow signed argument to 32 bits.
    fn narrowSigned(a: i8) callconv(.c) i32 {
        return a;
    }
    // AAPCS32: a homogeneous aggregate of three doubles comes back in d0-d2.
    fn doublesResult(x: f64) callconv(.c) Doubles3 {
        return .{ .a = x, .b = x * 2, .c = x * 3 };
    }
    // AAPCS32: a in s0, v in q1 (s4-s7, after s1-s3 are skipped); the result
    // comes back in q0.
    fn floatAndVector(a: f32, v: @Vector(4, u32)) callconv(.c) @Vector(4, u32) {
        return v * @as(@Vector(4, u32), @splat(@intFromFloat(a)));
    }
    // AAPCS32: a0-a15 fill s0-s15 and a16 goes on the stack (C.2).
    fn floats17(
        a0: f32,
        a1: f32,
        a2: f32,
        a3: f32,
        a4: f32,
        a5: f32,
        a6: f32,
        a7: f32,
        a8: f32,
        a9: f32,
        a10: f32,
        a11: f32,
        a12: f32,
        a13: f32,
        a14: f32,
        a15: f32,
        a16: f32,
    ) callconv(.c) f32 {
        const args = [_]f32{ a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15, a16 };
        var sum: f32 = 0;
        for (args, 1..) |arg, weight| sum += arg * @as(f32, @floatFromInt(weight));
        return sum;
    }
};

test "host trampoline places integers, an even register pair and a stack word" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    var ret: i64 = 0;
    try callForTest(&store, @ptrCast(&TestC.intsAndWide), &.{ .i32, .i64, .i32 }, .i64, &.{
        std.mem.asBytes(&@as(i32, 7)), std.mem.asBytes(&@as(i64, -42)), std.mem.asBytes(&@as(i32, 3)),
    }, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@as(i64, 7 * 1_000_000 - 42 * 1000 + 3), ret);
}

test "host trampoline back-fills a single-precision register" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    var ret: f64 = 0;
    try callForTest(&store, @ptrCast(&TestC.floatsBackFill), &.{ .f32, .f64, .f32 }, .f64, &.{
        std.mem.asBytes(&@as(f32, 1.5)), std.mem.asBytes(&@as(f64, 2.25)), std.mem.asBytes(&@as(f32, 4.0)),
    }, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@as(f64, 150 + 22.5 + 4), ret);
}

test "host trampoline splits a struct between the last core registers and the stack" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const words4 = try store.putStructFields(&.{
        .{ .index = 0, .layout = .i32 }, .{ .index = 1, .layout = .i32 }, .{ .index = 2, .layout = .i32 }, .{ .index = 3, .layout = .i32 },
    });
    const s: TestC.Words4 = .{ .a = 1, .b = 2, .c = 3, .d = 4 };
    var ret: i32 = 0;
    try callForTest(&store, @ptrCast(&TestC.splitStruct), &.{ .i32, words4 }, .i32, &.{
        std.mem.asBytes(&@as(i32, 5)), std.mem.asBytes(&s),
    }, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@as(i32, 51234), ret);
}

test "host trampoline starts an 8-byte-aligned struct at an even register before splitting it" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const wide_and_word = try store.putStructFields(&.{ .{ .index = 0, .layout = .i64 }, .{ .index = 1, .layout = .i32 } });
    const s: TestC.WideAndWord = .{ .a = -9, .b = 8 };
    var ret: i64 = 0;
    try callForTest(&store, @ptrCast(&TestC.splitWideStruct), &.{ .i32, wide_and_word }, .i64, &.{
        std.mem.asBytes(&@as(i32, 6)), std.mem.asBytes(&s),
    }, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@as(i64, 6 * 1_000_000 - 9 * 1000 + 8), ret);
}

test "host trampoline gathers a homogeneous float aggregate result" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const floats3 = try store.putStructFields(&.{
        .{ .index = 0, .layout = .f32 }, .{ .index = 1, .layout = .f32 }, .{ .index = 2, .layout = .f32 },
    });
    var ret: TestC.Floats3 = undefined;
    try callForTest(&store, @ptrCast(&TestC.floatsResult), &.{.f32}, floats3, &.{std.mem.asBytes(&@as(f32, 1.5))}, std.mem.asBytes(&ret));
    try std.testing.expectEqual(TestC.Floats3{ .a = 1.5, .b = 3, .c = 4.5 }, ret);
}

test "host trampoline passes a pointer for a result returned in memory" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const words5 = try store.putStructFields(&.{
        .{ .index = 0, .layout = .i32 }, .{ .index = 1, .layout = .i32 }, .{ .index = 2, .layout = .i32 }, .{ .index = 3, .layout = .i32 }, .{ .index = 4, .layout = .i32 },
    });
    var ret: TestC.Words5 = undefined;
    try callForTest(&store, @ptrCast(&TestC.wordsResult), &.{.i32}, words5, &.{std.mem.asBytes(&@as(i32, 10))}, std.mem.asBytes(&ret));
    try std.testing.expectEqual(TestC.Words5{ .a = 10, .b = 11, .c = 12, .d = 13, .e = 14 }, ret);
}

test "host trampoline sign-extends a narrow signed argument" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    var ret: i32 = 0;
    try callForTest(&store, @ptrCast(&TestC.narrowSigned), &.{.i8}, .i32, &.{std.mem.asBytes(&@as(i8, -5))}, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@as(i32, -5), ret);
}

test "host trampoline gathers a homogeneous double aggregate result" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const doubles3 = try store.putStructFields(&.{
        .{ .index = 0, .layout = .f64 }, .{ .index = 1, .layout = .f64 }, .{ .index = 2, .layout = .f64 },
    });
    var ret: TestC.Doubles3 = undefined;
    try callForTest(&store, @ptrCast(&TestC.doublesResult), &.{.f64}, doubles3, &.{std.mem.asBytes(&@as(f64, 1.5))}, std.mem.asBytes(&ret));
    try std.testing.expectEqual(TestC.Doubles3{ .a = 1.5, .b = 3, .c = 4.5 }, ret);
}

test "host trampoline passes and gathers a vector after a float" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const v: @Vector(4, u32) = .{ 1, 2, 3, 4 };
    var ret: @Vector(4, u32) = @splat(0);
    try callForTest(&store, @ptrCast(&TestC.floatAndVector), &.{ .f32, .u32x4 }, .u32x4, &.{
        std.mem.asBytes(&@as(f32, 3)), std.mem.asBytes(&v),
    }, std.mem.asBytes(&ret));
    try std.testing.expectEqual(@Vector(4, u32){ 3, 6, 9, 12 }, ret);
}

test "host trampoline puts a float on the stack once the float registers are full" {
    if (!available) return error.SkipZigTest;
    var store = try Store.init(std.testing.allocator, base.target.TargetUsize.native);
    defer store.deinit();
    const layouts: [17]Idx = @splat(.f32);
    var values: [17]f32 = undefined;
    var args: [17][]const u8 = undefined;
    for (&values, &args, 1..) |*value, *arg, n| {
        value.* = @floatFromInt(n);
        arg.* = std.mem.asBytes(value);
    }
    var ret: f32 = 0;
    try callForTest(&store, @ptrCast(&TestC.floats17), &layouts, .f32, &args, std.mem.asBytes(&ret));
    // The sum of n * n for n = 1..17.
    try std.testing.expectEqual(@as(f32, 1785), ret);
}

//! A tag union the LLVM backend builds around another tag union defines every
//! byte it copies from that payload. A procedure returning a tag union through
//! its result pointer writes only up to the union's discriminant; a caller
//! that copies the whole payload into the value it builds carries the
//! unwritten bytes after that discriminant into it. LLVM then folds the outer
//! tag check into a wider compare that reads them, which Valgrind memcheck
//! reports as a conditional jump on uninitialised values.
const std = @import("std");
const builtin = @import("builtin");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const harness = @import("lower_to_lir_harness.zig");

/// The `%name` token starting at the first `%` in `text`.
fn localName(text: []const u8) ?[]const u8 {
    const start = std.mem.findScalar(u8, text, '%') orelse return null;
    var end = start + 1;
    while (end < text.len and text[end] != ',' and text[end] != ')' and text[end] != ' ') end += 1;
    return text[start..end];
}

/// The integer after the last `i64 ` in `text`: the length of a memcpy.
fn memcpyLen(text: []const u8) ?usize {
    const at = std.mem.findLast(u8, text, "i64 ") orelse return null;
    var end = at + "i64 ".len;
    while (end < text.len and std.ascii.isDigit(text[end])) end += 1;
    return std.fmt.parseInt(usize, text[at + "i64 ".len .. end], 10) catch null;
}

/// The length of the memcpy on `line` from `src`, if it is one.
fn copyFrom(line: []const u8, src: []const u8) ?usize {
    if (std.mem.find(u8, line, "@llvm.memcpy.") == null) return null;
    const args = line[(std.mem.findScalar(u8, line, '(') orelse return null) + 1 ..];
    const comma = std.mem.findScalar(u8, args, ',') orelse return null;
    const from = localName(args[comma + 1 ..]) orelse return null;
    if (!std.mem.eql(u8, from, src)) return null;
    return memcpyLen(args);
}

fn inspect(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(std.testing.allocator, &lowered.lir_result.store, builtin.target);
    defer codegen.deinit();
    codegen.layout_store = &lowered.lir_result.layouts;
    var out: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer out.deinit();
    codegen.printEntrypointModule("issue_13578", &.{}, &out.writer) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.TestUnexpectedResult,
    };
    const ir = out.written();

    // `make` is the one procedure returning `Inner` through a result pointer.
    // It writes the 25 bytes up to and including `Inner`'s discriminant.
    var make: ?[]const u8 = null;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ") or std.mem.find(u8, line, " sret(") == null) continue;
        const at = std.mem.findScalar(u8, line, '@') orelse continue;
        try std.testing.expect(make == null);
        make = line[at .. std.mem.findScalarPos(u8, line, at, '(') orelse continue];
    }
    const callee = make orelse return error.TestUnexpectedResult;
    const written = 25;

    // Every copy out of the buffer `make` returned into reads only bytes it
    // wrote.
    var calls: usize = 0;
    var result: ?[]const u8 = null;
    lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) result = null;
        if (std.mem.find(u8, line, "call ") != null and std.mem.find(u8, line, callee) != null and !std.mem.startsWith(u8, line, "define ")) {
            const args = line[(std.mem.find(u8, line, callee) orelse continue) + callee.len ..];
            result = localName(args);
            calls += 1;
            continue;
        }
        if (result) |buffer| {
            if (copyFrom(line, buffer)) |len| {
                if (len > written) std.debug.print("copies {d} bytes out of the {d} that {s} wrote: {s}\n", .{ len, written, callee, std.mem.trim(u8, line, " ") });
                try std.testing.expect(len <= written);
            }
        }
    }
    try std.testing.expect(calls > 0);
}

test "a tag union built around a returned tag union copies only the bytes the call wrote" {
    // `Inner` is 32 bytes with its 1-byte discriminant at byte 24, so its
    // last 7 bytes are alignment padding. `Ok(make(n))` puts it at the start
    // of a 40-byte `Try`, whose discriminant follows at byte 32.
    try harness.runLoweredInspection(
        \\Inner : [A(U64, U64, U64), B(Str)]
        \\make : U64 -> Inner
        \\make = |n| if n > 5 A(n, n * 2, n * 3) else B(n.to_str())
        \\main! = |args| {
        \\    r : Try(Inner, Str)
        \\    r = if args.len() > 100 Err("x") else Ok(make(args.len()))
        \\    match r {
        \\        Ok(A(a, _, _)) => echo!(a.to_str())
        \\        Ok(B(s)) => echo!(s)
        \\        Err(e) => echo!(e)
        \\    }
        \\    Ok({})
        \\}
    , .{}, inspect);
}

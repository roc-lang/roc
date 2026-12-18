//! A function's DWARF `DW_AT_decl_line` is the line of its definition (or of
//! its type annotation), not the line its body starts on.
const std = @import("std");
const backend = @import("backend");
const lir = @import("lir");
const layout = @import("layout");
const harness = @import("lower_to_lir_harness.zig");

/// The harness puts the app body after a 7-line header.
const header_lines = 7;

const app_body =
    \\same_line : U64 -> U64
    \\same_line = |n| n * 3 + 1
    \\
    \\next_line : U64 -> U64
    \\next_line = |n|
    \\    n * 5 + 2
    \\
    \\match_body : U64 -> U64
    \\match_body = |n|
    \\    match n % 3 {
    \\        0 => n + 7
    \\        1 => n * 5
    \\        _ => n - 1
    \\    }
    \\
    \\main! = |args| {
    \\    n = args.len() + 1000
    \\    echo!((same_line(n) + next_line(n) + match_body(n)).to_str())
    \\    Ok({})
    \\}
;

const Expected = struct {
    name: []const u8,
    annotation_line: u32,
    definition_line: u32,
};

const expected = [_]Expected{
    .{ .name = "same_line", .annotation_line = 1 + header_lines, .definition_line = 2 + header_lines },
    .{ .name = "next_line", .annotation_line = 4 + header_lines, .definition_line = 5 + header_lines },
    .{ .name = "match_body", .annotation_line = 8 + header_lines, .definition_line = 9 + header_lines },
};

fn readUleb(bytes: []const u8, pos: *usize) u64 {
    var result: u64 = 0;
    var shift: u6 = 0;
    while (true) {
        const byte = bytes[pos.*];
        pos.* += 1;
        result |= @as(u64, byte & 0x7f) << shift;
        if (byte & 0x80 == 0) return result;
        shift += 7;
    }
}

fn endsWithName(debug_name: []const u8, name: []const u8) bool {
    if (!std.mem.endsWith(u8, debug_name, name)) return false;
    if (debug_name.len == name.len) return true;
    return debug_name[debug_name.len - name.len - 1] == '.';
}

test "issue 13608: a function's DWARF decl_line is the line it is defined on" {
    try harness.expectLirInspection(app_body, struct {
        fn inspect(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
            const allocator = std.testing.allocator;
            var compiler = backend.dev.ObjectFileCompiler.init(allocator);
            var pieces = compiler.compileToPieces(store, layouts, &.{}, &.{}, store.getProcSpecs(), .x64linux) catch return error.Internal;
            defer pieces.deinit();
            var composed = compiler.composeObject(&.{&pieces}, .x64linux, .{ .roots = null }) catch return error.Internal;
            defer composed.deinit();
            const object = composed.object_bytes;

            for (expected) |want| {
                var found = false;
                for (store.getProcSpecs(), 0..) |spec, index| {
                    const id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(index));
                    const debug_name = store.procDebugName(id) orelse continue;
                    if (!endsWithName(debug_name, want.name)) continue;
                    var symbol_buffer: [lir.ProcIdentity.symbol_name_len]u8 = undefined;
                    const symbol = spec.identity.writeSymbolName(&symbol_buffer);
                    // The subprogram DIE: name, linkage name, low_pc, high_pc,
                    // decl_file, decl_line.
                    var entry_buffer: [256]u8 = undefined;
                    const entry = std.fmt.bufPrint(&entry_buffer, "{s}\x00{s}\x00", .{ debug_name, symbol }) catch return error.Internal;
                    const entry_start = std.mem.find(u8, object, entry) orelse continue;
                    var pos = entry_start + entry.len + 8 + 8;
                    _ = readUleb(object, &pos);
                    const decl_line: u32 = @intCast(readUleb(object, &pos));
                    if (decl_line != want.annotation_line and decl_line != want.definition_line) {
                        std.debug.print(
                            "{s}: DW_AT_decl_line is {d}, expected its definition (line {d}) or annotation (line {d})\n",
                            .{ want.name, decl_line, want.definition_line, want.annotation_line },
                        );
                        return error.TestUnexpectedResult;
                    }
                    found = true;
                }
                if (!found) {
                    std.debug.print("{s}: no DWARF subprogram found\n", .{want.name});
                    return error.TestUnexpectedResult;
                }
            }
        }
    }.inspect);
}

const nested_body =
    \\outer : U64 -> U64
    \\outer = |n| {
    \\    inner = |m|
    \\        m * 7 + n
    \\    inner(n) + inner(n + 1)
    \\}
    \\
    \\main! = |args| {
    \\    echo!(outer(args.len()).to_str())
    \\    Ok({})
    \\}
;

/// Every source location a procedure or an inlined function's debug entry
/// names when `nested_body` lowers with `strategy`. `outer` and its local
/// `inner` are named at their lambdas (`|n|` and `|m|`), never at their bodies
/// (`{` and `m * 7 + n`), whether or not they were inlined.
fn expectNestedLocatedAtDefinitions(strategy: @import("base").SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.expectLirInspectionWithOptions(nested_body, .{ .specialization_strategy = strategy }, struct {
        fn inspect(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
            var locs: std.ArrayList(@import("base").SourceLoc) = .empty;
            defer locs.deinit(std.testing.allocator);
            for (0..store.getProcSpecs().len) |index| {
                try locs.append(std.testing.allocator, store.procLoc(@fromBackingInt(@intCast(index))));
            }
            for (0..store.bodyOwnedInlineScopeCount()) |index| {
                try locs.append(std.testing.allocator, store.inlineScope(.fromRow(@intCast(index))).source_loc);
            }

            const outer_lambda = .{ 2 + header_lines, 9 };
            const outer_body = .{ 2 + header_lines, 13 };
            const inner_lambda = .{ 3 + header_lines, 13 };
            const inner_body = .{ 4 + header_lines, 9 };
            var outer_located = false;
            var inner_located = false;
            for (locs.items) |loc| {
                if (!loc.hasLocation()) continue;
                const at = .{ loc.line, loc.column };
                if (std.meta.eql(at, outer_body) or std.meta.eql(at, inner_body)) {
                    std.debug.print("a function is located at its body, {d}:{d}\n", .{ loc.line, loc.column });
                    return error.TestUnexpectedResult;
                }
                if (std.meta.eql(at, outer_lambda)) outer_located = true;
                if (std.meta.eql(at, inner_lambda)) inner_located = true;
            }
            try std.testing.expect(outer_located);
            try std.testing.expect(inner_located);
        }
    }.inspect);
}

test "issue 13608: lambda-set specialized procedures are located at their lambdas" {
    try expectNestedLocatedAtDefinitions(.lss);
}

test "issue 13608: boxy procedures are located at their lambdas" {
    try expectNestedLocatedAtDefinitions(.boxy);
}

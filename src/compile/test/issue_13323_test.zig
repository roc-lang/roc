//! repro for https://github.com/roc-lang/roc/issues/13323
//!
//! A function that builds a list of many interpolated strings must not reach
//! LLVM's code generation as one basic block whose length grows with the list.
//! LLVM's SelectionDAG list schedulers are superlinear in block size, so such a
//! block costs minutes of `roc build --opt=speed` time. The block measured is
//! the one code generation receives: after optimization has inlined the
//! builtins into it, and after the block budget has cut long blocks.
const std = @import("std");
const builtin = @import("builtin");
const eval = @import("eval");
const lir = @import("lir");
const llvm_codegen = @import("llvm_codegen");
const llvm_compile = @import("llvm_compile");
const harness = @import("lower_to_lir_harness.zig");

const small_list = 200;
const large_list = 800;

/// The longest run of instructions in one basic block of the printed module.
/// Static allocas are skipped: they only reserve frame space and emit no code.
fn longestBlock(ir: []const u8) usize {
    var longest: usize = 0;
    var current: usize = 0;
    var in_function = false;
    var lines = std.mem.splitScalar(u8, ir, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, line, "define ")) {
            in_function = true;
            current = 0;
            continue;
        }
        if (!in_function or line.len == 0) continue;
        if (line[0] != ' ' and line[0] != '\t') {
            longest = @max(longest, current);
            current = 0;
            if (line[0] == '}') in_function = false;
            continue;
        }
        if (std.mem.find(u8, line, " = alloca ") == null) current += 1;
    }
    return longest;
}

var measured_block: usize = 0;

/// Compiles the lowered program with LLVM at `--opt=speed` and measures the
/// module code generation received.
fn measure(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const store = &lowered.lir_result.store;
    const roots = lowered.lir_result.root_procs.items;
    const entrypoints = try allocator.alloc(llvm_codegen.MonoLlvmCodeGen.Entrypoint, roots.len);
    defer allocator.free(entrypoints);
    const names = try allocator.alloc([]u8, roots.len);
    defer allocator.free(names);
    var built: usize = 0;
    defer for (names[0..built]) |name| allocator.free(name);
    defer for (entrypoints[0..built]) |entrypoint| allocator.free(entrypoint.arg_layouts);
    for (roots, entrypoints, names, 0..) |root, *entrypoint, *name, i| {
        name.* = try std.fmt.allocPrint(allocator, "issue_13323_root_{d}", .{i});
        errdefer allocator.free(name.*);
        entrypoint.* = .{
            .symbol_name = name.*,
            .proc = root,
            .arg_layouts = try eval.InspectedRun.mainProcArgLayouts(allocator, store, root),
            .ret_layout = store.getProcSpec(root).ret_layout,
        };
        built += 1;
    }

    var bitcode = generate: {
        var codegen = llvm_codegen.MonoLlvmCodeGen.initForLinkedObject(allocator, store, builtin.target);
        defer codegen.deinit();
        codegen.layout_store = &lowered.lir_result.layouts;
        break :generate codegen.generateEntrypointModule("issue_13323", entrypoints) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => {
                std.debug.print("LLVM module generation failed: {t}\n", .{err});
                return error.TestUnexpectedResult;
            },
        };
    };
    defer bitcode.deinit();

    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "codegen.ll", .data = "" });
    const ir_path = try tmp.dir.realPathFileAlloc(io, "codegen.ll", allocator);
    defer allocator.free(ir_path);
    const ir_path_z = try allocator.dupeSentinel(u8, ir_path, 0);
    defer allocator.free(ir_path_z);

    var compile_options = eval.InspectedRun.llvmCompileOptions(allocator, lowered.target_usize, .O3) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => {
            std.debug.print("LLVM compile options failed: {t}\n", .{err});
            return error.TestUnexpectedResult;
        },
    };
    defer compile_options.deinit(allocator);
    compile_options.options.codegen_ir_path = ir_path_z.ptr;
    var diagnostic = llvm_compile.compile.Diagnostic.init(allocator);
    defer diagnostic.deinit();
    compile_options.options.diagnostic = &diagnostic;
    const object = llvm_compile.compileBitcodeModulesToObject(allocator, io, &.{bitcode.bitcode}, compile_options.options) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => {
            std.debug.print("LLVM compile failed: {t}: {s}\n", .{ err, diagnostic.message orelse "" });
            return error.TestUnexpectedResult;
        },
    };
    allocator.free(object);

    const ir = tmp.dir.readFileAlloc(io, "codegen.ll", allocator, .unlimited) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        else => {
            std.debug.print("reading the code generation IR failed: {t}\n", .{err});
            return error.TestUnexpectedResult;
        },
    };
    defer allocator.free(ir);
    measured_block = longestBlock(ir);
}

/// The issue's program: `greet` builds a list of `elements` interpolated
/// strings and joins them.
fn longestBlockAt(elements: usize) (std.Io.Writer.Error || harness.LowerToLirHarnessError)!usize {
    var app: std.Io.Writer.Allocating = .init(std.testing.allocator);
    defer app.deinit();
    try app.writer.writeAll("greet : Str -> Str\ngreet = |name| {\n    parts = [\n");
    for (0..elements) |i| try app.writer.print("        \"line {d} for ${{name}} and some literal text\",\n", .{i});
    try app.writer.writeAll(
        \\    ]
        \\    Str.join_with(parts, "\n")
        \\}
        \\
        \\main! = |args| {
        \\    echo!("${Str.inspect(greet(List.len(args).to_str()).count_utf8_bytes())}\n")
        \\    Ok({})
        \\}
    );
    try harness.runLoweredInspection(app.written(), .{ .inline_mode = .wrappers }, measure);
    return measured_block;
}

test "issue 13323: quadrupling interpolated list elements at most doubles the longest basic block" {
    const at_small = try longestBlockAt(small_list);
    const at_large = try longestBlockAt(large_list);

    try std.testing.expect(at_small > 0);
    // Past a few thousand instructions a longer block only costs LLVM's
    // schedulers more time, so the longest block stays bounded as the list
    // grows rather than growing with it.
    if (at_large > 2 * at_small) {
        std.debug.print("longest block: {d} instructions at {d} elements, {d} at {d}\n", .{
            at_small,
            small_list,
            at_large,
            large_list,
        });
        return error.TestUnexpectedResult;
    }
}

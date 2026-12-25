//! Regression test for https://github.com/roc-lang/roc/issues/11899.
//!
//! Compile-time evaluation never calls a platform (hosted) function. Checking
//! keeps every hosted call out of compile-time roots, and the evaluators do
//! not depend on it: each one stops at a hosted call instead of dispatching
//! it. These tests hand each evaluator a root that makes one.

const std = @import("std");
const builtin = @import("builtin");
const backend = @import("backend");
const base = @import("base");
const builtins = @import("builtins");
const layout = @import("layout");
const lir = @import("lir");
const roc_target = @import("roc_target");

const CompileTimeHost = @import("../compile_time_host.zig");
const CompilerHost = @import("../compiler_host.zig");
const Interpreter = @import("../interpreter.zig").Interpreter;

const Allocator = std.mem.Allocator;
const HostLirCodeGen = backend.HostLirCodeGen;
const HostSplice = backend.dev.HostSplice;

const hosted_symbol = "roc_fx_test";
const unavailable_message = "hosted function `" ++ hosted_symbol ++ "` is not available while evaluating at compile time";

/// A root that returns the `I64` a hosted function gives it.
const HostedCallProgram = struct {
    store: lir.LirStore,
    layouts: layout.Store,
    root: lir.LIR.LirProcSpecId,

    fn init(allocator: Allocator) Allocator.Error!HostedCallProgram {
        var store = lir.LirStore.init(allocator);
        errdefer store.deinit();
        var layouts = try layout.Store.init(allocator, base.target.TargetUsize.native);
        errdefer layouts.deinit();

        const hosted = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(1),
            .args = lir.LIR.LocalSpan.empty(),
            .ret_layout = .i64,
            .hosted = .some(.{ .symbol = try store.insertString(hosted_symbol), .dispatch_index = 0 }),
        }, .none);
        const result = try store.addLocal(.{ .layout_idx = .i64 });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const call = try store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = hosted,
            .args = lir.LIR.LocalSpan.empty(),
            .next = ret,
        } }, .test_fixture);
        const root = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = lir.LIR.ProcIdentity.forTest(2),
            .args = lir.LIR.LocalSpan.empty(),
            .body = .some(call),
            .ret_layout = .i64,
            .frame_locals = try store.addLocalSpan(&.{result}),
        }, .none);
        return .{ .store = store, .layouts = layouts, .root = root };
    }

    fn deinit(self: *HostedCallProgram) void {
        self.layouts.deinit();
        self.store.deinit();
    }

    fn initCodeGen(self: *HostedCallProgram, allocator: Allocator) Allocator.Error!HostLirCodeGen {
        return HostLirCodeGen.init(allocator, &self.store, &self.layouts, .{}, roc_target.host_cpu.level());
    }
};

/// A native image and the host it runs under: the compile-time evaluator's
/// own, watching how the image calls `roc_crashed`.
const CompileTimeRun = struct {
    codegen: *const HostLirCodeGen,
    executable: *const backend.ExecutableMemory,
    host: CompileTimeHost,
    host_crashed: *const fn (*builtins.host_abi.RocOps, [*]const u8, usize) callconv(.c) void = undefined,
    crashed_frame: usize = 0,

    fn init(codegen: *const HostLirCodeGen, executable: *const backend.ExecutableMemory) CompileTimeRun {
        return .{ .codegen = codegen, .executable = executable, .host = CompileTimeHost.init(std.testing.allocator) };
    }

    fn deinit(self: *CompileTimeRun) void {
        self.host.deinit();
    }

    /// Call the code at `offset` and expect it to crash as a hosted call does
    /// at compile time.
    fn expectUnavailable(self: *CompileTimeRun, offset: usize) (base.eval_stack.Error || error{ TestUnexpectedResult, TestExpectedEqual })!void {
        const ops = self.host.ops();
        self.host_crashed = ops.roc_crashed;
        ops.roc_crashed = watchCrash;
        self.host.resetForRun();
        self.host.code = .{ .context = self, .classify = classify };

        var call: Call = .{ .run = self, .offset = offset };
        var crash_boundary = self.host.enterCrashBoundary();
        const entered = builtins.in_process_host.enter(ops, null);
        const ran = crash_boundary.run(Call, &call, Call.call);
        builtins.in_process_host.leave(entered);
        crash_boundary.deinit();
        _ = try ran;

        try std.testing.expectEqual(CompileTimeHost.Termination.crashed, self.host.termination);
        try std.testing.expectEqual(@as(usize, 1), self.host.events.items.len);
        try std.testing.expectEqualStrings(unavailable_message, self.host.events.items[0].crashed);
        // A function entered with the stack the x86_64 ABIs require pushes its
        // frame pointer at a multiple of 16.
        if (builtin.cpu.arch == .x86_64) try std.testing.expectEqual(@as(usize, 0), self.crashed_frame % 16);
    }

    /// The failure is reported at a statement of `proc`, which made the call.
    fn expectFailedIn(self: *const CompileTimeRun, proc: lir.LIR.LirProcSpecId) error{TestUnexpectedResult}!void {
        const failure = self.host.failure orelse return error.TestUnexpectedResult;
        const region = self.regionOf(failure.source orelse return error.TestUnexpectedResult) orelse return error.TestUnexpectedResult;
        try std.testing.expect(region.kind == .proc and region.kind.proc == proc);
    }

    const Call = struct {
        run: *CompileTimeRun,
        offset: usize,

        fn call(self: *Call) void {
            var result: i64 = 0;
            self.run.host.entry_frame = @frameAddress();
            self.run.executable.callRocABIAt(self.offset, @ptrCast(&result), null);
        }
    };

    fn watchCrash(ops: *builtins.host_abi.RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const host: *CompileTimeHost = @ptrCast(@alignCast(ops.env));
        const self: *CompileTimeRun = @fieldParentPtr("host", host);
        self.crashed_frame = @frameAddress();
        self.host_crashed(ops, bytes, len);
    }

    /// The region of the image's code the call returning to `return_address`
    /// is in.
    fn regionOf(self: *const CompileTimeRun, return_address: usize) ?HostLirCodeGen.CodeRegion {
        const start = @intFromPtr(self.executable.codePtr());
        if (return_address <= start) return null;
        const offset = return_address - 1 - start;
        for (self.codegen.codeRegions()) |region| {
            if (offset >= region.start and offset < region.end) return region;
        }
        return null;
    }

    fn classify(context: *const anyopaque, return_address: usize) CompileTimeHost.CallLocation {
        const self: *const CompileTimeRun = @ptrCast(@alignCast(context));
        const region = self.regionOf(return_address) orelse return .outside;
        return if (region.kind == .proc) .source else .generated;
    }
};

test "issue 11899: native execution without a hosted symbol resolver crashes at a hosted call" {
    if (comptime !backend.host_lir_codegen_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var program = try HostedCallProgram.init(allocator);
    defer program.deinit();
    var codegen = try program.initCodeGen(allocator);
    defer codegen.deinit();
    try codegen.compileAllProcSpecs(program.store.getProcSpecs());
    const entry = try codegen.generateEntrypointWrapper("hosted_call_root", program.root, &.{}, .i64);
    try codegen.finishImage();
    var executable = try backend.ExecutableMemory.initWithEntryOffset(codegen.getGeneratedCode(), 0);
    defer executable.deinit();

    var run = CompileTimeRun.init(&codegen, &executable);
    defer run.deinit();
    try run.expectUnavailable(entry.offset);
    try run.expectFailedIn(program.root);
}

test "issue 11899: object code spliced for compile-time evaluation crashes at a hosted call" {
    if (comptime !backend.host_lir_codegen_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var program = try HostedCallProgram.init(allocator);
    defer program.deinit();
    var codegen = try program.initCodeGen(allocator);
    defer codegen.deinit();
    codegen.generation_mode = .object_file;
    try codegen.compileAllProcSpecs(program.store.getProcSpecs());
    codegen.generation_mode = .native_execution;
    const entry = try codegen.generateEntrypointWrapper("hosted_call_root", program.root, &.{}, .i64);
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    try splice.generateHostedStubs(&codegen);
    try codegen.finishImage();
    var executable = try splice.link(&codegen);
    defer executable.deinit();

    var run = CompileTimeRun.init(&codegen, &executable);
    defer run.deinit();
    try run.expectUnavailable(entry.offset);
    try run.expectFailedIn(program.root);
}

test "issue 11899: a hosted function held in spliced data crashes when it is called" {
    if (comptime !backend.host_lir_codegen_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var program = try HostedCallProgram.init(allocator);
    defer program.deinit();
    var codegen = try program.initCodeGen(allocator);
    defer codegen.deinit();
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    try splice.addDataItems(&.{.{
        .name = "function_value",
        .bytes = &(@as([@sizeOf(usize)]u8, @splat(0))),
        .alignment = @alignOf(usize),
        .symbol_offset = 0,
        .relocations = &.{.{ .offset = 0, .name = hosted_symbol, .addend = 0, .function = true }},
    }});
    try splice.generateHostedStubs(&codegen);
    try codegen.finishImage();
    var executable = try splice.link(&codegen);
    defer executable.deinit();
    const held = std.mem.readInt(usize, executable.memory[splice.data_offsets.get("function_value").?..][0..@sizeOf(usize)], .little);

    var run = CompileTimeRun.init(&codegen, &executable);
    defer run.deinit();
    try run.expectUnavailable(held - @intFromPtr(executable.codePtr()));
}

fn interpretHostedCall() (Allocator.Error || Interpreter.Error)!void {
    const allocator = std.testing.allocator;
    var program = try HostedCallProgram.init(allocator);
    defer program.deinit();
    var host = CompilerHost.init(allocator);
    defer host.deinit();
    var static_strings = try Interpreter.buildStaticStrings(allocator, &program.store);
    defer static_strings.deinit();
    var interpreter = try Interpreter.init(allocator, &program.store, &program.layouts, static_strings.view(), host.ops());
    defer interpreter.deinit();
    host.bindInterpreter(&interpreter);
    _ = try interpreter.eval(.{ .proc_id = program.root, .ret_layout = .i64 });
}

test "issue 11899: the interpreter reports a hosted call with no hosted functions as an invariant violation" {
    try base.death_test.expectPanic("hosted call index 0 out of bounds", interpretHostedCall, .{});
}

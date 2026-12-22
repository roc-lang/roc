//! Regression test for https://github.com/roc-lang/roc/issues/14057.
//!
//! `Str.contains` compiled by the LLVM and wasm backends must search in time
//! linear in the haystack and needle, as the builtin's Two-Way search does.
//! Each test compiles `Str.contains` of `n` copies of "a" and a needle of
//! `n / 2` copies of "a" followed by "b" (a periodic needle that matches a
//! long prefix at every candidate position) at three doubling sizes, runs
//! the compiled root, and counts the user-space instructions the run alone
//! retires. Doubling n may at most roughly double the increase. A search
//! that rescans the needle at every candidate position quadruples it.

const std = @import("std");
const builtin = @import("builtin");
const backend = @import("backend");
const builtins = @import("builtins");
const collections = @import("collections");
const llvm_compile = @import("llvm_compile");

const Inspected = @import("../inspected.zig");
const InspectedRun = @import("../inspected_run.zig");
const RuntimeHostEnv = @import("../runtime_host.zig");
const object_image = @import("../object_image.zig");
const WasmRunner = @import("../wasm_runner.zig");

const linux = std.os.linux;

/// A user-space instruction counter for the calling thread.
const InstructionCounter = struct {
    fd: linux.fd_t,

    fn open() error{InstructionCounterUnavailable}!InstructionCounter {
        var attr: linux.perf_event_attr = .{
            .type = .HARDWARE,
            .config = @backingInt(linux.PERF.COUNT.HW.INSTRUCTIONS),
            .flags = .{ .disabled = true, .exclude_kernel = true, .exclude_hv = true },
        };
        const rc = linux.perf_event_open(&attr, 0, -1, -1, linux.PERF.FLAG.FD_CLOEXEC);
        if (linux.errno(rc) != .SUCCESS) return error.InstructionCounterUnavailable;
        return .{ .fd = @intCast(rc) };
    }

    fn close(self: InstructionCounter) void {
        _ = linux.close(self.fd);
    }

    fn start(self: InstructionCounter) void {
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.RESET, 0);
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.ENABLE, 0);
    }

    fn stop(self: InstructionCounter) error{InstructionCounterUnavailable}!u64 {
        _ = linux.ioctl(self.fd, linux.PERF.EVENT_IOC.DISABLE, 0);
        var count: u64 = 0;
        const rc = linux.read(self.fd, std.mem.asBytes(&count), @sizeOf(u64));
        if (linux.errno(rc) != .SUCCESS or rc != @sizeOf(u64)) return error.InstructionCounterUnavailable;
        return count;
    }
};

fn containsSource(buf: []u8, n: usize) std.fmt.BufPrintError![]const u8 {
    return std.fmt.bufPrint(buf,
        \\{{
        \\    n = {d}
        \\    Str.contains(Str.repeat("a", n), Str.concat(Str.repeat("a", n // 2), "b"))
        \\}}
    , .{n});
}

/// Fail unless the instruction counts at three doubling sizes grow linearly:
/// linear work doubles the increase when n doubles (a quarter more is allowed
/// for allocator noise), while work proportional to n * needle length
/// quadruples it.
fn expectLinearGrowth(backend_name: []const u8, sizes: [3]usize, counts: [3]u64) error{ TestUnexpectedResult, StrContainsGrewSuperlinearly }!void {
    try std.testing.expect(counts[1] > counts[0]);
    const first_stretch = counts[1] - counts[0];
    const second_stretch = counts[2] - counts[1];
    if (second_stretch * 4 > first_stretch * 10) {
        std.debug.print(
            "{s} Str.contains retired {d}, {d} and {d} instructions for n = {d}, {d} and {d}\n",
            .{ backend_name, counts[0], counts[1], counts[2], sizes[0], sizes[1], sizes[2] },
        );
        return error.StrContainsGrewSuperlinearly;
    }
}

test "issue 14057: LLVM Str.contains of a periodic needle grows linearly with the haystack" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;

    // Instruction counts are the measure; a machine that does not expose
    // hardware counters to this process cannot take it.
    const counter = InstructionCounter.open() catch return error.SkipZigTest;
    defer counter.close();

    const sizes = [_]usize{ 4096, 8192, 16384 };
    var counts: [3]u64 = undefined;
    for (sizes, &counts) |n, *count| {
        // Compile the root with the LLVM backend, then run it several times
        // and keep the fewest instructions one root call retired.
        var source_buf: [256]u8 = undefined;
        const source = try containsSource(&source_buf, n);
        const expected = "False";
        const allocator = std.testing.allocator;
        var compiled = try Inspected.compileInspectedProgramWithOptions(allocator, std.testing.io, .expr, source, &.{}, .{ .wasm = .skip });
        defer compiled.deinit(allocator);
        const lowered = &compiled.lowered;
        const store = &lowered.view.store;
        const layouts = &lowered.view.layouts;
        const main_proc = lowered.mainProc();

        var static_image = try backend.StaticDataImage.init(allocator, lowered.view.static_data);
        defer static_image.deinit();
        const addresses = try static_image.lirValueAddresses(allocator, lowered.view.static_data_value_count);
        defer allocator.free(addresses);
        const static_procs = try @import("static_data").collectReferencedProcs(allocator, lowered.view.static_data);
        defer allocator.free(static_procs);
        const static_helpers = try backend.collectRequiredRcHelpers(allocator, lowered.view.static_data);
        defer allocator.free(static_helpers);

        const proc = store.getProcSpec(main_proc);
        const arg_layouts = try InspectedRun.mainProcArgLayouts(allocator, store, main_proc);
        defer allocator.free(arg_layouts);

        const entrypoints = [_]llvm_compile.MonoLlvmCodeGen.Entrypoint{.{
            .symbol_name = "roc_eval_main",
            .proc = main_proc,
            .arg_layouts = arg_layouts,
            .ret_layout = proc.ret_layout,
        }};
        const bitcode = generate: {
            var codegen = llvm_compile.MonoLlvmCodeGen.init(allocator, store);
            codegen.layout_store = layouts;
            codegen.static_data_addresses = addresses;
            codegen.proc_symbol_mode = .lir_symbol;
            codegen.static_symbol_prefix = "roc_inspect_";
            codegen.static_data_procs = static_procs;
            codegen.static_data_rc_helpers = static_helpers;
            defer codegen.deinit();
            break :generate try codegen.generateEntrypointModule("roc_eval_module", entrypoints[0..]);
        };
        defer {
            var owned = bitcode;
            owned.deinit();
        }

        var compile_options = try InspectedRun.llvmCompileOptions(allocator, layouts.targetUsize(), llvm_compile.bindings.IrOptimizationLevel.O3);
        defer compile_options.deinit(allocator);
        const object_bytes = try llvm_compile.compileBitcodeModulesToObject(allocator, std.Options.debug_io, &.{bitcode.bitcode}, compile_options.options);
        defer allocator.free(object_bytes);

        var lib = try object_image.load(allocator, object_bytes);
        defer lib.deinit();
        // The program builds its strings at runtime, so its static data has no
        // function pointers to resolve.
        for (lowered.view.static_data) |data_export| for (data_export.relocations) |relocation| {
            try std.testing.expect(relocation.kind != .function_pointer);
        };

        const EntryFn = *const fn ([*]u8, ?*anyopaque) callconv(.c) void;
        const entry = lib.lookup(EntryFn, "roc_eval_main") orelse return error.TestUnexpectedResult;

        var runtime_env = RuntimeHostEnv.init(allocator);
        defer runtime_env.deinit();
        const arg_buffer = try InspectedRun.zeroedEntrypointArgBuffer(allocator, layouts, arg_layouts);
        defer if (arg_buffer) |buf| allocator.free(buf);
        const size_align = layouts.layoutSizeAlign(layouts.getLayout(proc.ret_layout));
        const ret_buf = try allocator.alignedAlloc(u8, collections.max_roc_alignment, @max(size_align.size, 1));
        defer allocator.free(ret_buf);

        const entered = builtins.in_process_host.enter(runtime_env.get_ops(), null);
        defer builtins.in_process_host.leave(entered);

        var fewest: u64 = std.math.maxInt(u64);
        for (0..3) |_| {
            @memset(ret_buf, 0);
            counter.start();
            entry(ret_buf.ptr, if (arg_buffer) |buf| @ptrCast(buf.ptr) else null);
            const instructions = try counter.stop();
            try std.testing.expectEqual(RuntimeHostEnv.CrashState.did_not_crash, runtime_env.crashState());
            const output = try InspectedRun.copyReturnedRocStr(allocator, layouts, proc.ret_layout, ret_buf.ptr, runtime_env.get_ops());
            defer allocator.free(output);
            try std.testing.expectEqualStrings(expected, output);
            fewest = @min(fewest, instructions);
        }
        count.* = fewest;
    }
    try expectLinearGrowth("LLVM", sizes, counts);
}

test "issue 14057: wasm Str.contains of a periodic needle grows linearly with the haystack" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;

    const counter = InstructionCounter.open() catch return error.SkipZigTest;
    defer counter.close();

    // The wasm module runs in an interpreter, so smaller sizes keep a
    // quadratic search's cost bounded.
    const sizes = [_]usize{ 1024, 2048, 4096 };
    var counts: [3]u64 = undefined;
    for (sizes, &counts) |n, *count| {
        // Count the instructions the wasm module's run retires:
        // instantiation, which does not depend on the strings' lengths, and
        // the root call.
        var source_buf: [256]u8 = undefined;
        const source = try containsSource(&source_buf, n);
        const expected = "False";
        const allocator = std.testing.allocator;
        var compiled = try Inspected.compileInspectedProgramWithOptions(allocator, std.testing.io, .expr, source, &.{}, .{});
        defer compiled.deinit(allocator);
        const lowered = &compiled.lowered;
        const module = try InspectedRun.generateWasmModule(allocator, .{
            .store = &lowered.view.store,
            .layouts = &lowered.view.layouts,
            .erased_capture_prefix = 0,
            .main_proc = lowered.mainProc(),
            .static_data = lowered.view.static_data,
            .static_data_value_count = lowered.view.static_data_value_count,
        }, .default);
        defer allocator.free(module.wasm_bytes);

        counter.start();
        const result = try WasmRunner.runWasmOutcomeWithStats(allocator, module.wasm_bytes, module.heap_base, module.has_imports);
        defer result.deinitEvents(allocator);
        const instructions = try counter.stop();
        switch (result.outcome) {
            .returned => |output| {
                defer allocator.free(output);
                try std.testing.expectEqualStrings(expected, output);
            },
            .crashed => |message| {
                defer allocator.free(message);
                return error.TestUnexpectedResult;
            },
        }
        count.* = instructions;
    }
    try expectLinearGrowth("wasm", sizes, counts);
}

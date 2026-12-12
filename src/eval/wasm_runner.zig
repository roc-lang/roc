//! WebAssembly execution runner for eval and REPL.
//!
//! Provides the platform runtime callbacks and memory management for running
//! Roc expressions compiled to WebAssembly via the Bytebox runtime.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const builtins = @import("builtins");
const bytebox = @import("bytebox");
const collections = @import("collections");
const HostEvent = @import("runtime_host.zig").HostEvent;
const i128h = builtins.compiler_rt_128;
const is_freestanding = builtin.target.os.tag == .freestanding;

/// Infrastructure failures that can prevent a WebAssembly evaluation from
/// producing a semantic outcome.
pub const WasmOutcomeError = error{
    WasmExecFailed,
    OutOfMemory,
};

const debugPrint = if (is_freestanding)
    struct {
        fn print(comptime _: []const u8, _: anytype) void {}
    }.print
else
    struct {
        fn print(comptime fmt: []const u8, args: anytype) void {
            std.debug.print(fmt, args);
        }
    }.print;

fn readIntLittle(comptime T: type, buffer: []const u8, offset: usize) T {
    const UInt = @Int(.unsigned, @bitSizeOf(T));
    var result: UInt = 0;
    var i: usize = 0;
    while (i < @sizeOf(T)) : (i += 1) {
        result |= @as(UInt, buffer[offset + i]) << @intCast(i * 8);
    }
    return @bitCast(result);
}

fn writeIntLittle(comptime T: type, buffer: []u8, offset: usize, value: T) void {
    const UInt = @Int(.unsigned, @bitSizeOf(T));
    var remaining: UInt = @bitCast(value);
    var i: usize = 0;
    while (i < @sizeOf(T)) : (i += 1) {
        buffer[offset + i] = @intCast(remaining & 0xff);
        remaining >>= 8;
    }
}

/// The `len` bytes of linear memory at `ptr`. Generated code only hands the
/// host addresses inside its linear memory, so the range is computed in 64
/// bits and a range past the end is a compiler invariant violation.
fn guestBytes(mem_slice: []u8, ptr: u32, len: u32) []u8 {
    if (@as(u64, ptr) + len > mem_slice.len) {
        base.invariant("wasm runner invariant violated: generated code referenced linear memory [{d}, {d}+{d}) beyond its length {d}", .{ ptr, ptr, len, mem_slice.len });
    }
    return mem_slice[ptr..][0..len];
}

/// A wasm32 address or length passed through an `i32` parameter.
fn guestU32(val: bytebox.Val) u32 {
    return @bitCast(val.I32);
}

/// Pointer width in bytes for the wasm32 target this runner drives.
const wasm_word_size = 4;

/// Byte size of a RocStr header in wasm32 linear memory: `word_count`
/// pointer-sized words. The runner reads the root's RocStr result through it.
const wasm_roc_str_size = builtins.str.RocStr.word_count * wasm_word_size;

/// Largest length that fits in a small RocStr on wasm32 (the final byte holds
/// the small-string flag, so the inline bytes span the rest of the header).
const wasm_small_str_max_len = wasm_roc_str_size - 1;

/// Captures a wasm eval run's string output and host-observed allocation count.
pub const RunWasmStrResult = struct {
    output: []u8,
    allocation_count: u32,
};

/// Semantic result of invoking an inspect-wrapped WebAssembly root. The caller
/// owns the byte slice in either variant.
pub const RunWasmOutcome = union(enum) {
    returned: []u8,
    crashed: []u8,
};

/// WebAssembly evaluation outcome plus host-observed allocation count.
pub const RunWasmOutcomeResult = struct {
    outcome: RunWasmOutcome,
    events: []HostEvent,
    allocation_count: u32,

    pub fn deinitEvents(self: RunWasmOutcomeResult, allocator: std.mem.Allocator) void {
        for (self.events) |*event| event.deinit(allocator);
        allocator.free(self.events);
    }
};

const WasmRunState = struct {
    allocator: std.mem.Allocator,
    heap_ptr: u32,
    /// The end of the linear memory this host claimed through
    /// `memory.grow`. The program may grow memory itself (its runtime's
    /// page allocator does), so pages past this end belong to whoever grew
    /// them.
    owned_end: u32,
    allocation_count: u32 = 0,
    crashed: bool = false,
    crash_message: ?[]u8 = null,
    crash_message_oom: bool = false,
    events: std.ArrayListUnmanaged(HostEvent) = .empty,

    fn init(allocator: std.mem.Allocator, heap_base: u32) WasmRunState {
        return .{ .allocator = allocator, .heap_ptr = heap_base, .owned_end = heap_base };
    }

    fn deinit(self: *WasmRunState) void {
        if (self.crash_message) |message| self.allocator.free(message);
        for (self.events.items) |*event| event.deinit(self.allocator);
        self.events.deinit(self.allocator);
    }

    fn recordEvent(self: *WasmRunState, comptime tag: std.meta.Tag(HostEvent), message: []const u8) void {
        const owned = self.allocator.dupe(u8, message) catch @panic("out of memory recording wasm host event");
        self.events.append(self.allocator, @unionInit(HostEvent, @tagName(tag), owned)) catch {
            self.allocator.free(owned);
            @panic("out of memory recording wasm host event");
        };
    }

    fn recordCrash(self: *WasmRunState, message: []const u8) void {
        self.crashed = true;
        self.recordEvent(.crashed, message);
        if (self.crash_message) |old| {
            self.allocator.free(old);
            self.crash_message = null;
        }
        self.crash_message = self.allocator.dupe(u8, message) catch {
            self.crash_message_oom = true;
            return;
        };
        self.crash_message_oom = false;
    }

    fn takeCrashMessage(self: *WasmRunState) WasmOutcomeError![]u8 {
        if (self.crash_message) |message| {
            self.crash_message = null;
            return message;
        }
        if (self.crash_message_oom) return error.OutOfMemory;
        return error.WasmExecFailed;
    }

    fn takeEvents(self: *WasmRunState) std.mem.Allocator.Error![]HostEvent {
        const events = try self.events.toOwnedSlice(self.allocator);
        self.events = .empty;
        return events;
    }
};

fn crashedWasmResult(run_state: *WasmRunState) WasmOutcomeError!RunWasmOutcomeResult {
    const message = try run_state.takeCrashMessage();
    errdefer run_state.allocator.free(message);
    return .{
        .outcome = .{ .crashed = message },
        .events = try run_state.takeEvents(),
        .allocation_count = run_state.allocation_count,
    };
}

/// Executes a wasm module while preserving Roc crashes as semantic outcomes.
pub fn runWasmOutcomeWithStats(
    allocator: std.mem.Allocator,
    wasm_bytes: []const u8,
    heap_base: u32,
    has_imports: bool,
) WasmOutcomeError!RunWasmOutcomeResult {
    var run_state = WasmRunState.init(allocator, heap_base);
    defer run_state.deinit();

    var arena_impl = collections.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    var instance = try instantiate(allocator, arena_impl.allocator(), wasm_bytes, has_imports, &run_state);
    defer instance.destroy();
    const returned = try instance.invokeMain(&run_state) orelse return crashedWasmResult(&run_state);

    const str_ptr: u32 = @bitCast(returned.I32);
    const str_data = readWasmStr(instance.memoryAll(), str_ptr);
    const output = try allocator.dupe(u8, str_data);
    errdefer allocator.free(output);
    return .{
        .outcome = .{ .returned = output },
        .events = try run_state.takeEvents(),
        .allocation_count = run_state.allocation_count,
    };
}

/// How a raw run reads its root's result off the wasm return value.
pub const RawResult = union(enum) {
    /// The value itself, as four little-endian bytes.
    i32,
    /// The value itself, as eight little-endian bytes.
    i64,
    /// A pointer to this many bytes of linear memory.
    memory: u32,
    /// A pointer to a `RocStr`, whose text is returned.
    str,
};

/// Executes a wasm module whose `main` returns a value of `result`'s shape
/// and returns that value's bytes; a Roc crash is an error. The caller owns
/// the bytes.
pub fn runWasmRaw(
    allocator: std.mem.Allocator,
    wasm_bytes: []const u8,
    heap_base: u32,
    has_imports: bool,
    result: RawResult,
) WasmOutcomeError![]u8 {
    var run_state = WasmRunState.init(allocator, heap_base);
    defer run_state.deinit();

    var arena_impl = collections.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    var instance = try instantiate(allocator, arena_impl.allocator(), wasm_bytes, has_imports, &run_state);
    defer instance.destroy();
    const returned = try instance.invokeMain(&run_state) orelse {
        if (std.debug.runtime_safety) {
            if (run_state.crash_message) |message| debugPrint("wasm run crashed: {s}\n", .{message});
        }
        return error.WasmExecFailed;
    };
    switch (result) {
        .i32 => {
            const bytes = try allocator.alloc(u8, 4);
            std.mem.writeInt(u32, bytes[0..4], @bitCast(returned.I32), .little);
            return bytes;
        },
        .i64 => {
            const bytes = try allocator.alloc(u8, 8);
            std.mem.writeInt(u64, bytes[0..8], @bitCast(returned.I64), .little);
            return bytes;
        },
        .memory => |size| return allocator.dupe(u8, guestBytes(instance.memoryAll(), @bitCast(returned.I32), size)),
        .str => return allocator.dupe(u8, readWasmStr(instance.memoryAll(), @bitCast(returned.I32))),
    }
}

/// The bytes of the wasm32 `RocStr` at `str_ptr` in `mem_slice`.
pub fn readWasmStr(mem_slice: []u8, str_ptr: u32) []const u8 {
    const header = guestBytes(mem_slice, str_ptr, wasm_roc_str_size);
    const flag_byte = header[wasm_small_str_max_len];
    if (flag_byte & builtins.str.RocStr.small_str_flag != 0) {
        const sso_len: u32 = builtins.str.RocStr.smallStrLenFromFlagByte(flag_byte);
        if (sso_len > wasm_small_str_max_len) {
            base.invariant("wasm runner invariant violated: small RocStr at {d} has length {d}", .{ str_ptr, sso_len });
        }
        return header[0..sso_len];
    }
    const data_ptr = readIntLittle(u32, header, 0);
    const data_len = readIntLittle(u32, header, 2 * wasm_word_size);
    return guestBytes(mem_slice, data_ptr, data_len);
}

/// An instantiated module and the host import package it was given.
const Instance = struct {
    module_instance: *bytebox.ModuleInstance,
    env_imports: ?bytebox.ModuleImportPackage,

    fn destroy(self: *Instance) void {
        self.module_instance.destroy();
        if (self.env_imports) |*env_imports| env_imports.deinit();
    }

    fn memoryAll(self: *Instance) []u8 {
        return self.module_instance.memoryAll();
    }

    /// Call `main`; null when the run crashed through the host.
    fn invokeMain(self: *Instance, run_state: *WasmRunState) WasmOutcomeError!?bytebox.Val {
        const handle = self.module_instance.getFunctionHandle("main") catch |err| {
            if (std.debug.runtime_safety) {
                debugPrint("wasm get main handle failed: {s}\n", .{@errorName(err)});
            }
            return error.WasmExecFailed;
        };
        var returns: [1]bytebox.Val = undefined;
        self.module_instance.invoke(handle, &.{}, &returns, .{}) catch |err| {
            if (run_state.crashed) return null;
            if (std.debug.runtime_safety) {
                debugPrint("wasm invoke failed: {s}\n", .{@errorName(err)});
            }
            switch (err) {
                error.TrapUnreachable => base.invariant("wasm runner invariant violated: generated code executed an unreachable instruction", .{}),
                error.TrapDebug,
                error.TrapIndirectCallTypeMismatch,
                error.TrapIntegerDivisionByZero,
                error.TrapIntegerOverflow,
                error.TrapInvalidIntegerConversion,
                error.TrapInvalidResume,
                error.TrapNegativeDenominator,
                error.TrapOutOfBoundsMemoryAccess,
                error.TrapOutOfBoundsTableAccess,
                error.TrapStackExhausted,
                error.TrapUndefinedElement,
                error.TrapUninitializedElement,
                error.TrapUnknown,
                => return error.WasmExecFailed,
            }
            return error.WasmExecFailed;
        };
        if (run_state.crashed) return null;
        return returns[0];
    }
};

/// Decode and instantiate `wasm_bytes` with the evaluator's host imports.
fn instantiate(
    allocator: std.mem.Allocator,
    arena: std.mem.Allocator,
    wasm_bytes: []const u8,
    has_imports: bool,
    run_state: *WasmRunState,
) WasmOutcomeError!Instance {
    if (wasm_bytes.len == 0) return error.WasmExecFailed;

    var module_def = bytebox.createModuleDefinition(arena, .{}) catch return error.WasmExecFailed;
    module_def.decode(wasm_bytes) catch |err| {
        if (std.debug.runtime_safety) {
            debugPrint("wasm decode failed: {s}\n", .{@errorName(err)});
        }
        return error.WasmExecFailed;
    };

    var module_instance = bytebox.createModuleInstance(.Stack, module_def, arena) catch |err| {
        if (std.debug.runtime_safety) {
            debugPrint("wasm instance create failed: {s}\n", .{@errorName(err)});
        }
        return error.WasmExecFailed;
    };
    errdefer module_instance.destroy();

    if (has_imports) {
        var env_imports = bytebox.ModuleImportPackage.init("env", null, run_state, allocator) catch return error.WasmExecFailed;
        errdefer env_imports.deinit();

        // Compiler-rt intrinsics needed by merged builtins
        env_imports.addHostFunction("__multi3", &[_]bytebox.ValType{ .I32, .I64, .I64, .I64, .I64 }, &[_]bytebox.ValType{}, hostMulti3, null) catch return error.WasmExecFailed;
        env_imports.addHostFunction("__muloti4", &[_]bytebox.ValType{ .I32, .I64, .I64, .I64, .I64, .I32 }, &[_]bytebox.ValType{}, hostMuloti4, null) catch return error.WasmExecFailed;

        env_imports.addHostFunction(builtins.shim_symbols.roc_alloc, &[_]bytebox.ValType{ .I32, .I32 }, &[_]bytebox.ValType{.I32}, hostRocAlloc, run_state) catch return error.WasmExecFailed;
        env_imports.addHostFunction(builtins.shim_symbols.roc_dealloc, &[_]bytebox.ValType{ .I32, .I32 }, &[_]bytebox.ValType{}, hostRocDealloc, null) catch return error.WasmExecFailed;
        env_imports.addHostFunction(builtins.shim_symbols.roc_realloc, &[_]bytebox.ValType{ .I32, .I32, .I32 }, &[_]bytebox.ValType{.I32}, hostRocRealloc, run_state) catch return error.WasmExecFailed;
        env_imports.addHostFunction(builtins.shim_symbols.roc_dbg, &[_]bytebox.ValType{ .I32, .I32 }, &[_]bytebox.ValType{}, hostRocDbg, run_state) catch return error.WasmExecFailed;
        env_imports.addHostFunction(builtins.shim_symbols.roc_expect_failed, &[_]bytebox.ValType{ .I32, .I32 }, &[_]bytebox.ValType{}, hostRocExpectFailed, run_state) catch return error.WasmExecFailed;
        env_imports.addHostFunction(builtins.shim_symbols.roc_crashed, &[_]bytebox.ValType{ .I32, .I32 }, &[_]bytebox.ValType{}, hostRocCrashed, run_state) catch return error.WasmExecFailed;

        const imports = [_]bytebox.ModuleImportPackage{env_imports};
        module_instance.instantiate(.{ .stack_size = 1024 * 256, .imports = &imports }) catch |err| {
            if (std.debug.runtime_safety) {
                debugPrint("wasm instantiate failed: {s}\n", .{@errorName(err)});
            }
            return error.WasmExecFailed;
        };
        return .{ .module_instance = module_instance, .env_imports = env_imports };
    }
    module_instance.instantiate(.{ .stack_size = 1024 * 256 }) catch |err| {
        if (std.debug.runtime_safety) {
            debugPrint("wasm instantiate failed: {s}\n", .{@errorName(err)});
        }
        return error.WasmExecFailed;
    };
    return .{ .module_instance = module_instance, .env_imports = null };
}

fn allocExtraBytes(alignment: u32) u32 {
    const ptr_width: u32 = 8;
    return if (alignment > ptr_width) alignment else ptr_width;
}

fn allocWasmData(state: *WasmRunState, module: *bytebox.ModuleInstance, alignment: u32, length: usize) u32 {
    state.allocation_count += 1;
    const align_val: u32 = if (alignment > 4) alignment else 4;
    const extra_bytes = allocExtraBytes(alignment);
    var alloc_ptr = (state.heap_ptr + align_val - 1) & ~(align_val - 1);
    var data_ptr = alloc_ptr + extra_bytes;
    var end: u64 = @as(u64, data_ptr) + length;
    if (end > state.owned_end) {
        // Claim new pages. When the program grew memory past this host's
        // pages, the allocation starts at the new pages instead.
        const current_len: u32 = @intCast(module.memoryAll().len);
        if (current_len != state.owned_end) {
            alloc_ptr = (current_len + align_val - 1) & ~(align_val - 1);
            data_ptr = alloc_ptr + extra_bytes;
            end = @as(u64, data_ptr) + length;
        }
        if (std.math.cast(u32, end) == null) @panic("wasm evaluator exhausted the wasm32 address space");
        const missing = end - current_len;
        const pages = (missing + 65535) / 65536;
        if (!module.memoryGrow(@intCast(pages))) @panic("wasm evaluator could not grow linear memory");
        state.owned_end = @intCast(module.memoryAll().len);
    }
    state.heap_ptr = @intCast(end);
    const buffer = module.memoryAll();
    writeIntLittle(u32, buffer, data_ptr - 8, @intCast(length));
    writeIntLittle(u32, buffer, data_ptr - 4, 1);
    return data_ptr;
}

// RocOps callbacks follow the platform C ABI: a leading *RocOps (the i32 pointer to the
// RocOps struct in linear memory, unused here) followed by the natural arguments, with the
// result returned directly rather than written back into an args struct.

fn hostRocAlloc(ctx: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, results: [*]bytebox.Val) error{}!void {
    const state: *WasmRunState = @ptrCast(@alignCast(ctx));
    const length: u32 = @bitCast(params[0].I32);
    const alignment: u32 = @bitCast(params[1].I32);
    const data_ptr = allocWasmData(state, module, alignment, length);
    results[0] = .{ .I32 = @bitCast(data_ptr) };
}

fn hostRocDealloc(_: ?*anyopaque, _: *bytebox.ModuleInstance, _: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {}

fn hostRocRealloc(ctx: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, results: [*]bytebox.Val) error{}!void {
    const state: *WasmRunState = @ptrCast(@alignCast(ctx));
    const old_data_ptr = guestU32(params[0]);
    const new_length = guestU32(params[1]);
    const alignment = guestU32(params[2]);
    // Every block `allocWasmData` returns is preceded by its length and
    // refcount words, so the old length sits 8 bytes before its data.
    if (old_data_ptr < 8) {
        base.invariant("wasm runner invariant violated: roc_realloc of {d}, which no roc_alloc returned", .{old_data_ptr});
    }
    const old_length = readIntLittle(u32, guestBytes(module.memoryAll(), old_data_ptr - 8, 4), 0);
    const data_ptr = allocWasmData(state, module, alignment, new_length);
    const buffer = module.memoryAll();
    const copy_len = @min(old_length, new_length);
    @memcpy(guestBytes(buffer, data_ptr, copy_len), guestBytes(buffer, old_data_ptr, copy_len));
    results[0] = .{ .I32 = @bitCast(data_ptr) };
}

/// The message a `roc_dbg`, `roc_expect_failed` or `roc_crashed` call passed.
fn hostMessage(module: *bytebox.ModuleInstance, params: [*]const bytebox.Val) []const u8 {
    return guestBytes(module.memoryAll(), guestU32(params[0]), guestU32(params[1]));
}

fn hostRocDbg(ctx: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {
    const state: *WasmRunState = @ptrCast(@alignCast(ctx));
    state.recordEvent(.dbg, hostMessage(module, params));
}

fn hostRocExpectFailed(ctx: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {
    const state: *WasmRunState = @ptrCast(@alignCast(ctx));
    state.recordEvent(.expect_failed, hostMessage(module, params));
}

fn hostRocCrashed(ctx: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {
    const state: *WasmRunState = @ptrCast(@alignCast(ctx));
    state.recordCrash(hostMessage(module, params));
}

// --- Compiler-rt intrinsics ---

/// __multi3: 128-bit signed multiply. result_ptr = a * b (truncating to 128 bits).
fn hostMulti3(_: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {
    const result_bytes = guestBytes(module.memoryAll(), guestU32(params[0]), 16);
    const a_lo: u64 = @bitCast(params[1].I64);
    const a_hi: u64 = @bitCast(params[2].I64);
    const b_lo: u64 = @bitCast(params[3].I64);
    const b_hi: u64 = @bitCast(params[4].I64);
    const a: i128 = @bitCast(@as(u128, a_hi) << 64 | @as(u128, a_lo));
    const b: i128 = @bitCast(@as(u128, b_hi) << 64 | @as(u128, b_lo));
    writeIntLittle(i128, result_bytes, 0, i128h.mul_i128(a, b));
}

/// __muloti4: 128-bit signed multiply with overflow detection.
fn hostMuloti4(_: ?*anyopaque, module: *bytebox.ModuleInstance, params: [*]const bytebox.Val, _: [*]bytebox.Val) error{}!void {
    const buffer = module.memoryAll();
    const result_bytes = guestBytes(buffer, guestU32(params[0]), 16);
    const overflow_bytes = guestBytes(buffer, guestU32(params[5]), 4);
    const a_lo: u64 = @bitCast(params[1].I64);
    const a_hi: u64 = @bitCast(params[2].I64);
    const b_lo: u64 = @bitCast(params[3].I64);
    const b_hi: u64 = @bitCast(params[4].I64);
    const a: i128 = @bitCast(@as(u128, a_hi) << 64 | @as(u128, a_lo));
    const b: i128 = @bitCast(@as(u128, b_hi) << 64 | @as(u128, b_lo));
    var overflow_c: c_int = 0;
    const result = i128h.mulWithOverflow_i128(a, b, &overflow_c);
    writeIntLittle(i128, result_bytes, 0, result);
    writeIntLittle(i32, overflow_bytes, 0, @intCast(overflow_c));
}

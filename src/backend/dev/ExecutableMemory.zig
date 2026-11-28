//! Executable memory allocation and execution.
//!
//! This module handles allocating memory, making it executable, and calling it.
//! It does NOT handle code generation or relocation patching - that's the
//! caller's responsibility.

const std = @import("std");
const base = @import("base");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");
const coff = @import("object/coff.zig");
const host_isa = @import("isa.zig").host;
const instruction_cache = @import("instruction_cache.zig");

// std.os.windows.VirtualAlloc / VirtualFree / VirtualProtect were removed in Zig 0.16.
// Declare the thin extern bindings we need locally; only referenced on Windows.
const win32 = struct {
    const DWORD = u32;
    const SIZE_T = usize;
    const LPVOID = ?*anyopaque;
    const PDWORD = *DWORD;

    const MEM_COMMIT: DWORD = 0x1000;
    const MEM_RESERVE: DWORD = 0x2000;
    const MEM_RELEASE: DWORD = 0x8000;
    const PAGE_READWRITE: DWORD = 0x04;
    const PAGE_EXECUTE_READ: DWORD = 0x20;

    const RuntimeFunction = if (host_isa) |isa| switch (isa) {
        .arm32 => @compileError("arm32: RuntimeFunction is not written for an arm32 host yet"),
        .x86_64 => extern struct {
            BeginAddress: DWORD,
            EndAddress: DWORD,
            UnwindData: DWORD,
        },
        .aarch64 => extern struct {
            BeginAddress: DWORD,
            UnwindData: DWORD,
        },
    } else void;

    extern "kernel32" fn VirtualAlloc(
        lpAddress: LPVOID,
        dwSize: SIZE_T,
        flAllocationType: DWORD,
        flProtect: DWORD,
    ) callconv(.winapi) LPVOID;
    extern "kernel32" fn VirtualFree(
        lpAddress: LPVOID,
        dwSize: SIZE_T,
        dwFreeType: DWORD,
    ) callconv(.winapi) std.os.windows.BOOL;
    extern "kernel32" fn VirtualProtect(
        lpAddress: LPVOID,
        dwSize: SIZE_T,
        flNewProtect: DWORD,
        lpflOldProtect: PDWORD,
    ) callconv(.winapi) std.os.windows.BOOL;
    extern "ntdll" fn RtlAddFunctionTable(
        FunctionTable: [*]RuntimeFunction,
        EntryCount: DWORD,
        BaseAddress: usize,
    ) callconv(.winapi) std.os.windows.BOOLEAN;
    extern "ntdll" fn RtlDeleteFunctionTable(
        FunctionTable: [*]RuntimeFunction,
    ) callconv(.winapi) std.os.windows.BOOLEAN;
};

const WindowsUnwindState = if (builtin.os.tag == .windows) struct {
    entries: []win32.RuntimeFunction = &.{},
    registered: bool = false,

    const allocator = std.heap.smp_allocator;

    fn coffArch() error{UnsupportedPlatform}!coff.Architecture {
        return switch (host_isa orelse return error.UnsupportedPlatform) {
            .arm32 => @compileError("arm32: coffArch is not written for an arm32 host yet"),
            .x86_64 => .x86_64,
            .aarch64 => .aarch64,
        };
    }

    fn xdataSize(functions: []const coff.FunctionInfo) (Allocator.Error || error{UnsupportedPlatform})!usize {
        if (functions.len == 0) return 0;
        var writer = try coff.CoffWriter.init(allocator, try coffArch());
        defer writer.deinit();

        var total: usize = 0;
        for (functions) |function| {
            if (function.start_offset >= function.end_offset) {
                base.invariant("JIT unwind invariant violated: invalid function range {d}-{d}", .{ function.start_offset, function.end_offset });
            }
            total += try writer.functionXdataSize(function);
        }
        return total;
    }

    fn init(
        memory: []align(std.heap.page_size_min) u8,
        code_size: usize,
        xdata_offset: usize,
        /// Disjoint and sorted by start offset, as `coff.splitNestedFunctions` returns them.
        sorted_functions: []const coff.FunctionInfo,
    ) (Allocator.Error || error{ UnsupportedPlatform, UnwindRegistrationFailed })!WindowsUnwindState {
        if (sorted_functions.len == 0) return .{};

        var writer = try coff.CoffWriter.init(allocator, try coffArch());
        defer writer.deinit();

        var xdata: std.ArrayList(u8) = .empty;
        defer xdata.deinit(allocator);

        const xdata_offsets = try allocator.alloc(u32, sorted_functions.len);
        defer allocator.free(xdata_offsets);

        var previous_end: u32 = 0;
        for (sorted_functions, 0..) |function, i| {
            if (function.start_offset >= function.end_offset or function.end_offset > code_size or function.start_offset < previous_end) {
                base.invariant("JIT unwind invariant violated: invalid or overlapping function range {d}-{d} for code size {d}", .{ function.start_offset, function.end_offset, code_size });
            }
            previous_end = function.end_offset;

            xdata_offsets[i] = @intCast(xdata.items.len);
            try writer.appendFunctionXdata(&xdata, function);
        }

        @memcpy(memory[xdata_offset..][0..xdata.items.len], xdata.items);

        const entries = try allocator.alloc(win32.RuntimeFunction, sorted_functions.len);
        errdefer allocator.free(entries);

        for (sorted_functions, xdata_offsets, 0..) |function, xdata_function_offset, i| {
            const xdata_rva: u32 = @intCast(xdata_offset + xdata_function_offset);
            entries[i] = if (host_isa) |isa| switch (isa) {
                .arm32 => @compileError("arm32: init is not written for an arm32 host yet"),
                .x86_64 => .{
                    .BeginAddress = function.start_offset,
                    .EndAddress = function.end_offset,
                    .UnwindData = xdata_rva,
                },
                .aarch64 => .{
                    .BeginAddress = function.start_offset,
                    .UnwindData = xdata_rva,
                },
            } else unreachable; // coffArch above returned UnsupportedPlatform for every other architecture
        }

        if (win32.RtlAddFunctionTable(entries.ptr, @intCast(entries.len), @intFromPtr(memory.ptr)) == .FALSE) {
            return error.UnwindRegistrationFailed;
        }

        return .{
            .entries = entries,
            .registered = true,
        };
    }

    fn deinit(self: *WindowsUnwindState) void {
        if (self.registered) {
            _ = win32.RtlDeleteFunctionTable(self.entries.ptr);
        }
        allocator.free(self.entries);
        self.* = .{};
    }
} else struct {
    fn xdataSize(_: []const coff.FunctionInfo) (Allocator.Error || error{UnsupportedPlatform})!usize {
        return 0;
    }

    fn init(
        _: []align(std.heap.page_size_min) u8,
        _: usize,
        _: usize,
        _: []const coff.FunctionInfo,
    ) (Allocator.Error || error{ UnsupportedPlatform, UnwindRegistrationFailed })!WindowsUnwindState {
        return .{};
    }

    fn deinit(_: *WindowsUnwindState) void {}
};

/// A region of memory that can be executed as code.
pub const ExecutableMemory = struct {
    /// The executable memory region
    memory: []align(std.heap.page_size_min) u8,
    /// Size of the actual code (may be less than memory.len due to page alignment)
    code_size: usize,
    /// Offset from start where execution should begin (for compiled procedures)
    entry_offset: usize,
    windows_unwind: WindowsUnwindState = .{},

    const Self = @This();

    /// Allocate executable memory and copy the given code into it.
    /// The code bytes should already have any relocations applied.
    pub fn init(code: []const u8) (Allocator.Error || error{ EmptyCode, MmapFailed, VirtualAllocFailed, MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform, UnwindRegistrationFailed })!Self {
        return initWithEntryOffset(code, 0);
    }

    /// Allocate executable memory with a specific entry offset.
    /// Use this when procedures are compiled before the main expression.
    pub fn initWithEntryOffset(code: []const u8, entry_offset: usize) (Allocator.Error || error{ EmptyCode, MmapFailed, VirtualAllocFailed, MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform, UnwindRegistrationFailed })!Self {
        return initWithEntryOffsetAndUnwindInfo(code, entry_offset, &.{});
    }

    pub fn initWithEntryOffsetAndUnwindInfo(
        code: []const u8,
        entry_offset: usize,
        functions: []const coff.FunctionInfo,
    ) (Allocator.Error || error{ EmptyCode, MmapFailed, VirtualAllocFailed, MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform, UnwindRegistrationFailed })!Self {
        if (code.len == 0) {
            return error.EmptyCode;
        }

        // Unwind entries may not overlap, so an enclosing function is cut into
        // the fragments it owns before its unwind data is sized or registered.
        const unwind_functions = try coff.splitNestedFunctions(std.heap.smp_allocator, functions);
        defer std.heap.smp_allocator.free(unwind_functions);

        const xdata_size = try WindowsUnwindState.xdataSize(unwind_functions);
        const xdata_offset = std.mem.alignForward(usize, code.len, 4);
        const used_size = if (xdata_size == 0) code.len else xdata_offset + xdata_size;

        // Round up to page size
        const page_size = std.heap.pageSize();
        const alloc_size = std.mem.alignForward(usize, used_size, page_size);

        // Allocate memory with read-write permissions initially
        const memory = try allocateMemory(alloc_size);
        errdefer freeMemory(memory);

        // Copy the code
        @memcpy(memory[0..code.len], code);
        @memset(memory[code.len..], 0);

        var windows_unwind = try WindowsUnwindState.init(memory, code.len, xdata_offset, unwind_functions);
        errdefer windows_unwind.deinit();

        // Make the memory executable (and read-only)
        try protectExecutable(memory);

        return Self{
            .memory = memory,
            .code_size = code.len,
            .entry_offset = entry_offset,
            .windows_unwind = windows_unwind,
        };
    }

    /// Allocate writable memory that the caller will fill and relocate before
    /// marking it executable.
    pub fn initWritable(total_size: usize, code_size: usize, entry_offset: usize) (Allocator.Error || error{ EmptyCode, MmapFailed, VirtualAllocFailed, UnsupportedPlatform })!Self {
        if (total_size == 0 or code_size == 0) {
            return error.EmptyCode;
        }

        const page_size = std.heap.pageSize();
        const alloc_size = std.mem.alignForward(usize, total_size, page_size);
        const memory = try allocateMemory(alloc_size);

        return Self{
            .memory = memory,
            .code_size = code_size,
            .entry_offset = entry_offset,
        };
    }

    /// Mark a writable allocation returned by `initWritable` executable.
    pub fn finishWrite(self: *Self) error{ MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform }!void {
        try protectExecutable(self.memory);
    }

    /// Mark the first `executable_len` bytes of a writable allocation
    /// returned by `initWritable` executable, and leave the page-aligned rest
    /// writable data.
    pub fn finishWriteExecutablePrefix(self: *Self, executable_len: usize) error{ MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform }!void {
        std.debug.assert(std.mem.isAligned(executable_len, std.heap.pageSize()) and executable_len <= self.memory.len);
        try protectExecutable(self.memory[0..executable_len]);
    }

    /// Free the executable memory
    pub fn deinit(self: *Self) void {
        self.windows_unwind.deinit();
        freeMemory(self.memory);
        self.memory = &.{};
        self.code_size = 0;
    }

    /// Get a pointer to the start of the code
    pub fn codePtr(self: *const Self) [*]const u8 {
        return self.memory.ptr;
    }

    /// The generated code.
    pub fn generatedCode(self: *const Self) []const u8 {
        return self.memory[0..self.code_size];
    }

    /// Get a pointer to the entry point (may differ from codePtr if entry_offset is non-zero)
    pub fn entryPtr(self: *const Self) [*]const u8 {
        return self.memory.ptr + self.entry_offset;
    }

    /// Call the code as a function that takes no arguments and returns i64
    pub fn callReturnI64(self: *const Self) i64 {
        const func: *const fn () callconv(.c) i64 = @ptrCast(@alignCast(self.entryPtr()));
        return func();
    }

    /// Call the code as a function that takes no arguments and returns u64
    pub fn callReturnU64(self: *const Self) u64 {
        const func: *const fn () callconv(.c) u64 = @ptrCast(@alignCast(self.entryPtr()));
        return func();
    }

    /// Call using the internal entrypoint convention:
    /// fn(ret_ptr, args_ptr) callconv(.c) void. The host the calling thread
    /// entered through `builtins.in_process_host` serves the code's host calls.
    pub fn callRocABI(self: *const Self, ret_ptr: *anyopaque, args_ptr: ?*anyopaque) void {
        self.callRocABIAt(self.entry_offset, ret_ptr, args_ptr);
    }

    /// Call using the internal entrypoint convention at a specific code offset.
    pub fn callRocABIAt(self: *const Self, entry_offset: usize, ret_ptr: *anyopaque, args_ptr: ?*anyopaque) void {
        const func: *const fn (*anyopaque, ?*anyopaque) callconv(.c) void =
            @ptrCast(@alignCast(self.memory.ptr + entry_offset));
        // The host may have recorded its entry frame for failure walks.
        // Keep that frame live while generated code runs or escapes.
        @call(.never_tail, func, .{ ret_ptr, args_ptr });
    }
};

const MemoryOs = enum { posix, windows, unsupported };

fn classifyMemoryOs(os: std.Target.Os.Tag) MemoryOs {
    return switch (os) {
        .macos, .ios, .tvos, .watchos, .linux, .freebsd, .openbsd, .netbsd => .posix,
        .windows => .windows,
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .driverkit,
        .maccatalyst,
        .visionos,
        .uefi,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .wasi,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => .unsupported,
    };
}

/// Allocate memory that can be made executable
fn allocateMemory(size: usize) (Allocator.Error || error{ MmapFailed, VirtualAllocFailed, UnsupportedPlatform })![]align(std.heap.page_size_min) u8 {
    switch (comptime classifyMemoryOs(builtin.os.tag)) {
        .posix => {
            const prot: std.posix.PROT = .{ .READ = true, .WRITE = true };
            const flags = std.posix.MAP{ .TYPE = .PRIVATE, .ANONYMOUS = true };
            const result = std.posix.mmap(null, size, prot, flags, -1, 0) catch {
                return error.MmapFailed;
            };
            return @alignCast(result[0..size]);
        },
        .windows => {
            const mem = win32.VirtualAlloc(
                null,
                size,
                win32.MEM_COMMIT | win32.MEM_RESERVE,
                win32.PAGE_READWRITE,
            ) orelse return error.VirtualAllocFailed;
            const ptr: [*]align(std.heap.page_size_min) u8 = @ptrCast(@alignCast(mem));
            return ptr[0..size];
        },
        .unsupported => return error.UnsupportedPlatform,
    }
}

/// Publish the instructions written into `memory` to instruction fetch, then
/// make it executable and read-only.
fn protectExecutable(memory: []align(std.heap.page_size_min) u8) error{ MprotectFailed, VirtualProtectFailed, FlushInstructionCacheFailed, UnsupportedPlatform }!void {
    switch (comptime classifyMemoryOs(builtin.os.tag)) {
        .posix => {
            try instruction_cache.flush(memory);
            const prot: std.posix.PROT = .{ .READ = true, .EXEC = true };
            if (std.c.mprotect(@ptrCast(memory.ptr), memory.len, prot) != 0) return error.MprotectFailed;
        },
        .windows => {
            try instruction_cache.flush(memory);
            var old_protect: win32.DWORD = undefined;
            if (win32.VirtualProtect(
                memory.ptr,
                memory.len,
                win32.PAGE_EXECUTE_READ,
                &old_protect,
            ) == .FALSE) return error.VirtualProtectFailed;
        },
        .unsupported => return error.UnsupportedPlatform,
    }
}

/// Free executable memory
fn freeMemory(memory: []align(std.heap.page_size_min) u8) void {
    switch (comptime classifyMemoryOs(builtin.os.tag)) {
        .posix => {
            std.posix.munmap(memory);
        },
        .windows => {
            _ = win32.VirtualFree(memory.ptr, 0, win32.MEM_RELEASE);
        },
        .unsupported => unreachable, // allocateMemory returns UnsupportedPlatform on these OSes, so no memory exists to free
    }
}

// Tests

test "execute simple x86_64 code" {
    switch (host_isa orelse return error.SkipZigTest) {
        .arm32 => @compileError("the targets above are 64-bit"),
        .x86_64 => {},
        .aarch64 => return error.SkipZigTest,
    }

    // mov eax, 42; ret
    const code = [_]u8{ 0xB8, 0x2A, 0x00, 0x00, 0x00, 0xC3 };

    var mem = try ExecutableMemory.init(&code);
    defer mem.deinit();

    const result = mem.callReturnI64();
    try std.testing.expectEqual(@as(i64, 42), result);
}

test "execute x86_64 return 64-bit value" {
    switch (host_isa orelse return error.SkipZigTest) {
        .arm32 => @compileError("the targets above are 64-bit"),
        .x86_64 => {},
        .aarch64 => return error.SkipZigTest,
    }

    // movabs rax, 0x123456789ABCDEF0; ret
    const code = [_]u8{ 0x48, 0xB8, 0xF0, 0xDE, 0xBC, 0x9A, 0x78, 0x56, 0x34, 0x12, 0xC3 };

    var mem = try ExecutableMemory.init(&code);
    defer mem.deinit();

    const result = mem.callReturnU64();
    try std.testing.expectEqual(@as(u64, 0x123456789ABCDEF0), result);
}

test "execute aarch64 code" {
    switch (host_isa orelse return error.SkipZigTest) {
        .arm32 => @compileError("the targets above are 64-bit"),
        .x86_64 => return error.SkipZigTest,
        .aarch64 => {},
    }

    // mov w0, #42; ret
    const code = [_]u8{ 0x40, 0x05, 0x80, 0x52, 0xC0, 0x03, 0x5F, 0xD6 };

    var mem = try ExecutableMemory.init(&code);
    defer mem.deinit();

    const result = mem.callReturnI64();
    try std.testing.expectEqual(@as(i64, 42), result);
}

test "execute x86_64 with result ptr" {
    switch (host_isa orelse return error.SkipZigTest) {
        .arm32 => @compileError("the targets above are 64-bit"),
        .x86_64 => {},
        .aarch64 => return error.SkipZigTest,
    }

    // Entry convention: fn(result_ptr, args_ptr)
    // Windows x64: RCX = result_ptr
    // System V: RDI = result_ptr
    // mov qword [arg0], 42; ret
    const code = if (builtin.os.tag == .windows)
        // Windows: mov qword ptr [rcx], 42; ret
        [_]u8{ 0x48, 0xC7, 0x01, 0x2A, 0x00, 0x00, 0x00, 0xC3 }
    else
        // System V: mov qword ptr [rdi], 42; ret
        [_]u8{ 0x48, 0xC7, 0x07, 0x2A, 0x00, 0x00, 0x00, 0xC3 };

    var mem = try ExecutableMemory.init(&code);
    defer mem.deinit();

    var result: i64 = 0;
    mem.callRocABI(@ptrCast(&result), null);
    try std.testing.expectEqual(@as(i64, 42), result);
}

test "execute x86_64 with full prologue/epilogue" {
    switch (host_isa orelse return error.SkipZigTest) {
        .arm32 => @compileError("the targets above are 64-bit"),
        .x86_64 => {},
        .aarch64 => return error.SkipZigTest,
    }

    // This mimics the generated code structure:
    // - Prologue: push rbp; mov rbp,rsp; push rbx; push r12; sub rsp,1024
    // - Save args: mov rbx, rcx/rdi (result ptr)
    // - Compute: mov rax, 42
    // - Store result: mov [rbx], rax
    // - Epilogue: add rsp,1024; pop r12; pop rbx; pop rbp; ret

    const code = if (builtin.os.tag == .windows) blk: {
        // Windows x64: RCX = result_ptr
        break :blk [_]u8{
            // Prologue
            0x55, // push rbp
            0x48, 0x89, 0xE5, // mov rbp, rsp
            0x53, // push rbx
            0x41, 0x54, // push r12
            0x48, 0x81, 0xEC, 0x00, 0x04, 0x00, 0x00, // sub rsp, 1024
            // Save args
            0x48, 0x89, 0xCB, // mov rbx, rcx (result ptr)
            // Compute result
            0x48, 0xC7, 0xC0, 0x2A, 0x00, 0x00, 0x00, // mov rax, 42
            // Store to result ptr
            0x48, 0x89, 0x03, // mov [rbx], rax
            // Epilogue
            0x48, 0x81, 0xC4, 0x00, 0x04, 0x00, 0x00, // add rsp, 1024
            0x41, 0x5C, // pop r12
            0x5B, // pop rbx
            0x5D, // pop rbp
            0xC3, // ret
        };
    } else blk: {
        // System V: RDI = result_ptr
        break :blk [_]u8{
            // Prologue
            0x55, // push rbp
            0x48, 0x89, 0xE5, // mov rbp, rsp
            0x53, // push rbx
            0x41, 0x54, // push r12
            0x48, 0x81, 0xEC, 0x00, 0x04, 0x00, 0x00, // sub rsp, 1024
            // Save args
            0x48, 0x89, 0xFB, // mov rbx, rdi (result ptr)
            // Compute result
            0x48, 0xC7, 0xC0, 0x2A, 0x00, 0x00, 0x00, // mov rax, 42
            // Store to result ptr
            0x48, 0x89, 0x03, // mov [rbx], rax
            // Epilogue
            0x48, 0x81, 0xC4, 0x00, 0x04, 0x00, 0x00, // add rsp, 1024
            0x41, 0x5C, // pop r12
            0x5B, // pop rbx
            0x5D, // pop rbp
            0xC3, // ret
        };
    };

    var mem = try ExecutableMemory.init(&code);
    defer mem.deinit();

    var result: i64 = 0;
    mem.callRocABI(@ptrCast(&result), null);
    try std.testing.expectEqual(@as(i64, 42), result);
}

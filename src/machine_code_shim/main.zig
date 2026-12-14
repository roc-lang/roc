//! Shim for dev backend machine-code run images.
//!
//! The compiler parent process publishes a dev backend `RunImage` into shared
//! memory. This shim maps that image, applies its explicit relocations in place,
//! marks the generated code pages executable, and calls the requested Roc ABI
//! entrypoint wrapper directly from the shared mapping.

const std = @import("std");
const invariant = @import("base").invariant;
const builtin = @import("builtin");
const stack_probe = @import("shim_stack_probe");
const backend = @import("backend");
const instruction_cache = backend.dev.instruction_cache;
const builtins = @import("builtins");
const ipc = @import("ipc");
const sljmp = @import("sljmp");
const shim_host_abi = @import("shim_host_abi");
const shim_io = @import("shim_io");
/// The shim's own compiler-rt helpers, which the build supplies on Linux x86
/// and arm (`createMachineCodeShimCompilerRtModule` in build.zig).
const private_compiler_rt = if (builtin.os.tag == .linux and (builtin.cpu.arch == .x86 or builtin.cpu.arch.isArm()))
    @import("private_compiler_rt")
else
    struct {};

/// This archive runs inside user programs; compiler profiling must not add
/// Tracy client dependencies to its sealed symbol contract.
pub const roc_disable_tracy = true;
/// The platform host this shim is linked into defines the runtime symbols.
pub const roc_host_role: builtins.host_abi.HostRole = .platform;

/// Freestanding Linux has no TLS startup, including the TLS used by Zig's
/// default panic handler. Its fatal errors use the existing host crash ABI.
pub const panic = std.debug.FullPanic(if (builtin.os.tag == .linux and !builtin.link_libc)
    panicThroughHost
else
    std.debug.defaultPanic);

fn panicThroughHost(message: []const u8, _: ?usize) noreturn {
    builtins.host_abi.extern_host.roc_crashed(message.ptr, message.len);
    @trap();
}

/// Route std.debug.print / std.debug.panic through the minimal shim_io vtable so
/// the shim archive does not pull in `std.Io.Threaded`.
pub const std_options_elf_debug_info_search_paths = shim_io.elfDebugInfoSearchPaths;
/// Minimal std.Io override for debug output; avoids pulling in the full threaded IO vtable.
pub const std_options_debug_io = shim_io.io();
/// Disables threaded debug IO to prevent the threaded vtable from being linked into user programs.
pub const std_options_debug_threaded_io = null;

/// Keeps std off the symbols a roc program's link cannot resolve; see
/// `shim_io.std_options_static_archive`. Panics here go through the host's RocOps.
pub const std_options = shim_io.std_options_static_archive;

const Allocator = std.mem.Allocator;
const RocOps = builtins.host_abi.RocOps;
const shim_symbols = builtins.shim_symbols;
const SharedMemoryAllocator = ipc.SharedMemoryAllocator;
const hot_reload = ipc.hot_reload;
const isolated = ipc.isolated;
const RunImage = backend.RunImage;
const FrameRegistration = backend.dev.FrameRegistration;

const DevProgram = struct {
    entrypoints: []const RunImage.Entrypoint,
    code: []const u8,
    executable: []const u8,
    data: []const u8,
    generation: u64,
    descriptor: ?*hot_reload.ImageDescriptor,
    descriptor_offset: usize,
    local_refs: std.atomic.Value(usize),
    /// Whether the image's static data holds pointers to its own code.
    static_code_references: bool,
    /// The image's function table, registered with the process while the
    /// program is loaded (`registerFunctionTable`).
    function_table: ?*anyopaque,
    /// The image's call frame information, registered with the process's
    /// DWARF unwinder while the program is loaded.
    call_frames: FrameRegistration.Registered,

    fn deinit(self: *DevProgram) void {
        if (comptime builtin.os.tag == .windows) {
            if (self.function_table) |table| _ = unwind_tables.RtlDeleteFunctionTable(table);
        }
        self.function_table = null;
        self.call_frames.deregister();
        self.entrypoints = &.{};
        self.code = &.{};
        self.executable = &.{};
        self.data = &.{};
    }
};

const RuntimeState = struct {
    shm: SharedMemoryAllocator,
    program: *DevProgram,
    /// Loaded generations that are no longer the active entrypoint target.
    /// Each holds its loaded reference until `reclaimRetiredProgramsLocked`
    /// deregisters it. The compiler parent reclaims shared-memory bytes after
    /// the descriptor refcount reaches zero; the shim only frees these small
    /// process-local descriptors.
    retired_programs: std.ArrayList(*DevProgram),
    control: ?*hot_reload.Control,
    /// Present in a process the compiler started to run isolated effects.
    isolated_run: ?IsolatedRun,
};

/// What an isolated-effects process records into (design.md "Isolated
/// Effects").
const IsolatedRun = struct {
    slot: *isolated.Slot,
    layout: isolated.Layout,

    fn record(self: IsolatedRun, kind: isolated.EventKind, bytes: [*]const u8, len: usize) void {
        self.slot.record(self.layout.event_capacity, kind, bytes[0..len]);
    }
};

const LoadDevProgramError = Allocator.Error || RunImage.ImageError || error{
    BranchOutOfRange,
    EmptyCode,
    InvalidOffset,
    MisalignedBranchTarget,
    MprotectFailed,
    UnsupportedPlatform,
    UnsupportedRelocationEncoding,
    UnresolvedSymbol,
    VirtualProtectFailed,
    FlushInstructionCacheFailed,
    FunctionTableRegistrationFailed,
};

const RuntimeStateError = ipc.CoordinationError || ipc.platform.SharedMemoryError || LoadDevProgramError;

var runtime_state_initialized: std.atomic.Value(bool) = .init(false);
var runtime_state: RuntimeState = undefined;
var runtime_state_mutex: std.Io.Mutex = .init;

/// IO used for the shim's coordination reads and mutex.
fn shimIo() std.Io {
    return shim_io.io();
}

fn allocator() Allocator {
    return std.heap.page_allocator;
}

fn viewRuntimeImage(
    mapping: []align(1) u8,
    image_offset: usize,
    image_bound: usize,
) RunImage.ImageError!RunImage.ProgramView {
    if (image_offset > mapping.len) return error.InvalidDevRunImage;
    if (mapping.len - image_offset < @sizeOf(RunImage.Header)) return error.InvalidDevRunImage;
    if (image_bound == 0 or image_bound > mapping.len) return error.InvalidDevRunImage;

    const image_magic = std.mem.readInt(u32, mapping[image_offset..][0..4], .little);
    if (image_magic != RunImage.MAGIC) return error.InvalidDevRunImage;

    const header: *const RunImage.Header = @ptrCast(@alignCast(mapping.ptr + image_offset));
    if (header.image_size > image_bound) return error.InvalidDevRunImage;
    return RunImage.viewMappedImage(header, mapping.ptr, image_bound, mapping.len);
}

fn openRuntimeState(gpa: Allocator) RuntimeStateError!RuntimeState {
    var fd_info = try ipc.coordination.readFdInfo(gpa, shimIo());
    defer fd_info.deinit(gpa);
    const handle = try ipc.coordination.parseHandle(fd_info.fd_str);
    var shm = try SharedMemoryAllocator.fromFd(handle, fd_info.size, fd_info.page_size);
    // An isolated-effects process records into the mapping until it exits,
    // including the failure to load its program, so it never unmaps it.
    if (fd_info.isolated) |assignment| return openIsolatedRuntimeState(gpa, shm, assignment);
    errdefer shm.deinit(gpa);

    const header_offset = @sizeOf(SharedMemoryAllocator.Header);
    const control = hot_reload.controlFromBase(shm.base_ptr);
    const has_hot_reload = hot_reload.initialized(control);
    const retained_image = if (has_hot_reload)
        hot_reload.acquirePublishedImage(control, shm.base_ptr, shm.total_size) orelse return error.InvalidDevRunImage
    else
        null;
    errdefer if (retained_image) |image| hot_reload.releaseDescriptor(image.descriptor);

    const generation = if (retained_image) |image| image.generation else 0;
    const image_offset = if (retained_image) |image| image.image_offset else header_offset;
    const image_bound = if (retained_image) |image| image.image_size else shm.total_size;

    const view = try viewRuntimeImage(shm.base_ptr[0..shm.total_size], image_offset, image_bound);
    const program = try createDevProgram(
        gpa,
        &view,
        generation,
        if (retained_image) |image| image.descriptor_offset else hot_reload.invalid_descriptor_offset,
        if (retained_image) |image| image.descriptor else null,
    );
    errdefer destroyDevProgram(gpa, program);
    if (retained_image) |image| acceptHotReloadProgram(program, image.descriptor);

    return .{
        .shm = shm,
        .program = program,
        .retired_programs = .empty,
        .control = if (has_hot_reload) control else null,
        .isolated_run = null,
    };
}

/// Load the program for an isolated-effects process. Every such process maps
/// the same shared image, and loading relocates an image in place, so this
/// process loads a private copy and uses the shared mapping only for its
/// slot.
fn openIsolatedRuntimeState(
    gpa: Allocator,
    shm: SharedMemoryAllocator,
    assignment: isolated.Assignment,
) RuntimeStateError!RuntimeState {
    const mapping = shm.base_ptr[0..shm.total_size];
    const control = isolated.controlAt(mapping, assignment.control_offset) orelse return error.InvalidDevRunImage;
    if (assignment.slot >= control.slot_count) return error.InvalidDevRunImage;
    const run: IsolatedRun = .{
        .slot = isolated.slotAt(control, assignment.slot),
        .layout = control.layout(),
    };

    // The recorders are bound while the image loads, so they must be in
    // place first.
    isolated_recorder = run;
    const diagnostics: builtins.in_process_host.SymbolDiagnostics = .{
        .dbg = &isolatedOpsDbg,
        .expect_failed = &isolatedOpsExpectFailed,
        .crashed = &isolatedOpsCrashed,
        .expect_err_region = &isolatedExpectErrRegion,
        .checked_error = &isolatedCheckedError,
    };
    builtins.in_process_host.redirectSymbolDiagnostics(diagnostics);
    shim_host_abi.redirectDiagnostics(diagnostics);
    // A linked Boxy runtime reports through its own copy of the builtins.
    if (resolvePackageSymbol("roc_desc_redirect_diagnostics")) |address| {
        const redirect: *const fn (*const builtins.in_process_host.SymbolDiagnostics) callconv(.c) void = @ptrFromInt(address);
        redirect(&diagnostics);
    }
    const program = loadIsolatedProgram(gpa, mapping, shm.page_size, control) catch |err| {
        const message = switch (err) {
            error.UnresolvedSymbol => last_unresolved_symbol orelse @errorName(err),
            else => @errorName(err),
        };
        run.record(.crashed, message.ptr, message.len);
        run.slot.setState(.runner_failed);
        return err;
    };
    return .{
        .shm = shm,
        .program = program,
        .retired_programs = .empty,
        .control = null,
        .isolated_run = run,
    };
}

fn loadIsolatedProgram(gpa: Allocator, mapping: []align(1) u8, page_size: usize, control: *const isolated.Control) RuntimeStateError!*DevProgram {
    const image_end: usize = @intCast(control.image_end);
    const copy_len = std.mem.alignForward(usize, image_end, page_size);
    const private = gpa.rawAlloc(copy_len, .fromByteUnits(page_size), @returnAddress()) orelse return error.OutOfMemory;
    @memcpy(private[0..image_end], mapping[0..image_end]);
    @memset(private[image_end..copy_len], 0);
    const view = try viewRuntimeImage(private[0..copy_len], @intCast(control.image_offset), image_end);
    return createDevProgram(gpa, &view, 0, hot_reload.invalid_descriptor_offset, null);
}

/// The slot this process's Roc code records into, set before an
/// isolated-effects image is loaded.
var isolated_recorder: ?IsolatedRun = null;

fn isolatedDbg(bytes: [*]const u8, len: usize) callconv(.c) void {
    isolated_recorder.?.record(.dbg, bytes, len);
}

fn isolatedExpectFailed(bytes: [*]const u8, len: usize) callconv(.c) void {
    isolated_recorder.?.record(.expect_failed, bytes, len);
}

/// An `expect` statement ran. The compiler command reports each site by how
/// often its condition held, exactly as it does for an in-process test.
fn isolatedExpectObserved(site: u32, passed: u8) callconv(.c) void {
    const run = isolated_recorder.?;
    run.slot.observeExpect(run.layout, site, passed != 0);
}

/// Where a crash in the isolated entrypoint resumes: inside
/// `roc_isolated_run`, which then returns to the host.
var isolated_crash_return: sljmp.JmpBuf = undefined;
var isolated_crash_return_set = false;
var isolated_crash_return_thread: std.Thread.Id = undefined;

fn currentThreadId() std.Thread.Id {
    // A Linux executable without libc has no thread-local storage, which is
    // where `std.Thread` caches the id, so the kernel is asked directly.
    if (comptime builtin.os.tag == .linux and !builtin.link_libc) return @intCast(std.os.linux.gettid());
    return std.Thread.getCurrentId();
}

/// Record the crash for the compiler command and leave the Roc code. The
/// compiler command reports the crash, so the host is not told about it:
/// `roc_isolated_run` returns to the host as it does when the entrypoint
/// returns. Only a target with no way back to `roc_isolated_run`, or a crash
/// outside the entrypoint, ends the process through the host's `roc_crashed`.
fn isolatedCrashed(bytes: [*]const u8, len: usize) callconv(.c) noreturn {
    const run = isolated_recorder.?;
    run.record(.crashed, bytes, len);
    // A slot that already has its final state keeps it.
    _ = run.slot.finishRunning(.crashed);
    // Only the thread that called `roc_isolated_run` can return to it. A
    // crash on any other thread of the host ends the process through the
    // host.
    if (isolated_crash_return_set and currentThreadId() == isolated_crash_return_thread)
        sljmp.longjmp(&isolated_crash_return, 1);
    builtins.host_abi.extern_host.roc_crashed(bytes, len);
    @trap();
}

fn isolatedOpsDbg(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    isolatedDbg(bytes, len);
}

fn isolatedOpsExpectFailed(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    isolatedExpectFailed(bytes, len);
}

fn isolatedOpsCrashed(_: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    isolatedCrashed(bytes, len);
}

fn isolatedExpectErrRegion(start: u32, end: u32) callconv(.c) void {
    isolated_recorder.?.slot.recordExpectErrRegion(start, end);
}

fn isolatedCheckedError() callconv(.c) void {
    isolated_recorder.?.slot.recordCheckedError();
}

fn ensureRuntimeState(ops: *RocOps) *RuntimeState {
    if (runtime_state_initialized.load(.acquire)) return &runtime_state;

    runtime_state_mutex.lockUncancelable(shimIo());
    defer runtime_state_mutex.unlock(shimIo());

    if (runtime_state_initialized.load(.acquire)) return &runtime_state;

    runtime_state = openRuntimeState(allocator()) catch |err| {
        var message_buffer: [256]u8 = undefined;
        const message = switch (err) {
            error.UnresolvedSymbol => std.fmt.bufPrint(&message_buffer, "Machine-code shim could not map the compiled Roc image: unresolved symbol {s}", .{last_unresolved_symbol orelse "?"}) catch
                "Machine-code shim could not map the compiled Roc image",
            else => std.fmt.bufPrint(&message_buffer, "Machine-code shim could not map the compiled Roc image: {s}", .{@errorName(err)}) catch
                "Machine-code shim could not map the compiled Roc image",
        };
        ops.crash(message);
    };
    runtime_state_initialized.store(true, .release);
    return &runtime_state;
}

const FunctionStub = struct {
    name: []const u8,
    target_addr: usize,
    offset: usize = 0,
};

const RelocationContext = struct {
    view: *const RunImage.ProgramView,
    function_stubs: []const FunctionStub,
    code_base: usize,

    fn resolve(ctx: *const anyopaque, name: []const u8) ?usize {
        const self: *const RelocationContext = @ptrCast(@alignCast(ctx));

        for (self.function_stubs) |stub| {
            if (std.mem.eql(u8, stub.name, name)) {
                return self.code_base + stub.offset;
            }
        }

        return self.resolveDataSymbol(name);
    }

    fn resolveDataSymbol(self: *const RelocationContext, name: []const u8) ?usize {
        for (self.view.data_symbols) |symbol| {
            const symbol_name = self.view.dataSymbolName(symbol) catch return null;
            if (std.mem.eql(u8, symbol_name, name)) {
                const bytes = self.view.dataSymbolBytes(symbol) catch return null;
                return @intFromPtr(bytes.ptr) + @as(usize, @intCast(symbol.symbol_offset));
            }
        }

        return null;
    }

    fn resolveCodeSymbol(self: *const RelocationContext, name: []const u8) ?usize {
        for (self.view.code_symbols) |symbol| {
            const symbol_name = self.view.codeSymbolName(symbol) catch return null;
            if (std.mem.eql(u8, symbol_name, name)) {
                if (symbol.code_offset >= self.view.code.len) return null;
                return self.code_base + @as(usize, @intCast(symbol.code_offset));
            }
        }

        return null;
    }
};

fn loadDevProgram(
    gpa: Allocator,
    view: *const RunImage.ProgramView,
    generation: u64,
    descriptor_offset: usize,
    descriptor: ?*hot_reload.ImageDescriptor,
) LoadDevProgramError!DevProgram {
    if (view.code.len == 0) return error.EmptyCode;
    try validateDirectImageLayout(view);
    // A composed image's host imports own the stub area.
    if (view.host_imports.len != 0 and (view.relocations.len != 0 or view.data_relocations.len != 0)) return error.InvalidDevRunImage;
    try prepareDirectImageForRelocation(view);

    var function_stubs = std.ArrayList(FunctionStub).empty;
    defer function_stubs.deinit(gpa);

    const relocation_records = try gpa.alloc(backend.Relocation, view.relocations.len);
    defer gpa.free(relocation_records);

    for (view.relocations, relocation_records) |record, *relocation| {
        const name = try view.symbolName(record.symbol);
        const shim_function_addr = resolveShimFunction(name);
        const encoding = try record.relocationKind();
        const data_kind: ?@FieldType(@FieldType(backend.Relocation, "linked_data"), "kind") = switch (encoding) {
            .linked_function_x86_call_rel32, .linked_function_aarch64_call26, .linked_function_arm32_call => null,
            .linked_data_abs64 => .abs64,
            .linked_data_rel32 => .rel32,
            .linked_data_page21 => .page21,
            .linked_data_pageoff12 => .pageoff12,
            .linked_data_arm32_movw_prel => .arm32_movw_prel,
            .linked_data_arm32_movt_prel => .arm32_movt_prel,
        };
        if (data_kind) |kind| {
            if (shim_function_addr) |target_addr| {
                try ensureFunctionStub(gpa, &function_stubs, name, target_addr);
            }
            relocation.* = .{ .linked_data = .{
                .offset = record.code_offset,
                .name = name,
                .kind = kind,
            } };
        } else {
            const target_addr = shim_function_addr orelse return unresolvedSymbol(name);
            try ensureFunctionStub(gpa, &function_stubs, name, target_addr);
            relocation.* = .{
                .linked_function = .{
                    .offset = record.code_offset,
                    .name = name,
                    .kind = switch (encoding) {
                        .linked_function_x86_call_rel32 => .x86_call_rel32,
                        .linked_function_aarch64_call26 => .aarch64_call26,
                        .linked_function_arm32_call => .arm32_call,
                        .linked_data_abs64,
                        .linked_data_rel32,
                        .linked_data_page21,
                        .linked_data_pageoff12,
                        .linked_data_arm32_movw_prel,
                        .linked_data_arm32_movt_prel,
                        => unreachable, // data encodings were handled above
                    },
                },
            };
        }
    }
    const stub_size = try jumpStubSize();
    if (function_stubs.items.len > view.function_stubs.len / stub_size) {
        return error.InvalidDevRunImage;
    }
    for (function_stubs.items, 0..) |*stub, i| {
        stub.offset = (@intFromPtr(view.function_stubs.ptr) - @intFromPtr(view.code.ptr)) + i * stub_size;
    }

    @memset(view.function_stubs, 0);
    for (function_stubs.items) |stub| {
        const stub_offset = stub.offset - (@intFromPtr(view.function_stubs.ptr) - @intFromPtr(view.code.ptr));
        try writeJumpStub(view.function_stubs[stub_offset..][0..stub_size], stub.target_addr);
    }

    const relocation_context = RelocationContext{
        .view = view,
        .function_stubs = function_stubs.items,
        .code_base = @intFromPtr(view.code.ptr),
    };
    try backend.applyRelocationsWithContext(
        view.code,
        @intFromPtr(view.code.ptr),
        relocation_records,
        &relocation_context,
        RelocationContext.resolve,
    );
    try applyDataRelocations(view, &relocation_context);
    try applyComposedRelocations(view);
    try finishDirectImageRelocation(view);
    const function_table = try registerFunctionTable(view);
    // A composed image from ELF or Mach-O unit images carries call frame
    // information; an unwinder the host links learns its functions here.
    const call_frames: FrameRegistration.Registered = if (view.call_frames.len != 0) FrameRegistration.register(view.call_frames) else .{};

    return .{
        .entrypoints = view.entrypoints,
        .code = view.code,
        .executable = view.executable,
        .data = view.data,
        .generation = generation,
        .descriptor = descriptor,
        .descriptor_offset = descriptor_offset,
        .local_refs = std.atomic.Value(usize).init(1),
        .static_code_references = view.static_code_references,
        .function_table = function_table,
        .call_frames = call_frames,
    };
}

/// Register a composed image's function table with the process, so the
/// unwinder knows the image's functions: Windows finds a function's unwind
/// information only through a registered table. The table's addresses count
/// from the start of the image's code. Only an image composed from COFF
/// unit images, which runs only on Windows, has one.
fn registerFunctionTable(view: *const RunImage.ProgramView) LoadDevProgramError!?*anyopaque {
    if (view.function_table.len == 0) return null;
    if (comptime builtin.os.tag != .windows) return error.InvalidDevRunImage;
    // The shim runs on Windows only on 64-bit x86 and ARM.
    const entry_size: usize = if (builtin.cpu.arch == .aarch64) 8 else 12;
    if (view.function_table.len % entry_size != 0 or @intFromPtr(view.function_table.ptr) % 4 != 0) return error.InvalidDevRunImage;
    const count = std.math.cast(u32, view.function_table.len / entry_size) orelse return error.InvalidDevRunImage;
    const table: *anyopaque = @ptrCast(@constCast(view.function_table.ptr));
    if (unwind_tables.RtlAddFunctionTable(table, count, @intFromPtr(view.code.ptr)) == 0) return error.FunctionTableRegistrationFailed;
    return table;
}

const unwind_tables = struct {
    extern "ntdll" fn RtlAddFunctionTable(table: *anyopaque, count: u32, base_address: u64) callconv(.winapi) u8;
    extern "ntdll" fn RtlDeleteFunctionTable(table: *anyopaque) callconv(.winapi) u8;
};

/// Fill a composed image's host sites and rebase its absolute addresses into
/// itself: each host import is resolved once by name and its sites filled,
/// a displacement reaching it through the import's jump stub; each rebased
/// word becomes the image's code address plus its value.
fn applyComposedRelocations(view: *const RunImage.ProgramView) LoadDevProgramError!void {
    if (view.host_imports.len == 0 and view.rebases.len == 0) return;
    const stub_size = try jumpStubSize();
    if (view.host_imports.len > view.function_stubs.len / stub_size) return error.InvalidDevRunImage;
    const code_base = @intFromPtr(view.code.ptr);
    for (view.host_imports, 0..) |import, index| {
        const name = try view.symbolName(import.symbol);
        const address = resolveShimFunction(name) orelse return unresolvedSymbol(name);
        const stub = view.function_stubs[index * stub_size ..][0..stub_size];
        try writeJumpStub(stub, address);
        const stub_address: i64 = @intCast(@intFromPtr(stub.ptr));
        for (try view.hostImportSites(import)) |site| switch (try site.siteKind()) {
            .pc32 => {
                const field = try composedField(view, site.offset, 4);
                const displacement = std.math.cast(i32, stub_address + site.addend - @as(i64, @intCast(@intFromPtr(field.ptr)))) orelse return error.BranchOutOfRange;
                std.mem.writeInt(i32, field[0..4], displacement, .little);
            },
            .abs64 => {
                const field = try composedField(view, site.offset, 8);
                std.mem.writeInt(u64, field[0..8], @bitCast(@as(i64, @intCast(address)) + site.addend), .little);
            },
            .branch26 => {
                const field = try composedField(view, site.offset, 4);
                if (!backend.dev.UnitImage.applySite(field, .branch26, stub_address + site.addend, @intFromPtr(field.ptr))) return error.BranchOutOfRange;
            },
            .page21 => {
                const field = try composedField(view, site.offset, 4);
                if (!backend.dev.UnitImage.applySite(field, .page21, stub_address + site.addend, @intFromPtr(field.ptr))) return error.BranchOutOfRange;
            },
            .pageoff12 => {
                const field = try composedField(view, site.offset, 4);
                if (!backend.dev.UnitImage.applySite(field, .pageoff12, stub_address + site.addend, @intFromPtr(field.ptr))) return error.BranchOutOfRange;
            },
        };
    }
    for (view.rebases) |rebase| {
        const field = try composedField(view, rebase.offset, 8);
        std.mem.writeInt(u64, field[0..8], @as(u64, code_base) +% rebase.value, .little);
    }
}

/// The `width` bytes at `offset` from the start of a composed image's code,
/// which lie in its executable pages or its writable data.
fn composedField(view: *const RunImage.ProgramView, offset: u64, width: usize) RunImage.ImageError![]u8 {
    const native_offset = std.math.cast(usize, offset) orelse return error.InvalidDevRunImage;
    const address = @intFromPtr(view.code.ptr) +% native_offset;
    for ([_][]u8{ view.executable, view.writable_data }) |region| {
        const start = @intFromPtr(region.ptr);
        if (address >= start and address - start <= region.len and width <= region.len - (address - start)) {
            return region[address - start ..][0..width];
        }
    }
    return error.InvalidDevRunImage;
}

/// The name of the last symbol the image needed and this shim could not
/// resolve, copied out of the image for the crash message, since the image
/// is unmapped before the message is written.
var last_unresolved_symbol_buffer: [128]u8 = undefined;
var last_unresolved_symbol: ?[]const u8 = null;

fn unresolvedSymbol(name: []const u8) error{UnresolvedSymbol} {
    const len = @min(name.len, last_unresolved_symbol_buffer.len);
    @memcpy(last_unresolved_symbol_buffer[0..len], name[0..len]);
    last_unresolved_symbol = last_unresolved_symbol_buffer[0..len];
    return error.UnresolvedSymbol;
}

fn createDevProgram(
    gpa: Allocator,
    view: *const RunImage.ProgramView,
    generation: u64,
    descriptor_offset: usize,
    descriptor: ?*hot_reload.ImageDescriptor,
) RuntimeStateError!*DevProgram {
    const program = try gpa.create(DevProgram);
    errdefer gpa.destroy(program);

    program.* = try loadDevProgram(gpa, view, generation, descriptor_offset, descriptor);
    return program;
}

fn applyDataRelocations(
    view: *const RunImage.ProgramView,
    relocation_context: *const RelocationContext,
) LoadDevProgramError!void {
    for (view.data_relocations) |record| {
        const name = try view.symbolName(record.symbol);
        const target_addr = switch (try record.targetKind()) {
            .address => relocation_context.resolveDataSymbol(name),
            .function_pointer => relocation_context.resolveCodeSymbol(name),
        } orelse return unresolvedSymbol(name);
        const value = try relocatedDataAddress(target_addr, record.addend);
        const offset = std.math.cast(usize, record.data_offset) orelse return error.InvalidDevRunImage;
        if (offset > view.data.len or @sizeOf(usize) > view.data.len - offset) return error.InvalidDevRunImage;
        std.mem.writeInt(usize, view.data[offset..][0..@sizeOf(usize)], value, .little);
    }
}

fn relocatedDataAddress(base_addr: usize, addend: i64) RunImage.ImageError!usize {
    const magnitude = std.math.cast(usize, @abs(addend)) orelse return error.InvalidDevRunImage;
    const address = if (addend >= 0) std.math.add(usize, base_addr, magnitude) else std.math.sub(usize, base_addr, magnitude);
    return address catch error.InvalidDevRunImage;
}

fn destroyDevProgram(gpa: Allocator, program: *DevProgram) void {
    program.deinit();
    gpa.destroy(program);
}

fn validateDirectImageLayout(view: *const RunImage.ProgramView) RunImage.ImageError!void {
    if (view.page_size == 0 or !std.math.isPowerOfTwo(view.page_size)) return error.InvalidDevRunImage;
    if (@intFromPtr(view.executable.ptr) % view.page_size != 0) return error.InvalidDevRunImage;
    if (view.executable.len == 0 or view.executable.len % view.page_size != 0) return error.InvalidDevRunImage;
    if (!rangeContains(view.executable, view.code)) return error.InvalidDevRunImage;
    if (!rangeContains(view.executable, view.function_stubs)) return error.InvalidDevRunImage;
    if (!rangeContains(view.executable, view.function_table)) return error.InvalidDevRunImage;
    if (view.function_table.len != 0 and @intFromPtr(view.function_table.ptr) < @intFromPtr(view.code.ptr)) return error.InvalidDevRunImage;
    if (view.data.len > 0 and @intFromPtr(view.data.ptr) % view.page_size != 0) return error.InvalidDevRunImage;
    if (view.writable_data.len != 0) {
        if (@intFromPtr(view.writable_data.ptr) % view.page_size != 0) return error.InvalidDevRunImage;
        for ([_][]const u8{ view.executable, view.data }) |readonly| {
            if (readonly.len == 0) continue;
            const writable_start = @intFromPtr(view.writable_data.ptr);
            const readonly_start = @intFromPtr(readonly.ptr);
            if (writable_start < readonly_start + std.mem.alignForward(usize, readonly.len, view.page_size) and
                readonly_start < writable_start + std.mem.alignForward(usize, view.writable_data.len, view.page_size)) return error.InvalidDevRunImage;
        }
    }
    for (view.code_symbols) |symbol| {
        if (symbol.code_offset >= view.code.len) return error.InvalidDevRunImage;
        _ = try view.codeSymbolName(symbol);
    }
    _ = try maxDevDataAlignment(view);
}

fn rangeContains(outer: []const u8, inner: []const u8) bool {
    if (inner.len == 0) return true;
    const outer_start = @intFromPtr(outer.ptr);
    const inner_start = @intFromPtr(inner.ptr);
    if (inner_start < outer_start) return false;
    const inner_offset = inner_start - outer_start;
    return inner_offset <= outer.len and inner.len <= outer.len - inner_offset;
}

fn prepareDirectImageForRelocation(view: *const RunImage.ProgramView) ipc.platform.MemoryProtectError!void {
    try ipc.platform.protectMappedMemory(view.executable.ptr, view.executable.len, .read_write);
    try protectDataPages(view, .read_write);
    if (view.writable_data.len != 0) {
        try ipc.platform.protectMappedMemory(view.writable_data.ptr, std.mem.alignForward(usize, view.writable_data.len, view.page_size), .read_write);
    }
}

fn finishDirectImageRelocation(view: *const RunImage.ProgramView) (ipc.platform.MemoryProtectError || instruction_cache.Error)!void {
    try instruction_cache.flush(view.executable);
    try ipc.platform.protectMappedMemory(view.executable.ptr, view.executable.len, .read_execute);
    try protectDataPages(view, .read_only);
}

fn protectDataPages(
    view: *const RunImage.ProgramView,
    protection: ipc.platform.MemoryProtection,
) ipc.platform.MemoryProtectError!void {
    if (view.data.len == 0) return;
    const protected_len = std.mem.alignForward(usize, view.data.len, view.page_size);
    try ipc.platform.protectMappedMemory(view.data.ptr, protected_len, protection);
}

const HostArch = enum { x86, x86_64, aarch64, arm32, other };

fn hostArch() HostArch {
    return switch (builtin.cpu.arch) {
        .x86 => .x86,
        .x86_64 => .x86_64,
        .aarch64, .aarch64_be => .aarch64,
        .arm => .arm32,
        .alpha,
        .amdgcn,
        .arc,
        .arceb,
        .armeb,
        .avr,
        .bpfeb,
        .bpfel,
        .csky,
        .ez80,
        .hexagon,
        .hppa,
        .hppa64,
        .kalimba,
        .kvx,
        .lanai,
        .loongarch32,
        .loongarch64,
        .m68k,
        .m88k,
        .microblaze,
        .microblazeel,
        .mips,
        .mipsel,
        .mips64,
        .mips64el,
        .msp430,
        .nvptx,
        .nvptx64,
        .or1k,
        .powerpc,
        .powerpcle,
        .powerpc64,
        .powerpc64le,
        .propeller,
        .riscv32,
        .riscv32be,
        .riscv64,
        .riscv64be,
        .s390x,
        .sh,
        .sheb,
        .sparc,
        .sparc64,
        .spork8,
        .spirv32,
        .spirv64,
        .thumb,
        .thumbeb,
        .ve,
        .wasm32,
        .wasm64,
        .x86_16,
        .xcore,
        .xtensa,
        .xtensaeb,
        => .other,
    };
}

fn findFunctionStub(stubs: []const FunctionStub, name: []const u8) ?usize {
    for (stubs, 0..) |stub, i| {
        if (std.mem.eql(u8, stub.name, name)) return i;
    }
    return null;
}

fn ensureFunctionStub(gpa: Allocator, stubs: *std.ArrayList(FunctionStub), name: []const u8, target_addr: usize) Allocator.Error!void {
    if (findFunctionStub(stubs.items, name) != null) return;
    try stubs.append(gpa, .{
        .name = name,
        .target_addr = target_addr,
    });
}

fn resolveShimFunction(name: []const u8) ?usize {
    const registry = builtins.builtin_registry;
    if (std.mem.startsWith(u8, name, registry.symbol_prefix)) {
        const suffix = name[registry.symbol_prefix.len..];
        if (std.meta.stringToEnum(registry.BuiltinFn, suffix)) |builtin_fn| {
            return builtin_fn.wrapperAddress();
        }
    }
    if (resolveRuntimeSymbol(name)) |address| return address;
    if (resolveHostedSymbol(name)) |address| return address;
    if (resolvePackageSymbol(name)) |address| return address;
    if (resolveAeabiSymbol(name)) |address| return address;
    return resolveSystemSymbol(name);
}

/// An `__aeabi_*` function arm32 dev code divides and converts 64-bit
/// integers with (`native_runtime_libcalls.arm_eabi_routines`), bound to the
/// shim's private compiler-rt rather than to a name the platform host would
/// have to supply. Only an arm32 Linux shim runs code that calls them.
fn resolveAeabiSymbol(name: []const u8) ?usize {
    if (comptime !(builtin.os.tag == .linux and builtin.cpu.arch == .arm)) return null;
    for (builtins.native_runtime_libcalls.arm_eabi_routines) |routine| {
        if (std.mem.eql(u8, name, routine)) return private_compiler_rt.resolve(routine) orelse
            invariant("machine-code shim invariant violated: the private compiler-rt does not define {s}", .{routine});
    }
    return null;
}

/// A function of the system libraries the support image's builtins call,
/// looked up by name in this process: libSystem on macOS, kernel32 and
/// ntdll on Windows. A Linux support image calls none.
fn resolveSystemSymbol(name: []const u8) ?usize {
    var buffer: [256]u8 = undefined;
    if (name.len >= buffer.len) return null;
    @memcpy(buffer[0..name.len], name);
    buffer[name.len] = 0;
    const name_z: [*:0]const u8 = buffer[0..name.len :0];
    if (builtin.os.tag == .macos) {
        // `RTLD_DEFAULT`: every image the process has loaded.
        const default_handle: ?*anyopaque = @ptrFromInt(@as(usize, @bitCast(@as(isize, -2))));
        return @intFromPtr(std.c.dlsym(default_handle, name_z) orelse return null);
    }
    if (builtin.os.tag == .windows) {
        for ([_][*:0]const u16{ std.unicode.utf8ToUtf16LeStringLiteral("kernel32.dll"), std.unicode.utf8ToUtf16LeStringLiteral("ntdll.dll") }) |module_name| {
            const module = system_libraries.GetModuleHandleW(module_name) orelse continue;
            if (system_libraries.GetProcAddress(module, name_z)) |address| return @intFromPtr(address);
        }
        return null;
    }
    return null;
}

const system_libraries = struct {
    extern "kernel32" fn GetModuleHandleW(name: ?[*:0]const u16) callconv(.winapi) ?*anyopaque;
    extern "kernel32" fn GetProcAddress(module: *anyopaque, name: [*:0]const u8) callconv(.winapi) ?*anyopaque;
};

/// An object-cache entry linked into this executable, by its C-ABI entry
/// name, which the generated platform shim recorded next to its address.
fn resolvePackageSymbol(name: []const u8) ?usize {
    for (shim_host_abi.packageNames(), shim_host_abi.packageFns()) |package_name, package_fn| {
        if (std.mem.eql(u8, std.mem.span(package_name), name)) return @intFromPtr(package_fn);
    }
    return null;
}

/// The host's runtime symbols, which this shim links against directly.
fn resolveRuntimeSymbol(name: []const u8) ?usize {
    const extern_host = builtins.host_abi.extern_host;
    // Expect failures pass through the shim so the default run can fold
    // them into its exit status.
    if (isolated_recorder != null) {
        // The compiler command that started this process reports what the
        // Roc code does, so the image's calls are recorded for it.
        if (std.mem.eql(u8, name, shim_symbols.roc_dbg)) return @intFromPtr(&isolatedDbg);
        if (std.mem.eql(u8, name, shim_symbols.roc_expect_failed)) return @intFromPtr(&isolatedExpectFailed);
        if (std.mem.eql(u8, name, shim_symbols.roc_crashed)) return @intFromPtr(&isolatedCrashed);
        if (std.mem.eql(u8, name, builtins.in_process_host.roc_expect_observed)) return @intFromPtr(&isolatedExpectObserved);
    }
    if (std.mem.eql(u8, name, shim_symbols.roc_expect_failed)) return @intFromPtr(&shim_host_abi.recordExpectFailed);
    inline for (shim_symbols.runtime_set) |runtime_name| {
        if (std.mem.eql(u8, name, runtime_name)) return @intFromPtr(@field(extern_host, runtime_name));
    }
    return null;
}

/// A hosted function of the platform this shim is linked into, by the name
/// the generated platform shim recorded next to its dispatch table.
fn resolveHostedSymbol(name: []const u8) ?usize {
    const names = shim_host_abi.hostedNames();
    const fns = shim_host_abi.hostedFns();
    for (names, fns) |hosted_name, hosted_fn| {
        const candidate = hosted_name orelse continue;
        if (std.mem.eql(u8, std.mem.span(candidate), name)) return @intFromPtr(hosted_fn);
    }
    return null;
}

fn maxDevDataAlignment(view: *const RunImage.ProgramView) RunImage.ImageError!usize {
    var max_alignment: usize = 1;
    for (view.data_symbols) |symbol| {
        if (symbol.alignment == 0 or !std.math.isPowerOfTwo(symbol.alignment)) return error.InvalidDevRunImage;
        _ = try view.dataSymbolBytes(symbol);
        max_alignment = @max(max_alignment, symbol.alignment);
    }
    return max_alignment;
}

const JumpStubError = RunImage.ImageError || error{UnsupportedPlatform};

/// Bytes emitted for one host jump stub on x86_64 (`movabs r11, imm64; jmp r11`).
const x86_64_jump_stub_size = 13;
/// Bytes emitted for one host jump stub on aarch64 (four `movk`/`movz x16`
/// instructions followed by `br x16`).
const aarch64_jump_stub_size = 20;
/// Bytes emitted for one host jump stub on arm32 (`ldr pc, [pc, #-4]`
/// followed by the target address).
const arm32_jump_stub_size = 8;

comptime {
    // `RunImage` reserves `max_jump_stub_size` bytes per stub in the shared image;
    // the stub this shim emits for every supported host arch must fit within that
    // reservation. This is the single compile-time link between the emitted sizes
    // (owned here) and the reservation (owned by `RunImage`).
    std.debug.assert(x86_64_jump_stub_size <= RunImage.max_jump_stub_size);
    std.debug.assert(aarch64_jump_stub_size <= RunImage.max_jump_stub_size);
    std.debug.assert(arm32_jump_stub_size <= RunImage.max_jump_stub_size);
}

fn jumpStubSize() JumpStubError!usize {
    return switch (hostArch()) {
        .x86_64 => x86_64_jump_stub_size,
        .aarch64 => aarch64_jump_stub_size,
        .arm32 => arm32_jump_stub_size,
        .x86, .other => error.UnsupportedPlatform,
    };
}

fn writeJumpStub(buf: []u8, target_addr: usize) JumpStubError!void {
    switch (hostArch()) {
        .x86_64 => {
            if (buf.len < x86_64_jump_stub_size) return error.InvalidDevRunImage;
            buf[0] = 0x49; // movabs r11, imm64
            buf[1] = 0xBB;
            std.mem.writeInt(u64, buf[2..][0..8], @intCast(target_addr), .little);
            buf[10] = 0x41; // jmp r11
            buf[11] = 0xFF;
            buf[12] = 0xE3;
        },
        .aarch64 => {
            if (buf.len < aarch64_jump_stub_size) return error.InvalidDevRunImage;
            const addr: u64 = @intCast(target_addr);
            std.mem.writeInt(u32, buf[0..][0..4], movzX16(@truncate(addr), 0), .little);
            std.mem.writeInt(u32, buf[4..][0..4], movkX16(@truncate(addr >> 16), 16), .little);
            std.mem.writeInt(u32, buf[8..][0..4], movkX16(@truncate(addr >> 32), 32), .little);
            std.mem.writeInt(u32, buf[12..][0..4], movkX16(@truncate(addr >> 48), 48), .little);
            std.mem.writeInt(u32, buf[16..][0..4], 0xD61F_0200, .little); // br x16
        },
        .arm32 => {
            if (buf.len < arm32_jump_stub_size) return error.InvalidDevRunImage;
            // pc reads as the load's address + 8, so `ldr pc, [pc, #-4]`
            // loads the word after it, and a load into pc may switch to
            // Thumb code.
            std.mem.writeInt(u32, buf[0..][0..4], 0xE51F_F004, .little);
            std.mem.writeInt(u32, buf[4..][0..4], @intCast(target_addr), .little);
        },
        .x86, .other => return error.UnsupportedPlatform,
    }
}

fn movzX16(imm: u16, shift: u6) u32 {
    return 0xD280_0000 | (@as(u32, shift / 16) << 21) | (@as(u32, imm) << 5) | 16;
}

fn movkX16(imm: u16, shift: u6) u32 {
    return 0xF280_0000 | (@as(u32, shift / 16) << 21) | (@as(u32, imm) << 5) | 16;
}

fn devEntrypointForOrdinal(entrypoints: []const RunImage.Entrypoint, ordinal: u32) ?RunImage.Entrypoint {
    for (entrypoints) |entrypoint| {
        if (entrypoint.ordinal == ordinal) return entrypoint;
    }
    return null;
}

fn executeDevEntrypoint(
    program: *const DevProgram,
    entry_idx: u32,
    ops: *RocOps,
    ret_ptr: ?*anyopaque,
    arg_ptr: ?*anyopaque,
) void {
    const entrypoint = devEntrypointForOrdinal(program.entrypoints, entry_idx) orelse {
        invariant("machine-code shim invariant violated: missing dev entrypoint ordinal {d}", .{entry_idx});
    };
    const entry_offset = std.math.cast(usize, entrypoint.code_offset) orelse
        ops.crash("Machine-code shim received an invalid dev entrypoint offset");
    if (entry_offset >= program.code.len) {
        ops.crash("Machine-code shim received a dev entrypoint outside the code image");
    }
    const ret = ret_ptr orelse {
        ops.crash("Machine-code shim received no result buffer for dev execution");
    };
    // The image's entry takes the (ret_ptr, args_ptr) convention; it reaches
    // the host through this shim's runtime symbols.
    const func: *const fn (*anyopaque, ?*anyopaque) callconv(.c) void =
        @ptrCast(@alignCast(program.code.ptr + entry_offset));
    func(ret, arg_ptr);
}

/// Accept a loaded hot-reload image before any of its code runs. From then on
/// values the host keeps may point into its static data. Static data that
/// points at the image's own code is never dropped, so it holds a reference to
/// the image for the rest of the session.
fn acceptHotReloadProgram(program: *DevProgram, descriptor: *hot_reload.ImageDescriptor) void {
    hot_reload.markDescriptorAccepted(descriptor);
    if (program.static_code_references) acquireDevProgramRef(program);
}

fn devProgramContainsCodeAddress(program: *const DevProgram, address: usize) bool {
    const base = @intFromPtr(program.code.ptr);
    return address >= base and address - base < program.code.len;
}

fn findDevProgramByCodeAddressLocked(state: *RuntimeState, address: usize) ?*DevProgram {
    if (devProgramContainsCodeAddress(state.program, address)) return state.program;

    for (state.retired_programs.items) |program| {
        if (devProgramContainsCodeAddress(program, address)) return program;
    }

    return null;
}

fn acquireDevProgramRef(program: *DevProgram) void {
    if (program.descriptor) |descriptor| {
        hot_reload.retainDescriptor(descriptor);
        return;
    } else if (program.descriptor_offset != hot_reload.invalid_descriptor_offset) {
        invariant("machine-code shim invariant violated: hot reload program has no descriptor", .{});
    }

    const previous = program.local_refs.fetchAdd(1, .acquire);
    if (builtin.mode == .debug and previous == 0) {
        invariant("machine-code shim invariant violated: acquired unreferenced dev program", .{});
    }
}

fn releaseDevProgramRef(program: *DevProgram) void {
    runtime_state_mutex.lockUncancelable(shimIo());
    defer runtime_state_mutex.unlock(shimIo());

    if (program.descriptor) |descriptor| {
        hot_reload.releaseDescriptor(descriptor);
    } else if (program.descriptor_offset != hot_reload.invalid_descriptor_offset) {
        invariant("machine-code shim invariant violated: hot reload program has no descriptor", .{});
    } else {
        const previous = program.local_refs.fetchSub(1, .acq_rel);
        if (builtin.mode == .debug and previous == 0) {
            invariant("machine-code shim invariant violated: released unreferenced dev program", .{});
        }
    }

    if (runtime_state_initialized.load(.acquire)) {
        reclaimRetiredProgramsLocked(&runtime_state);
    }
}

/// Destroy each retired program that only its own loaded reference still
/// holds. Its call frames and function table are deregistered before that
/// reference is released: once the descriptor's count reaches zero, the
/// compiler parent may reuse the image's bytes, which the process's unwinder
/// reads while they are registered. A retired program gains references only
/// under the runtime mutex, which the caller holds.
fn reclaimRetiredProgramsLocked(state: *RuntimeState) void {
    var i: usize = 0;
    while (i < state.retired_programs.items.len) {
        const program = state.retired_programs.items[i];
        if (devProgramRefCount(program) == 1) {
            _ = state.retired_programs.swapRemove(i);
            program.deinit();
            releaseLoadedReference(program);
            allocator().destroy(program);
        } else {
            i += 1;
        }
    }
}

/// Release the reference a loaded program holds on itself.
fn releaseLoadedReference(program: *DevProgram) void {
    if (program.descriptor) |descriptor| {
        hot_reload.releaseDescriptor(descriptor);
    } else if (program.descriptor_offset != hot_reload.invalid_descriptor_offset) {
        invariant("machine-code shim invariant violated: hot reload program has no descriptor", .{});
    } else {
        const previous = program.local_refs.fetchSub(1, .acq_rel);
        if (builtin.mode == .debug and previous == 0) {
            invariant("machine-code shim invariant violated: released unreferenced dev program", .{});
        }
    }
}

fn devProgramRefCount(program: *const DevProgram) usize {
    if (program.descriptor) |descriptor| {
        const snapshot = hot_reload.descriptorSnapshot(descriptor);
        return snapshot.refs;
    }
    return program.local_refs.load(.acquire);
}

fn refreshRuntimeProgramIfNeeded(state: *RuntimeState) void {
    const control = state.control orelse return;

    while (true) {
        const published_image = hot_reload.publishedImage(control) orelse return;
        if (published_image.generation <= state.program.generation) return;

        const retained_image = hot_reload.acquirePublishedImage(control, state.shm.base_ptr, state.shm.total_size) orelse return;
        if (retained_image.generation <= state.program.generation) {
            hot_reload.releaseDescriptor(retained_image.descriptor);
            return;
        }

        const view = viewRuntimeImage(
            state.shm.base_ptr[0..state.shm.total_size],
            retained_image.image_offset,
            retained_image.image_size,
        ) catch {
            hot_reload.releaseDescriptor(retained_image.descriptor);
            hot_reload.acknowledge(control, retained_image.generation, .rejected);
            return;
        };

        const gpa = allocator();
        const next_program = createDevProgram(
            gpa,
            &view,
            retained_image.generation,
            retained_image.descriptor_offset,
            retained_image.descriptor,
        ) catch {
            hot_reload.releaseDescriptor(retained_image.descriptor);
            hot_reload.acknowledge(control, retained_image.generation, .rejected);
            return;
        };

        const current = hot_reload.publishedImage(control);
        if (current != null and
            current.?.generation > retained_image.generation and
            (current.?.descriptor_offset != retained_image.descriptor_offset or current.?.image_offset != retained_image.image_offset))
        {
            destroyDevProgram(gpa, next_program);
            hot_reload.releaseDescriptor(retained_image.descriptor);
            continue;
        }

        state.retired_programs.ensureUnusedCapacity(gpa, 1) catch {
            destroyDevProgram(gpa, next_program);
            hot_reload.releaseDescriptor(retained_image.descriptor);
            hot_reload.acknowledge(control, retained_image.generation, .rejected);
            return;
        };

        acceptHotReloadProgram(next_program, retained_image.descriptor);
        const old_program = state.program;
        state.program = next_program;
        state.retired_programs.appendAssumeCapacity(old_program);
        reclaimRetiredProgramsLocked(state);
        hot_reload.acknowledge(control, retained_image.generation, .accepted);
        return;
    }
}

fn evaluateEntrypoint(
    entry_idx: u32,
    ops: *RocOps,
    ret_ptr: ?*anyopaque,
    arg_ptr: ?*anyopaque,
) void {
    const state = ensureRuntimeState(ops);
    if (state.control != null) {
        runtime_state_mutex.lockUncancelable(shimIo());
        refreshRuntimeProgramIfNeeded(state);
        const program = state.program;
        acquireDevProgramRef(program);
        runtime_state_mutex.unlock(shimIo());

        defer releaseDevProgramRef(program);
        executeDevEntrypoint(program, entry_idx, ops, ret_ptr, arg_ptr);
    } else {
        executeDevEntrypoint(state.program, entry_idx, ops, ret_ptr, arg_ptr);
    }
}

/// Retain the loaded dev image containing a generated-code return address.
pub fn roc_hot_reload_enter(return_address: usize) ?*anyopaque {
    runtime_state_mutex.lockUncancelable(shimIo());
    defer runtime_state_mutex.unlock(shimIo());

    if (!runtime_state_initialized.load(.acquire)) return null;
    const program = findDevProgramByCodeAddressLocked(&runtime_state, return_address) orelse return null;
    acquireDevProgramRef(program);
    return program;
}

/// Release a loaded dev image token returned by `roc_hot_reload_enter`.
pub fn roc_hot_reload_leave(code_ref: ?*anyopaque) void {
    const program: *DevProgram = @ptrCast(@alignCast(code_ref orelse return));
    releaseDevProgramRef(program);
}

/// Retain the image that created a boxed erased-callable payload.
pub fn roc_hot_reload_retain_current(return_address: usize) ?*anyopaque {
    runtime_state_mutex.lockUncancelable(shimIo());
    defer runtime_state_mutex.unlock(shimIo());

    if (!runtime_state_initialized.load(.acquire)) return null;
    const program = findDevProgramByCodeAddressLocked(&runtime_state, return_address) orelse return null;
    acquireDevProgramRef(program);
    return program;
}

/// Release an image retained by `roc_hot_reload_retain_current`.
pub fn roc_hot_reload_release_retained(code_ref: ?*anyopaque) void {
    const program: *DevProgram = @ptrCast(@alignCast(code_ref orelse return));
    releaseDevProgramRef(program);
}

/// Retain the same code image when its closure's private captures are copied.
pub fn roc_hot_reload_retain_existing(code_ref: ?*anyopaque) void {
    const program: *DevProgram = @ptrCast(@alignCast(code_ref orelse return));
    acquireDevProgramRef(program);
}

comptime {
    @export(&shimGetOps, .{ .name = shim_symbols.roc_shim_get_ops });
    @export(&shimEntrypoint, .{ .name = shim_symbols.roc_entrypoint });
    @export(&shimDefaultMain, .{ .name = shim_symbols.roc_shim_default_main });
    @export(&shimIsolatedRun, .{ .name = shim_symbols.roc_isolated_run });
}

/// Run the entrypoint this process was started for and record what it did
/// (design.md "Isolated Effects"). An isolated-effects host calls this once,
/// between its own setup and teardown.
///
/// Returns whether the entrypoint ran to its end. When it crashed instead,
/// the crash is already recorded and whatever the Roc code had allocated was
/// abandoned, so a host that checks for leaks at teardown should not.
fn shimIsolatedRun() callconv(.c) bool {
    stack_probe.retain();
    const ops = shim_host_abi.getOps();
    const state = ensureRuntimeState(ops);
    const run = state.isolated_run orelse
        ops.crash("roc_isolated_run was called in a process that roc did not start to run isolated effects");
    if (run.slot.getState() != .assigned) ops.crash("roc_isolated_run was called more than once");

    run.slot.setState(.running);
    if (sljmp.supported) {
        isolated_crash_return_thread = currentThreadId();
        isolated_crash_return_set = true;
        if (sljmp.setjmp(&isolated_crash_return) != 0) {
            // The entrypoint crashed, and `isolatedCrashed` recorded it.
            isolated_crash_return_set = false;
            return false;
        }
    }
    var result: u8 align(16) = 0;
    executeDevEntrypoint(state.program, run.slot.ordinal, ops, &result, null);
    isolated_crash_return_set = false;
    run.slot.result = result;
    // A crash on another thread of the host has already decided the slot.
    return run.slot.finishRunning(.returned);
}

fn shimGetOps() callconv(.c) *anyopaque {
    return shim_host_abi.getOpsOpaque();
}

fn shimEntrypoint(
    entry_idx: u32,
    ops: *RocOps,
    ret_ptr: ?*anyopaque,
    arg_ptr: ?*anyopaque,
) callconv(.c) void {
    evaluateEntrypoint(entry_idx, ops, ret_ptr, arg_ptr);
}

fn shimDefaultMain(argc: usize, argv: [*][*:0]const u8) callconv(.c) usize {
    stack_probe.retain();
    if (!builtin.is_test and builtin.os.tag == .linux and
        (builtin.cpu.arch == .x86 or builtin.cpu.arch.isArm()))
        private_compiler_rt.retain();
    const ops = shim_host_abi.getOps();
    const app_args = if (argc > 1) argv[1..argc] else argv[0..0];
    var cli_args_list = shim_host_abi.buildDefaultRunCliArgs(app_args, allocator()) catch {
        ops.crash("Machine-code shim could not allocate default-app arguments");
    };

    var result: u8 align(16) = 0;
    shim_host_abi.resetInlineExpectFailed();
    evaluateEntrypoint(0, ops, &result, &cli_args_list);
    if (result == 0 and shim_host_abi.takeInlineExpectFailed()) return 1;
    return result;
}

test "loaded dev program borrows direct shared image metadata" {
    const code: []const u8 = switch (hostArch()) {
        .x86_64 => &[_]u8{0xC3},
        .aarch64 => &[_]u8{ 0xC0, 0x03, 0x5F, 0xD6 },
        .arm32 => &[_]u8{ 0x1E, 0xFF, 0x2F, 0xE1 }, // bx lr
        .x86, .other => return error.SkipZigTest,
    };

    const page_size = try SharedMemoryAllocator.getSystemPageSize();
    var shm = try SharedMemoryAllocator.createExecutable(std.testing.io, 64 * 1024, page_size);
    defer shm.deinit(std.testing.allocator);

    const entrypoints = [_]RunImage.EntrypointInput{
        .{ .ordinal = 0, .code_offset = 0 },
    };

    var plan = try RunImage.StaticDataPool.Plan.init(std.testing.allocator, &.{}, false);
    defer plan.deinit();
    const header = try RunImage.writeToSharedMemory(
        std.testing.allocator,
        shm.allocator(),
        shm.base_ptr,
        page_size,
        code,
        &entrypoints,
        &.{},
        &.{},
        &.{},
        &.{},
        &plan,
    );
    const view = try RunImage.viewMappedImage(header, shm.base_ptr, @intCast(header.image_size), shm.total_size);

    var program = try loadDevProgram(std.testing.allocator, &view, 0, hot_reload.invalid_descriptor_offset, null);
    defer program.deinit();

    try std.testing.expect(program.entrypoints.ptr == view.entrypoints.ptr);
    try std.testing.expect(program.code.ptr == view.code.ptr);
    try std.testing.expectEqual(@as(u32, 0), program.entrypoints[0].ordinal);
    try std.testing.expectEqual(@as(u64, 0), program.entrypoints[0].code_offset);
}

test "a jump stub jumps to its target" {
    const stub_size = jumpStubSize() catch return error.SkipZigTest;
    const Target = struct {
        fn answer() callconv(.c) u32 {
            return 42;
        }
    };
    var executable = try backend.ExecutableMemory.initWritable(stub_size, stub_size, 0);
    defer executable.deinit();
    try writeJumpStub(executable.memory[0..stub_size], @intFromPtr(&Target.answer));
    try executable.finishWrite();

    const stub: *const fn () callconv(.c) u32 = @ptrCast(@alignCast(executable.codePtr()));
    try std.testing.expectEqual(@as(u32, 42), stub());
}

test "an arm32 shim binds the __aeabi functions arm32 code divides and converts with" {
    if (comptime !(builtin.os.tag == .linux and builtin.cpu.arch == .arm)) return error.SkipZigTest;
    for (builtins.native_runtime_libcalls.arm_eabi_routines) |routine| {
        try std.testing.expect(resolveShimFunction(routine) != null);
    }
    // The quotient comes back in r0 and the remainder in r1: as a C
    // function, one 64-bit result with the quotient in its low word.
    const uidivmod: *const fn (u32, u32) callconv(.c) u64 = @ptrFromInt(resolveShimFunction("__aeabi_uidivmod").?);
    const result = uidivmod(47, 5);
    try std.testing.expectEqual(@as(u32, 9), @as(u32, @truncate(result)));
    try std.testing.expectEqual(@as(u32, 2), @as(u32, @truncate(result >> 32)));
    // A conversion returns its F64 in r0:r1 (the base procedure call
    // standard), not in d0: read it as the 64-bit integer C returns there.
    const l2d: *const fn (i64) callconv(.c) u64 = @ptrFromInt(resolveShimFunction("__aeabi_l2d").?);
    try std.testing.expectEqual(@as(f64, -4294967296.0), @as(f64, @bitCast(l2d(-(1 << 32)))));
}

test "data relocations patch data pointers" {
    var data = @as([(@sizeOf(usize) + 4)]u8, @splat(0));
    const source_name = "roc__source";
    const target_name = "roc__target";
    const symbol_names = source_name ++ target_name;
    const data_symbols = [_]RunImage.DataSymbol{
        .{
            .name = .{ .offset = 0, .len = source_name.len },
            .data_offset = 0,
            .len = @sizeOf(usize),
            .symbol_offset = 0,
            .alignment = @alignOf(usize),
        },
        .{
            .name = .{ .offset = source_name.len, .len = target_name.len },
            .data_offset = @sizeOf(usize),
            .len = data.len - @sizeOf(usize),
            .symbol_offset = 1,
            .alignment = 1,
        },
    };
    const data_relocations = [_]RunImage.DataRelocationRecord{
        .{
            .data_offset = 0,
            .symbol = .{ .offset = source_name.len, .len = target_name.len },
            .addend = 2,
            .target_kind = @backingInt(RunImage.StaticDataTargetKind.address),
        },
    };
    const view = RunImage.ProgramView{
        .executable = &.{},
        .code = &.{},
        .function_stubs = &.{},
        .entrypoints = &.{},
        .code_symbols = &.{},
        .relocations = &.{},
        .data_relocations = &data_relocations,
        .symbol_names = symbol_names,
        .data = &data,
        .data_symbols = &data_symbols,
        .page_size = 4096,
        .mapping = &.{},
        .static_code_references = false,
    };
    const relocation_context = RelocationContext{
        .view = &view,
        .function_stubs = &.{},
        .code_base = 0,
    };

    try applyDataRelocations(&view, &relocation_context);

    const expected = @intFromPtr(data[0..].ptr) + @sizeOf(usize) + 1 + 2;
    try std.testing.expectEqual(expected, std.mem.readInt(usize, data[0..@sizeOf(usize)], .little));
}

test "function-pointer data relocations patch generated Roc code pointers" {
    var code = [_]u8{ 0, 0, 0, 0 };
    var data = @as([@sizeOf(usize)]u8, @splat(0));
    const proc_name = "roc__p2a";
    const code_symbols = [_]RunImage.CodeSymbol{
        .{
            .name = .{ .offset = 0, .len = proc_name.len },
            .code_offset = 2,
        },
    };
    const data_relocations = [_]RunImage.DataRelocationRecord{
        .{
            .data_offset = 0,
            .symbol = .{ .offset = 0, .len = proc_name.len },
            .addend = 0,
            .target_kind = @backingInt(RunImage.StaticDataTargetKind.function_pointer),
        },
    };
    const view = RunImage.ProgramView{
        .executable = &code,
        .code = &code,
        .function_stubs = &.{},
        .entrypoints = &.{},
        .code_symbols = &code_symbols,
        .relocations = &.{},
        .data_relocations = &data_relocations,
        .symbol_names = proc_name,
        .data = &data,
        .data_symbols = &.{},
        .page_size = 4096,
        .mapping = &.{},
        .static_code_references = false,
    };
    const relocation_context = RelocationContext{
        .view = &view,
        .function_stubs = &.{},
        .code_base = @intFromPtr(code[0..].ptr),
    };

    try applyDataRelocations(&view, &relocation_context);

    const expected = @intFromPtr(code[0..].ptr) + 2;
    try std.testing.expectEqual(expected, std.mem.readInt(usize, data[0..], .little));
}

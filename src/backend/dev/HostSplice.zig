//! Links native excerpts into the compile-time evaluator's image. Runtime
//! symbols, builtins, Boxy support, hosted stubs, and carried data stay symbolic
//! until executable linking binds them in the compiler's process.
//!
//! The image is one mapping: the generated code, then a jump stub for every
//! function of the compiler the code calls, then the carried data, then the
//! program's static data, which stays writable so evaluation can publish
//! completed values into it. A call or data reference in object code is
//! PC-relative, and the compiler's own functions and heap can be anywhere in
//! the address space, so every such reference resolves to something inside
//! the mapping.

const std = @import("std");
const builtin = @import("builtin");
const builtins = @import("builtins");
const boxy_runtime = @import("boxy_runtime");
const lir = @import("lir");
const LirCodeGenMod = @import("LirCodeGen.zig");
const CodeExcerpt = @import("CodeExcerpt.zig");
const StaticDataExport = @import("StaticDataExport.zig").StaticDataExport;
const StaticDataImage = @import("StaticDataImage.zig").StaticDataImage;
const relocation_mod = @import("Relocation.zig");
const ExecutableMemory = @import("ExecutableMemory.zig").ExecutableMemory;
const arm32 = @import("arm32/mod.zig");
const Isa = @import("isa.zig").Isa;
const host_isa = @import("isa.zig").host;

const Allocator = std.mem.Allocator;
const HostLirCodeGen = LirCodeGenMod.HostLirCodeGen;
const BuiltinFn = builtins.builtin_registry.BuiltinFn;

/// Why an image could not be linked.
pub const LinkError = Allocator.Error || error{
    /// A relocation names something neither the compiler nor the image defines.
    UnresolvedSymbol,
    /// A relocation's site or encoding cannot be patched.
    InvalidRelocation,
    /// The executable mapping could not be made.
    MappingFailed,
    /// The code is larger than its calls to the stubs after it reach. Only
    /// an arm32 host returns it (design.md "arm32 Limits").
    CodeTooLarge,
};

const stub_size = 16;

/// Everything spliced into one image, until it is linked.
pub const HostSplice = struct {
    allocator: Allocator,
    /// The carried data items in placement order, one per name.
    data: std.ArrayList(CodeExcerpt.DataItem) = .empty,
    /// Each carried data item's index in `data`, by name.
    data_names: std.StringHashMap(u32),
    /// Counts carried data items examined to resolve relocation targets.
    test_target_reads: if (builtin.is_test) usize else void = if (builtin.is_test) 0 else {},
    /// Each data item's offset in the mapping once `link` has laid it out.
    data_offsets: std.StringHashMap(usize),
    /// Hosted functions spliced code calls, by name, with the stub's code
    /// offset.
    hosted_stubs: std.StringHashMap(usize),
    /// The name of the last relocation `link` could not bind.
    unresolved: ?[]const u8 = null,
    /// The program's static data, placed after the carried data.
    static_data: ?*const StaticDataImage.Layout = null,
    /// Where `link` placed the static data in the mapping.
    static_data_offset: usize = 0,
    /// Binds the code of objects already loaded into this process, which the
    /// image reaches through stubs as it reaches the compiler's functions.
    external: ?External = null,

    /// Addresses of functions defined outside the image, by symbol name.
    pub const External = struct {
        context: *const anyopaque,
        resolve: *const fn (context: *const anyopaque, name: []const u8) ?usize,
    };

    fn definedExternally(self: *const HostSplice, name: []const u8) bool {
        const defined = self.external orelse return false;
        return defined.resolve(defined.context, name) != null;
    }

    /// The function of the compiler compiled code calls by `name`.
    pub fn hostFunction(name: []const u8) ?usize {
        return compilerFunction(name);
    }

    pub fn init(allocator: Allocator) HostSplice {
        return .{
            .allocator = allocator,
            .data_names = std.StringHashMap(u32).init(allocator),
            .data_offsets = std.StringHashMap(usize).init(allocator),
            .hosted_stubs = std.StringHashMap(usize).init(allocator),
        };
    }

    fn targetItem(self: *HostSplice, index: usize) *const CodeExcerpt.DataItem {
        if (builtin.is_test) self.test_target_reads += 1;
        return &self.data.items[index];
    }

    /// Reserve the program's static data at the end of the mapping, laid
    /// out by `layout`, which must outlive `link`. Reserve it before
    /// generating hosted stubs, which no static data needs. The caller places
    /// the image in `staticDataMemory` once the mapping exists.
    pub fn reserveStaticData(self: *HostSplice, layout: *const StaticDataImage.Layout) void {
        std.debug.assert(layout.alignment.toByteUnits() <= std.heap.page_size_min);
        self.static_data = layout;
    }

    /// The memory `link` reserved for the static data in `executable`.
    pub fn staticDataMemory(self: *const HostSplice, executable: *ExecutableMemory) []u8 {
        const layout = self.static_data orelse unreachable; // callers reserve the static data with reserveStaticData before linking
        return executable.memory[self.static_data_offset..][0..layout.size];
    }

    pub fn deinit(self: *HostSplice) void {
        self.data.deinit(self.allocator);
        self.data_names.deinit();
        self.data_offsets.deinit();
        var stubs = self.hosted_stubs.keyIterator();
        while (stubs.next()) |name| self.allocator.free(name.*);
        self.hosted_stubs.deinit();
        self.* = undefined;
    }

    /// Carry excerpt data into the executable mapping, once per exact name.
    /// Records are copied; their names, bytes, and relocations remain borrowed
    /// and must outlive this splice and its `link` call.
    pub fn addDataItems(self: *HostSplice, items: []const CodeExcerpt.DataItem) Allocator.Error!void {
        for (items) |item| {
            const gop = try self.data_names.getOrPut(item.name);
            if (gop.found_existing) continue;
            errdefer _ = self.data_names.remove(item.name);
            gop.value_ptr.* = @intCast(self.data.items.len);
            try self.data.append(self.allocator, item);
        }
    }

    /// Forget the carried data `link` copied into the image. Its records,
    /// names, and bytes borrow their excerpts, which the caller may free
    /// once this returns; a spliced image whose excerpts are extracted
    /// later keeps both instead.
    pub fn releaseCarriedData(self: *HostSplice) void {
        self.data.clearAndFree(self.allocator);
        self.data_names.clearAndFree();
        self.data_offsets.clearAndFree();
    }

    /// Symbolic references which this program does not define itself. These
    /// come from emitted code, carried data and materialized callable pointers;
    /// a LIR call walk cannot account for the latter two. The caller owns the
    /// slice; names remain borrowed until code generation resumes.
    pub fn externalReferences(self: *const HostSplice, codegen: *HostLirCodeGen, materialized: []const StaticDataExport) Allocator.Error![][]const u8 {
        var code_symbols = std.StringHashMap(usize).init(self.allocator);
        defer {
            var keys = code_symbols.keyIterator();
            while (keys.next()) |name| self.allocator.free(name.*);
            code_symbols.deinit();
        }
        try collectCodeSymbols(self.allocator, codegen, &code_symbols);
        var names: std.StringHashMapUnmanaged(void) = .empty;
        defer names.deinit(self.allocator);
        const symbols = codegen.getSymbolNames();
        for (codegen.codegen.relocations.items) |relocation| {
            const name = switch (relocation) {
                .linked_function => |function| symbols[@backingInt(function.symbol)],
                .linked_data => |data| symbols[@backingInt(data.symbol)],
                .local_data, .retired => continue,
            };
            try names.put(self.allocator, name, {});
        }
        for (self.data.items) |item| for (item.relocations) |relocation| {
            try names.put(self.allocator, relocation.name, {});
        };
        for (materialized) |item| for (item.relocations) |relocation| {
            if (relocation.rc_helper != null or relocation.callable_capture_offset == .none) continue;
            const proc = relocation.procedure.get() orelse continue;
            if (codegen.compiledProcSymbol(proc) != null) continue;
            try names.put(self.allocator, relocation.target_symbol_name, {});
        };
        var result = std.ArrayList([]const u8).empty;
        errdefer result.deinit(self.allocator);
        var keys = names.keyIterator();
        while (keys.next()) |name| {
            if (compilerFunction(name.*) != null or code_symbols.contains(name.*) or self.data_names.contains(name.*)) continue;
            if (self.static_data) |layout| if (layout.symbolOffset(name.*) != null) continue;
            try result.append(self.allocator, name.*);
        }
        return result.toOwnedSlice(self.allocator);
    }

    /// Emit a stub for every hosted function the image names: a name that
    /// neither the compiler nor the image defines can only be the
    /// platform's, since object code is undefined in nothing else. The
    /// evaluator's own code names one where it takes a hosted function as a
    /// value. Runs after every procedure is compiled and before the image
    /// is finished.
    pub fn generateHostedStubs(self: *HostSplice, codegen: *HostLirCodeGen) Allocator.Error!void {
        var code_symbols = std.StringHashMap(usize).init(self.allocator);
        defer {
            var keys = code_symbols.keyIterator();
            while (keys.next()) |name| self.allocator.free(name.*);
            code_symbols.deinit();
        }
        try collectCodeSymbols(self.allocator, codegen, &code_symbols);
        var needed = std.ArrayList([]const u8).empty;
        defer needed.deinit(self.allocator);
        const names = codegen.getSymbolNames();
        for (codegen.codegen.relocations.items) |relocation| {
            const name = switch (relocation) {
                .linked_function => |function| names[@backingInt(function.symbol)],
                .linked_data => |data| blk: {
                    const name = names[@backingInt(data.symbol)];
                    if (self.static_data) |layout| if (layout.symbolOffset(name) != null) continue;
                    break :blk name;
                },
                .local_data, .retired => continue,
            };
            if (compilerFunction(name) != null or code_symbols.contains(name) or self.data_names.contains(name) or self.hosted_stubs.contains(name) or self.definedExternally(name)) continue;
            if (!containsName(needed.items, name)) try needed.append(self.allocator, name);
        }
        // A carried constant can hold a hosted function as a value.
        for (self.data.items) |item| for (item.relocations) |relocation| {
            // Data declarations are not hosted functions.
            if (!relocation.function) continue;
            const name = relocation.name;
            if (compilerFunction(name) != null or code_symbols.contains(name) or self.data_names.contains(name) or self.hosted_stubs.contains(name) or self.definedExternally(name)) continue;
            if (!containsName(needed.items, name)) try needed.append(self.allocator, name);
        };
        for (needed.items) |name| {
            const owned = try self.allocator.dupe(u8, name);
            errdefer self.allocator.free(owned);
            const offset = try codegen.generateHostedStub(name);
            try self.hosted_stubs.putNoClobber(owned, offset);
        }
    }

    /// Map the finished image executable: copy the code, give every function
    /// of the compiler it calls a stub, define the carried data, and patch
    /// every relocation.
    pub fn link(self: *HostSplice, codegen: *HostLirCodeGen) LinkError!ExecutableMemory {
        const code = codegen.getGeneratedCode();
        const names = codegen.getSymbolNames();

        var relocations = std.ArrayList(relocation_mod.Relocation).empty;
        defer relocations.deinit(self.allocator);
        for (codegen.getRelocations()) |indexed| {
            try relocations.append(self.allocator, switch (indexed) {
                .retired => continue,
                .linked_function => |function| .{ .linked_function = .{ .offset = function.offset, .name = names[@backingInt(function.symbol)], .kind = function.kind } },
                .linked_data => |data| .{ .linked_data = .{ .offset = data.offset, .name = names[@backingInt(data.symbol)], .kind = data.kind } },
                .local_data => |data| .{ .local_data = data },
            });
        }

        var code_symbols = std.StringHashMap(usize).init(self.allocator);
        defer {
            var keys = code_symbols.keyIterator();
            while (keys.next()) |name| self.allocator.free(name.*);
            code_symbols.deinit();
        }
        try collectCodeSymbols(self.allocator, codegen, &code_symbols);

        // Every compiler function the image reaches, in first-use order,
        // gets one stub.
        var stub_targets: std.AutoArrayHashMapUnmanaged(usize, void) = .empty;
        defer stub_targets.deinit(self.allocator);
        var binder = Binder{
            .splice = self,
            .code_symbols = &code_symbols,
            .stub_targets = &stub_targets,
            .allocator = self.allocator,
        };
        for (relocations.items) |relocation| {
            const name = switch (relocation) {
                .linked_function => |function| function.name,
                .linked_data => |data| data.name,
                .local_data => continue,
            };
            const binding = if (relocation == .linked_data) try binder.classifyData(name) else try binder.classify(name);
            if (binding == .unresolved) {
                self.unresolved = name;
                return error.UnresolvedSymbol;
            }
        }
        for (self.data.items) |item| for (item.relocations) |relocation| {
            const binding = if (relocation.function) try binder.classify(relocation.name) else try binder.classifyData(relocation.name);
            if (binding == .unresolved) {
                self.unresolved = relocation.name;
                return error.UnresolvedSymbol;
            }
        };

        const stubs_start = try placeStubs(host_isa, code.len, stub_targets.count());
        const data_start = std.mem.alignForward(usize, stubs_start + stub_targets.count() * stub_size, 16);
        var total = data_start;
        for (self.data.items) |item| {
            total = std.mem.alignForward(usize, total, @max(item.alignment, 1));
            try self.data_offsets.put(item.name, total);
            total += @max(item.bytes.len, 1);
        }
        // Static data starts on its own page, so it stays writable while
        // everything before it becomes executable. That is the kernel's page,
        // which can be larger than `page_size_min` (16 KiB on arm64 Linux).
        const executable_len = std.mem.alignForward(usize, total, std.heap.pageSize());
        if (self.static_data) |layout| {
            self.static_data_offset = executable_len;
            binder.static_data_start = executable_len;
            total = executable_len + layout.size;
        }

        var executable = ExecutableMemory.initWritable(total, code.len, 0) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.EmptyCode, error.MmapFailed, error.VirtualAllocFailed, error.UnsupportedPlatform => return error.MappingFailed,
        };
        errdefer executable.deinit();
        const image = executable.memory;
        @memcpy(image[0..code.len], code);
        binder.image_base = @intFromPtr(image.ptr);
        binder.stubs_start = stubs_start;
        for (stub_targets.keys(), 0..) |target, index| {
            writeStub(image[stubs_start + index * stub_size ..][0..stub_size], target);
        }
        for (self.data.items) |item| {
            const offset = self.data_offsets.get(item.name) orelse unreachable; // the layout loop above put every data item's name
            @memcpy(image[offset..][0..item.bytes.len], item.bytes);
        }

        for (relocations.items) |relocation| {
            const resolver: relocation_mod.SymbolResolverContext = if (relocation == .linked_data) Binder.resolveData else Binder.resolve;
            relocation_mod.applyRelocationsWithContext(image[0..code.len], binder.image_base, &.{relocation}, &binder, resolver) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.UnresolvedSymbol => return error.UnresolvedSymbol,
                error.InvalidOffset, error.UnsupportedRelocationEncoding, error.MisalignedBranchTarget, error.BranchOutOfRange => return error.InvalidRelocation,
            };
        }
        for (self.data.items) |item| {
            const offset = self.data_offsets.get(item.name) orelse unreachable; // the layout loop above put every data item's name
            for (item.relocations) |relocation| {
                const target = (if (relocation.function) binder.address(relocation.name) else binder.dataAddress(relocation.name)) orelse return error.UnresolvedSymbol;
                const field: usize = relocation.offset;
                if (field + @sizeOf(usize) > item.bytes.len) return error.InvalidRelocation;
                const value: usize = @intCast(@as(i128, target) + relocation.addend);
                std.mem.writeInt(usize, image[offset + field ..][0..@sizeOf(usize)], value, .little);
            }
        }

        if (self.static_data != null) {
            executable.finishWriteExecutablePrefix(executable_len) catch return error.MappingFailed;
        } else {
            executable.finishWrite() catch return error.MappingFailed;
        }
        return executable;
    }
};

/// The offset of the first of `stub_count` stubs placed after `code_len`
/// bytes of code. An arm32 call reaches a stub only by `bl`, -32 MiB to
/// +32 MiB - 4 from its own address + 8, and no linker adds a range thunk
/// between them. Any code word may call any stub, so the farthest stub
/// must be in reach of a `bl` at the first code byte; otherwise the code is
/// too large, which is refused before any call is patched.
fn placeStubs(comptime isa: ?Isa, code_len: usize, stub_count: usize) error{CodeTooLarge}!usize {
    const stubs_start = std.mem.alignForward(usize, code_len, stub_size);
    if (stub_count == 0) return stubs_start;
    if (isa) |known| switch (known) {
        .arm32 => if (!arm32.LinuxCodeGen.branchReaches(0, stubs_start + (stub_count - 1) * stub_size)) return error.CodeTooLarge,
        .x86_64, .aarch64 => {},
    };
    return stubs_start;
}

fn containsName(names: []const []const u8, name: []const u8) bool {
    for (names) |candidate| if (std.mem.eql(u8, candidate, name)) return true;
    return false;
}

const Binding = enum { compiler_function, image, unresolved };

/// Resolves relocation names against the compiler and the image.
const Binder = struct {
    splice: *HostSplice,
    code_symbols: *const std.StringHashMap(usize),
    stub_targets: *std.AutoArrayHashMapUnmanaged(usize, void),
    allocator: Allocator,
    image_base: usize = 0,
    stubs_start: usize = 0,
    static_data_start: usize = 0,

    /// Bind `name` before the image exists, registering a stub for a
    /// function of the compiler.
    fn classify(self: *Binder, name: []const u8) Allocator.Error!Binding {
        if (compilerFunction(name)) |target| {
            try self.stub_targets.put(self.allocator, target, {});
            return .compiler_function;
        }
        if (self.splice.hosted_stubs.contains(name) or self.code_symbols.contains(name) or self.splice.data_names.contains(name)) return .image;
        if (self.externalFunction(name)) |target| {
            try self.stub_targets.put(self.allocator, target, {});
            return .compiler_function;
        }
        return .unresolved;
    }

    fn externalFunction(self: *const Binder, name: []const u8) ?usize {
        const external = self.splice.external orelse return null;
        return external.resolve(external.context, name);
    }

    fn address(self: *const Binder, name: []const u8) ?usize {
        if (compilerFunction(name)) |target| {
            const index = self.stub_targets.getIndex(target) orelse return null;
            return self.image_base + self.stubs_start + index * stub_size;
        }
        if (self.splice.hosted_stubs.get(name)) |offset| return self.image_base + offset;
        if (self.code_symbols.get(name)) |offset| return self.image_base + offset;
        if (self.splice.data_offsets.get(name)) |offset| {
            const index = self.splice.data_names.get(name) orelse unreachable; // link keys data_offsets by data items, and addDataItems names every data item in data_names
            return self.image_base + offset + self.splice.targetItem(index).symbol_offset;
        }
        if (self.externalFunction(name)) |target| {
            const index = self.stub_targets.getIndex(target) orelse return null;
            return self.image_base + self.stubs_start + index * stub_size;
        }
        return null;
    }

    fn resolve(context: *const anyopaque, name: []const u8) ?usize {
        const self: *const Binder = @ptrCast(@alignCast(context));
        return self.address(name);
    }

    fn classifyData(self: *Binder, name: []const u8) Allocator.Error!Binding {
        if (self.splice.static_data) |layout| if (layout.symbolOffset(name) != null) return .image;
        return self.classify(name);
    }

    fn dataAddress(self: *const Binder, name: []const u8) ?usize {
        if (self.splice.static_data) |layout| if (layout.symbolOffset(name)) |offset| {
            return self.image_base + self.static_data_start + offset;
        };
        return self.address(name);
    }

    fn resolveData(context: *const anyopaque, name: []const u8) ?usize {
        const self: *const Binder = @ptrCast(@alignCast(context));
        return self.dataAddress(name);
    }
};

/// The compiler's own function `name` binds to: a builtin, a runtime symbol
/// of the in-process host, a Boxy runtime entry point, or a compiler-rt or C
/// routine. The dict seed is the compile-time evaluator's fixed zero, as it
/// is in the evaluator's own code.
fn compilerFunction(name: []const u8) ?usize {
    if (BuiltinFn.fromSymbolName(name)) |builtin_fn| {
        if (builtin_fn == .dict_pseudo_seed) return @intFromPtr(&comptimeDictSeed);
        return builtin_fn.wrapperAddress();
    }
    if (builtins.in_process_host.Symbol.fromName(name)) |symbol| return symbol.address();
    if (boxyRuntimeFunction(name)) |address| return address;
    return builtins.native_runtime_libcalls.resolve(name);
}

/// The in-process address of the Boxy runtime's `roc_desc_*` entry point
/// `name`, the one compiled code calls by that symbol.
fn boxyRuntimeFunction(name: []const u8) ?usize {
    const exports = boxy_runtime.exports;
    inline for (comptime @typeInfo(exports).@"struct".decl_names) |decl| {
        if (comptime std.mem.startsWith(u8, decl, "roc_desc_")) {
            if (std.mem.eql(u8, name, decl)) return @intFromPtr(&@field(exports, decl));
        }
    }
    return null;
}

fn comptimeDictSeed() callconv(.c) u64 {
    return 0;
}

/// Every procedure and refcount helper of the image by the name object code
/// gives it: the program's own, and the spliced ones.
fn collectCodeSymbols(allocator: Allocator, codegen: *const HostLirCodeGen, out: *std.StringHashMap(usize)) Allocator.Error!void {
    for (codegen.codeRegions()) |region| {
        const name: []u8 = switch (region.kind) {
            .proc => |proc_id| try codegen.store.getProcSpecImmediate(proc_id).identity.symbolName(allocator),
            .spliced_proc => |identity| try identity.symbolName(allocator),
            .rc_helper => |key| try LirCodeGenMod.compiledRcHelperSymbolName(allocator, codegen.layout_store, key),
            .spliced_helper => try allocator.dupe(u8, codegen.splicedHelperName(region.start + region.entry) orelse continue),
            .entrypoint, .message_pool_run, .branch_island, .hosted_stub => continue,
        };
        errdefer allocator.free(name);
        const gop = try out.getOrPut(name);
        if (gop.found_existing) {
            allocator.free(name);
            continue;
        }
        gop.value_ptr.* = region.start + region.entry;
    }
}

/// An absolute jump to `target`: x86_64 `jmp [rip]` over the address,
/// AArch64 `ldr x16, #8; br x16` over it, or arm32 `ldr pc, [pc, #-4]`
/// followed by it.
fn writeStub(stub: *[stub_size]u8, target: usize) void {
    @memset(stub, 0);
    if (host_isa) |isa| switch (isa) {
        .arm32 => {
            // `ldr pc, [pc, #-4]`: PC reads as this instruction's address + 8,
            // so the load takes the word that follows it.
            std.mem.writeInt(u32, stub[0..4], 0xE51FF004, .little);
            std.mem.writeInt(u32, stub[4..8], target, .little);
        },
        .x86_64 => {
            stub[0..6].* = .{ 0xFF, 0x25, 0x00, 0x00, 0x00, 0x00 };
            std.mem.writeInt(u64, stub[6..14], target, .little);
        },
        .aarch64 => {
            std.mem.writeInt(u32, stub[0..4], 0x58000050, .little);
            std.mem.writeInt(u32, stub[4..8], 0xD61F0200, .little);
            std.mem.writeInt(u64, stub[8..16], target, .little);
        },
    } else @import("base").invariant("HostSplice invariant violated: in-process stubs are written only on x86_64, aarch64 and arm32 hosts, not {t}", .{builtin.cpu.arch});
}

test "compiler functions resolve and the dict seed is the evaluator's zero" {
    try std.testing.expect(compilerFunction("roc_alloc") != null);
    try std.testing.expect(compilerFunction(BuiltinFn.crash_str.symbolName()) != null);
    try std.testing.expectEqual(@intFromPtr(&comptimeDictSeed), compilerFunction(BuiltinFn.dict_pseudo_seed.symbolName()).?);
    try std.testing.expect(compilerFunction("memcpy") != null);
    try std.testing.expect(compilerFunction("roc__p00") == null);
}

test "a stub jumps to its target" {
    if (comptime host_isa == null) return error.SkipZigTest;
    const Target = struct {
        fn answer() callconv(.c) u64 {
            return 42;
        }
    };
    var executable = try ExecutableMemory.initWritable(stub_size, stub_size, 0);
    defer executable.deinit();
    writeStub(executable.memory[0..stub_size], @intFromPtr(&Target.answer));
    try executable.finishWrite();
    const stub: *const fn () callconv(.c) u64 = @ptrCast(@alignCast(executable.codePtr()));
    try std.testing.expectEqual(@as(u64, 42), stub());
}

test "arm32 stubs out of reach of a bl at the first code byte are CodeTooLarge" {
    // A `bl` at the first code byte, as the encoder writes it before a
    // relocation points it at a stub.
    var emit = arm32.LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();
    try emit.bl(0);
    const call = [_]relocation_mod.Relocation{.{ .linked_function = .{ .offset = 0, .name = "stub", .kind = .arm32_call } }};
    const Stub = struct {
        fn address(context: *const anyopaque, _: []const u8) ?usize {
            return @as(*const usize, @ptrCast(@alignCast(context))).*;
        }
    };
    var code: [4]u8 = undefined;

    // Code at the limit with one stub: the stub, at 32 MiB, is in reach.
    const first = try placeStubs(.arm32, arm32.code_limit, 1);
    @memcpy(&code, emit.buf.items);
    try relocation_mod.applyRelocationsWithContext(&code, 0, &call, &first, Stub.address);

    // A second stub, 16 bytes further, is not.
    try std.testing.expectError(error.CodeTooLarge, placeStubs(.arm32, arm32.code_limit, 2));
    const second = first + stub_size;
    @memcpy(&code, emit.buf.items);
    try std.testing.expectError(error.BranchOutOfRange, relocation_mod.applyRelocationsWithContext(&code, 0, &call, &second, Stub.address));

    // Other hosts' calls reach that far.
    try std.testing.expectEqual(first, try placeStubs(.x86_64, arm32.code_limit, 2));
}

test "compiler symbols keep precedence over image definitions" {
    const allocator = std.testing.allocator;
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    var symbols = std.StringHashMap(usize).init(allocator);
    defer symbols.deinit();
    var targets: std.AutoArrayHashMapUnmanaged(usize, void) = .empty;
    defer targets.deinit(allocator);
    var binder = Binder{
        .splice = &splice,
        .code_symbols = &symbols,
        .stub_targets = &targets,
        .allocator = allocator,
        .image_base = 4096,
        .stubs_start = 32,
    };
    try std.testing.expectEqual(Binding.unresolved, try binder.classify("roc__comptime_unknown"));
    try symbols.put("memcpy", 8);
    try std.testing.expectEqual(Binding.compiler_function, try binder.classify("memcpy"));
    try symbols.put("roc__pexample", 8);
    try std.testing.expectEqual(Binding.image, try binder.classify("roc__pexample"));
    try std.testing.expectEqual(@as(?usize, 4104), binder.address("roc__pexample"));
}

test "CTFE external references include carried data and frozen callbacks but exclude local definitions" {
    if (comptime host_isa == null) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try @import("layout").Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    // The frozen value's callback names a procedure the image never compiles.
    const result = try store.addLocal(.{ .layout_idx = .i64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = result,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .i64 } },
        .next = ret,
    } }, .test_fixture);
    const uncompiled = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = lir.ProcIdentity.forTest(1),
        .args = lir.LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = .i64,
    }, .none);
    var codegen = try HostLirCodeGen.init(allocator, &store, &layouts, .{}, .default);
    defer codegen.deinit();
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    const bytes = @as([40]u8, @splat(0));
    try splice.addDataItems(&.{.{
        .name = "local_data",
        .bytes = &bytes,
        .alignment = 8,
        .symbol_offset = 0,
        .relocations = &.{
            .{ .offset = 0, .name = "carried_callback", .addend = 0, .function = true },
            .{ .offset = 8, .name = "external_data", .addend = 0, .function = false },
            .{ .offset = 16, .name = "local_data", .addend = 0, .function = false },
            .{ .offset = 24, .name = "memcpy", .addend = 0, .function = true },
            .{ .offset = 32, .name = "frozen_value", .addend = 0, .function = false },
        },
    }});
    const frozen = [_]StaticDataExport{.{
        .symbol_name = "frozen_value",
        .bytes = bytes[0..8],
        .alignment = 8,
        .relocations = &.{.{
            .offset = 0,
            .target_symbol_name = "frozen_callback",
            .kind = .function_pointer,
            .callable_capture_offset = .some(8),
            .procedure = .some(uncompiled),
        }},
    }};
    var layout = try StaticDataImage.Layout.plan(allocator, &frozen, .{});
    defer layout.deinit(allocator);
    splice.reserveStaticData(&layout);
    const references = try splice.externalReferences(&codegen, &frozen);
    defer allocator.free(references);
    try std.testing.expectEqual(@as(usize, 3), references.len);
    for ([_][]const u8{ "carried_callback", "external_data", "frozen_callback" }) |name| try std.testing.expect(containsName(references, name));
}

test "static data is placed in the mapping and stays writable" {
    if (comptime host_isa == null) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try @import("layout").Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    var codegen = try HostLirCodeGen.init(allocator, &store, &layouts, .{}, .default);
    defer codegen.deinit();
    _ = try codegen.generateHostedStub("test_unused_entry");

    const exports = [_]StaticDataExport{.{
        .symbol_name = "test_mutable_slot",
        .bytes = &(@as([16]u8, @splat(0))),
        .symbol_offset = 8,
        .alignment = 8,
    }};
    var layout = try StaticDataImage.Layout.plan(allocator, &exports, .{});
    var layout_live = true;
    defer if (layout_live) layout.deinit(allocator);
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    // A carried item that points at the slot.
    const pointers = [_]CodeExcerpt.DataItem{.{
        .name = "test_slot_pointer",
        .bytes = &(@as([8]u8, @splat(0))),
        .alignment = 8,
        .symbol_offset = 0,
        .relocations = &.{.{ .offset = 0, .name = "test_mutable_slot", .addend = 0, .function = false }},
    }};
    try splice.addDataItems(&pointers);
    splice.reserveStaticData(&layout);
    try splice.generateHostedStubs(&codegen);
    try codegen.finishImage();

    var executable = try splice.link(&codegen);
    defer executable.deinit();
    layout_live = false;
    var slots = try layout.place(allocator, splice.staticDataMemory(&executable));
    defer slots.deinit();
    const offset = splice.data_offsets.get("test_slot_pointer").?;
    const address = std.mem.readInt(usize, executable.memory[offset..][0..@sizeOf(usize)], .little);
    try std.testing.expectEqual(slots.symbolAddress("test_mutable_slot").?, address);
    const base_address = @intFromPtr(executable.memory.ptr);
    try std.testing.expect(address >= base_address and address < base_address + executable.memory.len);
    const slot: *u64 = @ptrFromInt(address);
    slot.* = 42;
    try std.testing.expectEqual(@as(u64, 42), std.mem.readInt(u64, slots.allocation[8..16], .little));
    // Linking must not bake the mapping's address into retained source data.
    try std.testing.expectEqual(@as(usize, 0), std.mem.readInt(usize, splice.data.items[0].bytes[0..@sizeOf(usize)], .little));
}

test "a linked image outlives its released carried data" {
    if (comptime host_isa == null) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try @import("layout").Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    var codegen = try HostLirCodeGen.init(allocator, &store, &layouts, .{}, .default);
    defer codegen.deinit();
    _ = try codegen.generateHostedStub("test_unused_entry");

    // The carried item's storage stands in for the excerpts that own it.
    const name = try allocator.dupe(u8, "test_carried_pointer");
    var name_live = true;
    defer if (name_live) allocator.free(name);
    const bytes = try allocator.alloc(u8, 2 * @sizeOf(usize));
    var bytes_live = true;
    defer if (bytes_live) allocator.free(bytes);
    @memset(bytes[0..@sizeOf(usize)], 0x5a);
    @memset(bytes[@sizeOf(usize)..], 0);
    const relocations = try allocator.dupe(CodeExcerpt.DataRelocation, &.{.{ .offset = @sizeOf(usize), .name = name, .addend = 0, .function = false }});
    var relocations_live = true;
    defer if (relocations_live) allocator.free(relocations);

    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    try splice.addDataItems(&.{.{ .name = name, .bytes = bytes, .alignment = 8, .symbol_offset = 0, .relocations = relocations }});
    try splice.generateHostedStubs(&codegen);
    try codegen.finishImage();
    var executable = try splice.link(&codegen);
    defer executable.deinit();
    const offset = splice.data_offsets.get(name).?;

    splice.releaseCarriedData();
    try std.testing.expectEqual(@as(usize, 0), splice.data.items.len);
    try std.testing.expectEqual(@as(u32, 0), splice.data_names.count());
    try std.testing.expectEqual(@as(u32, 0), splice.data_offsets.count());
    @memset(bytes, 0xa5);
    allocator.free(relocations);
    relocations_live = false;
    allocator.free(bytes);
    bytes_live = false;
    allocator.free(name);
    name_live = false;

    // The image holds its own copy of the item, pointing at itself.
    const placed = executable.memory[offset..][0 .. 2 * @sizeOf(usize)];
    try std.testing.expectEqualSlices(u8, &@as([@sizeOf(usize)]u8, @splat(0x5a)), placed[0..@sizeOf(usize)]);
    try std.testing.expectEqual(@intFromPtr(executable.memory.ptr) + offset, std.mem.readInt(usize, placed[@sizeOf(usize)..][0..@sizeOf(usize)], .little));
}

test "linking many data items resolves each pointer through its target's own symbol offset" {
    // Every item points at the next one, including the last back to the first.
    if (comptime host_isa == null) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var store = lir.LirStore.init(allocator);
    defer store.deinit();
    var layouts = try @import("layout").Store.init(allocator, @import("base").target.TargetUsize.native);
    defer layouts.deinit();
    var codegen = try HostLirCodeGen.init(allocator, &store, &layouts, .{}, .default);
    defer codegen.deinit();
    _ = try codegen.generateHostedStub("test_unused_entry");

    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const count = 256;
    const items = try arena.allocator().alloc(CodeExcerpt.DataItem, count);
    const names = try arena.allocator().alloc([]const u8, count);
    for (names, 0..) |*name, index| name.* = try std.fmt.allocPrint(arena.allocator(), "test_item_{d}", .{index});
    for (items, 0..) |*item, index| {
        const bytes = try arena.allocator().alloc(u8, 2 * @sizeOf(usize));
        @memset(bytes, 0);
        const relocations = try arena.allocator().alloc(CodeExcerpt.DataRelocation, 1);
        relocations[0] = .{ .offset = @sizeOf(usize), .name = names[(index + 1) % count], .addend = 0, .function = false };
        item.* = .{
            .name = names[index],
            .bytes = bytes,
            .alignment = @alignOf(usize),
            .symbol_offset = @sizeOf(usize),
            .relocations = relocations,
        };
    }
    var splice = HostSplice.init(allocator);
    defer splice.deinit();
    try splice.addDataItems(items);
    try splice.generateHostedStubs(&codegen);
    try codegen.finishImage();
    var executable = try splice.link(&codegen);
    defer executable.deinit();
    try std.testing.expectEqual(count, splice.test_target_reads);
    const base_address = @intFromPtr(executable.memory.ptr);
    for (names, 0..) |name, index| {
        const offset = splice.data_offsets.get(name).?;
        const pointer = std.mem.readInt(usize, executable.memory[offset + @sizeOf(usize) ..][0..@sizeOf(usize)], .little);
        const target = splice.data_offsets.get(names[(index + 1) % count]).?;
        try std.testing.expectEqual(base_address + target + @sizeOf(usize), pointer);
    }
}

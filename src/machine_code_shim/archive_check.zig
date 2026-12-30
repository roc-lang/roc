//! Build-time preparation and verification of each shim archive's complete
//! symbol contract: the machine-code shim's and the interpreter shim's.
//! This tool is a dependency of embedding/installing the archive, never a part
//! of Roc's runtime. Unknown imports and non-interface exports are errors even
//! when weak or hidden: a platform must not supply or interpose Roc internals.
const std = @import("std");
const symbols = @import("shim_symbols");
const Os = enum { linux, macos, windows };

const ArchiveError = std.fmt.ParseIntError || error{
    DuplicateExport,
    UnexpectedExport,
    UnexpectedImport,
    UnexpectedTls,
    NoObjectMembers,
    MissingExport,
    MalformedObject,
    NotAnArchive,
    MalformedArchive,
    NotElf,
    UnsupportedElf,
    NotRelocatable,
    MissingSymbolTable,
    NotMachO,
    MalformedSymbol,
    IndirectSymbol,
    UnsupportedCoff,
    UnsupportedCoffDefinition,
    TooManyCoffObjects,
};
const PrepareError = ArchiveError || std.mem.Allocator.Error || error{NoSpaceLeft};
const MainError = PrepareError || std.process.Args.ToSliceError ||
    std.Io.Dir.ReadFileAllocError || std.Io.Dir.WriteFileError || error{
    ExpectedShimArchOsInputAndOutputPaths,
    UnsupportedShim,
    UnsupportedTarget,
};

/// The Roc symbols one shim archive defines for, and requires of, the
/// platform link. Everything else it defines must be private to it.
const Contract = struct {
    exports: []const []const u8,
    imports: []const []const u8,
    /// Whether the shim may define thread-local variables, which a platform
    /// executable's C runtime then allocates. The interpreter keeps per-thread
    /// state; the freestanding machine-code shim has no TLS startup of its own.
    tls: bool,
};
/// The most exports any contract has.
const max_exports = 4;

/// Builtins reference these weakly; a platform executable leaves them
/// undefined, and the `?`-in-expect region or a crash at code checking
/// rejected goes unrecorded.
const in_process_recorders = [_][]const u8{
    symbols.roc_expect_err_region,
    symbols.roc_checked_error_reached,
};

const machine_code: Contract = .{
    .exports = &.{
        symbols.roc_shim_get_ops,
        symbols.roc_entrypoint,
        symbols.roc_shim_default_main,
        symbols.roc_isolated_run,
    },
    .imports = &(symbols.runtime_set ++ .{
        symbols.roc_shim_hosted_fns,
        symbols.roc_shim_hosted_count,
        symbols.roc_shim_hosted_names,
        symbols.roc_shim_package_fns,
        symbols.roc_shim_package_names,
        symbols.roc_shim_package_count,
    } ++ in_process_recorders),
    .tls = false,
};

const interpreter: Contract = .{
    // The interpreter's hosted-call trampoline is an assembly object of its
    // own (src/eval/host_trampoline.S), so the shim's Zig object reaches it by
    // this global name.
    .exports = interpreter_without_trampoline.exports ++ .{"rocCallTrampoline"},
    .imports = interpreter_without_trampoline.imports,
    .tls = interpreter_without_trampoline.tls,
};

/// The interpreter on an architecture the hosted-call trampoline is not
/// written for, where it calls hosted functions with a uniform signature
/// instead (`host_trampoline.available`).
const interpreter_without_trampoline: Contract = .{
    .exports = &.{
        symbols.roc_shim_get_ops,
        symbols.roc_entrypoint,
        symbols.roc_entrypoint_from_image,
    },
    .imports = &(symbols.runtime_set ++ .{
        symbols.roc_shim_hosted_fns,
        symbols.roc_shim_hosted_count,
    } ++ in_process_recorders),
    .tls = true,
};

comptime {
    for ([_]Contract{ machine_code, interpreter, interpreter_without_trampoline }) |contract| {
        if (contract.exports.len > max_exports) @compileError("raise max_exports");
    }
}

// Explicit OS ABI dependencies, not symbols discovered from the built archive.
// These standard C memory/math operations are also emitted as libcalls by
// Zig's backends. They belong to the platform C ABI, unlike __clear_cache and
// compiler-rt arithmetic helpers. IO itself uses direct syscalls on Linux.
const c_imports = symbols.c_memory_set ++ symbols.c_math_set;
// ELF's GOT anchor is supplied by the linker, not by a platform host.
// The freestanding shim has no TLS startup and must not import a TLS resolver.
// The DWARF unwinders a host may link, referenced weakly: a run image's
// call frame information is registered with whichever the host has
// (`backend.dev.FrameRegistration`), and none is required.
const linux_unwinder_imports = [_][]const u8{
    "__register_frame",                   "__deregister_frame",
    "__unw_add_dynamic_eh_frame_section", "__unw_remove_dynamic_eh_frame_section",
    "__unw_add_dynamic_fde",              "__unw_remove_dynamic_fde",
};
const linux_imports = c_imports ++ .{"_GLOBAL_OFFSET_TABLE_"} ++ linux_unwinder_imports;
// Position-independent code reaches a thread-local through the general-dynamic
// resolver, which the platform executable's link relaxes away.
const linux_tls_imports = [_][]const u8{ "__tls_get_addr", "___tls_get_addr" };
const darwin_imports = [_][]const u8{
    // libSystem's IO, mapping, synchronization, TLS and stack-protector ABI.
    "bzero",                 "_NSGetExecutablePath", "__bzero",                "__error",               "__stack_chk_fail",
    "__stack_chk_guard",     "__ulock_wait",         "__ulock_wake",           "_tlv_bootstrap",        "abort",
    "close",                 "close$NOCANCEL",       "mmap",                   "mprotect",              "munmap",
    "openat",                "os_unfair_lock_lock",  "os_unfair_lock_trylock", "os_unfair_lock_unlock", "pread",
    "pthread_threadid_np",   "read",                 "sigaction",              "sigemptyset",           "write",
    "sys_icache_invalidate",
    // The support image's system library calls are resolved by name.
    "dlsym",
    // LLVM lowers a fill with a repeating 16-byte pattern to this.
                   "memset_pattern16",
    // libunwind's registration of a run image's call frame information.
          "__register_frame",      "__deregister_frame",
    // Leaving crashed Roc code (`sljmp`).
    "_setjmp",               "_longjmp",
};
const windows_imports = c_imports ++ .{
    // Kernel32/ntdll APIs used by the mapping and minimal std.Io implementations.
    "CloseHandle",                       "CreateFileW",                "FlushInstructionCache",   "GetLastError",
    "GetModuleFileNameW",                "MapViewOfFile",              "NtAllocateVirtualMemory", "NtFreeVirtualMemory",
    "ReadFile",                          "RtlAcquireSRWLockExclusive", "RtlExitUserProcess",      "RtlReleaseSRWLockExclusive",
    "RtlTryAcquireSRWLockExclusive",     "RtlWaitOnAddress",           "RtlWakeAddressAll",       "RtlWakeAddressSingle",
    "UnmapViewOfFile",                   "VirtualProtect",             "WriteFile",               "MapViewOfFileEx",
    "RtlRemoveVectoredExceptionHandler",
    // The support image's system library calls are resolved by name.
    "GetModuleHandleW",           "GetProcAddress",
    // The Windows CRT initializes the module's native TLS index.
             "_tls_index",
    "_fltused",
} ++ .{
    // A composed run image's function table is registered with the process.
    "RtlAddFunctionTable",
    "RtlDeleteFunctionTable",
};
const Check = struct {
    os: Os,
    contract: *const Contract,
    found: [max_exports]bool = @splat(false),
    members: usize = 0,

    fn symbol(self: *Check, name: []const u8, defined: bool, global: bool) ArchiveError!void {
        if (!global) return;
        if (defined) {
            for (self.contract.exports, 0..) |expected, i| {
                if (std.mem.eql(u8, name, expected)) {
                    if (self.found[i]) return error.DuplicateExport;
                    self.found[i] = true;
                    return;
                }
            }
            if (!@import("builtin").is_test) std.debug.print("unexpected global definition: {s}\n", .{name});
            return error.UnexpectedExport;
        }
        // One of the archive's objects reaching another; `finish` requires
        // the definition.
        if (contains(self.contract.exports, name)) return;
        if (contains(self.contract.imports, name)) return;
        const permitted = switch (self.os) {
            .linux => contains(&linux_imports, name) or
                (self.contract.tls and contains(&linux_tls_imports, name)),
            .macos => contains(&darwin_imports, name) or contains(&c_imports, name),
            .windows => contains(&windows_imports, if (std.mem.startsWith(u8, name, "__imp_")) name[6..] else name),
        };
        if (!permitted) {
            if (!@import("builtin").is_test) std.debug.print("unexpected external dependency: {s}\n", .{name});
            return error.UnexpectedImport;
        }
    }

    fn finish(self: *const Check) ArchiveError!void {
        if (self.members == 0) return error.NoObjectMembers;
        for (self.contract.exports, self.found[0..self.contract.exports.len]) |name, found| {
            if (!found) {
                if (!@import("builtin").is_test) std.debug.print("missing shim export: {s}\n", .{name});
                return error.MissingExport;
            }
        }
    }
};

fn contains(names: []const []const u8, name: []const u8) bool {
    for (names) |expected| if (std.mem.eql(u8, expected, name)) return true;
    return false;
}

fn interpreterContract(arch: std.Target.Cpu.Arch) *const Contract {
    return if (arch == .x86_64 or arch == .aarch64) &interpreter else &interpreter_without_trampoline;
}

/// Prepare and verify an input archive, writing output only after its contract passes.
pub fn main(init: std.process.Init) MainError!void {
    const gpa = init.gpa;
    const args = try init.minimal.args.toSlice(init.arena.allocator());
    if (args.len != 6) return error.ExpectedShimArchOsInputAndOutputPaths;
    const arch = std.meta.stringToEnum(std.Target.Cpu.Arch, args[2]) orelse return error.UnsupportedTarget;
    const contract: *const Contract = if (std.mem.eql(u8, args[1], "machine_code"))
        &machine_code
    else if (std.mem.eql(u8, args[1], "interpreter"))
        interpreterContract(arch)
    else
        return error.UnsupportedShim;
    const os = std.meta.stringToEnum(Os, args[3]) orelse return error.UnsupportedTarget;
    const bytes = try std.Io.Dir.cwd().readFileAlloc(init.io, args[4], gpa, .unlimited);
    defer gpa.free(bytes);
    const prepared = if (os == .windows) try prepareCoffArchive(gpa, bytes, contract) else bytes;
    defer if (prepared.ptr != bytes.ptr) gpa.free(prepared);
    var check: Check = .{ .os = os, .contract = contract };
    scanArchive(prepared, &check) catch |err| {
        std.debug.print("FAILED: {s}: {s}\n", .{ args[4], @errorName(err) });
        return err;
    };
    try check.finish();
    try std.Io.Dir.cwd().writeFile(init.io, .{ .sub_path = args[5], .data = prepared });
}

// All byte access is checked. Truncated files, missing symbol tables, unknown
// archive members and unsupported encodings must fail closed, never pass a
// vacuous check. Object widths come from their headers, not the build host.
fn slice(bytes: []const u8, offset: usize, len: usize) error{MalformedObject}![]const u8 {
    if (offset > bytes.len or len > bytes.len - offset) return error.MalformedObject;
    return bytes[offset..][0..len];
}
fn int(comptime T: type, bytes: []const u8, offset: usize) error{MalformedObject}!T {
    return std.mem.readInt(T, (try slice(bytes, offset, @sizeOf(T)))[0..@sizeOf(T)], .little);
}
fn string(bytes: []const u8, offset: usize) error{MalformedObject}![]const u8 {
    const rest = try slice(bytes, offset, bytes.len -| offset);
    const len = std.mem.findScalar(u8, rest, 0) orelse return error.MalformedObject;
    return rest[0..len];
}

fn scanArchive(bytes: []const u8, check: *Check) ArchiveError!void {
    try walkArchive(bytes, check.os, check, struct {
        fn visit(state: *Check, member: []const u8) ArchiveError!void {
            switch (state.os) {
                .linux => try scanElf(member, state),
                .macos => try scanMachO(member, state),
                .windows => try scanCoff(member, state),
            }
            state.members += 1;
        }
    }.visit);
}

fn walkArchive(bytes: []const u8, os: Os, context: anytype, comptime visit: anytype) ArchiveError!void {
    if (!std.mem.startsWith(u8, bytes, "!<arch>\n")) return error.NotAnArchive;
    var offset: usize = 8;
    var long_names: []const u8 = &.{};
    while (offset < bytes.len) {
        const header = try slice(bytes, offset, 60);
        if (!std.mem.eql(u8, header[58..60], "`\n")) return error.MalformedArchive;
        var name = std.mem.trimEnd(u8, header[0..16], " ");
        const size = try std.fmt.parseInt(usize, std.mem.trimEnd(u8, header[48..58], " "), 10);
        offset += 60;
        var member = try slice(bytes, offset, size);
        if (std.mem.startsWith(u8, name, "#1/")) {
            const len = try std.fmt.parseInt(usize, name[3..], 10);
            name = std.mem.trimEnd(u8, try slice(member, 0, len), "\x00");
            member = member[len..];
        } else if (std.mem.eql(u8, name, "//")) {
            long_names = member;
        } else if (name.len > 1 and name[0] == '/' and std.ascii.isDigit(name[1])) {
            const start = try std.fmt.parseInt(usize, name[1..], 10);
            const rest = try slice(long_names, start, long_names.len -| start);
            const terminator: u8 = if (os == .windows) 0 else '\n';
            const len = std.mem.findScalar(u8, rest, terminator) orelse return error.MalformedArchive;
            name = std.mem.trimEnd(u8, rest[0..len], "/");
        }
        const index = std.mem.eql(u8, name, "/") or std.mem.eql(u8, name, "//") or
            std.mem.eql(u8, name, "/SYM64/") or std.mem.eql(u8, name, "__.SYMDEF") or
            std.mem.eql(u8, name, "__.SYMDEF SORTED") or std.mem.eql(u8, name, "__.SYMDEF_64") or
            std.mem.eql(u8, name, "__.SYMDEF_64 SORTED");
        if (!index) try visit(context, member);
        offset += size;
        if (offset % 2 != 0) {
            _ = try slice(bytes, offset, 1);
            offset += 1;
        }
    }
}

fn scanElf(bytes: []const u8, check: *Check) ArchiveError!void {
    if (!std.mem.startsWith(u8, bytes, "\x7fELF")) return error.NotElf;
    if (try int(u8, bytes, 5) != 1) return error.UnsupportedElf;
    return switch (try int(u8, bytes, 4)) {
        1 => scanElfClass(u32, bytes, check),
        2 => scanElfClass(u64, bytes, check),
        else => error.UnsupportedElf,
    };
}

fn scanElfClass(comptime Word: type, bytes: []const u8, check: *Check) ArchiveError!void {
    const wide = Word == u64;
    const section_size = if (wide) 64 else 40;
    const symbol_size = if (wide) 24 else 16;
    if (try int(u16, bytes, 16) != @backingInt(std.elf.ET.REL)) return error.NotRelocatable;
    const shoff = std.math.cast(usize, try int(Word, bytes, if (wide) 40 else 32)) orelse return error.MalformedObject;
    const shsize = try int(u16, bytes, if (wide) 58 else 46);
    const shnum = try int(u16, bytes, if (wide) 60 else 48);
    if (shsize != section_size or shnum == 0) return error.MalformedObject;
    const sections = try slice(bytes, shoff, @as(usize, shnum) * shsize);
    var found_table = false;
    for (0..shnum) |i| {
        const sh = sections[i * shsize ..][0..section_size];
        if (!check.contract.tls and try int(Word, sh, 8) & std.elf.SHF_TLS != 0) return error.UnexpectedTls;
        if (try int(u32, sh, 4) != std.elf.SHT_SYMTAB) continue;
        found_table = true;
        const link = try int(u32, sh, if (wide) 40 else 24);
        if (link >= shnum) return error.MalformedObject;
        const strsh = sections[@as(usize, link) * shsize ..][0..section_size];
        if (try int(u32, strsh, 4) != std.elf.SHT_STRTAB) return error.MalformedObject;
        const strings = try elfSectionBytes(Word, bytes, strsh);
        if (try int(Word, sh, if (wide) 56 else 36) != symbol_size) return error.MalformedObject;
        const table = try elfSectionBytes(Word, bytes, sh);
        if (table.len == 0 or table.len % symbol_size != 0) return error.MalformedObject;
        for (0..table.len / symbol_size) |s| {
            const sym = table[s * symbol_size ..][0..symbol_size];
            const info = sym[if (wide) 4 else 12];
            // Without the contract's TLS, local TLS is equally invalid: it still
            // needs the host to install a TLS image, even when codegen does not
            // call a global resolver.
            if (!check.contract.tls and info & 0xf == std.elf.STT_TLS) return error.UnexpectedTls;
            const bind = info >> 4;
            if (bind == std.elf.STB_LOCAL) continue;
            const name = try string(strings, try int(u32, sym, 0));
            try check.symbol(name, try int(u16, sym, if (wide) 6 else 14) != std.elf.SHN_UNDEF, true);
        }
    }
    if (!found_table) return error.MissingSymbolTable;
}

fn elfSectionBytes(comptime Word: type, bytes: []const u8, section: []const u8) ArchiveError![]const u8 {
    const offset = std.math.cast(usize, try int(Word, section, if (Word == u64) 24 else 16)) orelse return error.MalformedObject;
    const len = std.math.cast(usize, try int(Word, section, if (Word == u64) 32 else 20)) orelse return error.MalformedObject;
    return slice(bytes, offset, len);
}

fn scanMachO(bytes: []const u8, check: *Check) ArchiveError!void {
    if (try int(u32, bytes, 0) != std.macho.MH_MAGIC_64) return error.NotMachO;
    if (try int(u32, bytes, 12) != std.macho.MH_OBJECT) return error.NotRelocatable;
    const count = try int(u32, bytes, 16);
    const commands = try slice(bytes, 32, try int(u32, bytes, 20));
    var offset: usize = 0;
    var found_table = false;
    for (0..count) |_| {
        const cmd = try int(u32, commands, offset);
        const size = try int(u32, commands, offset + 4);
        if (size < 8) return error.MalformedObject;
        const command = try slice(commands, offset, size);
        if (cmd == @backingInt(std.macho.LC.SYMTAB)) {
            found_table = true;
            const table = try slice(bytes, try int(u32, command, 8), @as(usize, try int(u32, command, 12)) * 16);
            const strings = try slice(bytes, try int(u32, command, 16), try int(u32, command, 20));
            if (table.len == 0) return error.MissingSymbolTable;
            for (0..table.len / 16) |i| {
                const sym = table[i * 16 ..][0..16];
                const kind = sym[4];
                if (kind & 0xe0 != 0 or kind & 1 == 0) continue; // STAB or local
                const name = try string(strings, try int(u32, sym, 0));
                if (name.len == 0 or name[0] != '_') return error.MalformedSymbol;
                const symbol_kind = kind & 0x0e;
                if (symbol_kind == 0x0a) return error.IndirectSymbol;
                try check.symbol(name[1..], symbol_kind != 0 or try int(u64, sym, 8) != 0, true);
            }
        }
        offset += size;
    }
    if (offset != commands.len or !found_table) return error.MissingSymbolTable;
}

fn scanCoff(bytes: []const u8, check: *Check) ArchiveError!void {
    const machine = try int(u16, bytes, 0);
    if (machine != 0x8664 and machine != 0xaa64) return error.UnsupportedCoff;
    if (try int(u16, bytes, 16) != 0) return error.NotRelocatable;
    const start = try int(u32, bytes, 8);
    const count = try int(u32, bytes, 12);
    if (start == 0 or count == 0) return error.MissingSymbolTable;
    const table = try slice(bytes, start, @as(usize, count) * 18);
    const strstart = @as(usize, start) + table.len;
    const strings = try slice(bytes, strstart, try int(u32, bytes, strstart));
    if (strings.len < 4) return error.MalformedObject;
    var i: usize = 0;
    while (i < count) {
        const sym = table[i * 18 ..][0..18];
        const storage = sym[16];
        if (storage == 2 or storage == 105) { // EXTERNAL or WEAK_EXTERNAL
            const name = if (try int(u32, sym, 0) == 0)
                try string(strings, try int(u32, sym, 4))
            else
                std.mem.sliceTo(sym[0..8], 0);
            try check.symbol(name, try int(u16, sym, 12) != 0 or try int(u32, sym, 8) != 0, true);
        }
        i += 1 + @as(usize, sym[17]);
        if (i > count) return error.MalformedObject;
    }
}

test "complete contract rejects new imports and private exports" {
    var check: Check = .{ .os = .linux, .contract = &machine_code };
    try check.symbol("__clear_cache", true, false);
    try std.testing.expectError(error.UnexpectedImport, check.symbol("__clear_cache", false, true));
    try std.testing.expectError(error.UnexpectedImport, check.symbol("unknown_future_helper", false, true));
    try std.testing.expectError(error.UnexpectedExport, check.symbol("unknown_future_helper", true, true));
    for (machine_code.imports) |name| try check.symbol(name, false, true);
    for (machine_code.exports) |name| try check.symbol(name, true, true);
    try std.testing.expectError(error.DuplicateExport, check.symbol(machine_code.exports[0], true, true));
    check.members = 1;
    try check.finish();
}

test "the interpreter exports its trampoline exactly where it has one" {
    for ([_]std.Target.Cpu.Arch{ .x86_64, .aarch64, .x86, .arm }) |arch| {
        const has_trampoline = arch == .x86_64 or arch == .aarch64;
        var check: Check = .{ .os = .linux, .contract = interpreterContract(arch), .members = 1 };
        for ([_][]const u8{ symbols.roc_shim_get_ops, symbols.roc_entrypoint, symbols.roc_entrypoint_from_image }) |name|
            try check.symbol(name, true, true);
        if (has_trampoline) {
            try std.testing.expectError(error.MissingExport, check.finish());
            try check.symbol("rocCallTrampoline", true, true);
        } else {
            try std.testing.expectError(error.UnexpectedExport, check.symbol("rocCallTrampoline", true, true));
        }
        try check.finish();
    }
}

test "OS dependencies are explicit and target specific" {
    var linux: Check = .{ .os = .linux, .contract = &machine_code };
    var darwin: Check = .{ .os = .macos, .contract = &machine_code };
    var windows: Check = .{ .os = .windows, .contract = &machine_code };
    try linux.symbol("_GLOBAL_OFFSET_TABLE_", false, true);
    try std.testing.expectError(error.UnexpectedExport, linux.symbol("_GLOBAL_OFFSET_TABLE_", true, true));
    try std.testing.expectError(error.UnexpectedImport, darwin.symbol("_GLOBAL_OFFSET_TABLE_", false, true));
    try std.testing.expectError(error.UnexpectedImport, linux.symbol("__tls_get_addr", false, true));
    try std.testing.expectError(error.UnexpectedImport, linux.symbol("___tls_get_addr", false, true));
    try std.testing.expectError(error.UnexpectedImport, linux.symbol("sys_icache_invalidate", false, true));
    try darwin.symbol("sys_icache_invalidate", false, true);
    try windows.symbol("__imp_FlushInstructionCache", false, true);
    try std.testing.expectError(error.UnexpectedImport, windows.symbol("__imp_unknown", false, true));
}

test "empty and malformed archives cannot pass" {
    var check: Check = .{ .os = .linux, .contract = &machine_code };
    try std.testing.expectError(error.NotAnArchive, scanArchive("", &check));
    try scanArchive("!<arch>\n", &check);
    try std.testing.expectError(error.NoObjectMembers, check.finish());
    try std.testing.expectError(error.MalformedObject, scanArchive("!<arch>\ntruncated", &check));
    check.members = 1;
    try std.testing.expectError(error.MissingExport, check.finish());
}

/// LLVM's MSVC target gives constant pools and imported-address cells external
/// COMDAT definitions. These are compiler-owned, so localize their binding
/// before they can meet platform inputs. Each object localizes every
/// definition but the contract's exports, so the archive's objects reach one
/// another only through those exports.
fn prepareCoffArchive(gpa: std.mem.Allocator, bytes: []const u8, contract: *const Contract) PrepareError![]u8 {
    // Member names below are `shimN.obj/`, which fit an archive header.
    const max_objects = 10;
    const Members = struct {
        inputs: [max_objects][]const u8 = undefined,
        len: usize = 0,
        fn visit(self: *@This(), member: []const u8) ArchiveError!void {
            if (self.len == max_objects) return error.TooManyCoffObjects;
            self.inputs[self.len] = member;
            self.len += 1;
        }
    };
    var members: Members = .{};
    try walkArchive(bytes, .windows, &members, Members.visit);
    if (members.len == 0) return error.NoObjectMembers;
    var object_buf: [max_objects][]u8 = undefined;
    var duped: usize = 0;
    defer for (object_buf[0..duped]) |object| gpa.free(object);
    for (members.inputs[0..members.len]) |input| {
        object_buf[duped] = try gpa.dupe(u8, input);
        duped += 1;
    }
    const objects = object_buf[0..members.len];

    // Each export is indexed at the member that defines it.
    var defined_in: [max_exports]?usize = @splat(null);
    for (objects, 0..) |object, member| {
        try localizeCoff(object, contract);
        for (contract.exports, 0..) |name, i| {
            if (try coffDefines(object, name)) {
                if (defined_in[i] != null) return error.DuplicateExport;
                defined_in[i] = member;
            }
        }
    }

    // Rebuild the archive index so it advertises only the public roots.
    // COFF linkers accept the standard first (big-endian) linker member; no
    // long-name table or second linker member is needed for short names.
    var index_count: usize = 0;
    var index_size: usize = 4;
    for (contract.exports, defined_in[0..contract.exports.len]) |name, member| {
        if (member == null) continue;
        index_count += 1;
        index_size += 4 + name.len + 1;
    }
    var member_offsets: [max_objects]usize = undefined;
    var total = 8 + 60 + std.mem.alignForward(usize, index_size, 2);
    for (objects, 0..) |object, member| {
        member_offsets[member] = total;
        total += 60 + std.mem.alignForward(usize, object.len, 2);
    }
    const out = try gpa.alloc(u8, total);
    errdefer gpa.free(out);
    @memset(out, '\n');
    @memcpy(out[0..8], "!<arch>\n");
    try archiveHeader(out[8..][0..60], "/", index_size);
    const index = out[68..][0..index_size];
    std.mem.writeInt(u32, index[0..4], @intCast(index_count), .big);
    // The first linker member lists its symbols in member order.
    var entry: usize = 0;
    var names_offset: usize = 4 + 4 * index_count;
    for (0..objects.len) |member| {
        for (contract.exports, defined_in[0..contract.exports.len]) |name, defining| {
            if (defining != member) continue;
            std.mem.writeInt(u32, index[4 + entry * 4 ..][0..4], @intCast(member_offsets[member]), .big);
            entry += 1;
            @memcpy(index[names_offset..][0..name.len], name);
            index[names_offset + name.len] = 0;
            names_offset += name.len + 1;
        }
    }
    for (objects, 0..) |object, member| {
        var name_buf: [16]u8 = undefined;
        const name = try std.fmt.bufPrint(&name_buf, "shim{d}.obj/", .{member});
        try archiveHeader(out[member_offsets[member]..][0..60], name, object.len);
        @memcpy(out[member_offsets[member] + 60 ..][0..object.len], object);
    }
    return out;
}

/// Whether a COFF object defines the external symbol `wanted`.
fn coffDefines(bytes: []const u8, wanted: []const u8) ArchiveError!bool {
    const start = try int(u32, bytes, 8);
    const count = try int(u32, bytes, 12);
    if (start == 0 or count == 0) return error.MissingSymbolTable;
    const table = try slice(bytes, start, @as(usize, count) * 18);
    const strstart = @as(usize, start) + table.len;
    const strings = try slice(bytes, strstart, try int(u32, bytes, strstart));
    var i: usize = 0;
    while (i < count) {
        const sym = table[i * 18 ..][0..18];
        if (sym[16] == 2 and (try int(u16, sym, 12) != 0 or try int(u32, sym, 8) != 0)) {
            const name = if (try int(u32, sym, 0) == 0)
                try string(strings, try int(u32, sym, 4))
            else
                std.mem.sliceTo(sym[0..8], 0);
            if (std.mem.eql(u8, name, wanted)) return true;
        }
        i += 1 + @as(usize, sym[17]);
        if (i > count) return error.MalformedObject;
    }
    return false;
}

fn archiveHeader(out: *[60]u8, name: []const u8, size: usize) error{ NoSpaceLeft, MalformedArchive }!void {
    const header = try std.fmt.bufPrint(out, "{s:<16}{d:<12}{d:<6}{d:<6}{o:<8}{d:<10}`\n", .{ name, @as(u32, 0), @as(u32, 0), @as(u32, 0), @as(u32, 0o644), size });
    if (header.len != out.len) return error.MalformedArchive;
}

fn localizeCoff(bytes: []u8, contract: *const Contract) ArchiveError!void {
    const machine = try int(u16, bytes, 0);
    if (machine != 0x8664 and machine != 0xaa64) return error.UnsupportedCoff;
    if (try int(u16, bytes, 16) != 0) return error.NotRelocatable;
    const section_count = try int(u16, bytes, 2);
    _ = try slice(bytes, 20, @as(usize, section_count) * 40);
    // Each section now belongs to this compiler-owned object alone; none of its
    // private definitions participates in COMDAT selection with platform code
    // or with the archive's other objects. Relocations and symbol indices stay
    // intact.
    for (0..section_count) |section| {
        const offset = 20 + section * 40 + 36;
        putInt(u32, bytes, offset, (try int(u32, bytes, offset)) & ~@as(u32, 0x1000));
    }
    const start = try int(u32, bytes, 8);
    const count = try int(u32, bytes, 12);
    if (start == 0 or count == 0) return error.MissingSymbolTable;
    const table = try slice(bytes, start, @as(usize, count) * 18);
    const strstart = @as(usize, start) + table.len;
    const strings = try slice(bytes, strstart, try int(u32, bytes, strstart));
    if (strings.len < 4) return error.MalformedObject;
    var i: usize = 0;
    while (i < count) {
        const offset = start + i * 18;
        const sym = bytes[offset..][0..18];
        const section = try int(i16, sym, 12);
        const storage = sym[16];
        const aux = sym[17];
        if (i + 1 + aux > count) return error.MalformedObject;
        if ((storage == 2 or storage == 105) and (section != 0 or try int(u32, sym, 8) != 0)) {
            const name = if (try int(u32, sym, 0) == 0)
                try string(strings, try int(u32, sym, 4))
            else
                std.mem.sliceTo(sym[0..8], 0);
            if (!contains(contract.exports, name)) {
                // A private definition lives in one of this object's sections
                // or is absolute: the default a weak reference resolves to
                // when nothing defines its target is an absolute zero, named
                // for the reference and reached by symbol index.
                const absolute = section == -1;
                if ((section <= 0 and !absolute) or section > section_count or storage != 2) return error.UnsupportedCoffDefinition;
                sym[16] = 3; // STATIC: relocations keep referring to the same index.
            }
        }
        if (storage == 3 and section > 0 and try int(u16, sym, 14) == 0 and aux == 1) {
            // Section-definition auxiliary record: clear COMDAT selection and
            // its associative section number along with the section header flag.
            putInt(u16, bytes, offset + 18 + 12, 0);
            bytes[offset + 18 + 14] = 0;
            putInt(u16, bytes, offset + 18 + 16, 0);
        }
        i += 1 + @as(usize, aux);
    }
}

fn putInt(comptime T: type, bytes: []u8, offset: usize, value: T) void {
    std.mem.writeInt(T, bytes[offset..][0..@sizeOf(T)], value, .little);
}

test "ELF parser checks weak imports, hidden exports, and missing tables" {
    const name = "__clear_cache";
    var bytes = @as([(64 + 3 * 64 + 2 * 24 + 1 + name.len + 1)]u8, @splat(0));
    @memcpy(bytes[0..6], "\x7fELF\x02\x01");
    putInt(u16, &bytes, 16, 1); // ET_REL
    putInt(u64, &bytes, 40, 64);
    putInt(u16, &bytes, 58, 64);
    putInt(u16, &bytes, 60, 3);
    const sym_section = 64 + 64;
    const str_section = sym_section + 64;
    const table = 64 + 3 * 64;
    const sym = table + 24;
    const strings = table + 48;
    putInt(u32, &bytes, sym_section + 4, std.elf.SHT_SYMTAB);
    putInt(u64, &bytes, sym_section + 24, table);
    putInt(u64, &bytes, sym_section + 32, 48);
    putInt(u32, &bytes, sym_section + 40, 2);
    putInt(u64, &bytes, sym_section + 56, 24);
    putInt(u32, &bytes, str_section + 4, std.elf.SHT_STRTAB);
    putInt(u64, &bytes, str_section + 24, strings);
    putInt(u64, &bytes, str_section + 32, name.len + 2);
    putInt(u32, &bytes, sym, 1);
    bytes[sym + 4] = @as(u8, std.elf.STB_WEAK) << 4;
    @memcpy(bytes[strings + 1 ..][0..name.len], name);
    var check: Check = .{ .os = .linux, .contract = &machine_code };
    try std.testing.expectError(error.UnexpectedImport, scanElf(&bytes, &check));
    putInt(u16, &bytes, sym + 6, 1);
    bytes[sym + 5] = 2; // STV_HIDDEN does not make a definition private.
    try std.testing.expectError(error.UnexpectedExport, scanElf(&bytes, &check));
    bytes[sym + 4] = @as(u8, std.elf.STB_LOCAL) << 4;
    try scanElf(&bytes, &check);
    bytes[sym + 4] |= std.elf.STT_TLS;
    try std.testing.expectError(error.UnexpectedTls, scanElf(&bytes, &check));
    bytes[sym + 4] = @as(u8, std.elf.STB_LOCAL) << 4;
    putInt(u64, &bytes, 64 + 8, std.elf.SHF_TLS);
    try std.testing.expectError(error.UnexpectedTls, scanElf(&bytes, &check));
    putInt(u64, &bytes, 64 + 8, 0);
    putInt(u32, &bytes, sym_section + 4, std.elf.SHT_NULL);
    try std.testing.expectError(error.MissingSymbolTable, scanElf(&bytes, &check));
}

test "ELF32 parser preserves the symbol contract and rejects out-of-bounds sections" {
    const name = "_GLOBAL_OFFSET_TABLE_";
    const sym_section = 52 + 40;
    const str_section = sym_section + 40;
    const table = 52 + 3 * 40;
    const sym = table + 16;
    const strings = table + 32;
    var bytes = @as([(strings + name.len + 2)]u8, @splat(0));
    @memcpy(bytes[0..6], "\x7fELF\x01\x01");
    putInt(u16, &bytes, 16, 1); // ET_REL
    putInt(u32, &bytes, 32, 52);
    putInt(u16, &bytes, 46, 40);
    putInt(u16, &bytes, 48, 3);
    putInt(u32, &bytes, sym_section + 4, std.elf.SHT_SYMTAB);
    putInt(u32, &bytes, sym_section + 16, table);
    putInt(u32, &bytes, sym_section + 20, 32);
    putInt(u32, &bytes, sym_section + 24, 2);
    putInt(u32, &bytes, sym_section + 36, 16);
    putInt(u32, &bytes, str_section + 4, std.elf.SHT_STRTAB);
    putInt(u32, &bytes, str_section + 16, strings);
    putInt(u32, &bytes, str_section + 20, name.len + 2);
    putInt(u32, &bytes, sym, 1);
    bytes[sym + 12] = @as(u8, std.elf.STB_WEAK) << 4;
    @memcpy(bytes[strings + 1 ..][0..name.len], name);
    var check: Check = .{ .os = .linux, .contract = &machine_code };
    try scanElf(&bytes, &check);
    putInt(u32, &bytes, 52 + 8, std.elf.SHF_TLS);
    try std.testing.expectError(error.UnexpectedTls, scanElf(&bytes, &check));
    putInt(u32, &bytes, 52 + 8, 0);
    bytes[sym + 12] = std.elf.STT_TLS; // Local TLS is not a permitted private definition.
    putInt(u16, &bytes, sym + 14, 1);
    try std.testing.expectError(error.UnexpectedTls, scanElf(&bytes, &check));
    bytes[sym + 12] = @as(u8, std.elf.STB_WEAK) << 4;
    putInt(u16, &bytes, sym + 14, 1);
    bytes[sym + 13] = 2; // STV_HIDDEN still exports.
    try std.testing.expectError(error.UnexpectedExport, scanElf(&bytes, &check));
    putInt(u16, &bytes, sym + 14, 0);
    bytes[strings + 1] = 'X';
    try std.testing.expectError(error.UnexpectedImport, scanElf(&bytes, &check));
    putInt(u32, &bytes, str_section + 16, std.math.maxInt(u32));
    try std.testing.expectError(error.MalformedObject, scanElf(&bytes, &check));
    putInt(u32, &bytes, sym_section + 4, std.elf.SHT_NULL);
    try std.testing.expectError(error.MissingSymbolTable, scanElf(&bytes, &check));
}

test "Mach-O parser checks private externs and weak references" {
    const name = "___clear_cache"; // Includes Mach-O's leading underscore.
    var bytes = @as([(32 + 24 + 16 + 1 + name.len + 1)]u8, @splat(0));
    putInt(u32, &bytes, 0, std.macho.MH_MAGIC_64);
    putInt(u32, &bytes, 12, std.macho.MH_OBJECT);
    putInt(u32, &bytes, 16, 1);
    putInt(u32, &bytes, 20, 24);
    putInt(u32, &bytes, 32, @backingInt(std.macho.LC.SYMTAB));
    putInt(u32, &bytes, 36, 24);
    putInt(u32, &bytes, 40, 56);
    putInt(u32, &bytes, 44, 1);
    putInt(u32, &bytes, 48, 72);
    putInt(u32, &bytes, 52, name.len + 2);
    putInt(u32, &bytes, 56, 1);
    bytes[60] = 1; // N_EXT | N_UNDF
    putInt(u16, &bytes, 62, 0x40); // N_WEAK_REF
    @memcpy(bytes[73..][0..name.len], name);
    var check: Check = .{ .os = .macos, .contract = &machine_code };
    try std.testing.expectError(error.UnexpectedImport, scanMachO(&bytes, &check));
    bytes[60] = 0x1f; // N_PEXT | N_EXT | N_SECT is still globally bound.
    try std.testing.expectError(error.UnexpectedExport, scanMachO(&bytes, &check));
    bytes[60] = 0x0e;
    try scanMachO(&bytes, &check);
    try std.testing.expectError(error.MalformedObject, scanMachO(bytes[0 .. bytes.len - 1], &check));
}

test "COFF parser checks weak externs and skips auxiliary records" {
    const name = "__clear_cache";
    var bytes = @as([(20 + 36 + 4 + name.len + 1)]u8, @splat(0));
    putInt(u16, &bytes, 0, 0xaa64);
    putInt(u32, &bytes, 8, 20);
    putInt(u32, &bytes, 12, 2);
    putInt(u32, &bytes, 24, 4);
    bytes[36] = 105; // WEAK_EXTERNAL
    bytes[37] = 1; // Followed by one auxiliary record.
    putInt(u32, &bytes, 56, name.len + 5);
    @memcpy(bytes[60..][0..name.len], name);
    var check: Check = .{ .os = .windows, .contract = &machine_code };
    try std.testing.expectError(error.UnexpectedImport, scanCoff(&bytes, &check));
    bytes[36] = 2; // EXTERNAL
    putInt(u16, &bytes, 32, 1);
    try std.testing.expectError(error.UnexpectedExport, scanCoff(&bytes, &check));
    bytes[36] = 3; // STATIC
    try scanCoff(&bytes, &check);
    bytes[37] = 2;
    try std.testing.expectError(error.MalformedObject, scanCoff(&bytes, &check));
}

/// A one-section COFF object whose section is a COMDAT, holding an 8-byte
/// value with one relocation against the last symbol, and whose symbols are
/// external definitions in that section, named `names`.
fn testCoffObject(bytes: *[512]u8, names: []const []const u8) []u8 {
    const table_start = 20 + 40 + 8 + 10;
    const strings_start = table_start + names.len * 18;
    bytes.* = @splat(0);
    putInt(u16, bytes, 0, 0x8664);
    putInt(u16, bytes, 2, 1);
    putInt(u32, bytes, 8, table_start);
    putInt(u32, bytes, 12, @intCast(names.len));
    @memcpy(bytes[20..26], ".rdata");
    putInt(u32, bytes, 20 + 16, 8);
    putInt(u32, bytes, 20 + 20, 60);
    putInt(u32, bytes, 20 + 24, 68);
    putInt(u16, bytes, 20 + 32, 1);
    putInt(u32, bytes, 20 + 36, 0x40001040); // read-only initialized COMDAT
    putInt(u64, bytes, 60, 0x12345678);
    putInt(u32, bytes, 68 + 4, @intCast(names.len - 1)); // The relocation addresses the last symbol.
    putInt(u16, bytes, 68 + 8, 1); // IMAGE_REL_AMD64_ADDR64
    var strsize: usize = 4;
    for (names, 0..) |name, i| {
        const offset = table_start + i * 18;
        putInt(u32, bytes, offset + 4, @intCast(strsize));
        putInt(u16, bytes, offset + 12, 1);
        bytes[offset + 16] = 2;
        @memcpy(bytes[strings_start + strsize ..][0..name.len], name);
        strsize += name.len + 1;
    }
    putInt(u32, bytes, strings_start, @intCast(strsize));
    return bytes[0 .. strings_start + strsize];
}

/// An archive of `objects`, without an index.
fn testArchive(buf: []u8, objects: []const []const u8) []const u8 {
    @memset(buf, '\n');
    @memcpy(buf[0..8], "!<arch>\n");
    var offset: usize = 8;
    for (objects) |object| {
        archiveHeader(buf[offset..][0..60], "input.obj/", object.len) catch unreachable; // the name and a test object's size fit the header
        @memcpy(buf[offset + 60 ..][0..object.len], object);
        offset += 60 + std.mem.alignForward(usize, object.len, 2);
    }
    return buf[0..offset];
}

test "COFF preparation preserves relocations and indexes only public roots" {
    const exports = machine_code.exports;
    const names = exports ++ .{"compiler_private_constant"};
    const table_start = 20 + 40 + 8 + 10;
    var bytes: [512]u8 = undefined;
    const object = testCoffObject(&bytes, names);
    const original = bytes;
    try localizeCoff(object, &machine_code);
    try std.testing.expectEqual(@as(u8, 3), bytes[table_start + exports.len * 18 + 16]);
    for (0..exports.len) |i| try std.testing.expectEqual(@as(u8, 2), bytes[table_start + i * 18 + 16]);
    try std.testing.expectEqualSlices(u8, original[60..78], bytes[60..78]);
    try std.testing.expectEqual(@as(u32, 0), (try int(u32, object, 56)) & 0x1000);
    var check: Check = .{ .os = .windows, .contract = &machine_code, .members = 1 };
    try scanCoff(object, &check);
    try check.finish();

    var archive_buf: [600]u8 = undefined;
    const prepared = try prepareCoffArchive(std.testing.allocator, testArchive(&archive_buf, &.{object}), &machine_code);
    defer std.testing.allocator.free(prepared);
    try std.testing.expectEqual(@as(u32, exports.len), std.mem.readInt(u32, prepared[68..72], .big));
    const member_offset = std.mem.readInt(u32, prepared[72..76], .big);
    const names_bytes = prepared[68 + 4 + 4 * exports.len .. member_offset];
    try std.testing.expect(std.mem.find(u8, names_bytes, "compiler_private_constant") == null);
    var roundtrip: Check = .{ .os = .windows, .contract = &machine_code };
    try scanArchive(prepared, &roundtrip);
    try roundtrip.finish();
}

test "COFF preparation indexes each export at the object that defines it" {
    const exports = interpreter.exports;
    // The trampoline object, then the object with the Zig entry points; each
    // has a private constant of the same name.
    var first_bytes: [512]u8 = undefined;
    const first = testCoffObject(&first_bytes, exports[3..] ++ .{"compiler_private_constant"});
    var second_bytes: [512]u8 = undefined;
    const second = testCoffObject(&second_bytes, exports[0..3] ++ .{"compiler_private_constant"});
    var archive_buf: [1200]u8 = undefined;
    const prepared = try prepareCoffArchive(std.testing.allocator, testArchive(&archive_buf, &.{ first, second }), &interpreter);
    defer std.testing.allocator.free(prepared);

    try std.testing.expectEqual(@as(u32, exports.len), std.mem.readInt(u32, prepared[68..72], .big));
    const offsets = prepared[72..][0 .. 4 * exports.len];
    const first_offset = std.mem.readInt(u32, offsets[0..4], .big);
    const second_offset = std.mem.readInt(u32, offsets[4..8], .big);
    try std.testing.expect(first_offset < second_offset);
    // Symbols are listed in member order: the trampoline first.
    var names = std.mem.splitScalar(u8, prepared[72 + 4 * exports.len .. first_offset], 0);
    for (exports[3..] ++ exports[0..3], 0..) |name, i| {
        try std.testing.expectEqualStrings(name, names.next().?);
        const expected = if (i == 0) first_offset else second_offset;
        try std.testing.expectEqual(expected, std.mem.readInt(u32, offsets[i * 4 ..][0..4], .big));
    }
    try std.testing.expectEqualStrings("shim0.obj/", std.mem.trimEnd(u8, prepared[first_offset..][0..16], " "));
    try std.testing.expectEqualStrings("shim1.obj/", std.mem.trimEnd(u8, prepared[second_offset..][0..16], " "));

    var roundtrip: Check = .{ .os = .windows, .contract = &interpreter };
    try scanArchive(prepared, &roundtrip);
    try roundtrip.finish();
}

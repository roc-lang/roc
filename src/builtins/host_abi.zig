//! Since all of these can be passed across the host boundary, and since compiled Roc
//! programs must not depend on libc or on Zig's standard library, it's important that
//! none of these operations depend on any Zig types like slices or Allocator.
//!
//! Roc calls the host using the platform C ABI. Every host operation—the memory and
//! diagnostic callbacks in `RocOps`, and each platform-provided hosted function—takes a
//! leading `*RocOps` argument (the host's operation table, through which the host can reach
//! its own `env` context) and then its remaining arguments and return value in whatever
//! registers/memory the target's C ABI prescribes for their types.
//!
//! Hosted functions are exposed to the host with their natural C signatures (see
//! `src/layout/abi`), so small arguments and returns travel in registers exactly as a
//! hand-written C function would. A hosted function receives the leading `*RocOps` only when
//! its argument or return layouts require Roc memory management; otherwise it is a bare C
//! call.

const tracy = @import("tracy");
const shim_symbols = @import("shim_symbols.zig");
const llvm_payload = @import("llvm_payload.zig");

/// A type-erased pointer to a platform-provided hosted function.
///
/// Each hosted function will have its own natural C signature, determined by its Roc argument
/// and return types under the target C ABI, so there is no single concrete function-pointer
/// type for all of them. They are stored type-erased in `HostedFunctions` and cast back to
/// their concrete signature at the Roc call site (which knows the types).
///
/// (For now, hosted functions are still invoked through the uniform `(ops, ret_ptr, args_ptr)`
/// shape until the per-signature C-ABI call path lands; the erased pointer type below keeps
/// that working. The interpreter will bridge to the natural C ABI via a fixed assembly
/// register-image trampoline, and the compiled backends will emit direct C-ABI calls.)
///
/// Roc transfers ownership of refcounted arguments to hosted functions. A host function must
/// decref each owned refcounted argument when it is done with it, or transfer that ownership
/// into its return value or longer-lived storage. If the host keeps both the call argument
/// and a stored copy, it must incref the stored copy so each live reference has one
/// ownership.
/// Who defines the fixed runtime symbols in the binary a builtins build is
/// linked into.
pub const HostRole = enum {
    /// The compiler or one of its test runners: `in_process_host` defines
    /// the symbols as forwarders to the `RocOps` the current thread entered.
    in_process,
    /// A platform archive, shim, or in-process library: the host that links
    /// it defines the symbols, and nothing here may.
    platform,
};

/// Selected by the root module (like std_options): declaring
/// `pub const roc_host_role: host_abi.HostRole = .platform;` at the root
/// keeps the in-process host's symbol definitions out of the build.
pub const host_role: HostRole = if (@hasDecl(@import("root"), "roc_host_role"))
    @import("root").roc_host_role
else
    .in_process;

/// The fixed runtime symbols every host defines under the symbol ABI.
///
/// These are the same operations as the `RocOps` vtable methods below, but
/// without the leading `*RocOps` parameter: compiled code resolves them as
/// linker symbols, and a host's `RocOps` vtable forwards to them. The shim host
/// (`src/shim_host_abi.zig`) reuses this declaration rather than restating it,
/// so the extern symbol ABI is written down in exactly one place. The names are
/// held in lockstep with `shim_symbols.runtime_set` by the comptime check
/// below; mirrors that cannot import this module (the glue templates'
/// generated output) are pinned by the glue ABI lock tests instead.
///
/// These function-pointer types can be used without linking a host.
pub const ExternHostFns = struct {
    pub const roc_alloc = *const fn (length: usize, alignment: usize) callconv(.c) *anyopaque;
    pub const roc_dealloc = *const fn (ptr: *anyopaque, alignment: usize) callconv(.c) void;
    pub const roc_realloc = *const fn (ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque;
    pub const roc_dbg = *const fn (bytes: [*]const u8, len: usize) callconv(.c) void;
    pub const roc_expect_failed = *const fn (bytes: [*]const u8, len: usize) callconv(.c) void;
    pub const roc_crashed = *const fn (bytes: [*]const u8, len: usize) callconv(.c) void;
};

/// Resolve the canonical runtime operations using their shared symbol names.
pub const extern_host = struct {
    pub const roc_alloc = @extern(ExternHostFns.roc_alloc, .{ .name = shim_symbols.roc_alloc });
    pub const roc_dealloc = @extern(ExternHostFns.roc_dealloc, .{ .name = shim_symbols.roc_dealloc });
    pub const roc_realloc = @extern(ExternHostFns.roc_realloc, .{ .name = shim_symbols.roc_realloc });
    pub const roc_dbg = @extern(ExternHostFns.roc_dbg, .{ .name = shim_symbols.roc_dbg });
    pub const roc_expect_failed = @extern(ExternHostFns.roc_expect_failed, .{ .name = shim_symbols.roc_expect_failed });
    pub const roc_crashed = @extern(ExternHostFns.roc_crashed, .{ .name = shim_symbols.roc_crashed });
};

comptime {
    // extern_host and shim_symbols.runtime_set must list the same symbols in
    // the same order.
    const decls = @typeInfo(extern_host).@"struct".decl_names;
    if (decls.len != shim_symbols.runtime_set.len) {
        @compileError("host_abi.extern_host is out of sync with shim_symbols.runtime_set");
    }
    for (decls, shim_symbols.runtime_set) |decl, name| {
        if (decl.len != name.len) {
            @compileError("host_abi.extern_host declares " ++ decl ++
                " where shim_symbols.runtime_set has " ++ name);
        }
        for (decl, name) |decl_byte, name_byte| {
            if (decl_byte != name_byte) {
                @compileError("host_abi.extern_host declares " ++ decl ++
                    " where shim_symbols.runtime_set has " ++ name);
            }
        }
    }
}

/// Type-erased pointer to a hosted platform function stored in the
/// interpreter-internal vtable. The interpreter's trampoline rebuilds each
/// function's natural C ABI from its layouts before calling through this.
pub const HostedFn = *const fn (*anyopaque, *anyopaque, *anyopaque) callconv(.c) void;

/// Type-erase a concrete hosted function pointer to `HostedFn` for storage in the vtable.
pub fn hostedFn(func: anytype) HostedFn {
    return @ptrCast(func);
}

/// Array of hosted function pointers provided by the platform.
///
/// Dispatch is positional: the interpreter calls `fns[i]`. For a
/// typical platform—hosted functions in a single module—`i` is the
/// function's alphabetical index by `Module.fn_name` (trailing `!`
/// stripped). When hosted functions span multiple modules the ordering
/// rule is more involved; see `src/compile/README.md` ("Host functions").
/// Wrong order is silent: the wrong function gets called.
pub const HostedFunctions = extern struct {
    count: u32,
    fns: [*]HostedFn,
};

const empty_hosted_fns = struct {
    fn dummyHostedFn(_: *anyopaque, _: *anyopaque, _: *anyopaque) callconv(.c) void {}

    var fns: [1]HostedFn = .{hostedFn(&dummyHostedFn)};
};

/// Return a valid empty hosted function table for callers that don't expose any
/// platform functions but still need an initialized `RocOps.hosted_fns`.
pub fn emptyHostedFunctions() HostedFunctions {
    return .{ .count = 0, .fns = &empty_hosted_fns.fns };
}

/// Operations that the host provides to Roc code, including memory management,
/// panic handling, and platform-specific effects.
pub const RocOps = extern struct {
    /// The host's own context pointer. Roc never interprets it; the host's callbacks reach it
    /// through their leading `*RocOps` argument (`ops.env`) to find things like an arena
    /// allocator. May be null if the host has no context.
    env: *anyopaque,
    /// Allocate `length` bytes aligned to `alignment`, returning the allocation. Similar to
    /// `_aligned_malloc`, except that it never returns null.
    ///
    /// Roc writes through the returned pointer without checking it, so returning null is
    /// undefined behavior. A host that cannot satisfy the allocation (e.g. due to OOM) must
    /// stop execution of the Roc program and not return to it, exactly as `roc_crashed` does
    /// (a platform host aborts; the compiler-internal hosts longjmp out). A host whose
    /// allocator cannot fail in the first place needs no check at all.
    ///
    /// `length` comes from the Roc program and can be any value up to `maxInt(usize)`. A host
    /// that allocates extra bytes of its own (a header recording the size, say) must treat a
    /// total that overflows `usize` as an allocation it cannot satisfy, rather than letting it
    /// wrap to a small block that Roc would then write past the end of.
    roc_alloc: *const fn (*RocOps, usize, usize) callconv(.c) *anyopaque,
    /// Free the allocation at `ptr` that had alignment `alignment`. Similar to `_aligned_free`.
    /// (The length is not provided, because seamless slices make it unknown at runtime.)
    roc_dealloc: *const fn (*RocOps, *anyopaque, usize) callconv(.c) void,
    /// Reallocate `ptr` to `new_length` bytes aligned to `alignment`, returning the new
    /// allocation. Similar to `_aligned_realloc`, except that it never returns null: a host
    /// that cannot satisfy the reallocation must not return to Roc, as for `roc_alloc`.
    /// `new_length` can be any value up to `maxInt(usize)`, as `length` can for `roc_alloc`.
    roc_realloc: *const fn (*RocOps, *anyopaque, usize, usize) callconv(.c) *anyopaque,
    /// Called when the Roc program runs `dbg`, with the UTF-8 message bytes and length.
    /// The bytes are non-null but not guaranteed to be null-terminated.
    roc_dbg: *const fn (*RocOps, [*]const u8, usize) callconv(.c) void,
    /// Called when an inline `expect` fails, with the UTF-8 message bytes and length.
    roc_expect_failed: *const fn (*RocOps, [*]const u8, usize) callconv(.c) void,
    /// Called when the Roc program crashes (e.g. integer overflow), with the UTF-8 message
    /// bytes and length. The host must stop execution of the Roc program and never return to
    /// it: a platform host exits the process, and a host that keeps running (like the
    /// compiler's own hosts) longjmps to a point outside the Roc code it called. Every Roc
    /// call site follows this call with a trap, so a host that returns anyway terminates the
    /// process there. The type stays `void` because C cannot spell `noreturn` on a function
    /// pointer, and a longjmp-based host is not statically noreturn either.
    roc_crashed: *const fn (*RocOps, [*]const u8, usize) callconv(.c) void,
    /// Hosted functions provided by the platform (sorted alphabetically by name).
    /// These are effectful operations like I/O that the platform provides to Type Modules.
    hosted_fns: HostedFunctions,

    // In a platform build every `RocOps` a builtin sees is the symbol-backed
    // adapter, whose callbacks forward to the runtime symbols, so the
    // allocation helpers call those symbols directly: one call to a known
    // symbol instead of a load from a mutable table and an indirect call on
    // every allocation. An in-process host enters a per-thread `RocOps` and
    // needs the dispatch. Isolated-effects processes can redirect diagnostics
    // in their adapter. The size bitcode has no such entry point: direct calls
    // let dead stripping remove the table and its callback relocations.

    /// Crash the Roc program. The host never returns control to Roc; if it
    /// returns anyway, the trap after the call terminates the process instead
    /// of letting the caller run on past a failed operation.
    pub fn crash(self: *RocOps, msg: []const u8) noreturn {
        if (comptime llvm_payload.compact)
            extern_host.roc_crashed(msg.ptr, msg.len)
        else
            self.roc_crashed(self, msg.ptr, msg.len);
        @trap();
    }

    /// Helper to send debug output to the host.
    pub fn dbg(self: *RocOps, msg: []const u8) void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (comptime llvm_payload.compact) return extern_host.roc_dbg(msg.ptr, msg.len);
        self.roc_dbg(self, msg.ptr, msg.len);
    }

    /// Helper to report a failed `expect` to the host.
    pub fn expectFailed(self: *RocOps, msg: []const u8) void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (comptime llvm_payload.compact) return extern_host.roc_expect_failed(msg.ptr, msg.len);
        self.roc_expect_failed(self, msg.ptr, msg.len);
    }

    pub fn alloc(self: *RocOps, alignment: usize, length: usize) *anyopaque {
        const trace = tracy.trace(@src());
        defer trace.end();

        const answer = self.allocRaw(length, alignment);

        if (tracy.enable_allocation) {
            tracy.alloc(@ptrCast(answer), length);
        }

        return answer;
    }

    /// Allocate through the host without tracing. The host never returns null.
    pub fn allocRaw(self: *RocOps, length: usize, alignment: usize) *anyopaque {
        if (comptime host_role == .platform) return extern_host.roc_alloc(length, alignment);
        return self.roc_alloc(self, length, alignment);
    }

    /// Reallocate through the host. The host never returns null.
    pub fn realloc(self: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) *anyopaque {
        if (comptime host_role == .platform) return extern_host.roc_realloc(ptr, new_length, alignment);
        return self.roc_realloc(self, ptr, new_length, alignment);
    }

    pub fn dealloc(self: *RocOps, ptr: *anyopaque, alignment: usize) void {
        const trace = tracy.trace(@src());
        defer trace.end();

        if (tracy.enable_allocation) {
            tracy.free(@ptrCast(ptr));
        }

        if (comptime host_role == .platform) return extern_host.roc_dealloc(ptr, alignment);
        self.roc_dealloc(self, ptr, alignment);
    }
};

/// A host that breaks the `roc_crashed` contract by returning.
const ReturningCrashHost = struct {
    // These crashes happen before any allocation, and a host that cannot
    // allocate stops the program rather than returning.
    fn rocAlloc(_: *RocOps, _: usize, _: usize) callconv(.c) *anyopaque {
        @trap();
    }
    fn rocDealloc(_: *RocOps, _: *anyopaque, _: usize) callconv(.c) void {}
    fn rocRealloc(_: *RocOps, _: *anyopaque, _: usize, _: usize) callconv(.c) *anyopaque {
        @trap();
    }
    fn rocMessage(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {}

    fn ops() RocOps {
        return .{
            .env = undefined,
            .roc_alloc = &rocAlloc,
            .roc_dealloc = &rocDealloc,
            .roc_realloc = &rocRealloc,
            .roc_dbg = &rocMessage,
            .roc_expect_failed = &rocMessage,
            .roc_crashed = &rocMessage,
            .hosted_fns = emptyHostedFunctions(),
        };
    }

    fn divideDecByZero() void {
        var roc_ops = ops();
        const dec = @import("dec.zig");
        _ = dec.RocDec.fromU64(1).div(dec.RocDec.fromU64(0), &roc_ops);
    }

    fn repeatPastTheAddressSpace() void {
        var roc_ops = ops();
        const str = @import("str.zig");
        _ = str.repeatC(str.RocStr.fromSliceSmall("ab"), ~@as(u64, 0), &roc_ops);
    }
};

/// Run `work` in a child process and require that it dies on a trap instead
/// of exiting normally after its crash.
pub fn expectChildTraps(comptime work: fn () void) error{ ForkFailed, WaitFailed, SkipZigTest, TestUnexpectedResult }!void {
    const std = @import("std");
    const builtin = @import("builtin");
    if (comptime builtin.os.tag != .linux and !builtin.os.tag.isDarwin()) return error.SkipZigTest;

    const pid = std.c.fork();
    if (pid < 0) return error.ForkFailed;
    if (pid == 0) {
        // The test runner's fault handler would report the trap as a failure
        // of this test through the parent's pipe; let the kernel end the
        // child instead.
        const default_action: std.c.Sigaction = .{
            .handler = .{ .handler = std.c.SIG.DFL },
            .mask = std.mem.zeroes(std.c.sigset_t),
            .flags = 0,
        };
        _ = std.c.sigaction(.ILL, &default_action, null);
        _ = std.c.sigaction(.TRAP, &default_action, null);
        work();
        std.c._exit(0);
    }

    var status: c_int = 0;
    while (std.c.waitpid(pid, &status, 0) < 0) {
        if (@as(std.c.E, @fromBackingInt(@intCast(std.c._errno().*))) != .INTR) return error.WaitFailed;
    }
    const raw: u32 = @bitCast(status);
    const signal = raw & 0x7f;
    // A child that ran on past the crash exits normally, with signal 0.
    try std.testing.expect(signal == @backingInt(std.c.SIG.ILL) or signal == @backingInt(std.c.SIG.TRAP));
}

test "a host returning from roc_crashed traps after Dec division by zero" {
    try expectChildTraps(ReturningCrashHost.divideDecByZero);
}

test "a host returning from roc_crashed traps after Str.repeat length overflow" {
    try expectChildTraps(ReturningCrashHost.repeatPastTheAddressSpace);
}

//! Call frame information (`.eh_frame` records) of code a process loads at
//! run time, registered with the process's DWARF unwinder so it can unwind
//! through that code: C++ exceptions and Rust panics crossing Roc frames,
//! backtraces taken inside them, and profilers that unwind with DWARF.
//!
//! Which unwinder a process has is a property of how it was linked, so the
//! entry points are looked up as weak symbols and used as the unwinder that
//! defines them says:
//!
//! - Apple's libunwind takes one FDE per `__register_frame` call.
//! - LLVM's libunwind elsewhere takes a whole section through
//!   `__unw_add_dynamic_eh_frame_section`, and, before it had that, one FDE
//!   per `__unw_add_dynamic_fde` call.
//! - libgcc takes a whole zero-terminated section through
//!   `__register_frame`.
//!
//! A process none of these link has no DWARF unwinder to tell. Windows
//! processes use function tables instead (`RtlAddFunctionTable`).
//!
//! This file depends on `std` alone, so the machine-code shim can use it.

const std = @import("std");
const builtin = @import("builtin");
const eh_frame = @import("object/eh_frame.zig");

const apple = builtin.os.tag.isDarwin();

const RegisterFn = *const fn (*const anyopaque) callconv(.c) void;
const SectionFn = *const fn (usize) callconv(.c) void;

/// How a section was registered, so it is deregistered the same way.
const Api = enum { none, apple_per_fde, llvm_section, llvm_per_fde, libgcc_section };

/// The terminator that ends a section `register` takes.
pub const terminator = [4]u8{ 0, 0, 0, 0 };

/// A registered section. It must stay mapped, unchanged, until
/// `deregister`.
pub const Registered = struct {
    section: []const u8 = &.{},
    api: Api = .none,

    /// Remove the section's records from the unwinder.
    pub fn deregister(self: *Registered) void {
        switch (self.api) {
            .none => {},
            .apple_per_fde => if (apple) forEachFde(self.section, apple_api.__deregister_frame) else unreachable, // `register` uses this API only on Apple targets
            // An unwinder that registers sections also removes them.
            .llvm_section => llvm.removeSection().?(@intFromPtr(self.section.ptr)),
            .llvm_per_fde => forEachFdeAddress(self.section, llvm.removeFde().?),
            .libgcc_section => libgcc.deregister().?(self.section.ptr),
        }
        self.* = .{};
    }
};

/// Register `section`: `.eh_frame` records whose pointers hold their
/// targets' addresses as loaded, followed by `terminator`.
pub fn register(section: []const u8) Registered {
    std.debug.assert(section.len >= terminator.len and std.mem.eql(u8, section[section.len - terminator.len ..], &terminator));
    if (section.len == terminator.len) return .{};
    if (apple) {
        forEachFde(section, apple_api.__register_frame);
        return .{ .section = section, .api = .apple_per_fde };
    }
    if (builtin.os.tag == .windows) return .{};
    if (llvm.addSection()) |add| {
        add(@intFromPtr(section.ptr));
        return .{ .section = section, .api = .llvm_section };
    }
    if (llvm.addFde()) |add| {
        forEachFdeAddress(section, add);
        return .{ .section = section, .api = .llvm_per_fde };
    }
    if (libgcc.register()) |add| {
        add(section.ptr);
        return .{ .section = section, .api = .libgcc_section };
    }
    return .{};
}

const apple_api = struct {
    extern fn __register_frame(fde: *const anyopaque) callconv(.c) void;
    extern fn __deregister_frame(fde: *const anyopaque) callconv(.c) void;
};

const llvm = struct {
    fn addSection() ?SectionFn {
        return weak(SectionFn, "__unw_add_dynamic_eh_frame_section");
    }
    fn removeSection() ?SectionFn {
        return weak(SectionFn, "__unw_remove_dynamic_eh_frame_section");
    }
    fn addFde() ?SectionFn {
        return weak(SectionFn, "__unw_add_dynamic_fde");
    }
    fn removeFde() ?SectionFn {
        return weak(SectionFn, "__unw_remove_dynamic_fde");
    }
};

const libgcc = struct {
    fn register() ?RegisterFn {
        return weak(RegisterFn, "__register_frame");
    }
    fn deregister() ?RegisterFn {
        return weak(RegisterFn, "__deregister_frame");
    }
};

/// A weak symbol's address, which is null when nothing defines it.
///
/// The address passes through an empty inline-asm block before it is
/// tested, because the compiler otherwise takes the address of a global as
/// non-null and deletes the test.
fn weak(comptime T: type, comptime name: []const u8) ?T {
    if (apple or builtin.os.tag == .windows) return null;
    var address: usize = @intFromPtr(@extern(T, .{ .name = name, .linkage = .weak }));
    asm volatile (""
        : [address] "+r" (address),
    );
    if (address == 0) return null;
    return @ptrFromInt(address);
}

fn forEachFde(section: []const u8, comptime call: fn (*const anyopaque) callconv(.c) void) void {
    var it: eh_frame.Iterator = .{ .bytes = section };
    while (true) {
        const next = it.next() catch unreachable; // only this compiler writes the sections it registers
        const record = next orelse break;
        if (record.kind == .fde) call(@ptrCast(section.ptr + record.offset));
    }
}

fn forEachFdeAddress(section: []const u8, call: SectionFn) void {
    var it: eh_frame.Iterator = .{ .bytes = section };
    while (true) {
        const next = it.next() catch unreachable; // only this compiler writes the sections it registers
        const record = next orelse break;
        if (record.kind == .fde) call(@intFromPtr(section.ptr + record.offset));
    }
}

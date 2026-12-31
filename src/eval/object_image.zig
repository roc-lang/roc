//! Loads an object either backend compiled for in-process execution and
//! binds it to this compiler's own host: the runtime symbols of
//! `builtins.in_process_host`, the
//! compiler-rt helpers native codegen emits, and the C memory and math
//! routines this binary already carries. After loading, the object's calls into the
//! compiler are ordinary direct calls (or stubs where the address space puts
//! the compiler out of reach), exactly as a platform host's are after a link.

const std = @import("std");
const backend = @import("backend");
const relocatable_loader = @import("vendor_relocatable_loader");

const Allocator = std.mem.Allocator;

pub const Image = relocatable_loader.Image;
pub const LoadError = relocatable_loader.LoadError;

/// Load `object_bytes` against this compiler's host.
pub fn load(gpa: Allocator, object_bytes: []const u8) LoadError!Image {
    return Image.load(gpa, object_bytes, .{ .resolve = resolveHostSymbol });
}

fn resolveHostSymbol(_: ?*anyopaque, name: []const u8) ?usize {
    return backend.dev.HostSplice.runtimeFunction(name);
}

pub const Parsed = relocatable_loader.Parsed;
pub const parse = relocatable_loader.parse;

/// Load an object `parse` already read, which either backend compiled,
/// against this compiler's host.
pub fn loadParsed(gpa: Allocator, parsed: Parsed) LoadError!Image {
    return Image.loadParsed(gpa, parsed, .{ .resolve = resolveCompilerFunction });
}

/// Every symbol `resolveHostSymbol` covers, and the builtins, which a dev
/// object calls by name where an LLVM object has them linked in.
fn resolveCompilerFunction(_: ?*anyopaque, name: []const u8) ?usize {
    return backend.dev.HostSplice.hostFunction(name);
}

test "the host resolver covers the runtime and libcall symbols" {
    try std.testing.expect(resolveHostSymbol(null, "roc_alloc") != null);
    try std.testing.expect(resolveHostSymbol(null, "roc_expect_err_region") != null);
    try std.testing.expect(resolveHostSymbol(null, "__divti3") != null);
    try std.testing.expect(resolveHostSymbol(null, "memcpy") != null);
    try std.testing.expect(resolveHostSymbol(null, "fmod") != null);
    try std.testing.expect(resolveHostSymbol(null, "fmodf") != null);
    try std.testing.expect(resolveHostSymbol(null, "roc_desc_copy") != null);
}

test {
    std.testing.refAllDecls(relocatable_loader);
}

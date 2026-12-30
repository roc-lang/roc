//! Layout guards for the per-function tables every post-check pass walks.
//!
//! Hot function tables must not carry cold SHA-256 identity digests inline,
//! and `Mono.Program` must hold each function's `FnTemplate` exactly once (in
//! `fns[fn_id].source`), never again inside `Mono.Def` / `Mono.NestedDef`.

const std = @import("std");
const Mono = @import("monotype/ast.zig");
const Lifted = @import("monotype_lifted/ast.zig");

fn hasFieldOfType(comptime T: type, comptime Field: type) bool {
    inline for (@typeInfo(T).@"struct".field_types) |field_type| {
        if (field_type == Field or field_type == ?Field) return true;
    }
    return false;
}

test "Lifted.Fn hot entry fits in one cache line" {
    try std.testing.expect(@sizeOf(Lifted.Fn) <= 64);
}

test "Mono.Def does not duplicate the FnTemplate stored in fns" {
    try std.testing.expect(!hasFieldOfType(Mono.Def, Mono.FnTemplate));
}

test "Mono.NestedDef does not duplicate the FnTemplate stored in fns" {
    try std.testing.expect(!hasFieldOfType(Mono.NestedDef, Mono.FnTemplate));
}

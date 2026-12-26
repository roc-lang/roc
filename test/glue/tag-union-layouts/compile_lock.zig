//! Compile generated tag-union layouts and ownership methods across host targets.

/// This compile-only object has no host runtime; safety failures trap on every target.
pub const panic = @import("std").debug.no_panic;

const abi = @import("glue_abi");

fn Return(comptime function: anytype) type {
    return @typeInfo(@TypeOf(function)).@"fn".return_type.?;
}

comptime {
    for (.{ abi.roc_first_scope, abi.roc_second_scope, abi.roc_nested, abi.roc_tuple }) |function| {
        const T = Return(function);
        if (@typeInfo(T) != .@"enum" or @sizeOf(T) != 1 or @alignOf(T) != 1)
            @compileError("zero-sized payloads must use a one-byte enum");
    }
    for (.{ abi.roc_mixed, abi.roc_scalar }) |function| {
        const T = Return(function);
        if (!@hasField(T, "tag") or !@hasField(T, "payload"))
            @compileError("nonzero payloads must retain tag and payload storage");
    }
    if (abi.ShapesNestedPayload != Return(abi.roc_nested_payload) or
        abi.ShapesMixedEmptyPayload != Return(abi.roc_mixed_empty_payload))
        @compileError("omitted payload types must not reserve legitimate alias names");
    if (abi.ShapesSecond_scopeResult != abi.ShapesFirst_scopeResult)
        @compileError("shared payload-free unions must alias the same type");

    // Roc lays out I128, U128 and Dec 16-aligned on every target, including
    // 32-bit Arm, where Zig aligns i128 and u128 to 8.
    const Wide = Return(abi.roc_wide);
    if (@sizeOf(Wide) != 64 or @alignOf(Wide) != 16 or @offsetOf(Wide, "dec") != 16 or
        @offsetOf(Wide, "wide") != 32 or @offsetOf(Wide, "byte") != 48)
        @compileError("128-bit fields must keep Roc's 16-byte alignment");
    // The single-variant wrapper renders as its payload and is the record's
    // only 16-aligned field, so the field must state the alignment.
    const WideWrapper = Return(abi.roc_wide_wrapper);
    if (@sizeOf(WideWrapper) != 32 or @alignOf(WideWrapper) != 16 or
        @offsetOf(WideWrapper, "wide") != 0 or @offsetOf(WideWrapper, "byte") != 16)
        @compileError("a single-variant wrapper around I128 must keep Roc's 16-byte alignment");
}

// Exported callers force analysis of generated method bodies, including RC
// branches for zero-sized payloads nested inside an owning union.
export fn retain_and_release(roc_host: *abi.RocHost, input: u8) void {
    inline for (.{ abi.roc_first_scope, abi.roc_second_scope, abi.roc_nested, abi.roc_tuple, abi.roc_mixed, abi.roc_scalar }) |function| {
        const value = function(input);
        value.incref(1);
        value.decref(roc_host);
        value.decref(roc_host);
    }
}

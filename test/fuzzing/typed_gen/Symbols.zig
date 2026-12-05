//! Symbol generation and formatting shared across the typed fuzz generator,
//! build wrapper generator, and syntax generator.
//!
//! Every userspace Roc identifier (module, type, tag, field, value, function,
//! type variable, package, filename) is emitted through `Symbol` so no
//! userspace name is ever hardcoded.

const std = @import("std");

pub const SymbolKind = enum {
    app_file,
    platform_file,
    package,
    type,
    tag,
    field,
    value,
    mutable_var,
    function,
    type_var,
};

pub const Symbol = struct {
    kind: SymbolKind,
    id: u32,
};

pub fn symbolPrefix(kind: SymbolKind) u8 {
    return switch (kind) {
        .app_file => 'B',
        .platform_file => 'P',
        .package => 'p',
        .type => 'T',
        .tag => 'A',
        .field => 'r',
        .value => 'v',
        .mutable_var => 'v',
        .function => 'f',
        .type_var => 'a',
    };
}

pub fn writeSymbolTo(output: *std.ArrayList(u8), allocator: std.mem.Allocator, symbol: Symbol) std.mem.Allocator.Error!void {
    if (symbol.kind == .mutable_var) {
        try output.print(allocator, "$v{d}", .{symbol.id});
        return;
    }
    try output.print(allocator, "{c}{d}", .{ symbolPrefix(symbol.kind), symbol.id });
}

/// Deterministic fresh symbol counter. Each module and each declaration can
/// construct its own `SymbolGen` at a fixed stride so mutations inside one
/// declaration never shift symbol IDs of subsequent declarations.
pub const SymbolGen = struct {
    next_id: u32 = 0,

    pub fn initAt(start_id: u32) SymbolGen {
        return .{ .next_id = start_id };
    }

    pub fn fresh(self: *SymbolGen, kind: SymbolKind) Symbol {
        const symbol: Symbol = .{ .kind = kind, .id = self.next_id };
        self.next_id += 1;
        return symbol;
    }
};

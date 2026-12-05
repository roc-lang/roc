//! Fuel-free introduction forms for every `TypeTerm` plus reader-driven
//! primitive literal writers.
//!
//! Because `writeZeroFuel` terminates unconditionally for every inhabited
//! `TypeTerm`, the module generator never needs seed methods to guarantee
//! termination.

const std = @import("std");
const FuzzReader = @import("../FuzzReader.zig");
const Symbols = @import("Symbols.zig");
const Types = @import("Types.zig");
const Patterns = @import("Patterns.zig");

pub const SymbolGen = Symbols.SymbolGen;
pub const TypeId = Types.TypeId;
pub const TypeTable = Types.TypeTable;
pub const ExprContext = Types.ExprContext;
pub const Substitution = Types.Substitution;

/// Emit a finite, fuel-free expression of type `typ` using only `ctx` (for
/// abstract `type_var`s) and zero-fuel constructors. Always terminates.
pub fn writeZeroFuel(
    types: *TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    sym_gen: *SymbolGen,
    typ: TypeId,
    ctx: ExprContext,
) std.mem.Allocator.Error!void {
    if (types.containsTypeVar(typ)) {
        if (ctx.firstOfType(typ)) |sym| {
            try Patterns.writeBindingSymbol(types, output, allocator, sym, typ);
            return;
        }
    }
    switch (types.get(typ)) {
        .bool => try output.appendSlice(allocator, "False"),
        .str => try output.appendSlice(allocator, "\"\""),
        .u8 => try output.appendSlice(allocator, "0.U8"),
        .i8 => try output.appendSlice(allocator, "0.I8"),
        .u16 => try output.appendSlice(allocator, "0.U16"),
        .i16 => try output.appendSlice(allocator, "0.I16"),
        .u32 => try output.appendSlice(allocator, "0.U32"),
        .i32 => try output.appendSlice(allocator, "0.I32"),
        .u64 => try output.appendSlice(allocator, "0.U64"),
        .i64 => try output.appendSlice(allocator, "0.I64"),
        .u128 => try output.appendSlice(allocator, "0.U128"),
        .i128 => try output.appendSlice(allocator, "0.I128"),
        .f32 => try output.appendSlice(allocator, "0.0.F32"),
        .f64 => try output.appendSlice(allocator, "0.0.F64"),
        .dec => try output.appendSlice(allocator, "0.0.Dec"),
        .empty_record => try output.appendSlice(allocator, "{}"),
        .list => try output.appendSlice(allocator, "[]"),
        .dict => try output.appendSlice(allocator, "Dict.empty()"),
        .set => try output.appendSlice(allocator, "Set.empty()"),
        .box_type => |elem| {
            try output.appendSlice(allocator, "Box.box(");
            try writeZeroFuel(types, output, allocator, sym_gen, elem, ctx);
            try output.appendSlice(allocator, ")");
        },
        .try_type => |tr| {
            if (types.isInhabited(tr.ok, ctx)) {
                try output.appendSlice(allocator, "Ok(");
                try writeZeroFuel(types, output, allocator, sym_gen, tr.ok, ctx);
                try output.appendSlice(allocator, ")");
            } else {
                try output.appendSlice(allocator, "Err(");
                try writeZeroFuel(types, output, allocator, sym_gen, tr.err, ctx);
                try output.appendSlice(allocator, ")");
            }
        },
        .tuple => |range| {
            try output.appendSlice(allocator, "(");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const elem = types.types.items[range.start + i];
                try writeZeroFuel(types, output, allocator, sym_gen, elem, ctx);
            }
            try output.appendSlice(allocator, ")");
        },
        .record => |range| {
            try output.appendSlice(allocator, "{ ");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const field = types.fields.items[range.start + i];
                try Symbols.writeSymbolTo(output, allocator, field.name);
                try output.appendSlice(allocator, ": ");
                if (field.optional) {
                    try output.appendSlice(allocator, "_");
                } else {
                    try writeZeroFuel(types, output, allocator, sym_gen, field.typ, ctx);
                }
            }
            try output.appendSlice(allocator, " }");
        },
        .tag_union => |tu| {
            // Pick the simplest inhabited variant (prefer 0-payload variants).
            var best_idx: ?usize = null;
            var best_arity: u16 = std.math.maxInt(u16);
            for (0..tu.tags.len) |i| {
                const tag = types.tags.items[tu.tags.start + i];
                var inhabited = true;
                for (0..tag.payloads.len) |pi| {
                    const ptyp = types.types.items[tag.payloads.start + pi];
                    if (!types.isInhabited(ptyp, ctx)) {
                        inhabited = false;
                        break;
                    }
                }
                if (inhabited and tag.payloads.len < best_arity) {
                    best_idx = i;
                    best_arity = tag.payloads.len;
                }
            }
            const tag = types.tags.items[tu.tags.start + best_idx.?];
            try Symbols.writeSymbolTo(output, allocator, tag.name);
            if (tag.payloads.len > 0) {
                try output.appendSlice(allocator, "(");
                for (0..tag.payloads.len) |pi| {
                    if (pi > 0) try output.appendSlice(allocator, ", ");
                    const ptyp = types.types.items[tag.payloads.start + pi];
                    try writeZeroFuel(types, output, allocator, sym_gen, ptyp, ctx);
                }
                try output.appendSlice(allocator, ")");
            }
        },
        .nominal => |n| {
            const def = types.nominalDef(n.def);
            const subst = Substitution.fromArgs(types.typesOf(n.type_args));
            switch (def.kind) {
                .record => |fr| {
                    try types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".{ ");
                    var wrote: usize = 0;
                    for (0..fr.len) |i| {
                        const field = types.fields.items[fr.start + i];
                        if (field.optional) continue;
                        if (wrote > 0) try output.appendSlice(allocator, ", ");
                        try Symbols.writeSymbolTo(output, allocator, field.name);
                        try output.appendSlice(allocator, ": ");
                        const ftyp = try types.substitute(field.typ, subst);
                        try writeZeroFuel(types, output, allocator, sym_gen, ftyp, ctx);
                        wrote += 1;
                    }
                    try output.appendSlice(allocator, " }");
                },
                .tag_union => |tr| {
                    var best_idx: ?usize = null;
                    var best_arity: u16 = std.math.maxInt(u16);
                    for (0..tr.len) |i| {
                        const tag = types.tags.items[tr.start + i];
                        var inhabited = true;
                        for (0..tag.payloads.len) |pi| {
                            const raw_ptyp = types.types.items[tag.payloads.start + pi];
                            const ptyp = try types.substitute(raw_ptyp, subst);
                            if (!types.isInhabited(ptyp, ctx)) {
                                inhabited = false;
                                break;
                            }
                        }
                        if (inhabited and tag.payloads.len < best_arity) {
                            best_idx = i;
                            best_arity = tag.payloads.len;
                        }
                    }
                    const tag = types.tags.items[tr.start + best_idx.?];
                    try types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".");
                    try Symbols.writeSymbolTo(output, allocator, tag.name);
                    if (tag.payloads.len > 0) {
                        try output.appendSlice(allocator, "(");
                        for (0..tag.payloads.len) |pi| {
                            if (pi > 0) try output.appendSlice(allocator, ", ");
                            const raw_ptyp = types.types.items[tag.payloads.start + pi];
                            const ptyp = try types.substitute(raw_ptyp, subst);
                            try writeZeroFuel(types, output, allocator, sym_gen, ptyp, ctx);
                        }
                        try output.appendSlice(allocator, ")");
                    }
                },
            }
        },
        .func => |f| {
            var body_ctx = ctx.withEffectful(f.effectful);
            try output.appendSlice(allocator, "|");
            for (0..f.params.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const ptyp = types.types.items[f.params.start + i];
                const sym = sym_gen.fresh(.value);
                try Patterns.writeBindingSymbol(types, output, allocator, sym, ptyp);
                body_ctx = body_ctx.extend(sym, ptyp);
            }
            try output.appendSlice(allocator, "| ");
            try writeZeroFuel(types, output, allocator, sym_gen, f.result, body_ctx);
        },
        .type_var => {
            const sym = ctx.firstOfType(typ) orelse unreachable;
            try Patterns.writeBindingSymbol(types, output, allocator, sym, typ);
        },
    }
}

/// Emit a reader-driven primitive literal for any primitive `TypeTerm`.
pub fn writePrimitiveLiteral(
    types: *const TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    typ: TypeId,
) std.mem.Allocator.Error!void {
    switch (types.get(typ)) {
        .bool => try output.appendSlice(allocator, if (reader.boolean()) "True" else "False"),
        .str => {
            try output.appendSlice(allocator, "\"");
            try writeStringChars(output, allocator, reader, reader.intRangeAtMost(u8, 0, 6));
            try output.appendSlice(allocator, "\"");
        },
        .u8 => try output.print(allocator, "{d}.U8", .{reader.intRangeAtMost(u8, 0, 50)}),
        .i8 => try output.print(allocator, "{d}.I8", .{reader.intRangeAtMost(i8, -25, 25)}),
        .u16 => try output.print(allocator, "{d}.U16", .{reader.intRangeAtMost(u8, 0, 100)}),
        .i16 => try output.print(allocator, "{d}.I16", .{reader.intRangeAtMost(i8, -50, 50)}),
        .u32 => try output.print(allocator, "{d}.U32", .{reader.intRangeAtMost(u8, 0, 100)}),
        .i32 => try output.print(allocator, "{d}.I32", .{reader.intRangeAtMost(i8, -50, 50)}),
        .u64 => try output.print(allocator, "{d}.U64", .{reader.intRangeAtMost(u8, 0, 100)}),
        .i64 => try output.print(allocator, "{d}.I64", .{reader.intRangeAtMost(i8, -50, 50)}),
        .u128 => try output.print(allocator, "{d}.U128", .{reader.intRangeAtMost(u8, 0, 100)}),
        .i128 => try output.print(allocator, "{d}.I128", .{reader.intRangeAtMost(i8, -50, 50)}),
        .f32 => try output.print(allocator, "{d}.5.F32", .{reader.intRangeAtMost(u8, 0, 20)}),
        .f64 => try output.print(allocator, "{d}.5.F64", .{reader.intRangeAtMost(u8, 0, 20)}),
        .dec => try output.print(allocator, "{d}.25.Dec", .{reader.intRangeAtMost(u8, 0, 20)}),
        .empty_record => try output.appendSlice(allocator, "{}"),
        else => unreachable,
    }
}

pub fn writeStringChars(
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    len: usize,
) std.mem.Allocator.Error!void {
    for (0..len) |_| {
        const ch = reader.intRangeAtMost(u8, 'a', 'z');
        try output.append(allocator, ch);
    }
}

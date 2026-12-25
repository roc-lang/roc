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
    caller_module: ?u8,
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
            try writeZeroFuel(types, output, allocator, sym_gen, elem, ctx, caller_module);
            try output.appendSlice(allocator, ")");
        },
        .try_type => |tr| {
            if (types.isInhabited(tr.ok, ctx)) {
                try output.appendSlice(allocator, "Ok(");
                try writeZeroFuel(types, output, allocator, sym_gen, tr.ok, ctx, caller_module);
                try output.appendSlice(allocator, ")");
            } else {
                try output.appendSlice(allocator, "Err(");
                try writeZeroFuel(types, output, allocator, sym_gen, tr.err, ctx, caller_module);
                try output.appendSlice(allocator, ")");
            }
        },
        .tuple => |range| {
            try output.appendSlice(allocator, "(");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const elem = types.types.items[range.start + i];
                try writeZeroFuel(types, output, allocator, sym_gen, elem, ctx, caller_module);
            }
            try output.appendSlice(allocator, ")");
        },
        .record => |rec| {
            const range = rec.fields;
            try output.appendSlice(allocator, "{ ");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const field = types.fields.items[range.start + i];
                try Symbols.writeSymbolTo(output, allocator, field.name);
                try output.appendSlice(allocator, ": ");
                if (field.optional) {
                    try output.appendSlice(allocator, "_");
                } else {
                    try writeZeroFuel(types, output, allocator, sym_gen, field.typ, ctx, caller_module);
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
                    try writeZeroFuel(types, output, allocator, sym_gen, ptyp, ctx, caller_module);
                }
                try output.appendSlice(allocator, ")");
            }
        },
        .nominal => |n| {
            const def = types.nominalDef(n.def);
            if (!types.canLiftNominal(n.def, caller_module)) {
                const ctor = def.ctor_method.?;
                try Symbols.writeSymbolTo(output, allocator, def.owner_root);
                try output.appendSlice(allocator, ".");
                try Symbols.writeSymbolTo(output, allocator, ctor);
                try output.appendSlice(allocator, "(");
                for (types.typesOf(n.type_args), 0..) |arg, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try writeZeroFuel(types, output, allocator, sym_gen, arg, ctx, caller_module);
                }
                try output.appendSlice(allocator, ")");
                return;
            }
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
                        try writeZeroFuel(types, output, allocator, sym_gen, ftyp, ctx, caller_module);
                        wrote += 1;
                    }
                    try output.appendSlice(allocator, " }");
                },
                .tag_union => |tr| {
                    const chosen_idx: usize = if (def.is_recursive) 0 else blk: {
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
                        break :blk best_idx.?;
                    };
                    const tag = types.tags.items[tr.start + chosen_idx];
                    try types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".");
                    try Symbols.writeSymbolTo(output, allocator, tag.name);
                    if (tag.payloads.len > 0) {
                        try output.appendSlice(allocator, "(");
                        for (0..tag.payloads.len) |pi| {
                            if (pi > 0) try output.appendSlice(allocator, ", ");
                            const raw_ptyp = types.types.items[tag.payloads.start + pi];
                            const ptyp = try types.substitute(raw_ptyp, subst);
                            try writeZeroFuel(types, output, allocator, sym_gen, ptyp, ctx, caller_module);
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
            try writeZeroFuel(types, output, allocator, sym_gen, f.result, body_ctx, caller_module);
        },
        .type_var => {
            const sym = ctx.firstOfType(typ) orelse unreachable;
            try Patterns.writeBindingSymbol(types, output, allocator, sym, typ);
        },
    }
}

/// Emit a reader-driven primitive literal for any primitive `TypeTerm`,
/// covering boundary values across all numeric widths and small-string/heap
/// lengths + UTF-8 multibyte characters for strings.
pub fn writePrimitiveLiteral(
    types: *const TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    typ: TypeId,
) std.mem.Allocator.Error!void {
    switch (types.get(typ)) {
        .bool => try output.appendSlice(allocator, if (reader.boolean()) "True" else "False"),
        .str => try writeVariedStringLiteral(output, allocator, reader),
        .u8 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.U8", "1.U8", "255.U8", "127.U8" }, "U8", false),
        .i8 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.I8", "1.I8", "-1.I8", "-128.I8", "127.I8" }, "I8", true),
        .u16 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.U16", "1.U16", "65535.U16", "256.U16" }, "U16", false),
        .i16 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.I16", "1.I16", "-1.I16", "-32768.I16", "32767.I16" }, "I16", true),
        .u32 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.U32", "1.U32", "4294967295.U32", "65536.U32" }, "U32", false),
        .i32 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.I32", "1.I32", "-1.I32", "-2147483648.I32", "2147483647.I32" }, "I32", true),
        .u64 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.U64", "1.U64", "18446744073709551615.U64", "4294967296.U64" }, "U64", false),
        .i64 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.I64", "1.I64", "-1.I64", "-9223372036854775808.I64", "9223372036854775807.I64" }, "I64", true),
        .u128 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.U128", "1.U128", "340282366920938463463374607431768211455.U128", "18446744073709551616.U128" }, "U128", false),
        .i128 => try writeBoundaryOrSmall(output, allocator, reader, &.{ "0.I128", "1.I128", "-1.I128", "-170141183460469231731687303715884105728.I128", "170141183460469231731687303715884105727.I128" }, "I128", true),
        .f32 => {
            const vals = [_][]const u8{ "0.0.F32", "1.0.F32", "-1.0.F32", "0.5.F32", "123.25.F32", "-42.5.F32" };
            try output.appendSlice(allocator, vals[reader.intRangeLessThan(usize, 0, vals.len)]);
        },
        .f64 => {
            const vals = [_][]const u8{ "0.0.F64", "1.0.F64", "-1.0.F64", "0.5.F64", "12345.625.F64", "-987.25.F64" };
            try output.appendSlice(allocator, vals[reader.intRangeLessThan(usize, 0, vals.len)]);
        },
        .dec => {
            const vals = [_][]const u8{ "0.0.Dec", "1.0.Dec", "-1.0.Dec", "0.25.Dec", "0.000000000000000001.Dec", "123456.789.Dec", "-99999.125.Dec" };
            try output.appendSlice(allocator, vals[reader.intRangeLessThan(usize, 0, vals.len)]);
        },
        .empty_record => try output.appendSlice(allocator, "{}"),
        .list, .try_type, .box_type, .dict, .set, .record, .tuple, .tag_union, .nominal, .func, .type_var => unreachable,
    }
}

fn writeBoundaryOrSmall(
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    boundaries: []const []const u8,
    suffix: []const u8,
    signed: bool,
) std.mem.Allocator.Error!void {
    if (reader.intRangeAtMost(u8, 0, 2) == 0) {
        try output.appendSlice(allocator, boundaries[reader.intRangeLessThan(usize, 0, boundaries.len)]);
        return;
    }
    if (signed) {
        try output.print(allocator, "{d}.{s}", .{ reader.intRangeAtMost(i8, -32, 32), suffix });
    } else {
        try output.print(allocator, "{d}.{s}", .{ reader.intRangeAtMost(u8, 0, 64), suffix });
    }
}

/// Emit a string literal whose byte length spans the 24-byte small-string
/// boundary (0, 1, 8, 22, 23, 24, 25, 32, and occasionally 128..256 bytes)
/// and occasionally includes valid UTF-8 multibyte sequences.
pub fn writeVariedStringLiteral(
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
) std.mem.Allocator.Error!void {
    const target_len: usize = switch (reader.intRangeAtMost(u8, 0, 15)) {
        0 => 0,
        1 => 1,
        2, 3 => 8,
        4, 5 => 22,
        6, 7 => 23,
        8, 9 => 24,
        10, 11 => 25,
        12, 13 => 32,
        14 => 128 + reader.intRangeAtMost(usize, 0, 64),
        15 => 256 + reader.intRangeAtMost(usize, 0, 128),
        else => unreachable,
    };
    const include_utf8 = target_len >= 4 and reader.intRangeAtMost(u8, 0, 3) == 0;
    try output.appendSlice(allocator, "\"");
    if (include_utf8) {
        const multibyte = [_][]const u8{ "\xc3\xa9", "\xc3\xb1", "\xe2\x82\xac", "\xe4\xb8\xad", "\xf0\x9f\x9a\x80" };
        var written: usize = 0;
        const first = multibyte[reader.intRangeLessThan(usize, 0, multibyte.len)];
        if (written + first.len <= target_len) {
            try output.appendSlice(allocator, first);
            written += first.len;
        }
        while (written < target_len) {
            const rem = target_len - written;
            if (rem >= 4 and reader.intRangeAtMost(u8, 0, 4) == 0) {
                const seq = multibyte[reader.intRangeLessThan(usize, 0, multibyte.len)];
                if (seq.len <= rem) {
                    try output.appendSlice(allocator, seq);
                    written += seq.len;
                    continue;
                }
            }
            const ch = reader.intRangeAtMost(u8, 'a', 'z');
            try output.append(allocator, ch);
            written += 1;
        }
    } else {
        try writeStringChars(output, allocator, reader, target_len);
    }
    try output.appendSlice(allocator, "\"");
}

pub fn writeStringChars(
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    len: usize,
) std.mem.Allocator.Error!void {
    if (len <= 32) {
        for (0..len) |_| {
            const ch = reader.intRangeAtMost(u8, 'a', 'z');
            try output.append(allocator, ch);
        }
        return;
    }
    // For long strings (128..384 bytes), draw a small repeating pattern so we
    // don't exhaust the declaration's FuzzReader window!
    var pat: [8]u8 = undefined;
    for (&pat) |*b| b.* = reader.intRangeAtMost(u8, 'a', 'z');
    for (0..len) |i| {
        try output.append(allocator, pat[i % pat.len]);
    }
}

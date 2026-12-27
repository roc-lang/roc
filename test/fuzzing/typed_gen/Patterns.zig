//! Pattern writers and destructuring helpers for records, tuples, nominal
//! records, single-tag wrappers, and tag unions.

const std = @import("std");
const Symbols = @import("Symbols.zig");
const Types = @import("Types.zig");

pub const Symbol = Symbols.Symbol;
pub const SymbolGen = Symbols.SymbolGen;
pub const TypeId = Types.TypeId;
pub const NominalId = Types.NominalId;
pub const TypeTable = Types.TypeTable;
pub const ExprContext = Types.ExprContext;
pub const Substitution = Types.Substitution;
pub const TagVariant = Types.TagVariant;

/// Write a bound value/parameter symbol, appending `!` when its type is an
/// effectful function (as Roc requires for effectful function identifiers).
pub fn writeBindingSymbol(
    types: *const TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    sym: Symbol,
    typ: TypeId,
) std.mem.Allocator.Error!void {
    try Symbols.writeSymbolTo(output, allocator, sym);
    if (types.isEffectfulFunc(typ)) {
        try output.appendSlice(allocator, "!");
    }
}

/// Write an irrefutable destructuring pattern for `typ` (requires
/// `types.isDestructurable(typ, caller_module)`) and return `ctx` extended
/// with every bound component.
pub fn writeDestructurePattern(
    types: *TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    sym_gen: *SymbolGen,
    typ: TypeId,
    ctx: ExprContext,
    caller_module: ?u8,
) std.mem.Allocator.Error!ExprContext {
    switch (types.get(typ)) {
        .empty_record => {
            try output.appendSlice(allocator, "{}");
            return ctx;
        },
        .tuple => |range| {
            var next_ctx = ctx;
            try output.appendSlice(allocator, "(");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const elem_typ = types.types.items[range.start + i];
                const sym = sym_gen.fresh(.value);
                try writeBindingSymbol(types, output, allocator, sym, elem_typ);
                next_ctx = next_ctx.extend(sym, elem_typ);
            }
            try output.appendSlice(allocator, ")");
            return next_ctx;
        },
        .record => |rec| {
            const range = rec.fields;
            var next_ctx = ctx;
            try output.appendSlice(allocator, "{ ");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const field = types.fields.items[range.start + i];
                std.debug.assert(!field.optional);
                const sym = sym_gen.fresh(.value);
                try Symbols.writeSymbolTo(output, allocator, field.name);
                try output.appendSlice(allocator, ": ");
                try writeBindingSymbol(types, output, allocator, sym, field.typ);
                next_ctx = next_ctx.extend(sym, field.typ);
            }
            try output.appendSlice(allocator, " }");
            return next_ctx;
        },
        .nominal => |n| {
            std.debug.assert(types.canLiftNominal(n.def, caller_module));
            const def = types.nominalDef(n.def);
            const subst = Substitution.fromArgs(types.typesOf(n.type_args));
            switch (def.kind) {
                .record => |fr| {
                    var next_ctx = ctx;
                    try types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".{ ");
                    for (0..fr.len) |i| {
                        if (i > 0) try output.appendSlice(allocator, ", ");
                        const field = types.fields.items[fr.start + i];
                        try Symbols.writeSymbolTo(output, allocator, field.name);
                        try output.appendSlice(allocator, ": ");
                        if (field.optional) {
                            try output.appendSlice(allocator, "_");
                        } else {
                            const ftyp = try types.substitute(field.typ, subst);
                            const sym = sym_gen.fresh(.value);
                            try writeBindingSymbol(types, output, allocator, sym, ftyp);
                            next_ctx = next_ctx.extend(sym, ftyp);
                        }
                    }
                    try output.appendSlice(allocator, " }");
                    return next_ctx;
                },
                .tag_union => |tr| {
                    std.debug.assert(tr.len == 1);
                    const variant = types.tags.items[tr.start];
                    return writeTagPattern(types, output, allocator, sym_gen, n.def, variant, subst, ctx);
                },
            }
        },
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .list, .try_type, .box_type, .dict, .set, .tag_union, .func, .type_var => unreachable,
    }
}

/// Write a tag pattern `Tag` / `Tag(v0, v1)` (prefixed with `QualName.` when
/// `qual_def` is non-null) and return `ctx` extended with each bound payload.
/// When `nest_destructurable` is true, a destructurable payload (e.g. a tuple
/// or closed required record) is nested as `Tag((a, b))` or `Tag({ r0: a })`.
pub fn writeTagPattern(
    types: *TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    sym_gen: *SymbolGen,
    qual_def: ?NominalId,
    variant: TagVariant,
    subst: Substitution,
    ctx: ExprContext,
) std.mem.Allocator.Error!ExprContext {
    return writeTagPatternEx(types, output, allocator, sym_gen, qual_def, variant, subst, ctx, false);
}

pub fn writeTagPatternEx(
    types: *TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    sym_gen: *SymbolGen,
    qual_def: ?NominalId,
    variant: TagVariant,
    subst: Substitution,
    ctx: ExprContext,
    nest_destructurable: bool,
) std.mem.Allocator.Error!ExprContext {
    if (qual_def) |def_id| {
        try types.writeNominalNameTo(output, allocator, def_id);
        try output.appendSlice(allocator, ".");
    }
    try Symbols.writeSymbolTo(output, allocator, variant.name);

    var next_ctx = ctx;
    const plen = variant.payloads.len;
    if (plen > 0) {
        try output.appendSlice(allocator, "(");
        for (0..plen) |i| {
            if (i > 0) try output.appendSlice(allocator, ", ");
            const raw_ptyp = types.types.items[variant.payloads.start + i];
            const ptyp = try types.substitute(raw_ptyp, subst);
            if (nest_destructurable and canNestPattern(types, ptyp)) {
                next_ctx = try writeDestructurePattern(types, output, allocator, sym_gen, ptyp, next_ctx, null);
            } else {
                const sym = sym_gen.fresh(.value);
                try writeBindingSymbol(types, output, allocator, sym, ptyp);
                next_ctx = next_ctx.extend(sym, ptyp);
            }
        }
        try output.appendSlice(allocator, ")");
    }
    return next_ctx;
}

/// Write a wildcarded tag pattern (`Tag` or `Tag(_, _)`) suitable for
/// alternative patterns (`Tag0 | Tag1(_) => ...`) without binding variables.
pub fn writeWildcardTagPattern(
    types: *const TypeTable,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    qual_def: ?NominalId,
    variant: TagVariant,
) std.mem.Allocator.Error!void {
    if (qual_def) |def_id| {
        try types.writeNominalNameTo(output, allocator, def_id);
        try output.appendSlice(allocator, ".");
    }
    try Symbols.writeSymbolTo(output, allocator, variant.name);
    if (variant.payloads.len > 0) {
        try output.appendSlice(allocator, "(");
        for (0..variant.payloads.len) |i| {
            if (i > 0) try output.appendSlice(allocator, ", ");
            try output.appendSlice(allocator, "_");
        }
        try output.appendSlice(allocator, ")");
    }
}

/// Whether `ptyp` can safely be nested as a destructuring pattern inside an
/// enclosing pattern (tuple or closed required record without type vars).
pub fn canNestPattern(types: *const TypeTable, ptyp: TypeId) bool {
    if (types.containsTypeVar(ptyp)) return false;
    return switch (types.get(ptyp)) {
        .tuple, .empty_record => true,
        .record => types.isDestructurable(ptyp, null),
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .list, .try_type, .box_type, .dict, .set, .tag_union, .nominal, .func, .type_var => false,
    };
}

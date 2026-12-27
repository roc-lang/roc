//! Composable `TypeTerm` representation, interned `TypeTable`, structural
//! equality, first-order unification/substitution, and Roc type formatting.
//!
//! Replaces the old fixed 11-variant `Type` enum so arbitrary nested types
//! (`List(List(U64))`, `Try(Record, Str)`, `Box(T)`, `Dict(K, V)`, `Set(T)`,
//! records with required/optional fields, tuples, closed/open tag unions,
//! module-local and generic nominal types, function types, and type variables)
//! compose freely.

const std = @import("std");
const FuzzReader = @import("../FuzzReader.zig");
const Symbols = @import("Symbols.zig");

pub const Symbol = Symbols.Symbol;
pub const SymbolKind = Symbols.SymbolKind;

pub const TypeId = enum(u32) { _ };
pub const NominalId = enum(u32) { _ };

pub const max_type_vars: u8 = 4;
pub const max_context_values: usize = 64;
pub const max_record_fields: usize = 6;
pub const max_tuple_elems: usize = 4;
pub const max_tag_variants: usize = 6;
pub const max_tag_payloads: usize = 3;
pub const max_func_params: usize = 4;

pub const TypeRange = struct {
    start: u32 = 0,
    len: u16 = 0,
};

pub const FieldRange = struct {
    start: u32 = 0,
    len: u16 = 0,
};

pub const TagRange = struct {
    start: u32 = 0,
    len: u16 = 0,
};

pub const RecordField = struct {
    name: Symbol,
    typ: TypeId,
    optional: bool,
};

pub const TagVariant = struct {
    name: Symbol,
    payloads: TypeRange,
};

pub const NominalKind = union(enum) {
    tag_union: TagRange,
    record: FieldRange,
};

pub const NominalDef = struct {
    module: u8,
    owner_root: Symbol,
    name: Symbol,
    is_root: bool,
    type_param_count: u8,
    kind: NominalKind,
    is_recursive: bool = false,
    is_opaque: bool = false,
    ctor_method: ?Symbol = null,
    has_is_eq: bool = false,
    has_to_hash: bool = false,
    has_encoder: bool = false,
    has_parser: bool = false,
    has_to_inspect: bool = false,
};

pub const RecordType = struct {
    fields: FieldRange,
    open: bool = false,
    rest_var: ?u8 = null,
};

pub const TagUnionType = struct {
    tags: TagRange,
    open: bool = false,
    rest_var: ?u8 = null,
};

pub const TypeTerm = union(enum) {
    // Primitives
    bool,
    str,
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    i64,
    u128,
    i128,
    f32,
    f64,
    dec,
    empty_record,

    // Parameterized builtin containers
    list: TypeId,
    try_type: struct { ok: TypeId, err: TypeId },
    box_type: TypeId,
    dict: struct { key: TypeId, value: TypeId },
    set: TypeId,

    // Structural composites
    record: RecordType,
    tuple: TypeRange,
    tag_union: TagUnionType,

    // Module-local nominal types (optionally generic or recursive)
    nominal: struct { def: NominalId, type_args: TypeRange },

    // Function types
    func: struct { params: TypeRange, result: TypeId, effectful: bool },

    // Generic type variable (0..max_type_vars-1), formatted via SymbolKind.type_var
    type_var: u8,
};

/// Lexical value environment visible to an expression being generated.
pub const ExprContext = struct {
    args: [max_context_values]Symbol = undefined,
    arg_types: [max_context_values]TypeId = undefined,
    arity: u8 = 0,
    /// Whether the expression may perform effects (call `!` methods / `!` fn values).
    effectful: bool = false,

    pub fn empty() ExprContext {
        return .{};
    }

    pub fn pure(self: ExprContext) ExprContext {
        var copy = self;
        copy.effectful = false;
        return copy;
    }

    pub fn withEffectful(self: ExprContext, eff: bool) ExprContext {
        var copy = self;
        copy.effectful = eff;
        return copy;
    }

    pub fn extend(self: ExprContext, sym: Symbol, typ: TypeId) ExprContext {
        if (self.arity >= max_context_values) return self;
        var extended = self;
        extended.args[extended.arity] = sym;
        extended.arg_types[extended.arity] = typ;
        extended.arity += 1;
        return extended;
    }

    pub fn hasType(self: ExprContext, typ: TypeId) bool {
        for (0..self.arity) |i| {
            if (self.arg_types[i] == typ) return true;
        }
        return false;
    }

    pub fn firstOfType(self: ExprContext, typ: TypeId) ?Symbol {
        for (0..self.arity) |i| {
            if (self.arg_types[i] == typ) return self.args[i];
        }
        return null;
    }

    pub fn chooseSymbol(self: ExprContext, typ: TypeId, reader: *FuzzReader) ?Symbol {
        var count: usize = 0;
        for (0..self.arity) |i| {
            if (self.arg_types[i] == typ) count += 1;
        }
        if (count == 0) return null;
        var selected = reader.intRangeLessThan(usize, 0, count);
        for (0..self.arity) |i| {
            if (self.arg_types[i] != typ) continue;
            if (selected == 0) return self.args[i];
            selected -= 1;
        }
        unreachable;
    }
};

/// First-order substitution mapping type variable indices `0..max_type_vars-1`
/// to `TypeId`s.
pub const Substitution = struct {
    bindings: [max_type_vars]?TypeId = @splat(null),

    pub fn fromArgs(args: []const TypeId) Substitution {
        var subst: Substitution = .{};
        for (args, 0..) |arg, i| {
            if (i < max_type_vars) subst.bindings[i] = arg;
        }
        return subst;
    }

    pub fn isEmpty(self: Substitution) bool {
        for (self.bindings) |b| {
            if (b != null) return false;
        }
        return true;
    }
};

pub const TypeTable = struct {
    allocator: std.mem.Allocator,
    terms: std.ArrayList(TypeTerm) = .empty,
    nominal_defs: std.ArrayList(NominalDef) = .empty,
    fields: std.ArrayList(RecordField) = .empty,
    types: std.ArrayList(TypeId) = .empty,
    tags: std.ArrayList(TagVariant) = .empty,

    // Pre-interned primitive TypeIds (populated by `init` and `reset`).
    bool_id: TypeId = @fromBackingInt(@intCast(0)),
    str_id: TypeId = @fromBackingInt(@intCast(0)),
    u8_id: TypeId = @fromBackingInt(@intCast(0)),
    i8_id: TypeId = @fromBackingInt(@intCast(0)),
    u16_id: TypeId = @fromBackingInt(@intCast(0)),
    i16_id: TypeId = @fromBackingInt(@intCast(0)),
    u32_id: TypeId = @fromBackingInt(@intCast(0)),
    i32_id: TypeId = @fromBackingInt(@intCast(0)),
    u64_id: TypeId = @fromBackingInt(@intCast(0)),
    i64_id: TypeId = @fromBackingInt(@intCast(0)),
    u128_id: TypeId = @fromBackingInt(@intCast(0)),
    i128_id: TypeId = @fromBackingInt(@intCast(0)),
    f32_id: TypeId = @fromBackingInt(@intCast(0)),
    f64_id: TypeId = @fromBackingInt(@intCast(0)),
    dec_id: TypeId = @fromBackingInt(@intCast(0)),
    empty_record_id: TypeId = @fromBackingInt(@intCast(0)),

    pub fn init(allocator: std.mem.Allocator) TypeTable {
        return .{ .allocator = allocator };
    }

    pub fn deinit(self: *TypeTable) void {
        self.terms.deinit(self.allocator);
        self.nominal_defs.deinit(self.allocator);
        self.fields.deinit(self.allocator);
        self.types.deinit(self.allocator);
        self.tags.deinit(self.allocator);
    }

    pub fn reset(self: *TypeTable) std.mem.Allocator.Error!void {
        self.terms.clearRetainingCapacity();
        self.nominal_defs.clearRetainingCapacity();
        self.fields.clearRetainingCapacity();
        self.types.clearRetainingCapacity();
        self.tags.clearRetainingCapacity();

        self.bool_id = try self.internRaw(.bool);
        self.str_id = try self.internRaw(.str);
        self.u8_id = try self.internRaw(.u8);
        self.i8_id = try self.internRaw(.i8);
        self.u16_id = try self.internRaw(.u16);
        self.i16_id = try self.internRaw(.i16);
        self.u32_id = try self.internRaw(.u32);
        self.i32_id = try self.internRaw(.i32);
        self.u64_id = try self.internRaw(.u64);
        self.i64_id = try self.internRaw(.i64);
        self.u128_id = try self.internRaw(.u128);
        self.i128_id = try self.internRaw(.i128);
        self.f32_id = try self.internRaw(.f32);
        self.f64_id = try self.internRaw(.f64);
        self.dec_id = try self.internRaw(.dec);
        self.empty_record_id = try self.internRaw(.empty_record);
    }

    pub fn get(self: *const TypeTable, id: TypeId) TypeTerm {
        return self.terms.items[@backingInt(id)];
    }

    pub fn nominalDef(self: *const TypeTable, id: NominalId) NominalDef {
        return self.nominal_defs.items[@backingInt(id)];
    }

    pub fn nominalDefMut(self: *TypeTable, id: NominalId) *NominalDef {
        return &self.nominal_defs.items[@backingInt(id)];
    }

    pub fn fieldsOf(self: *const TypeTable, range: FieldRange) []const RecordField {
        return self.fields.items[range.start .. range.start + range.len];
    }

    pub fn typesOf(self: *const TypeTable, range: TypeRange) []const TypeId {
        return self.types.items[range.start .. range.start + range.len];
    }

    pub fn tagsOf(self: *const TypeTable, range: TagRange) []const TagVariant {
        return self.tags.items[range.start .. range.start + range.len];
    }

    pub fn addNominalDef(self: *TypeTable, def: NominalDef) std.mem.Allocator.Error!NominalId {
        const id: NominalId = @fromBackingInt(@intCast(self.nominal_defs.items.len));
        try self.nominal_defs.append(self.allocator, def);
        return id;
    }

    pub fn appendTypes(self: *TypeTable, items: []const TypeId) std.mem.Allocator.Error!TypeRange {
        const start: u32 = @intCast(self.types.items.len);
        try self.types.appendSlice(self.allocator, items);
        return .{ .start = start, .len = @intCast(items.len) };
    }

    pub fn appendFields(self: *TypeTable, items: []const RecordField) std.mem.Allocator.Error!FieldRange {
        const start: u32 = @intCast(self.fields.items.len);
        try self.fields.appendSlice(self.allocator, items);
        return .{ .start = start, .len = @intCast(items.len) };
    }

    pub fn appendTags(self: *TypeTable, items: []const TagVariant) std.mem.Allocator.Error!TagRange {
        const start: u32 = @intCast(self.tags.items.len);
        try self.tags.appendSlice(self.allocator, items);
        return .{ .start = start, .len = @intCast(items.len) };
    }

    pub fn makeList(self: *TypeTable, elem: TypeId) std.mem.Allocator.Error!TypeId {
        return self.internRaw(.{ .list = elem });
    }

    pub fn makeTry(self: *TypeTable, ok: TypeId, err: TypeId) std.mem.Allocator.Error!TypeId {
        return self.internRaw(.{ .try_type = .{ .ok = ok, .err = err } });
    }

    pub fn makeBox(self: *TypeTable, elem: TypeId) std.mem.Allocator.Error!TypeId {
        return self.internRaw(.{ .box_type = elem });
    }

    pub fn makeDict(self: *TypeTable, key: TypeId, value: TypeId) std.mem.Allocator.Error!TypeId {
        return self.internRaw(.{ .dict = .{ .key = key, .value = value } });
    }

    pub fn makeSet(self: *TypeTable, elem: TypeId) std.mem.Allocator.Error!TypeId {
        return self.internRaw(.{ .set = elem });
    }

    pub fn makeTypeVar(self: *TypeTable, idx: u8) std.mem.Allocator.Error!TypeId {
        std.debug.assert(idx < max_type_vars);
        return self.internRaw(.{ .type_var = idx });
    }

    pub fn makeTuple(self: *TypeTable, elems: []const TypeId) std.mem.Allocator.Error!TypeId {
        std.debug.assert(elems.len >= 2);
        // Check for existing identical tuple before appending storage.
        for (self.terms.items, 0..) |term, i| {
            if (term == .tuple) {
                const existing = self.typesOf(term.tuple);
                if (std.mem.eql(TypeId, existing, elems)) return @fromBackingInt(@intCast(i));
            }
        }
        const range = try self.appendTypes(elems);
        return self.appendTerm(.{ .tuple = range });
    }

    pub fn makeRecord(self: *TypeTable, raw_fields: []const RecordField) std.mem.Allocator.Error!TypeId {
        return self.makeRecordWithOpen(raw_fields, false, null);
    }

    pub fn makeOpenRecord(self: *TypeTable, raw_fields: []const RecordField, rest_var: ?u8) std.mem.Allocator.Error!TypeId {
        return self.makeRecordWithOpen(raw_fields, true, rest_var);
    }

    pub fn makeRecordWithOpen(self: *TypeTable, raw_fields: []const RecordField, open: bool, rest_var: ?u8) std.mem.Allocator.Error!TypeId {
        if (raw_fields.len == 0 and !open) return self.empty_record_id;
        std.debug.assert(raw_fields.len <= max_record_fields);
        var sorted: [max_record_fields]RecordField = undefined;
        @memcpy(sorted[0..raw_fields.len], raw_fields);
        const slice = sorted[0..raw_fields.len];
        sortFields(slice);

        for (self.terms.items, 0..) |term, i| {
            if (term == .record and term.record.open == open and term.record.rest_var == rest_var) {
                if (fieldsEql(self.fieldsOf(term.record.fields), slice)) return @fromBackingInt(@intCast(i));
            }
        }
        const range = try self.appendFields(slice);
        return self.appendTerm(.{ .record = .{ .fields = range, .open = open, .rest_var = rest_var } });
    }

    pub fn makeTagUnion(self: *TypeTable, raw_tags: []const TagVariant, open: bool) std.mem.Allocator.Error!TypeId {
        return self.makeTagUnionWithRest(raw_tags, open, null);
    }

    pub fn makeTagUnionWithRest(self: *TypeTable, raw_tags: []const TagVariant, open: bool, rest_var: ?u8) std.mem.Allocator.Error!TypeId {
        std.debug.assert(raw_tags.len > 0 and raw_tags.len <= max_tag_variants);
        var sorted: [max_tag_variants]TagVariant = undefined;
        @memcpy(sorted[0..raw_tags.len], raw_tags);
        const slice = sorted[0..raw_tags.len];
        sortTags(slice);

        for (self.terms.items, 0..) |term, i| {
            if (term == .tag_union and term.tag_union.open == open and term.tag_union.rest_var == rest_var) {
                if (self.tagsEql(self.tagsOf(term.tag_union.tags), slice)) return @fromBackingInt(@intCast(i));
            }
        }
        const range = try self.appendTags(slice);
        return self.appendTerm(.{ .tag_union = .{ .tags = range, .open = open, .rest_var = rest_var } });
    }

    pub fn makeNominal(self: *TypeTable, def: NominalId, type_args: []const TypeId) std.mem.Allocator.Error!TypeId {
        std.debug.assert(type_args.len == self.nominalDef(def).type_param_count);
        for (self.terms.items, 0..) |term, i| {
            if (term == .nominal and term.nominal.def == def) {
                if (std.mem.eql(TypeId, self.typesOf(term.nominal.type_args), type_args)) return @fromBackingInt(@intCast(i));
            }
        }
        const range = try self.appendTypes(type_args);
        return self.appendTerm(.{ .nominal = .{ .def = def, .type_args = range } });
    }

    pub fn makeFunc(self: *TypeTable, params: []const TypeId, result: TypeId, effectful: bool) std.mem.Allocator.Error!TypeId {
        std.debug.assert(params.len <= max_func_params);
        for (self.terms.items, 0..) |term, i| {
            if (term == .func and term.func.result == result and term.func.effectful == effectful) {
                if (std.mem.eql(TypeId, self.typesOf(term.func.params), params)) return @fromBackingInt(@intCast(i));
            }
        }
        const range = try self.appendTypes(params);
        return self.appendTerm(.{ .func = .{ .params = range, .result = result, .effectful = effectful } });
    }

    /// Structural equality. Because all constructors intern into `terms`,
    /// `a == b` is already exact structural equality.
    pub fn eql(self: *const TypeTable, a: TypeId, b: TypeId) bool {
        _ = self;
        return a == b;
    }

    pub fn isEffectfulFunc(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .func => |f| f.effectful,
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .dict, .set, .record, .tuple, .tag_union, .nominal, .type_var => false,
        };
    }

    pub fn containsEffectfulFunc(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .type_var => false,
            .list => |t| self.containsEffectfulFunc(t),
            .box_type => |t| self.containsEffectfulFunc(t),
            .set => |t| self.containsEffectfulFunc(t),
            .try_type => |tr| self.containsEffectfulFunc(tr.ok) or self.containsEffectfulFunc(tr.err),
            .dict => |d| self.containsEffectfulFunc(d.key) or self.containsEffectfulFunc(d.value),
            .tuple => |r| {
                for (self.typesOf(r)) |t| if (self.containsEffectfulFunc(t)) return true;
                return false;
            },
            .record => |rec| {
                for (self.fieldsOf(rec.fields)) |f| if (self.containsEffectfulFunc(f.typ)) return true;
                return false;
            },
            .tag_union => |tu| {
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| if (self.containsEffectfulFunc(p)) return true;
                }
                return false;
            },
            .nominal => |n| {
                for (self.typesOf(n.type_args)) |a| if (self.containsEffectfulFunc(a)) return true;
                return false;
            },
            .func => |f| {
                if (f.effectful) return true;
                for (self.typesOf(f.params)) |p| if (self.containsEffectfulFunc(p)) return true;
                return self.containsEffectfulFunc(f.result);
            },
        };
    }

    pub fn containsTypeVar(self: *const TypeTable, id: TypeId) bool {
        return self.collectTypeVars(id) != 0;
    }

    /// Bitmask of `type_var` indices appearing anywhere inside `id`.
    pub fn collectTypeVars(self: *const TypeTable, id: TypeId) u8 {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => 0,
            .type_var => |idx| @as(u8, 1) << @intCast(idx),
            .list => |t| self.collectTypeVars(t),
            .box_type => |t| self.collectTypeVars(t),
            .set => |t| self.collectTypeVars(t),
            .try_type => |tr| self.collectTypeVars(tr.ok) | self.collectTypeVars(tr.err),
            .dict => |d| self.collectTypeVars(d.key) | self.collectTypeVars(d.value),
            .tuple => |r| blk: {
                var mask: u8 = 0;
                for (self.typesOf(r)) |t| mask |= self.collectTypeVars(t);
                break :blk mask;
            },
            .record => |rec| blk: {
                var mask: u8 = if (rec.rest_var) |rv| (@as(u8, 1) << @intCast(rv)) else 0;
                for (self.fieldsOf(rec.fields)) |f| mask |= self.collectTypeVars(f.typ);
                break :blk mask;
            },
            .tag_union => |tu| blk: {
                var mask: u8 = if (tu.rest_var) |rv| (@as(u8, 1) << @intCast(rv)) else 0;
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| mask |= self.collectTypeVars(p);
                }
                break :blk mask;
            },
            .nominal => |n| blk: {
                var mask: u8 = 0;
                for (self.typesOf(n.type_args)) |a| mask |= self.collectTypeVars(a);
                break :blk mask;
            },
            .func => |f| blk: {
                var mask: u8 = self.collectTypeVars(f.result);
                for (self.typesOf(f.params)) |p| mask |= self.collectTypeVars(p);
                break :blk mask;
            },
        };
    }

    /// Whether `id` contains an open record or open tag union row anywhere inside.
    pub fn containsOpenRow(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .type_var => false,
            .list => |t| self.containsOpenRow(t),
            .box_type => |t| self.containsOpenRow(t),
            .set => |t| self.containsOpenRow(t),
            .try_type => |tr| self.containsOpenRow(tr.ok) or self.containsOpenRow(tr.err),
            .dict => |d| self.containsOpenRow(d.key) or self.containsOpenRow(d.value),
            .tuple => |r| {
                for (self.typesOf(r)) |t| if (self.containsOpenRow(t)) return true;
                return false;
            },
            .record => |rec| {
                if (rec.open) return true;
                for (self.fieldsOf(rec.fields)) |f| if (self.containsOpenRow(f.typ)) return true;
                return false;
            },
            .tag_union => |tu| {
                if (tu.open) return true;
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| if (self.containsOpenRow(p)) return true;
                }
                return false;
            },
            .nominal => |n| {
                for (self.typesOf(n.type_args)) |a| if (self.containsOpenRow(a)) return true;
                return false;
            },
            .func => |f| {
                for (self.typesOf(f.params)) |p| if (self.containsOpenRow(p)) return true;
                return self.containsOpenRow(f.result);
            },
        };
    }

    /// Whether `id` structurally contains an optional record field anywhere inside.
    pub fn containsOptionalField(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .type_var => false,
            .list => |t| self.containsOptionalField(t),
            .box_type => |t| self.containsOptionalField(t),
            .set => |t| self.containsOptionalField(t),
            .try_type => |tr| self.containsOptionalField(tr.ok) or self.containsOptionalField(tr.err),
            .dict => |d| self.containsOptionalField(d.key) or self.containsOptionalField(d.value),
            .tuple => |r| {
                for (self.typesOf(r)) |t| if (self.containsOptionalField(t)) return true;
                return false;
            },
            .record => |rec| {
                for (self.fieldsOf(rec.fields)) |f| {
                    if (f.optional or self.containsOptionalField(f.typ)) return true;
                }
                return false;
            },
            .tag_union => |tu| {
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| if (self.containsOptionalField(p)) return true;
                }
                return false;
            },
            .nominal => |n| {
                for (self.typesOf(n.type_args)) |a| if (self.containsOptionalField(a)) return true;
                return false;
            },
            .func => |f| {
                for (self.typesOf(f.params)) |p| if (self.containsOptionalField(p)) return true;
                return self.containsOptionalField(f.result);
            },
        };
    }

    /// Whether `caller_module` may construct, destructure, field-access, or
    /// pattern-match `def_id` (always true for `:=`, or inside `def.module`
    /// for `::`).
    pub fn canLiftNominal(self: *const TypeTable, def_id: NominalId, caller_module: ?u8) bool {
        const def = self.nominalDef(def_id);
        return !def.is_opaque or (caller_module != null and caller_module.? == def.module);
    }

    /// Whether `id` contains an opaque `::` nominal whose defining module
    /// differs from `caller_module`.
    pub fn containsOpaqueNominalOutside(self: *const TypeTable, id: TypeId, caller_module: ?u8) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .type_var => false,
            .list => |t| self.containsOpaqueNominalOutside(t, caller_module),
            .box_type => |t| self.containsOpaqueNominalOutside(t, caller_module),
            .set => |t| self.containsOpaqueNominalOutside(t, caller_module),
            .try_type => |tr| self.containsOpaqueNominalOutside(tr.ok, caller_module) or
                self.containsOpaqueNominalOutside(tr.err, caller_module),
            .dict => |d| self.containsOpaqueNominalOutside(d.key, caller_module) or
                self.containsOpaqueNominalOutside(d.value, caller_module),
            .tuple => |r| {
                for (self.typesOf(r)) |t| if (self.containsOpaqueNominalOutside(t, caller_module)) return true;
                return false;
            },
            .record => |rec| {
                for (self.fieldsOf(rec.fields)) |f| if (self.containsOpaqueNominalOutside(f.typ, caller_module)) return true;
                return false;
            },
            .tag_union => |tu| {
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| if (self.containsOpaqueNominalOutside(p, caller_module)) return true;
                }
                return false;
            },
            .nominal => |n| {
                if (!self.canLiftNominal(n.def, caller_module)) return true;
                for (self.typesOf(n.type_args)) |a| if (self.containsOpaqueNominalOutside(a, caller_module)) return true;
                return false;
            },
            .func => |f| {
                for (self.typesOf(f.params)) |p| if (self.containsOpaqueNominalOutside(p, caller_module)) return true;
                return self.containsOpaqueNominalOutside(f.result, caller_module);
            },
        };
    }

    /// Whether a value of `id` can be destructured unconditionally in a pattern
    /// (parameter pattern, let destructure, single-arm match) from `caller_module`.
    pub fn isDestructurable(self: *const TypeTable, id: TypeId, caller_module: ?u8) bool {
        return switch (self.get(id)) {
            .empty_record => true,
            .tuple => true,
            .record => |rec| blk: {
                if (rec.open) break :blk false;
                const flds = self.fieldsOf(rec.fields);
                if (flds.len == 0) break :blk false;
                for (flds) |f| {
                    if (f.optional) break :blk false;
                }
                break :blk true;
            },
            .nominal => |n| blk: {
                if (!self.canLiftNominal(n.def, caller_module)) break :blk false;
                break :blk switch (self.nominalDef(n.def).kind) {
                    .record => true,
                    .tag_union => |tr| tr.len == 1,
                };
            },
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .list, .try_type, .box_type, .dict, .set, .tag_union, .func, .type_var => false,
        };
    }

    /// Whether `id` supports `==` and `!=` without extra `where` clauses.
    pub fn isEq(self: *const TypeTable, id: TypeId) bool {
        return self.isEqInner(id, 12);
    }

    fn isEqInner(self: *const TypeTable, id: TypeId, depth: u8) bool {
        if (depth == 0) return false;
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec, .empty_record => true,
            .f32, .f64, .box_type, .func, .type_var => false,
            .list => |elem| self.isEqInner(elem, depth - 1),
            .try_type => |tr| self.isEqInner(tr.ok, depth - 1) and self.isEqInner(tr.err, depth - 1),
            .dict => |d| self.isHashableEqInner(d.key, depth - 1) and self.isEqInner(d.value, depth - 1),
            .set => |elem| self.isHashableEqInner(elem, depth - 1),
            .tuple => |r| blk: {
                for (self.typesOf(r)) |t| if (!self.isEqInner(t, depth - 1)) break :blk false;
                break :blk true;
            },
            .record => |rec| blk: {
                if (rec.open) break :blk false;
                for (self.fieldsOf(rec.fields)) |f| {
                    if (f.optional) break :blk false;
                    if (!self.isEqInner(f.typ, depth - 1)) break :blk false;
                }
                break :blk true;
            },
            .tag_union => |tu| blk: {
                if (tu.open) break :blk false;
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| {
                        if (!self.isEqInner(p, depth - 1)) break :blk false;
                    }
                }
                break :blk true;
            },
            .nominal => |n| blk: {
                const def = self.nominalDef(n.def);
                if (!def.has_is_eq) break :blk false;
                for (self.typesOf(n.type_args)) |a| {
                    if (!self.isEqInner(a, depth - 1)) break :blk false;
                }
                break :blk true;
            },
        };
    }

    /// Whether `id` satisfies `is_eq` and `to_hash` (required by `Dict` keys
    /// and `Set` elements).
    pub fn isHashableEq(self: *const TypeTable, id: TypeId) bool {
        return self.isHashableEqInner(id, 12);
    }

    fn isHashableEqInner(self: *const TypeTable, id: TypeId, depth: u8) bool {
        if (depth == 0) return false;
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec, .empty_record => true,
            .f32, .f64, .box_type, .func, .type_var => false,
            .list => |elem| self.isHashableEqInner(elem, depth - 1),
            .try_type => |tr| self.isHashableEqInner(tr.ok, depth - 1) and self.isHashableEqInner(tr.err, depth - 1),
            .dict => |d| self.isHashableEqInner(d.key, depth - 1) and self.isHashableEqInner(d.value, depth - 1),
            .set => |elem| self.isHashableEqInner(elem, depth - 1),
            .tuple => |r| blk: {
                for (self.typesOf(r)) |t| if (!self.isHashableEqInner(t, depth - 1)) break :blk false;
                break :blk true;
            },
            .record => |rec| blk: {
                if (rec.open) break :blk false;
                for (self.fieldsOf(rec.fields)) |f| {
                    if (f.optional) break :blk false;
                    if (!self.isHashableEqInner(f.typ, depth - 1)) break :blk false;
                }
                break :blk true;
            },
            .tag_union => |tu| blk: {
                if (tu.open) break :blk false;
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| {
                        if (!self.isHashableEqInner(p, depth - 1)) break :blk false;
                    }
                }
                break :blk true;
            },
            .nominal => |n| blk: {
                const def = self.nominalDef(n.def);
                if (!def.has_is_eq or !def.has_to_hash) break :blk false;
                for (self.typesOf(n.type_args)) |a| {
                    if (!self.isHashableEqInner(a, depth - 1)) break :blk false;
                }
                break :blk true;
            },
        };
    }

    /// Whether `id` has a public `to_str : T -> Str` method.
    pub fn hasToStr(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => true,
            .bool, .empty_record, .list, .try_type, .box_type, .dict, .set, .record, .tuple, .tag_union, .nominal, .func, .type_var => false,
        };
    }

    /// Whether `id` has a public `to_inspect : T -> Str` method (usable with
    /// `where [a.to_inspect : a -> Str]`).
    pub fn hasToInspect(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .dict, .set => true,
            .nominal => |n| self.nominalDef(n.def).has_to_inspect,
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .record, .tuple, .tag_union, .func, .type_var => false,
        };
    }

    /// Whether `id` can serve as a string-rendered `Dict` key for `Json`.
    pub fn isJsonDictKey(self: *const TypeTable, id: TypeId) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec => true,
            .tag_union => |tu| blk: {
                if (tu.open) break :blk false;
                for (self.tagsOf(tu.tags)) |tag| {
                    if (tag.payloads.len > 0) break :blk false;
                }
                break :blk true;
            },
            .f32, .f64, .empty_record, .list, .try_type, .box_type, .dict, .set, .record, .tuple, .nominal, .func, .type_var => false,
        };
    }

    /// Whether `id` supports `Json.to_str` (`Encodable([])`, i.e. infallible).
    pub fn isJsonEncodable(self: *const TypeTable, id: TypeId) bool {
        return self.isJsonCodecInner(id, true, 12);
    }

    /// Whether `id` supports `Json.parse` (`Parseable([InvalidJson(Str)])`).
    pub fn isJsonParseable(self: *const TypeTable, id: TypeId) bool {
        return self.isJsonCodecInner(id, false, 12);
    }

    fn isJsonCodecInner(self: *const TypeTable, id: TypeId, is_encode: bool, depth: u8) bool {
        if (depth == 0) return false;
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .dec, .empty_record => true,
            .f32, .f64, .func, .type_var => false,
            .list => |e| self.isJsonCodecInner(e, is_encode, depth - 1),
            .box_type => |e| self.isJsonCodecInner(e, is_encode, depth - 1),
            .set => |e| self.isHashableEq(e) and self.isJsonCodecInner(e, is_encode, depth - 1),
            .try_type => |tr| self.isJsonCodecInner(tr.ok, is_encode, depth - 1) and self.isJsonCodecInner(tr.err, is_encode, depth - 1),
            .dict => |d| self.isJsonDictKey(d.key) and self.isHashableEq(d.key) and self.isJsonCodecInner(d.value, is_encode, depth - 1),
            .tuple => |r| blk: {
                for (self.typesOf(r)) |t| if (!self.isJsonCodecInner(t, is_encode, depth - 1)) break :blk false;
                break :blk true;
            },
            .record => |rec| blk: {
                if (rec.open) break :blk false;
                for (self.fieldsOf(rec.fields)) |f| {
                    if (f.optional) break :blk false;
                    if (!self.isJsonCodecInner(f.typ, is_encode, depth - 1)) break :blk false;
                }
                break :blk true;
            },
            .tag_union => |tu| blk: {
                if (tu.open) break :blk false;
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| {
                        if (!self.isJsonCodecInner(p, is_encode, depth - 1)) break :blk false;
                    }
                }
                break :blk true;
            },
            .nominal => |n| blk: {
                const def = self.nominalDef(n.def);
                const has_flag = if (is_encode) def.has_encoder else def.has_parser;
                if (!has_flag) break :blk false;
                for (self.typesOf(n.type_args)) |a| {
                    if (!self.isJsonCodecInner(a, is_encode, depth - 1)) break :blk false;
                }
                break :blk true;
            },
        };
    }

    /// Check whether a nominal body component type supports derived `is_eq` /
    /// `to_hash` / `encoder_for` / `parser_for` (treating `type_var` as allowed).
    pub fn componentSupportsDerivedEq(self: *const TypeTable, id: TypeId) bool {
        if (self.get(id) == .type_var) return true;
        return self.isEq(id);
    }

    pub fn componentSupportsDerivedHash(self: *const TypeTable, id: TypeId) bool {
        if (self.get(id) == .type_var) return true;
        return self.isHashableEq(id);
    }

    pub fn componentSupportsDerivedJson(self: *const TypeTable, id: TypeId) bool {
        if (self.get(id) == .type_var) return true;
        return self.isJsonEncodable(id) and self.isJsonParseable(id);
    }

    /// Whether every nominal type referenced inside `id` belongs to `module`
    /// or to a module imported in `imports_mask`.
    pub fn isAccessibleFrom(self: *const TypeTable, id: TypeId, module: u8, imports_mask: u8) bool {
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .type_var => true,
            .list => |t| self.isAccessibleFrom(t, module, imports_mask),
            .box_type => |t| self.isAccessibleFrom(t, module, imports_mask),
            .set => |t| self.isAccessibleFrom(t, module, imports_mask),
            .try_type => |tr| self.isAccessibleFrom(tr.ok, module, imports_mask) and self.isAccessibleFrom(tr.err, module, imports_mask),
            .dict => |d| self.isAccessibleFrom(d.key, module, imports_mask) and self.isAccessibleFrom(d.value, module, imports_mask),
            .tuple => |r| {
                for (self.typesOf(r)) |t| if (!self.isAccessibleFrom(t, module, imports_mask)) return false;
                return true;
            },
            .record => |rec| {
                for (self.fieldsOf(rec.fields)) |f| if (!self.isAccessibleFrom(f.typ, module, imports_mask)) return false;
                return true;
            },
            .tag_union => |tu| {
                for (self.tagsOf(tu.tags)) |tag| {
                    for (self.typesOf(tag.payloads)) |p| if (!self.isAccessibleFrom(p, module, imports_mask)) return false;
                }
                return true;
            },
            .nominal => |n| {
                const def = self.nominalDef(n.def);
                if (def.module != module) {
                    const bit: u8 = @as(u8, 1) << @intCast(def.module);
                    if ((imports_mask & bit) == 0) return false;
                }
                for (self.typesOf(n.type_args)) |a| if (!self.isAccessibleFrom(a, module, imports_mask)) return false;
                return true;
            },
            .func => |f| {
                if (!self.isAccessibleFrom(f.result, module, imports_mask)) return false;
                for (self.typesOf(f.params)) |p| if (!self.isAccessibleFrom(p, module, imports_mask)) return false;
                return true;
            },
        };
    }

    /// Whether a zero-fuel expression of type `id` can always be constructed
    /// given `ctx` (critical when `id` contains `type_var`s inside a generic
    /// method body).
    pub fn isInhabited(self: *const TypeTable, id: TypeId, ctx: ExprContext) bool {
        return self.isInhabitedInner(id, .{}, ctx, 16);
    }

    fn isInhabitedInner(self: *const TypeTable, id: TypeId, subst: Substitution, ctx: ExprContext, depth: u8) bool {
        if (depth == 0) return false;
        if (subst.isEmpty() and ctx.hasType(id)) return true;
        return switch (self.get(id)) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => true,
            .list, .dict, .set => true,
            .type_var => |idx| blk: {
                if (subst.bindings[idx]) |bound| {
                    break :blk self.isInhabitedInner(bound, .{}, ctx, depth - 1);
                }
                break :blk ctx.hasType(id);
            },
            .box_type => |elem| self.isInhabitedInner(elem, subst, ctx, depth - 1),
            .try_type => |tr| self.isInhabitedInner(tr.ok, subst, ctx, depth - 1) or self.isInhabitedInner(tr.err, subst, ctx, depth - 1),
            .tuple => |r| blk: {
                for (self.typesOf(r)) |t| {
                    if (!self.isInhabitedInner(t, subst, ctx, depth - 1)) break :blk false;
                }
                break :blk true;
            },
            .record => |rec| blk: {
                for (self.fieldsOf(rec.fields)) |f| {
                    if (f.optional) continue;
                    if (!self.isInhabitedInner(f.typ, subst, ctx, depth - 1)) break :blk false;
                }
                break :blk true;
            },
            .tag_union => |tu| blk: {
                for (self.tagsOf(tu.tags)) |tag| {
                    var ok = true;
                    for (self.typesOf(tag.payloads)) |p| {
                        if (!self.isInhabitedInner(p, subst, ctx, depth - 1)) {
                            ok = false;
                            break;
                        }
                    }
                    if (ok) break :blk true;
                }
                break :blk false;
            },
            .nominal => |n| blk: {
                const def = self.nominalDef(n.def);
                const args = self.typesOf(n.type_args);
                var nom_subst: Substitution = .{};
                for (args, 0..) |arg, i| {
                    if (i < max_type_vars) {
                        // Resolve arg through outer `subst` if it's a type_var.
                        nom_subst.bindings[i] = if (self.get(arg) == .type_var)
                            subst.bindings[self.get(arg).type_var] orelse arg
                        else
                            arg;
                    }
                }
                switch (def.kind) {
                    .record => |fr| {
                        for (self.fieldsOf(fr)) |f| {
                            if (f.optional) continue;
                            if (!self.isInhabitedInner(f.typ, nom_subst, ctx, depth - 1)) break :blk false;
                        }
                        break :blk true;
                    },
                    .tag_union => |tr| {
                        for (self.tagsOf(tr)) |tag| {
                            var ok = true;
                            for (self.typesOf(tag.payloads)) |p| {
                                if (!self.isInhabitedInner(p, nom_subst, ctx, depth - 1)) {
                                    ok = false;
                                    break;
                                }
                            }
                            if (ok) break :blk true;
                        }
                        break :blk false;
                    },
                }
            },
            .func => |f| blk: {
                var body_ctx = ctx;
                for (self.typesOf(f.params)) |p| {
                    // Only simple direct type_var params need binding for inhabitation check.
                    const resolved_p = if (self.get(p) == .type_var)
                        subst.bindings[self.get(p).type_var] orelse p
                    else
                        p;
                    body_ctx = body_ctx.extend(.{ .kind = .value, .id = 0 }, resolved_p);
                }
                break :blk self.isInhabitedInner(f.result, subst, body_ctx, depth - 1);
            },
        };
    }

    /// First-order pattern matching: match `pattern` (whose `type_var`s are
    /// unified) against `target` (treated as ground/rigid). Updates `subst` on
    /// success; caller should pass a fresh or copy `Substitution` when probing.
    pub fn matchPattern(self: *const TypeTable, pattern: TypeId, target: TypeId, subst: *Substitution) bool {
        const pterm = self.get(pattern);
        if (pterm == .type_var) {
            const idx = pterm.type_var;
            if (subst.bindings[idx]) |existing| {
                return existing == target;
            }
            subst.bindings[idx] = target;
            return true;
        }
        const tterm = self.get(target);
        if (std.meta.activeTag(pterm) != std.meta.activeTag(tterm)) return false;

        return switch (pterm) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => true,
            .type_var => unreachable,
            .list => |pe| self.matchPattern(pe, tterm.list, subst),
            .box_type => |pe| self.matchPattern(pe, tterm.box_type, subst),
            .set => |pe| self.matchPattern(pe, tterm.set, subst),
            .try_type => |pt| self.matchPattern(pt.ok, tterm.try_type.ok, subst) and
                self.matchPattern(pt.err, tterm.try_type.err, subst),
            .dict => |pd| self.matchPattern(pd.key, tterm.dict.key, subst) and
                self.matchPattern(pd.value, tterm.dict.value, subst),
            .tuple => |pr| blk: {
                const pe = self.typesOf(pr);
                const te = self.typesOf(tterm.tuple);
                if (pe.len != te.len) break :blk false;
                for (pe, te) |a, b| {
                    if (!self.matchPattern(a, b, subst)) break :blk false;
                }
                break :blk true;
            },
            .record => |pr| blk: {
                if (pr.open != tterm.record.open or pr.rest_var != tterm.record.rest_var) break :blk false;
                const pf = self.fieldsOf(pr.fields);
                const tf = self.fieldsOf(tterm.record.fields);
                if (pf.len != tf.len) break :blk false;
                for (pf, tf) |a, b| {
                    if (a.name.id != b.name.id or a.name.kind != b.name.kind or a.optional != b.optional) break :blk false;
                    if (!self.matchPattern(a.typ, b.typ, subst)) break :blk false;
                }
                break :blk true;
            },
            .tag_union => |ptu| blk: {
                if (ptu.open != tterm.tag_union.open or ptu.rest_var != tterm.tag_union.rest_var) break :blk false;
                const pt = self.tagsOf(ptu.tags);
                const tt = self.tagsOf(tterm.tag_union.tags);
                if (pt.len != tt.len) break :blk false;
                for (pt, tt) |a, b| {
                    if (a.name.id != b.name.id or a.name.kind != b.name.kind) break :blk false;
                    const ap = self.typesOf(a.payloads);
                    const bp = self.typesOf(b.payloads);
                    if (ap.len != bp.len) break :blk false;
                    for (ap, bp) |x, y| {
                        if (!self.matchPattern(x, y, subst)) break :blk false;
                    }
                }
                break :blk true;
            },
            .nominal => |p_nom| blk: {
                if (p_nom.def != tterm.nominal.def) break :blk false;
                const pa = self.typesOf(p_nom.type_args);
                const ta = self.typesOf(tterm.nominal.type_args);
                if (pa.len != ta.len) break :blk false;
                for (pa, ta) |x, y| {
                    if (!self.matchPattern(x, y, subst)) break :blk false;
                }
                break :blk true;
            },
            .func => |pf| blk: {
                if (pf.effectful != tterm.func.effectful) break :blk false;
                const pp = self.typesOf(pf.params);
                const tp = self.typesOf(tterm.func.params);
                if (pp.len != tp.len) break :blk false;
                for (pp, tp) |x, y| {
                    if (!self.matchPattern(x, y, subst)) break :blk false;
                }
                break :blk self.matchPattern(pf.result, tterm.func.result, subst);
            },
        };
    }

    /// Apply `subst` to every `type_var` inside `id`, returning an interned `TypeId`.
    pub fn substitute(self: *TypeTable, id: TypeId, subst: Substitution) std.mem.Allocator.Error!TypeId {
        if (!self.containsTypeVar(id)) return id;
        const term = self.get(id);
        return switch (term) {
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => id,
            .type_var => |idx| subst.bindings[idx] orelse id,
            .list => |e| self.makeList(try self.substitute(e, subst)),
            .box_type => |e| self.makeBox(try self.substitute(e, subst)),
            .set => |e| self.makeSet(try self.substitute(e, subst)),
            .try_type => |tr| self.makeTry(try self.substitute(tr.ok, subst), try self.substitute(tr.err, subst)),
            .dict => |d| self.makeDict(try self.substitute(d.key, subst), try self.substitute(d.value, subst)),
            .tuple => |r| blk: {
                var buf: [max_tuple_elems]TypeId = undefined;
                const len = r.len;
                for (0..len) |i| {
                    const elem = self.types.items[r.start + i];
                    buf[i] = try self.substitute(elem, subst);
                }
                break :blk self.makeTuple(buf[0..len]);
            },
            .record => |rec| blk: {
                var buf: [max_record_fields]RecordField = undefined;
                const len = rec.fields.len;
                for (0..len) |i| {
                    const f = self.fields.items[rec.fields.start + i];
                    buf[i] = .{ .name = f.name, .typ = try self.substitute(f.typ, subst), .optional = f.optional };
                }
                const next_rest: ?u8 = if (rec.rest_var) |rv| (if (subst.bindings[rv] != null) null else rv) else null;
                break :blk self.makeRecordWithOpen(buf[0..len], rec.open, next_rest);
            },
            .tag_union => |tu| blk: {
                var tbuf: [max_tag_variants]TagVariant = undefined;
                const len = tu.tags.len;
                for (0..len) |i| {
                    const tag = self.tags.items[tu.tags.start + i];
                    var pbuf: [max_tag_payloads]TypeId = undefined;
                    const plen = tag.payloads.len;
                    for (0..plen) |pi| {
                        const p = self.types.items[tag.payloads.start + pi];
                        pbuf[pi] = try self.substitute(p, subst);
                    }
                    const prange = try self.appendTypes(pbuf[0..plen]);
                    tbuf[i] = .{ .name = tag.name, .payloads = prange };
                }
                const next_rest: ?u8 = if (tu.rest_var) |rv| (if (subst.bindings[rv] != null) null else rv) else null;
                break :blk self.makeTagUnionWithRest(tbuf[0..len], tu.open, next_rest);
            },
            .nominal => |n| blk: {
                var abuf: [max_type_vars]TypeId = undefined;
                const len = n.type_args.len;
                for (0..len) |i| {
                    const a = self.types.items[n.type_args.start + i];
                    abuf[i] = try self.substitute(a, subst);
                }
                break :blk self.makeNominal(n.def, abuf[0..len]);
            },
            .func => |f| blk: {
                var pbuf: [max_func_params]TypeId = undefined;
                const len = f.params.len;
                for (0..len) |i| {
                    const p = self.types.items[f.params.start + i];
                    pbuf[i] = try self.substitute(p, subst);
                }
                const res = try self.substitute(f.result, subst);
                break :blk self.makeFunc(pbuf[0..len], res, f.effectful);
            },
        };
    }

    /// Format a type variable index (`0..3`) using the symbol generator's
    /// `.type_var` prefix (`a0`, `a1`, ...).
    pub fn writeTypeVarTo(output: *std.ArrayList(u8), allocator: std.mem.Allocator, idx: u8) std.mem.Allocator.Error!void {
        try Symbols.writeSymbolTo(output, allocator, .{ .kind = .type_var, .id = idx });
    }

    /// Format a nominal's qualified name without type arguments (`T0` for a
    /// module root nominal, `T0.T5` for a nested nominal).
    pub fn writeNominalNameTo(self: *const TypeTable, output: *std.ArrayList(u8), allocator: std.mem.Allocator, def_id: NominalId) std.mem.Allocator.Error!void {
        const def = self.nominalDef(def_id);
        if (def.is_root) {
            try Symbols.writeSymbolTo(output, allocator, def.name);
        } else {
            try Symbols.writeSymbolTo(output, allocator, def.owner_root);
            try output.appendSlice(allocator, ".");
            try Symbols.writeSymbolTo(output, allocator, def.name);
        }
    }

    /// Format a `TypeId` as Roc type syntax.
    pub fn writeTypeTo(self: *const TypeTable, output: *std.ArrayList(u8), allocator: std.mem.Allocator, id: TypeId) std.mem.Allocator.Error!void {
        try self.writeTypeInner(output, allocator, id, false);
    }

    pub fn writeTypeInner(self: *const TypeTable, output: *std.ArrayList(u8), allocator: std.mem.Allocator, id: TypeId, parens_for_func: bool) std.mem.Allocator.Error!void {
        switch (self.get(id)) {
            .bool => try output.appendSlice(allocator, "Bool"),
            .str => try output.appendSlice(allocator, "Str"),
            .u8 => try output.appendSlice(allocator, "U8"),
            .i8 => try output.appendSlice(allocator, "I8"),
            .u16 => try output.appendSlice(allocator, "U16"),
            .i16 => try output.appendSlice(allocator, "I16"),
            .u32 => try output.appendSlice(allocator, "U32"),
            .i32 => try output.appendSlice(allocator, "I32"),
            .u64 => try output.appendSlice(allocator, "U64"),
            .i64 => try output.appendSlice(allocator, "I64"),
            .u128 => try output.appendSlice(allocator, "U128"),
            .i128 => try output.appendSlice(allocator, "I128"),
            .f32 => try output.appendSlice(allocator, "F32"),
            .f64 => try output.appendSlice(allocator, "F64"),
            .dec => try output.appendSlice(allocator, "Dec"),
            .empty_record => try output.appendSlice(allocator, "{}"),
            .list => |elem| {
                try output.appendSlice(allocator, "List(");
                try self.writeTypeInner(output, allocator, elem, true);
                try output.appendSlice(allocator, ")");
            },
            .box_type => |elem| {
                try output.appendSlice(allocator, "Box(");
                try self.writeTypeInner(output, allocator, elem, true);
                try output.appendSlice(allocator, ")");
            },
            .set => |elem| {
                try output.appendSlice(allocator, "Set(");
                try self.writeTypeInner(output, allocator, elem, true);
                try output.appendSlice(allocator, ")");
            },
            .try_type => |tr| {
                try output.appendSlice(allocator, "Try(");
                try self.writeTypeInner(output, allocator, tr.ok, true);
                try output.appendSlice(allocator, ", ");
                try self.writeTypeInner(output, allocator, tr.err, true);
                try output.appendSlice(allocator, ")");
            },
            .dict => |d| {
                try output.appendSlice(allocator, "Dict(");
                try self.writeTypeInner(output, allocator, d.key, true);
                try output.appendSlice(allocator, ", ");
                try self.writeTypeInner(output, allocator, d.value, true);
                try output.appendSlice(allocator, ")");
            },
            .record => |rec| {
                const flds = self.fieldsOf(rec.fields);
                if (flds.len == 0 and !rec.open) {
                    try output.appendSlice(allocator, "{}");
                    return;
                }
                try output.appendSlice(allocator, "{ ");
                for (flds, 0..) |field, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try Symbols.writeSymbolTo(output, allocator, field.name);
                    try output.appendSlice(allocator, if (field.optional) " ?: " else " : ");
                    try self.writeTypeInner(output, allocator, field.typ, true);
                }
                if (rec.open) {
                    if (flds.len > 0) try output.appendSlice(allocator, ", ");
                    try output.appendSlice(allocator, "..");
                    if (rec.rest_var) |rv| {
                        try writeTypeVarTo(output, allocator, rv);
                    }
                }
                try output.appendSlice(allocator, " }");
            },
            .tuple => |range| {
                const elems = self.typesOf(range);
                try output.appendSlice(allocator, "(");
                for (elems, 0..) |elem, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try self.writeTypeInner(output, allocator, elem, true);
                }
                try output.appendSlice(allocator, ")");
            },
            .tag_union => |tu| {
                const variants = self.tagsOf(tu.tags);
                try output.appendSlice(allocator, "[");
                for (variants, 0..) |tag, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try Symbols.writeSymbolTo(output, allocator, tag.name);
                    const payloads = self.typesOf(tag.payloads);
                    if (payloads.len > 0) {
                        try output.appendSlice(allocator, "(");
                        for (payloads, 0..) |p, pi| {
                            if (pi > 0) try output.appendSlice(allocator, ", ");
                            try self.writeTypeInner(output, allocator, p, true);
                        }
                        try output.appendSlice(allocator, ")");
                    }
                }
                if (tu.open) {
                    try output.appendSlice(allocator, ", ..");
                    if (tu.rest_var) |rv| {
                        try writeTypeVarTo(output, allocator, rv);
                    }
                }
                try output.appendSlice(allocator, "]");
            },
            .nominal => |n| {
                try self.writeNominalNameTo(output, allocator, n.def);
                const args = self.typesOf(n.type_args);
                if (args.len > 0) {
                    try output.appendSlice(allocator, "(");
                    for (args, 0..) |a, i| {
                        if (i > 0) try output.appendSlice(allocator, ", ");
                        try self.writeTypeInner(output, allocator, a, true);
                    }
                    try output.appendSlice(allocator, ")");
                }
            },
            .func => |f| {
                if (parens_for_func) try output.appendSlice(allocator, "(");
                const params = self.typesOf(f.params);
                if (params.len == 0) {
                    try output.appendSlice(allocator, "()");
                } else {
                    for (params, 0..) |p, i| {
                        if (i > 0) try output.appendSlice(allocator, ", ");
                        try self.writeTypeInner(output, allocator, p, true);
                    }
                }
                try output.appendSlice(allocator, if (f.effectful) " => " else " -> ");
                try self.writeTypeInner(output, allocator, f.result, true);
                if (parens_for_func) try output.appendSlice(allocator, ")");
            },
            .type_var => |idx| try writeTypeVarTo(output, allocator, idx),
        }
    }

    /// Format a `NominalDef` body (`[A0, A1(U64)]` or `{ r0 : Bool, r1 ?: U64 }`).
    pub fn writeNominalBodyTo(self: *const TypeTable, output: *std.ArrayList(u8), allocator: std.mem.Allocator, def: NominalDef) std.mem.Allocator.Error!void {
        switch (def.kind) {
            .tag_union => |tr| {
                const variants = self.tagsOf(tr);
                try output.appendSlice(allocator, "[");
                for (variants, 0..) |tag, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try Symbols.writeSymbolTo(output, allocator, tag.name);
                    const payloads = self.typesOf(tag.payloads);
                    if (payloads.len > 0) {
                        try output.appendSlice(allocator, "(");
                        for (payloads, 0..) |p, pi| {
                            if (pi > 0) try output.appendSlice(allocator, ", ");
                            try self.writeTypeInner(output, allocator, p, true);
                        }
                        try output.appendSlice(allocator, ")");
                    }
                }
                try output.appendSlice(allocator, "]");
            },
            .record => |fr| {
                const flds = self.fieldsOf(fr);
                try output.appendSlice(allocator, "{ ");
                for (flds, 0..) |field, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try Symbols.writeSymbolTo(output, allocator, field.name);
                    try output.appendSlice(allocator, if (field.optional) " ?: " else " : ");
                    try self.writeTypeInner(output, allocator, field.typ, true);
                }
                try output.appendSlice(allocator, " }");
            },
        }
    }

    fn internRaw(self: *TypeTable, term: TypeTerm) std.mem.Allocator.Error!TypeId {
        for (self.terms.items, 0..) |existing, i| {
            if (std.meta.eql(existing, term)) return @fromBackingInt(@intCast(i));
        }
        return self.appendTerm(term);
    }

    fn appendTerm(self: *TypeTable, term: TypeTerm) std.mem.Allocator.Error!TypeId {
        const id: TypeId = @fromBackingInt(@intCast(self.terms.items.len));
        try self.terms.append(self.allocator, term);
        return id;
    }

    fn tagsEql(self: *const TypeTable, a: []const TagVariant, b: []const TagVariant) bool {
        if (a.len != b.len) return false;
        for (a, b) |x, y| {
            if (x.name.id != y.name.id or x.name.kind != y.name.kind) return false;
            if (!std.mem.eql(TypeId, self.typesOf(x.payloads), self.typesOf(y.payloads))) return false;
        }
        return true;
    }
};

fn sortFields(slice: []RecordField) void {
    var i: usize = 1;
    while (i < slice.len) : (i += 1) {
        const key = slice[i];
        var j = i;
        while (j > 0 and slice[j - 1].name.id > key.name.id) : (j -= 1) {
            slice[j] = slice[j - 1];
        }
        slice[j] = key;
    }
}

fn sortTags(slice: []TagVariant) void {
    var i: usize = 1;
    while (i < slice.len) : (i += 1) {
        const key = slice[i];
        var j = i;
        while (j > 0 and slice[j - 1].name.id > key.name.id) : (j -= 1) {
            slice[j] = slice[j - 1];
        }
        slice[j] = key;
    }
}

fn fieldsEql(a: []const RecordField, b: []const RecordField) bool {
    if (a.len != b.len) return false;
    for (a, b) |x, y| {
        if (x.name.id != y.name.id or x.name.kind != y.name.kind or x.typ != y.typ or x.optional != y.optional) return false;
    }
    return true;
}

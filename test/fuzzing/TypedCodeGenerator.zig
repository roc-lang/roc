//! Typed Roc type-module generator for fuzzers.
//!
//! Public facade orchestrating `typed_gen/` modules:
//! - `typed_gen/Symbols.zig`: fresh userspace symbol generation (never hardcoded)
//! - `typed_gen/Types.zig`: composable `TypeTerm` table, unification & formatting
//! - `typed_gen/Builtins.zig`: comptime-parsed `Builtin.roc` call inventory
//! - `typed_gen/Literals.zig`: fuel-free introduction forms for every `TypeTerm`
//! - `typed_gen/Patterns.zig`: destructuring & tag pattern writers
//! - `typed_gen/Errors.zig`: deliberate type-error injection hooks
//!
//! Each module header/type section and each declaration draws from its own
//! `FuzzReader` window and deterministic `SymbolGen` ID range, so a byte
//! mutation inside one declaration's body leaves subsequent declarations
//! byte-for-byte unchanged.

const std = @import("std");
const FuzzReader = @import("FuzzReader.zig");

pub const Symbols = @import("typed_gen/Symbols.zig");
pub const Types = @import("typed_gen/Types.zig");
pub const Builtins = @import("typed_gen/Builtins.zig");
pub const Literals = @import("typed_gen/Literals.zig");
pub const Patterns = @import("typed_gen/Patterns.zig");
pub const Statements = @import("typed_gen/Statements.zig");
pub const Errors = @import("typed_gen/Errors.zig");

pub const SymbolKind = Symbols.SymbolKind;
pub const Symbol = Symbols.Symbol;
pub const SymbolGen = Symbols.SymbolGen;
pub const symbolPrefix = Symbols.symbolPrefix;
pub const writeSymbolTo = Symbols.writeSymbolTo;

pub const TypeId = Types.TypeId;
pub const NominalId = Types.NominalId;
pub const TypeTable = Types.TypeTable;
pub const TypeTerm = Types.TypeTerm;
pub const ExprContext = Types.ExprContext;
pub const Substitution = Types.Substitution;
pub const RecordField = Types.RecordField;
pub const TagVariant = Types.TagVariant;

pub const TypeError = Errors.TypeError;
pub const TypeErrorSite = Errors.TypeErrorSite;

const Self = @This();

pub const max_modules: usize = 3;
pub const max_methods: usize = 128;
pub const max_method_arity: usize = 3;
const max_top_level_values: u8 = 2;
const max_pool_types: usize = 40;
const max_nested_nominals: usize = 6;
const max_shared_fields: usize = 6;
const max_shared_tags: usize = 6;

// Fixed per-section FuzzReader window sizes for input locality.
const type_section_window_bytes: usize = 36;
const top_value_window_bytes: usize = 16;
const expect_window_bytes: usize = 10;
const method_sig_window_bytes: usize = 10;
const method_body_window_bytes: usize = 28;
const inferred_row_window_bytes: usize = 16;

// Deterministic ID layout so symbol allocation inside one declaration never
// shifts symbol IDs of any subsequent declaration or module.
const module_id_stride: u32 = 100_000;
const pre_val_id_offset: u32 = 1_000;
const pre_mutual_top_val_id_offset: u32 = 4_000;
const post_val_id_offset: u32 = 5_000;
const expect_id_offset: u32 = 8_000;
const mutual_top_val_id_offset: u32 = 9_000;
const top_val_id_stride: u32 = 1_000;
const method_id_offset: u32 = 10_000;
const method_id_stride: u32 = 2_000;
const mutual_method_id_offset: u32 = 70_000;
const ctor_id_offset: u32 = 80_000;
const inferred_row_method_id_offset: u32 = 90_000;
const inferred_row_uses_id_offset: u32 = 95_000;
const wrapper_id_base: u32 = 500_000;

pub const WhereKind = enum {
    none,
    is_eq,
    hash_eq,
    to_str,
    to_inspect,
};

pub const Method = struct {
    symbol: Symbol,
    module: u8,
    effectful: bool,
    generic_var_count: u8,
    where_kind: WhereKind = .none,
    is_recursive: bool = false,
    has_open_row: bool = false,
    /// Every parameter is a closed row the body infers, so an argument can be
    /// a value of any nominal type declared over that row (`RowShape`).
    infers_rows: bool = false,
    param_types: [max_method_arity]TypeId,
    arity: u8,
    result_type: TypeId,
};

/// A structural row every module declares a nominal type over, and whose
/// values a function without an annotation can take apart. One inferred row
/// then meets the nominal types of several modules.
const RowShape = enum { tag_union, record };
const row_shapes = std.enums.values(RowShape);

const ModuleInfo = struct {
    root_symbol: Symbol = undefined,
    root_nominal: NominalId = @fromBackingInt(@intCast(0)),
    root_type: TypeId = @fromBackingInt(@intCast(0)),
    nested_nominals: [max_nested_nominals]NominalId = undefined,
    nested_count: usize = 0,
    /// This module's nominal type over each `RowShape`.
    row_nominals: [row_shapes.len]TypeId = undefined,
    pool: [max_pool_types]TypeId = undefined,
    pool_len: usize = 0,
};

allocator: std.mem.Allocator,
reader: *FuzzReader,
types: TypeTable,
outputs: [max_modules]std.ArrayList(u8),
file_names: [max_modules]?[]u8,
modules: [max_modules]ModuleInfo,
module_count: u8,
current_module: u8,
current_imports: u8,
cycle_imports: [max_modules]u8,
module_values: ExprContext,
shared_fields: [max_shared_fields]Symbol,
shared_tags: [max_shared_tags]Symbol,
wrapper_syms: SymbolGen,
methods: [max_methods]Method,
method_count: usize,
main_methods_start: usize,
errors: Errors.ErrorTracker,
eval_safe: bool,
allow_effectful_expects: bool,
share_nested_bare_name: bool,

pub fn init(allocator: std.mem.Allocator, reader: *FuzzReader) Self {
    return .{
        .allocator = allocator,
        .reader = reader,
        .types = TypeTable.init(allocator),
        .outputs = @splat(.empty),
        .file_names = @splat(null),
        .modules = @splat(.{}),
        .module_count = 0,
        .current_module = 0,
        .current_imports = 0,
        .cycle_imports = @splat(0),
        .module_values = ExprContext.empty(),
        .shared_fields = undefined,
        .shared_tags = undefined,
        .wrapper_syms = SymbolGen.initAt(wrapper_id_base),
        .methods = undefined,
        .method_count = 0,
        .main_methods_start = 0,
        .errors = .{},
        .eval_safe = false,
        .allow_effectful_expects = false,
        .share_nested_bare_name = false,
    };
}

/// Enable deterministic, effect-free, crash-free generation suitable for
/// differential runtime evaluation (`fuzz-eval`).
pub fn setEvalSafeMode(self: *Self, enabled: bool) void {
    self.eval_safe = enabled;
}

/// Enable top-level `expect!` generation (only valid for standalone module
/// checking in `fuzz-typecheck`, since build platforms lack `isolated` targets).
pub fn setAllowEffectfulExpects(self: *Self, enabled: bool) void {
    self.allow_effectful_expects = enabled;
}

pub fn deinit(self: *Self) void {
    self.types.deinit();
    for (&self.outputs) |*output| output.deinit(self.allocator);
    for (self.file_names) |file_name| {
        if (file_name) |name| self.allocator.free(name);
    }
}

pub fn moduleCount(self: *const Self) usize {
    return self.module_count;
}

/// The module the program's app imports; it imports the others, if at all.
pub fn mainModule(self: *const Self) usize {
    std.debug.assert(self.module_count > 0);
    return self.module_count - 1;
}

pub fn moduleOutput(self: *const Self, index: usize) []const u8 {
    return self.outputs[index].items;
}

pub fn moduleFileName(self: *const Self, index: usize) []const u8 {
    return self.file_names[index] orelse @panic("typed fuzz module file name requested before generation");
}

pub fn getRootSymbol(self: *const Self) Symbol {
    return self.modules[self.mainModule()].root_symbol;
}

pub fn getMainRootType(self: *const Self) TypeId {
    return self.modules[self.mainModule()].root_type;
}

pub fn getMainPool(self: *const Self) []const TypeId {
    const info = &self.modules[self.mainModule()];
    return info.pool[0..info.pool_len];
}

/// A generated module's root type symbol.
pub fn moduleRootSymbol(self: *const Self, index: usize) Symbol {
    std.debug.assert(index < self.module_count);
    return self.modules[index].root_symbol;
}

/// A generated module's root type id.
pub fn moduleRootType(self: *const Self, index: usize) TypeId {
    std.debug.assert(index < self.module_count);
    return self.modules[index].root_type;
}

/// The main module's methods.
pub fn getMethods(self: *const Self) []const Method {
    return self.methods[self.main_methods_start..self.method_count];
}

/// Every generated method across all modules.
pub fn allMethods(self: *const Self) []const Method {
    return self.methods[0..self.method_count];
}

pub fn getTypeTable(self: *Self) *TypeTable {
    return &self.types;
}

pub fn getTypeTableConst(self: *const Self) *const TypeTable {
    return &self.types;
}

pub fn freshSymbol(self: *Self, kind: SymbolKind) Symbol {
    return self.wrapper_syms.fresh(kind);
}

pub fn writeTypeTo(self: *const Self, output: *std.ArrayList(u8), allocator: std.mem.Allocator, typ: TypeId) std.mem.Allocator.Error!void {
    try self.types.writeTypeTo(output, allocator, typ);
}

pub fn allowTypeErrors(self: *Self, budget: u8) void {
    self.errors.allow(budget);
}

pub fn typeErrorSites(self: *const Self) []const TypeErrorSite {
    return self.errors.sitesSlice();
}

/// Generate a pure concrete expression of `typ` into `output` (for use by
/// `BuildWrapperGenerator` and future runtime oracles).
pub fn writePureExprForType(
    self: *Self,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    typ: TypeId,
    fuel: u8,
) std.mem.Allocator.Error!void {
    try self.writeExternalExpr(output, allocator, reader, &self.wrapper_syms, typ, fuel);
}

pub fn generateModules(self: *Self) std.mem.Allocator.Error!void {
    try self.types.reset();
    self.method_count = 0;
    self.main_methods_start = 0;
    self.errors.resetWritten();
    self.wrapper_syms = SymbolGen.initAt(wrapper_id_base);

    // Deterministic shared structural field & tag pools (never shift with module bodies).
    var shared_gen = SymbolGen.initAt(0);
    for (&self.shared_fields) |*f| f.* = shared_gen.fresh(.field);
    for (&self.shared_tags) |*t| t.* = shared_gen.fresh(.tag);

    // Weighted module count: 0,1 -> 1; 2 -> 2; 3 -> 3 (so 0x00 yields 1 module).
    const mod_byte = self.reader.readByte() & 3;
    self.module_count = if (mod_byte <= 1) 1 else mod_byte;
    self.share_nested_bare_name = self.module_count >= 2 and self.reader.intRangeAtMost(u8, 0, 2) == 1;
    self.errors.prepareRun(self.reader, self.module_count);

    // Assign deterministic module root type symbols & filenames up front.
    for (0..self.module_count) |index| {
        const root_sym: Symbol = .{ .kind = .type, .id = 100 + @as(u32, @intCast(index)) };
        self.modules[index] = .{ .root_symbol = root_sym };
        self.outputs[index].clearRetainingCapacity();
        self.cycle_imports[index] = 0;
        try self.setFileName(index, root_sym);
    }

    for (0..self.module_count) |index| {
        try self.generateModule(@intCast(index));
    }
}

fn setFileName(self: *Self, index: usize, symbol: Symbol) std.mem.Allocator.Error!void {
    if (self.file_names[index]) |name| self.allocator.free(name);
    self.file_names[index] = try std.fmt.allocPrint(self.allocator, "{c}{d}.roc", .{ symbolPrefix(symbol.kind), symbol.id });
}

fn generateModule(self: *Self, index: u8) std.mem.Allocator.Error!void {
    const is_main = index + 1 == self.module_count;
    self.current_module = index;
    self.module_values = ExprContext.empty();
    if (is_main) self.main_methods_start = self.method_count;

    const module_base: u32 = (@as(u32, index) + 1) * module_id_stride;

    // Compact declaration counts (starts at 1; byte 0 yields 1 method, 0 top-level values).
    const count_byte = self.reader.readByte();
    const method_count: usize = if (is_main) blk: {
        if ((count_byte & 7) == 7) {
            break :blk 9 + @as(usize, (count_byte >> 3) % 16); // occasional 9..24
        }
        break :blk 1 + @as(usize, (count_byte >> 3) % 8); // typical 1..8
    } else blk: {
        if ((count_byte & 7) == 7) {
            break :blk 5 + @as(usize, (count_byte >> 3) % 4); // occasional 5..8
        }
        break :blk 1 + @as(usize, (count_byte >> 3) % 4); // typical 1..4
    };

    const val_byte = self.reader.readByte();
    const pre_val_count: usize = @min(@as(usize, val_byte & 3), max_top_level_values);
    const post_val_count: usize = @min(@as(usize, (val_byte >> 2) & 3), max_top_level_values);

    // 1. Type section & imports (isolated window + deterministic symbol generator).
    var type_win = self.reader.subWindow(type_section_window_bytes);
    var type_syms = SymbolGen.initAt(module_base);
    try self.writeImports(&type_win);
    try self.buildModuleTypes(&type_win, &type_syms, index);

    // 2. Pre-root top-level values (isolated windows + deterministic symbol ranges).
    for (0..pre_val_count) |i| {
        var val_win = self.reader.subWindow(top_value_window_bytes);
        var val_syms = SymbolGen.initAt(module_base + pre_val_id_offset + @as(u32, @intCast(i)) * top_val_id_stride);
        try self.generateTopLevelValue(&val_win, &val_syms);
    }
    if (self.errors.shouldInjectKind(.mutual_top_level_values, index, self.reader, 8)) {
        var mut_win = self.reader.subWindow(8);
        var mut_syms = SymbolGen.initAt(module_base + pre_val_id_offset + max_top_level_values * top_val_id_stride);
        try self.writeMutualTopLevelValues(&mut_win, &mut_syms);
    }
    try self.maybeEmitMutualTopLevelFuncs(module_base, pre_mutual_top_val_id_offset);

    // 3. Root type header and nested nominal definitions.
    try self.writeRootTypeHeader(index);
    try self.writeNestedNominals(index);

    // 4. Methods (each declaration has its own signature window, body window, and symbol range).
    for (0..method_count) |k| {
        var sig_win = self.reader.subWindow(method_sig_window_bytes);
        var body_win = self.reader.subWindow(method_body_window_bytes);
        var meth_syms = SymbolGen.initAt(module_base + method_id_offset + @as(u32, @intCast(k)) * method_id_stride);
        try self.generateMethod(&sig_win, &body_win, &meth_syms);
    }
    {
        var row_win = self.reader.subWindow(inferred_row_window_bytes);
        var row_syms = SymbolGen.initAt(module_base + inferred_row_method_id_offset);
        try self.writeInferredRowMethod(&row_win, &row_syms);
    }
    try self.maybeEmitMutualMethodPair(module_base);
    try self.writeOpaqueCtorMethods(index, module_base);

    try self.write("}\n");

    // 5. Post-root top-level values.
    for (0..post_val_count) |i| {
        var val_win = self.reader.subWindow(top_value_window_bytes);
        var val_syms = SymbolGen.initAt(module_base + post_val_id_offset + @as(u32, @intCast(i)) * top_val_id_stride);
        try self.generateTopLevelValue(&val_win, &val_syms);
    }
    if (self.errors.shouldInjectKind(.mutual_top_level_values, index, self.reader, 8)) {
        var mut_win = self.reader.subWindow(8);
        var mut_syms = SymbolGen.initAt(module_base + post_val_id_offset + max_top_level_values * top_val_id_stride);
        try self.writeMutualTopLevelValues(&mut_win, &mut_syms);
    }
    try self.maybeEmitMutualTopLevelFuncs(module_base, mutual_top_val_id_offset);
    {
        var use_win = self.reader.subWindow(inferred_row_window_bytes);
        var use_syms = SymbolGen.initAt(module_base + inferred_row_uses_id_offset);
        try self.writeInferredRowUses(&use_win, &use_syms);
    }
    if (self.errors.wantsFocus(.effectful_top_level_value, index)) {
        var eff_win = self.reader.subWindow(8);
        var eff_syms = SymbolGen.initAt(module_base + post_val_id_offset + (max_top_level_values + 1) * top_val_id_stride);
        _ = try self.tryWriteEffectfulTopLevelValue(self.method_count, &eff_win, &eff_syms);
    }

    // 6. Guaranteed-passing top-level `expect` statements (0..2 per module).
    const expect_count: usize = @as(usize, (val_byte >> 4) & 3);
    const capped_expects = @min(expect_count, 2);
    for (0..capped_expects) |i| {
        var exp_win = self.reader.subWindow(expect_window_bytes);
        var exp_syms = SymbolGen.initAt(module_base + expect_id_offset + @as(u32, @intCast(i)) * 500);
        try Statements.writeTopLevelExpect(self, self.method_count, &exp_win, &exp_syms);
    }
}

fn writeImports(self: *Self, reader: *FuzzReader) std.mem.Allocator.Error!void {
    const index = self.current_module;
    const is_main = index + 1 == self.module_count;
    var imports = self.cycle_imports[index];
    for (0..index) |earlier| {
        if (is_main or reader.boolean()) imports |= moduleBit(earlier);
    }
    self.current_imports = imports;

    var wrote_import = false;
    for (0..index) |earlier| {
        if (imports & moduleBit(earlier) == 0) continue;
        try self.writeImport(earlier);
        wrote_import = true;
    }
    if (self.errors.shouldInjectKind(.self_import, index, reader, 8)) {
        self.recordTypeError(.self_import);
        try self.writeImport(index);
        wrote_import = true;
    }
    if (index + 1 < self.module_count and self.errors.shouldInjectKind(.import_cycle, index, reader, 8)) {
        const later = reader.intRangeLessThan(u8, index + 1, self.module_count);
        self.recordTypeError(.import_cycle);
        try self.writeImport(later);
        self.cycle_imports[later] |= moduleBit(index);
        wrote_import = true;
    }
    if (wrote_import) try self.write("\n");
}

fn writeImport(self: *Self, module: usize) std.mem.Allocator.Error!void {
    try self.write("import ");
    try self.writeSymbol(self.modules[module].root_symbol);
    try self.write("\n");
}

fn moduleBit(module: usize) u8 {
    return @as(u8, 1) << @intCast(module);
}

/// Populate the module's root nominal, nested nominals (including 1-2 param
/// generic nominals and recursive nominals through `List`/`Box`), and frozen
/// `module_pool` of composable `TypeTerm`s.
fn buildModuleTypes(self: *Self, reader: *FuzzReader, syms: *SymbolGen, module: u8) std.mem.Allocator.Error!void {
    const info = &self.modules[module];
    info.nested_count = 0;
    info.pool_len = 0;
    var ctor_syms = SymbolGen.initAt((@as(u32, module) + 1) * module_id_stride + ctor_id_offset);

    // Seed pool with core primitives.
    self.addPoolType(module, self.types.bool_id);
    self.addPoolType(module, self.types.str_id);
    self.addPoolType(module, self.types.u64_id);
    self.addPoolType(module, self.types.empty_record_id);

    // Actively include 2..4 extra numeric primitives so ALL numeric widths
    // (`U8`..`U128`, `I8`..`I128`, `F32`, `F64`, `Dec`) appear across seeds.
    const extra_prims = [_]TypeId{
        self.types.u8_id,
        self.types.i8_id,
        self.types.u16_id,
        self.types.i16_id,
        self.types.u32_id,
        self.types.i32_id,
        self.types.i64_id,
        self.types.u128_id,
        self.types.i128_id,
        self.types.f32_id,
        self.types.f64_id,
        self.types.dec_id,
    };
    const extra_prim_count = reader.intRangeAtMost(usize, 2, 4);
    for (0..extra_prim_count) |_| {
        self.addPoolType(module, extra_prims[reader.intRangeLessThan(usize, 0, extra_prims.len)]);
    }

    // Build a structural required record and a structural optional record so
    // record/optional-field constructs, derived `==`/`to_hash`/`Json`, and
    // error modes always have targets.
    const base_record = try self.types.makeRecord(&.{
        .{ .name = self.shared_fields[0], .typ = self.types.bool_id, .optional = false },
        .{ .name = self.shared_fields[1], .typ = self.types.u64_id, .optional = false },
        .{ .name = self.shared_fields[2], .typ = self.types.str_id, .optional = false },
    });
    const opt_record = try self.types.makeRecord(&.{
        .{ .name = self.shared_fields[0], .typ = self.types.bool_id, .optional = false },
        .{ .name = self.shared_fields[3], .typ = self.types.u64_id, .optional = true },
    });
    self.addPoolType(module, base_record);
    self.addPoolType(module, opt_record);

    // Seed refcounted list, closed structural tag union, and `Try` with
    // multi-tag error row so `?` widening and refcounted collections fire often.
    self.addPoolType(module, try self.types.makeList(self.types.str_id));
    const err_p1 = try self.types.appendTypes(&.{self.types.str_id});
    const base_tag_union = try self.types.makeTagUnion(&.{
        .{ .name = self.shared_tags[0], .payloads = .{} },
        .{ .name = self.shared_tags[1], .payloads = err_p1 },
    }, false);
    self.addPoolType(module, base_tag_union);
    self.addPoolType(module, try self.types.makeTry(self.types.u64_id, base_tag_union));

    // Seed composite-keyed `Dict`, `Set`, and `Box` so derived hashing and
    // heap-boxed containers are always represented.
    const dict_key = if (reader.boolean()) base_record else self.types.str_id;
    self.addPoolType(module, try self.types.makeDict(dict_key, self.types.u64_id));
    const set_elem = if (reader.boolean()) base_tag_union else self.types.str_id;
    self.addPoolType(module, try self.types.makeSet(set_elem));
    self.addPoolType(module, try self.types.makeBox(self.types.str_id));

    // Build root nominal tag union: 2..4 tags, first always 0-payload for guaranteed zero-fuel base.
    const root_tag_count = reader.intRangeAtMost(usize, 2, 4);
    var root_tags: [4]TagVariant = undefined;
    var root_can_eq = true;
    var root_can_hash = true;
    var root_can_json = true;
    for (0..root_tag_count) |ti| {
        const tsym = syms.fresh(.tag);
        if (ti == 0) {
            root_tags[ti] = .{ .name = tsym, .payloads = .{} };
        } else {
            const pcount = reader.intRangeAtMost(usize, 1, 2);
            var ptypes: [2]TypeId = undefined;
            for (0..pcount) |pi| {
                const pt = self.pickNonEffectfulPoolType(module, reader);
                ptypes[pi] = pt;
                if (!self.types.componentSupportsDerivedEq(pt)) root_can_eq = false;
                if (!self.types.componentSupportsDerivedHash(pt)) root_can_hash = false;
                if (!self.types.componentSupportsDerivedJson(pt)) root_can_json = false;
            }
            root_tags[ti] = .{ .name = tsym, .payloads = try self.types.appendTypes(ptypes[0..pcount]) };
        }
    }
    const root_tags_range = try self.types.appendTags(root_tags[0..root_tag_count]);
    const root_has_to_inspect = reader.boolean();
    const root_is_opaque = reader.intRangeAtMost(u8, 0, 3) == 1;
    const root_ctor: ?Symbol = if (root_is_opaque) ctor_syms.fresh(.function) else null;
    const root_nom = try self.types.addNominalDef(.{
        .module = module,
        .owner_root = info.root_symbol,
        .name = info.root_symbol,
        .is_root = true,
        .type_param_count = 0,
        .kind = .{ .tag_union = root_tags_range },
        .is_opaque = root_is_opaque,
        .ctor_method = root_ctor,
        .has_is_eq = root_can_eq,
        .has_to_hash = root_can_hash,
        .has_encoder = root_can_json,
        .has_parser = root_can_json,
        .has_to_inspect = root_has_to_inspect,
    });
    const root_type = try self.types.makeNominal(root_nom, &.{});
    info.root_nominal = root_nom;
    info.root_type = root_type;
    self.addPoolType(module, root_type);

    // Nested nominal 0: nominal record with 0, 1, or 2 type params (instantiated
    // at 2 distinct concrete type tuples in the pool when generic!).
    const nom_rec_params: u8 = reader.intRangeAtMost(u8, 0, 2);
    const nom_rec_sym = if (self.share_nested_bare_name and (module == 0 or module == 1))
        Symbol{ .kind = .type, .id = 50 }
    else
        syms.fresh(.type);
    const nom_rec_opaque = reader.intRangeAtMost(u8, 0, 2) == 1;
    const nom_rec_ctor: ?Symbol = if (nom_rec_opaque) ctor_syms.fresh(.function) else null;
    const nom_rec_f0_typ = if (nom_rec_params >= 1) try self.types.makeTypeVar(0) else self.types.bool_id;
    const nom_rec_f1_typ = if (nom_rec_params >= 2) try self.types.makeTypeVar(1) else self.pickNonEffectfulPoolType(module, reader);
    const nom_rec_fields = try self.types.appendFields(&.{
        .{ .name = self.shared_fields[0], .typ = nom_rec_f0_typ, .optional = false },
        .{ .name = self.shared_fields[1], .typ = nom_rec_f1_typ, .optional = false },
        .{ .name = self.shared_fields[3], .typ = self.types.u64_id, .optional = true },
    });
    const nom_rec_id = try self.types.addNominalDef(.{
        .module = module,
        .owner_root = info.root_symbol,
        .name = nom_rec_sym,
        .is_root = false,
        .type_param_count = nom_rec_params,
        .kind = .{ .record = nom_rec_fields },
        .is_opaque = nom_rec_opaque,
        .ctor_method = nom_rec_ctor,
    });
    info.nested_nominals[info.nested_count] = nom_rec_id;
    info.nested_count += 1;
    try self.addGenericNominalInstances(module, nom_rec_id, nom_rec_params, reader);

    // Nested nominal 1: single-tag nominal wrapper with 0, 1, or 2 type params
    // and derived `is_eq`/`to_hash`/`encoder_for`/`parser_for` when eligible!
    const wrap_params: u8 = reader.intRangeAtMost(u8, 0, 2);
    const wrap_sym = syms.fresh(.type);
    const wrap_opaque = reader.intRangeAtMost(u8, 0, 2) == 1;
    const wrap_ctor: ?Symbol = if (wrap_opaque) ctor_syms.fresh(.function) else null;
    const wrap_tag_sym = syms.fresh(.tag);
    const wrap_p0 = if (wrap_params >= 1) try self.types.makeTypeVar(0) else self.pickNonEffectfulPoolType(module, reader);
    const wrap_p1 = if (wrap_params >= 2) try self.types.makeTypeVar(1) else self.pickNonEffectfulPoolType(module, reader);
    const wrap_can_eq = self.types.componentSupportsDerivedEq(wrap_p0) and self.types.componentSupportsDerivedEq(wrap_p1);
    const wrap_can_hash = self.types.componentSupportsDerivedHash(wrap_p0) and self.types.componentSupportsDerivedHash(wrap_p1);
    const wrap_can_json = self.types.componentSupportsDerivedJson(wrap_p0) and self.types.componentSupportsDerivedJson(wrap_p1);
    const wrap_payloads = try self.types.appendTypes(&.{ wrap_p0, wrap_p1 });
    const wrap_tags = try self.types.appendTags(&.{.{ .name = wrap_tag_sym, .payloads = wrap_payloads }});
    const wrap_id = try self.types.addNominalDef(.{
        .module = module,
        .owner_root = info.root_symbol,
        .name = wrap_sym,
        .is_root = false,
        .type_param_count = wrap_params,
        .kind = .{ .tag_union = wrap_tags },
        .is_opaque = wrap_opaque,
        .ctor_method = wrap_ctor,
        .has_is_eq = wrap_can_eq,
        .has_to_hash = wrap_can_hash,
        .has_encoder = wrap_can_json,
        .has_parser = wrap_can_json,
    });
    info.nested_nominals[info.nested_count] = wrap_id;
    info.nested_count += 1;
    try self.addGenericNominalInstances(module, wrap_id, wrap_params, reader);

    // Nested nominal 2: recursive nominal tag union through `List` or `Box`
    // (`T := [Base(P0), Rec(List(T))]` or `T := [Base(P0), Rec(Box(T))]`),
    // where variant 0 is always non-recursive so zero-fuel intro terminates!
    if (info.nested_count < max_nested_nominals and reader.intRangeAtMost(u8, 0, 2) != 0) {
        const rec_sym = syms.fresh(.type);
        const rec_opaque = reader.intRangeAtMost(u8, 0, 2) == 1;
        const rec_ctor: ?Symbol = if (rec_opaque) ctor_syms.fresh(.function) else null;
        const base_tag = syms.fresh(.tag);
        const rec_tag = syms.fresh(.tag);
        const use_box = reader.boolean();
        const base_payload = if (reader.boolean()) self.types.u64_id else self.types.str_id;

        const rec_id = try self.types.addNominalDef(.{
            .module = module,
            .owner_root = info.root_symbol,
            .name = rec_sym,
            .is_root = false,
            .type_param_count = 0,
            .kind = .{ .tag_union = .{} },
            .is_recursive = true,
            .is_opaque = rec_opaque,
            .ctor_method = rec_ctor,
            .has_is_eq = !use_box,
            .has_to_hash = !use_box,
        });
        const rec_self_type = try self.types.makeNominal(rec_id, &.{});
        const rec_payload = if (use_box)
            try self.types.makeBox(rec_self_type)
        else
            try self.types.makeList(rec_self_type);
        const base_payloads = try self.types.appendTypes(&.{base_payload});
        const rec_payloads = try self.types.appendTypes(&.{rec_payload});
        const rec_tags = try self.types.appendTags(&.{
            .{ .name = base_tag, .payloads = base_payloads },
            .{ .name = rec_tag, .payloads = rec_payloads },
        });
        self.types.nominalDefMut(rec_id).kind = .{ .tag_union = rec_tags };

        info.nested_nominals[info.nested_count] = rec_id;
        info.nested_count += 1;
        self.addPoolType(module, rec_self_type);
    }

    // Optional nested nominal 3: multi-tag nominal (generic or concrete) with
    // derived equality/hashing.
    if (reader.boolean() and info.nested_count < max_nested_nominals) {
        const extra_params: u8 = if (reader.boolean()) 1 else 0;
        const extra_sym = syms.fresh(.type);
        const extra_opaque = reader.intRangeAtMost(u8, 0, 2) == 1;
        const extra_ctor: ?Symbol = if (extra_opaque) ctor_syms.fresh(.function) else null;
        const t0 = syms.fresh(.tag);
        const t1 = syms.fresh(.tag);
        const p0 = if (extra_params == 1) try self.types.makeTypeVar(0) else self.pickNonEffectfulPoolType(module, reader);
        const can_eq = self.types.componentSupportsDerivedEq(p0);
        const can_hash = self.types.componentSupportsDerivedHash(p0);
        const can_json = self.types.componentSupportsDerivedJson(p0);
        const t1_payloads = try self.types.appendTypes(&.{p0});
        const extra_tags = try self.types.appendTags(&.{
            .{ .name = t0, .payloads = .{} },
            .{ .name = t1, .payloads = t1_payloads },
        });
        const extra_id = try self.types.addNominalDef(.{
            .module = module,
            .owner_root = info.root_symbol,
            .name = extra_sym,
            .is_root = false,
            .type_param_count = extra_params,
            .kind = .{ .tag_union = extra_tags },
            .is_opaque = extra_opaque,
            .ctor_method = extra_ctor,
            .has_is_eq = can_eq,
            .has_to_hash = can_hash,
            .has_encoder = can_json,
            .has_parser = can_json,
        });
        info.nested_nominals[info.nested_count] = extra_id;
        info.nested_count += 1;
        try self.addGenericNominalInstances(module, extra_id, extra_params, reader);
    }

    // A nominal type over each row shape an unannotated method can infer.
    for (row_shapes) |shape| {
        const row_nominal = try self.types.addNominalDef(.{
            .module = module,
            .owner_root = info.root_symbol,
            .name = syms.fresh(.type),
            .is_root = false,
            .type_param_count = 0,
            .kind = switch (self.types.get(try self.rowShapeType(shape))) {
                .tag_union => |row| .{ .tag_union = row.tags },
                .record => |row| .{ .record = row.fields },
                else => unreachable, // `rowShapeType` makes one of these two
            },
        });
        info.nested_nominals[info.nested_count] = row_nominal;
        info.nested_count += 1;
        const row_nominal_type = try self.types.makeNominal(row_nominal, &.{});
        info.row_nominals[@backingInt(shape)] = row_nominal_type;
        self.addPoolType(module, row_nominal_type);
    }

    // Compose arbitrary nested compound TypeTerms into the frozen module pool.
    // Includes closures inside lists/records/tags/tuples, composite Dict/Set,
    // refcounted Lists, Try, Box, records, tuples, and tag unions.
    const compound_count = reader.intRangeAtMost(usize, 6, 14);
    for (0..compound_count) |_| {
        if (info.pool_len >= max_pool_types) break;
        const t = try self.composePoolType(module, reader);
        self.addPoolType(module, t);
    }
}

/// The structural type of `shape`, the same in every module.
fn rowShapeType(self: *Self, shape: RowShape) std.mem.Allocator.Error!TypeId {
    return switch (shape) {
        .tag_union => self.types.makeTagUnion(&.{
            .{ .name = self.shared_tags[2], .payloads = .{} },
            .{ .name = self.shared_tags[3], .payloads = .{} },
        }, false),
        .record => self.types.makeRecord(&.{
            .{ .name = self.shared_fields[1], .typ = self.types.u64_id, .optional = false },
            .{ .name = self.shared_fields[2], .typ = self.types.str_id, .optional = false },
        }),
    };
}

fn addGenericNominalInstances(self: *Self, module: u8, def_id: NominalId, param_count: u8, reader: *FuzzReader) std.mem.Allocator.Error!void {
    if (param_count == 0) {
        self.addPoolType(module, try self.types.makeNominal(def_id, &.{}));
        return;
    }
    if (param_count == 1) {
        const a0 = self.pickNonEffectfulPoolType(module, reader);
        const a1 = self.pickDistinctNonEffectfulPoolType(module, a0, reader);
        self.addPoolType(module, try self.types.makeNominal(def_id, &.{a0}));
        self.addPoolType(module, try self.types.makeNominal(def_id, &.{a1}));
        return;
    }
    const a0 = self.pickNonEffectfulPoolType(module, reader);
    const b0 = self.pickNonEffectfulPoolType(module, reader);
    const a1 = self.pickDistinctNonEffectfulPoolType(module, a0, reader);
    const b1 = self.pickDistinctNonEffectfulPoolType(module, b0, reader);
    self.addPoolType(module, try self.types.makeNominal(def_id, &.{ a0, b0 }));
    self.addPoolType(module, try self.types.makeNominal(def_id, &.{ a1, b1 }));
}

fn composePoolType(self: *Self, module: u8, reader: *FuzzReader) std.mem.Allocator.Error!TypeId {
    const max_arm: u8 = if (self.eval_safe) 11 else 12;
    return switch (reader.intRangeAtMost(u8, 0, max_arm)) {
        0 => self.types.makeList(self.pickNonEffectfulPoolType(module, reader)),
        1 => self.types.makeTry(
            self.pickNonEffectfulPoolType(module, reader),
            self.pickNonEffectfulPoolType(module, reader),
        ),
        2 => self.types.makeBox(self.pickNonEffectfulPoolType(module, reader)),
        3 => self.types.makeDict(
            self.pickHashablePoolType(module, reader),
            self.pickNonEffectfulPoolType(module, reader),
        ),
        4 => self.types.makeSet(self.pickHashablePoolType(module, reader)),
        5 => blk: {
            const arity = reader.intRangeAtMost(usize, 2, 3);
            var elems: [3]TypeId = undefined;
            for (0..arity) |i| elems[i] = self.pickNonEffectfulPoolType(module, reader);
            break :blk self.types.makeTuple(elems[0..arity]);
        },
        6 => blk: {
            const fcount = reader.intRangeAtMost(usize, 2, 3);
            var flds: [3]RecordField = undefined;
            const start = reader.intRangeLessThan(usize, 0, max_shared_fields - fcount + 1);
            for (0..fcount) |i| {
                const is_opt = (i == fcount - 1) and reader.boolean();
                flds[i] = .{
                    .name = self.shared_fields[start + i],
                    .typ = self.pickNonEffectfulPoolType(module, reader),
                    .optional = is_opt,
                };
            }
            break :blk self.types.makeRecord(flds[0..fcount]);
        },
        7 => blk: {
            // Closed structural tag union
            const tcount = reader.intRangeAtMost(usize, 2, 3);
            var tags: [3]TagVariant = undefined;
            const start = reader.intRangeLessThan(usize, 0, max_shared_tags - tcount + 1);
            for (0..tcount) |i| {
                if (i == 0 or reader.boolean()) {
                    tags[i] = .{ .name = self.shared_tags[start + i], .payloads = .{} };
                } else {
                    const p = self.pickNonEffectfulPoolType(module, reader);
                    tags[i] = .{ .name = self.shared_tags[start + i], .payloads = try self.types.appendTypes(&.{p}) };
                }
            }
            break :blk self.types.makeTagUnion(tags[0..tcount], false);
        },
        8 => blk: {
            // Pure function type: A -> B or A, B -> C
            const arity = reader.intRangeAtMost(usize, 1, 2);
            var params: [2]TypeId = undefined;
            for (0..arity) |i| params[i] = self.pickNonEffectfulPoolType(module, reader);
            const res = self.pickNonEffectfulPoolType(module, reader);
            break :blk self.types.makeFunc(params[0..arity], res, false);
        },
        9 => blk: {
            // List of functions: `List(A -> B)` (closures stored in lists!)
            const p0 = self.pickNonEffectfulPoolType(module, reader);
            const res = self.pickNonEffectfulPoolType(module, reader);
            const fn_t = try self.types.makeFunc(&.{p0}, res, false);
            break :blk self.types.makeList(fn_t);
        },
        10 => blk: {
            // Record containing a function field: `{ r0 : A -> B, r1 : C }`
            const p0 = self.pickNonEffectfulPoolType(module, reader);
            const res = self.pickNonEffectfulPoolType(module, reader);
            const fn_t = try self.types.makeFunc(&.{p0}, res, false);
            const extra = self.pickNonEffectfulPoolType(module, reader);
            break :blk self.types.makeRecord(&.{
                .{ .name = self.shared_fields[0], .typ = fn_t, .optional = false },
                .{ .name = self.shared_fields[1], .typ = extra, .optional = false },
            });
        },
        11 => blk: {
            // Tag union carrying a function payload: `[A0(A -> B), A1(C)]`
            const p0 = self.pickNonEffectfulPoolType(module, reader);
            const res = self.pickNonEffectfulPoolType(module, reader);
            const fn_t = try self.types.makeFunc(&.{p0}, res, false);
            const alt = self.pickNonEffectfulPoolType(module, reader);
            const fn_payload = try self.types.appendTypes(&.{fn_t});
            const alt_payload = try self.types.appendTypes(&.{alt});
            break :blk self.types.makeTagUnion(&.{
                .{ .name = self.shared_tags[0], .payloads = fn_payload },
                .{ .name = self.shared_tags[1], .payloads = alt_payload },
            }, false);
        },
        12 => blk: {
            // Effectful function type: A => B (omitted in eval_safe mode)
            const p0 = self.pickNonEffectfulPoolType(module, reader);
            const res = self.pickNonEffectfulPoolType(module, reader);
            break :blk self.types.makeFunc(&.{p0}, res, true);
        },
        else => unreachable,
    };
}

fn addPoolType(self: *Self, module: u8, typ: TypeId) void {
    const info = &self.modules[module];
    for (info.pool[0..info.pool_len]) |existing| {
        if (existing == typ) return;
    }
    if (info.pool_len < max_pool_types) {
        info.pool[info.pool_len] = typ;
        info.pool_len += 1;
    }
}

fn pickPoolType(self: *const Self, module: u8, reader: *FuzzReader) TypeId {
    if (self.eval_safe) return self.pickNonEffectfulPoolType(module, reader);
    const info = &self.modules[module];
    return info.pool[reader.intRangeLessThan(usize, 0, info.pool_len)];
}

fn pickNonEffectfulPoolType(self: *const Self, module: u8, reader: *FuzzReader) TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (!self.types.containsEffectfulFunc(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn pickDistinctNonEffectfulPoolType(self: *const Self, module: u8, avoid: TypeId, reader: *FuzzReader) TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (t == avoid) continue;
        if (!self.types.containsEffectfulFunc(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return if (avoid == self.types.u64_id) self.types.str_id else self.types.u64_id;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

pub fn pickBlockLocalType(self: *const Self, allow_effectful: bool, reader: *FuzzReader) TypeId {
    if (allow_effectful and !self.eval_safe) return self.pickPoolType(self.current_module, reader);
    return self.pickNonEffectfulPoolType(self.current_module, reader);
}

pub fn pickConcreteLocalType(self: *const Self, reader: *FuzzReader) TypeId {
    return self.pickNonEffectfulPoolType(self.current_module, reader);
}

pub fn pickDistinctConcreteLocalType(self: *const Self, avoid: TypeId, reader: *FuzzReader) TypeId {
    return self.pickDistinctNonEffectfulPoolType(self.current_module, avoid, reader);
}

pub fn pickEqPoolType(self: *const Self, module: u8, reader: *FuzzReader) TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (self.types.isEq(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return self.types.u64_id;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn pickHashablePoolType(self: *const Self, module: u8, reader: *FuzzReader) TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (self.types.isHashableEq(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return self.types.u64_id;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn pickJsonEncodablePoolType(self: *const Self, module: u8, reader: *FuzzReader) ?TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (self.types.isJsonEncodable(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return null;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn pickJsonParseablePoolType(self: *const Self, module: u8, reader: *FuzzReader) ?TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (self.types.isJsonParseable(t)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return null;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

pub fn satisfiesWhere(self: *const Self, typ: TypeId, where_kind: WhereKind) bool {
    if (self.types.containsTypeVar(typ) or self.types.containsEffectfulFunc(typ) or self.types.containsOpenRow(typ)) return false;
    return switch (where_kind) {
        .none => true,
        .is_eq => self.types.isEq(typ),
        .hash_eq => self.types.isHashableEq(typ),
        .to_str => self.types.hasToStr(typ),
        .to_inspect => self.types.hasToInspect(typ),
    };
}

fn pickPoolTypeForWhere(self: *const Self, module: u8, where_kind: WhereKind, reader: *FuzzReader) ?TypeId {
    const info = &self.modules[module];
    var buf: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (info.pool[0..info.pool_len]) |t| {
        if (self.satisfiesWhere(t, where_kind)) {
            buf[count] = t;
            count += 1;
        }
    }
    if (count == 0) return null;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn writeRootTypeHeader(self: *Self, module: u8) std.mem.Allocator.Error!void {
    const info = &self.modules[module];
    const def = self.types.nominalDef(info.root_nominal);
    try self.writeSymbol(def.name);
    try self.write(if (def.is_opaque) " :: " else " := ");
    try self.types.writeNominalBodyTo(self.currentOutput(), self.allocator, def);
    try self.write(".{\n");
    if (def.has_is_eq) {
        try self.writeIndent(1);
        try self.write("is_eq : _\n");
    }
    if (def.has_to_hash) {
        try self.writeIndent(1);
        try self.write("to_hash : _\n");
    }
    if (def.has_encoder) {
        try self.writeIndent(1);
        try self.write("encoder_for : _\n");
    }
    if (def.has_parser) {
        try self.writeIndent(1);
        try self.write("parser_for : _\n");
    }
    if (def.has_to_inspect) {
        try self.writeIndent(1);
        try self.write("to_inspect : ");
        try self.writeSymbol(def.name);
        try self.write(" -> Str\n");
        try self.writeIndent(1);
        try self.write("to_inspect = |_| \"\"\n");
    }
}

fn writeNestedNominals(self: *Self, module: u8) std.mem.Allocator.Error!void {
    const info = &self.modules[module];
    for (info.nested_nominals[0..info.nested_count]) |nom_id| {
        const def = self.types.nominalDef(nom_id);
        try self.writeIndent(1);
        try self.writeSymbol(def.name);
        if (def.type_param_count > 0) {
            try self.write("(");
            for (0..def.type_param_count) |pi| {
                if (pi > 0) try self.write(", ");
                try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, @intCast(pi));
            }
            try self.write(")");
        }
        try self.write(if (def.is_opaque) " :: " else " := ");
        try self.types.writeNominalBodyTo(self.currentOutput(), self.allocator, def);
        const has_derives = def.has_is_eq or def.has_to_hash or def.has_encoder or def.has_parser;
        if (has_derives) {
            try self.write(".{\n");
            if (def.has_is_eq) {
                try self.writeIndent(2);
                try self.write("is_eq : _\n");
            }
            if (def.has_to_hash) {
                try self.writeIndent(2);
                try self.write("to_hash : _\n");
            }
            if (def.has_encoder) {
                try self.writeIndent(2);
                try self.write("encoder_for : _\n");
            }
            if (def.has_parser) {
                try self.writeIndent(2);
                try self.write("parser_for : _\n");
            }
            try self.writeIndent(1);
            try self.write("}");
        }
        try self.write("\n");
    }
}

/// Top-level value outside the module's type. Those before the type are
/// visible to its methods; those after it can call every method.
fn generateTopLevelValue(self: *Self, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const visible_methods = self.method_count;
    if (self.errors.shouldInjectKind(.effectful_top_level_value, self.current_module, reader, 4)) {
        if (try self.tryWriteEffectfulTopLevelValue(visible_methods, reader, syms)) return;
    }

    const typ = self.pickNonEffectfulPoolType(self.current_module, reader);
    if (!self.types.isDestructurable(typ, self.current_module) or reader.boolean()) {
        try self.writeAnnotatedTopLevelValue(typ, visible_methods, reader, syms);
        return;
    }

    const source_type = self.chooseWrittenType(typ, self.module_values, reader);
    const has_var = self.module_values.hasType(source_type);
    const has_meth = self.hasCallableMethod(source_type, false, visible_methods);
    if (!has_var and !has_meth) {
        try self.writeAnnotatedTopLevelValue(source_type, visible_methods, reader, syms);
    }
    const ctx = self.module_values;
    self.module_values = try self.writeDestructurePatternOrError(typ, ctx, reader, syms);
    try self.write(" = ");
    try self.writeTypedSource(source_type, ctx, visible_methods, reader, syms);
    try self.write("\n");
}

fn writeAnnotatedTopLevelValue(self: *Self, typ: TypeId, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const value = syms.fresh(.value);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, value, typ);
    try self.write(" : ");
    try self.writeTypeOrError(typ, false, reader);
    try self.write("\n");
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, value, typ);
    try self.write(" = ");
    const fuel = reader.intRangeAtMost(u8, 0, 2);
    try self.genExpr(typ, self.module_values, fuel, visible_methods, reader, syms);
    try self.write("\n");
    self.module_values = self.module_values.extend(value, typ);
}

fn writeTopLevelPattern(self: *Self, typ: TypeId, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.types.isDestructurable(typ, self.current_module) and reader.boolean()) {
        self.module_values = try Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, typ, self.module_values, self.current_module);
        return;
    }
    const value = syms.fresh(.value);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, value, typ);
    self.module_values = self.module_values.extend(value, typ);
}

fn writeTypedSource(self: *Self, typ: TypeId, ctx: ExprContext, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (ctx.chooseSymbol(typ, reader)) |value| {
        if (reader.boolean() or !self.hasCallableMethod(typ, false, visible_methods)) {
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, value, typ);
            return;
        }
    }
    if (try self.writeAssociatedMethodCall(typ, ctx.pure(), 1, visible_methods, reader, syms, false)) return;
    // Fallback when method lookup didn't fire (only reachable via type-error mode):
    try self.writeTypedBlockExpr(typ, ctx.pure(), 0, visible_methods, reader, syms);
}

/// Generate one method inside the current module's associated block.
/// Uses `sig_win` exclusively for the signature and `body_win` exclusively for
/// the body so mutating the body never alters the signature or subsequent
/// declarations.
fn generateMethod(self: *Self, sig_win: *FuzzReader, body_win: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.method_count >= self.methods.len) return;

    const method_sym = syms.fresh(.function);
    const flavor = sig_win.intRangeAtMost(u8, 0, 15);
    const effectful = !self.eval_safe and flavor >= 10 and sig_win.intRangeAtMost(u8, 0, 4) == 4;

    var param_types: [max_method_arity]TypeId = undefined;
    var arity: u8 = undefined;
    var result_type: TypeId = undefined;
    var generic_var_count: u8 = 0;
    var where_kind: WhereKind = .none;
    var is_recursive = false;
    var has_open_row = false;
    var unannotated = false;
    var unannotated_kind: u8 = 0;

    if (flavor <= 1) {
        // Bounded self-recursive method: param 0 is a `U64` countdown fuel.
        is_recursive = true;
        arity = sig_win.intRangeAtMost(u8, 1, 2);
        param_types[0] = self.types.u64_id;
        if (arity >= 2) {
            param_types[1] = self.pickNonEffectfulPoolType(self.current_module, sig_win);
        }
        result_type = self.pickNonEffectfulPoolType(self.current_module, sig_win);
    } else if (flavor <= 5) {
        // Generic method (1..2 type variables) with optional `where` clause.
        generic_var_count = sig_win.intRangeAtMost(u8, 1, 2);
        arity = sig_win.intRangeAtMost(u8, generic_var_count, max_method_arity);
        const tv0 = try self.types.makeTypeVar(0);
        const tv1 = if (generic_var_count >= 2) try self.types.makeTypeVar(1) else tv0;

        where_kind = switch (sig_win.intRangeAtMost(u8, 0, 5)) {
            0, 1 => .none,
            2 => .is_eq,
            3 => .hash_eq,
            4 => .to_str,
            5 => .to_inspect,
            else => unreachable,
        };

        if (where_kind != .none) {
            // Put `a0` directly in param 0 so constrained calls (`v0 == v0`,
            // `v0.to_str()`, `v0.to_inspect()`, `Dict.single(v0, ...)`) always
            // have a value of type `a0` in scope.
            param_types[0] = tv0;
        } else {
            param_types[0] = switch (sig_win.intRangeAtMost(u8, 0, 2)) {
                0 => tv0,
                1 => try self.types.makeList(tv0),
                2 => try self.types.makeTuple(&.{ tv0, self.pickNonEffectfulPoolType(self.current_module, sig_win) }),
                else => unreachable,
            };
        }
        if (arity >= 2) {
            if (generic_var_count >= 2) {
                param_types[1] = if (sig_win.boolean()) tv1 else try self.types.makeFunc(&.{tv0}, tv1, false);
            } else {
                param_types[1] = self.pickNonEffectfulPoolType(self.current_module, sig_win);
            }
        }
        if (arity >= 3) {
            param_types[2] = self.pickNonEffectfulPoolType(self.current_module, sig_win);
        }

        var check_ctx = self.module_values.withEffectful(effectful);
        for (0..arity) |i| {
            check_ctx = check_ctx.extend(.{ .kind = .value, .id = @intCast(i) }, param_types[i]);
        }

        const candidate = switch (sig_win.intRangeAtMost(u8, 0, 5)) {
            0 => tv0,
            1 => try self.types.makeList(tv0),
            2 => try self.types.makeBox(tv0),
            3 => try self.types.makeTuple(&.{ tv0, tv1 }),
            4 => try self.types.makeTry(tv0, self.types.str_id),
            5 => self.pickNonEffectfulPoolType(self.current_module, sig_win),
            else => unreachable,
        };
        result_type = if (self.types.isInhabited(candidate, check_ctx))
            candidate
        else
            param_types[0];
    } else if (flavor <= 7) {
        // Open-row method: open record parameter `{ r0 : Bool, .. }`,
        // open tag union parameter `[A0, A1(U64), ..]`, or open error-row Try return.
        has_open_row = true;
        arity = 1;
        switch (sig_win.intRangeAtMost(u8, 0, 2)) {
            0 => {
                // Open record parameter `{ r0 : Bool, .. }` (or `{ r0 : Bool, r1 : U64, .. }`)
                if (sig_win.boolean()) {
                    param_types[0] = try self.types.makeOpenRecord(&.{
                        .{ .name = self.shared_fields[0], .typ = self.types.bool_id, .optional = false },
                    }, null);
                } else {
                    param_types[0] = try self.types.makeOpenRecord(&.{
                        .{ .name = self.shared_fields[0], .typ = self.types.bool_id, .optional = false },
                        .{ .name = self.shared_fields[1], .typ = self.types.u64_id, .optional = false },
                    }, null);
                }
                result_type = self.pickNonEffectfulPoolType(self.current_module, sig_win);
            },
            1 => {
                // Open tag union parameter `[A0, A1(U64), ..]`
                const p_u64 = try self.types.appendTypes(&.{self.types.u64_id});
                param_types[0] = try self.types.makeTagUnion(&.{
                    .{ .name = self.shared_tags[0], .payloads = .{} },
                    .{ .name = self.shared_tags[1], .payloads = p_u64 },
                }, true);
                result_type = self.pickNonEffectfulPoolType(self.current_module, sig_win);
            },
            2 => {
                // Function returning `Try(Ok, [A0, A1(Str), ..])` (open error union + `?` widening!)
                param_types[0] = self.pickNonEffectfulPoolType(self.current_module, sig_win);
                const p_str = try self.types.appendTypes(&.{self.types.str_id});
                const open_err = try self.types.makeTagUnion(&.{
                    .{ .name = self.shared_tags[0], .payloads = .{} },
                    .{ .name = self.shared_tags[1], .payloads = p_str },
                }, true);
                const ok_t = self.pickNonEffectfulPoolType(self.current_module, sig_win);
                result_type = try self.types.makeTry(ok_t, open_err);
            },
            else => unreachable,
        }
    } else if (flavor <= 9) {
        // Unannotated module method (concrete or polymorphic) to exercise type inference.
        unannotated = true;
        arity = 1;
        unannotated_kind = sig_win.intRangeAtMost(u8, 0, 5);
        switch (unannotated_kind) {
            0 => {
                param_types[0] = self.types.u64_id;
                result_type = self.types.u64_id;
            },
            1 => {
                param_types[0] = self.types.str_id;
                result_type = self.types.str_id;
            },
            2 => {
                param_types[0] = self.types.bool_id;
                result_type = self.types.bool_id;
            },
            3 => {
                // Polymorphic `|v0| (v0, v0)` -> `a0 -> (a0, a0)`
                generic_var_count = 1;
                const tv0 = try self.types.makeTypeVar(0);
                param_types[0] = tv0;
                result_type = try self.types.makeTuple(&.{ tv0, tv0 });
            },
            4 => {
                // Polymorphic `|v0| [v0]` -> `a0 -> List(a0)`
                generic_var_count = 1;
                const tv0 = try self.types.makeTypeVar(0);
                param_types[0] = tv0;
                result_type = try self.types.makeList(tv0);
            },
            5 => {
                // Polymorphic `|v0| Str.inspect(v0)` -> `a0 -> Str`
                generic_var_count = 1;
                const tv0 = try self.types.makeTypeVar(0);
                param_types[0] = tv0;
                result_type = self.types.str_id;
            },
            else => unreachable,
        }
    } else {
        // Standard concrete method (pure or effectful when not eval_safe).
        arity = sig_win.intRangeAtMost(u8, 1, max_method_arity);
        for (0..arity) |i| {
            const p = self.pickPoolType(self.current_module, sig_win);
            param_types[i] = if (!effectful and self.types.containsEffectfulFunc(p))
                self.pickNonEffectfulPoolType(self.current_module, sig_win)
            else
                p;
        }
        const res = self.pickPoolType(self.current_module, sig_win);
        result_type = if (!effectful and self.types.containsEffectfulFunc(res))
            self.pickNonEffectfulPoolType(self.current_module, sig_win)
        else
            res;
    }

    const method: Method = .{
        .symbol = method_sym,
        .module = self.current_module,
        .effectful = effectful,
        .generic_var_count = generic_var_count,
        .where_kind = where_kind,
        .is_recursive = is_recursive,
        .has_open_row = has_open_row,
        .param_types = param_types,
        .arity = arity,
        .result_type = result_type,
    };
    const visible_methods = self.method_count;

    // Emit method type annotation (unless this is an unannotated method).
    if (!unannotated) {
        try self.writeIndent(1);
        try self.writeMethodSymbol(method);
        try self.write(" : ");
        for (0..arity) |i| {
            if (i > 0) try self.write(", ");
            try self.writeTypeOrError(param_types[i], true, sig_win);
        }
        try self.write(if (effectful) " => " else " -> ");
        try self.writeTypeOrError(result_type, true, sig_win);
        try self.writeWhereClause(where_kind);
        try self.write("\n");
    }

    // Emit method definition.
    try self.writeIndent(1);
    try self.writeMethodSymbol(method);
    try self.write(" = |");
    var ctx = self.module_values.withEffectful(effectful);
    var param_syms: [max_method_arity]Symbol = undefined;
    for (0..arity) |i| {
        if (i > 0) try self.write(", ");
        if (is_recursive or unannotated or where_kind != .none or has_open_row) {
            const arg = syms.fresh(.value);
            param_syms[i] = arg;
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, arg, param_types[i]);
            ctx = ctx.extend(arg, param_types[i]);
        } else {
            ctx = try self.writeParamPattern(param_types[i], ctx, body_win, syms);
            param_syms[i] = .{ .kind = .value, .id = 0 };
        }
    }
    try self.write("| ");

    const fuel = body_win.intRangeAtMost(u8, 1, 3);
    if (is_recursive) {
        try self.writeRecursiveMethodBody(method, param_syms[0..arity], ctx, fuel, visible_methods, body_win, syms);
    } else if (unannotated) {
        try self.writeUnannotatedMethodBody(unannotated_kind, param_syms[0], ctx, fuel, visible_methods, body_win, syms);
    } else if (where_kind != .none) {
        try self.writeWhereMethodBody(where_kind, param_syms[0], result_type, ctx, fuel, visible_methods, body_win, syms);
    } else if (has_open_row and self.types.get(param_types[0]) == .record and self.types.get(param_types[0]).record.open) {
        try self.writeOpenRecordMethodBody(param_syms[0], param_types[0], result_type, ctx, fuel, visible_methods, body_win, syms);
    } else if (has_open_row and self.types.get(param_types[0]) == .tag_union and self.types.get(param_types[0]).tag_union.open) {
        try self.writeOpenTagUnionMethodBody(param_syms[0], param_types[0], result_type, ctx, fuel, visible_methods, body_win, syms);
    } else {
        try Statements.writeBlockBody(self, result_type, ctx, fuel, visible_methods, true, body_win, syms);
    }
    try self.write("\n");

    self.methods[self.method_count] = method;
    self.method_count += 1;
}

fn writeWhereClause(self: *Self, where_kind: WhereKind) std.mem.Allocator.Error!void {
    switch (where_kind) {
        .none => {},
        .is_eq => {
            try self.write(" where [");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(".is_eq : ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(", ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(" -> Bool]");
        },
        .hash_eq => {
            try self.write(" where [");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(".is_eq : ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(", ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(" -> Bool, ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(".to_hash : ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(", Hasher -> Hasher]");
        },
        .to_str => {
            try self.write(" where [");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(".to_str : ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(" -> Str]");
        },
        .to_inspect => {
            try self.write(" where [");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(".to_inspect : ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, 0);
            try self.write(" -> Str]");
        },
    }
}

fn writeRecursiveMethodBody(
    self: *Self,
    method: Method,
    param_syms: []const Symbol,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const fuel_sym = param_syms[0];
    const rec_sym = syms.fresh(.value);
    try self.write("if ");
    try self.writeSymbol(fuel_sym);
    try self.write(" == 0.U64 {\n");
    try self.writeIndent(2);
    try self.genExpr(method.result_type, ctx, if (fuel > 1) fuel - 1 else 0, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("} else {\n");
    try self.writeIndent(2);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, rec_sym, method.result_type);
    try self.write(" = ");
    try self.writeSymbol(self.modules[method.module].root_symbol);
    try self.write(".");
    try self.writeMethodSymbol(method);
    try self.write("(U64.minus_wrap(");
    try self.writeSymbol(fuel_sym);
    try self.write(", 1.U64)");
    for (1..method.arity) |i| {
        try self.write(", ");
        try self.genExpr(method.param_types[i], ctx, 0, visible_methods, reader, syms);
    }
    try self.write(")\n");
    try self.writeIndent(2);
    const rec_ctx = ctx.extend(rec_sym, method.result_type);
    try self.genExpr(method.result_type, rec_ctx, if (fuel > 1) fuel - 1 else 0, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn writeUnannotatedMethodBody(
    self: *Self,
    kind: u8,
    arg_sym: Symbol,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    switch (kind) {
        0 => {
            try self.write("U64.plus_wrap(");
            try self.writeSymbol(arg_sym);
            try self.write(", ");
            try self.genExpr(self.types.u64_id, ctx, if (fuel > 0) fuel - 1 else 0, visible_methods, reader, syms);
            try self.write(")");
        },
        1 => {
            try self.write("Str.concat(");
            try self.writeSymbol(arg_sym);
            try self.write(", ");
            try self.genExpr(self.types.str_id, ctx, if (fuel > 0) fuel - 1 else 0, visible_methods, reader, syms);
            try self.write(")");
        },
        2 => {
            try self.write("Bool.not(");
            try self.writeSymbol(arg_sym);
            try self.write(")");
        },
        3 => {
            try self.write("(");
            try self.writeSymbol(arg_sym);
            try self.write(", ");
            try self.writeSymbol(arg_sym);
            try self.write(")");
        },
        4 => {
            try self.write("[");
            try self.writeSymbol(arg_sym);
            try self.write("]");
        },
        5 => {
            try self.write("Str.inspect(");
            try self.writeSymbol(arg_sym);
            try self.write(")");
        },
        else => unreachable,
    }
}

/// A method without an annotation whose one or two parameters are closed rows
/// its body infers, by matching on every tag or on every field.
fn writeInferredRowMethod(self: *Self, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.method_count >= self.methods.len) return;
    const arity = reader.intRangeAtMost(u8, 1, 2);
    var method: Method = .{
        .symbol = syms.fresh(.function),
        .module = self.current_module,
        .effectful = false,
        .generic_var_count = 0,
        .infers_rows = true,
        .param_types = undefined,
        .arity = arity,
        .result_type = self.types.str_id,
    };
    var params: [max_method_arity]Symbol = undefined;
    try self.writeIndent(1);
    try self.writeMethodSymbol(method);
    try self.write(" = |");
    for (0..arity) |i| {
        if (i > 0) try self.write(", ");
        params[i] = syms.fresh(.value);
        method.param_types[i] = try self.rowShapeType(row_shapes[reader.intRangeLessThan(usize, 0, row_shapes.len)]);
        try self.writeSymbol(params[i]);
    }
    try self.write("| ");
    if (arity == 2) try self.write("Str.concat(");
    for (0..arity) |i| {
        if (i > 0) try self.write(", ");
        try self.writeInferredRowMatch(params[i], method.param_types[i], reader, syms);
    }
    if (arity == 2) try self.write(")");
    try self.write("\n");

    self.methods[self.method_count] = method;
    self.method_count += 1;
}

/// A `Str` match on `param` that determines the whole row `row_type`.
fn writeInferredRowMatch(self: *Self, param: Symbol, row_type: TypeId, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    try self.write("match ");
    try self.writeSymbol(param);
    try self.write(" {\n");
    switch (self.types.get(row_type)) {
        .tag_union => |row| for (0..row.tags.len) |i| {
            try self.writeIndent(2);
            try self.writeSymbol(self.types.tags.items[row.tags.start + i].name);
            try self.write(" => ");
            try Literals.writePrimitiveLiteral(&self.types, self.currentOutput(), self.allocator, reader, self.types.str_id);
            try self.write("\n");
        },
        .record => |row| {
            const fields = self.types.fieldsOf(row.fields);
            var names: [Types.max_record_fields]Symbol = undefined;
            try self.writeIndent(2);
            try self.write("{ ");
            for (fields, 0..) |field, i| {
                if (i > 0) try self.write(", ");
                names[i] = syms.fresh(.value);
                try self.writeSymbol(field.name);
                try self.write(": ");
                try self.writeSymbol(names[i]);
            }
            // The body fixes each field's type: the row's fields are a `U64`
            // and a `Str` in either order.
            try self.write(" } => Str.concat(");
            for (fields, 0..) |field, i| {
                if (i > 0) try self.write(", ");
                if (field.typ == self.types.str_id) {
                    try self.writeSymbol(names[i]);
                } else {
                    try self.write("U64.to_str(");
                    try self.writeSymbol(names[i]);
                    try self.write(")");
                }
            }
            try self.write(")\n");
        },
        else => unreachable, // `rowShapeType` makes one of these two
    }
    try self.writeIndent(1);
    try self.write("}");
}

/// For each method that infers its rows and is visible here, a list of calls
/// that each choose their arguments' types.
fn writeInferredRowUses(self: *Self, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const visible_methods = self.method_count;
    for (0..visible_methods) |index| {
        const method = self.methods[index];
        if (!method.infers_rows or !self.methodAccessible(method)) continue;
        try self.writeSymbol(syms.fresh(.value));
        try self.write(" = [");
        for (0..reader.intRangeAtMost(usize, 2, 3)) |i| {
            if (i > 0) try self.write(", ");
            try self.writeAssociatedCallWithTypes(method, method.param_types[0..method.arity], self.module_values, 0, visible_methods, reader, syms);
        }
        try self.write("]\n");
    }
}

/// The type to give an argument whose parameter is the inferred row
/// `row_type`: the row itself, or a visible module's nominal type over it.
fn chooseRowArgumentType(self: *Self, row_type: TypeId, reader: *FuzzReader) TypeId {
    const shape: RowShape = if (self.types.get(row_type) == .record) .record else .tag_union;
    var choices: [max_modules + 1]TypeId = undefined;
    choices[0] = row_type;
    var count: usize = 1;
    for (self.modules[0 .. @as(usize, self.current_module) + 1], 0..) |info, module| {
        if (module != self.current_module and (self.current_imports & moduleBit(module)) == 0) continue;
        choices[count] = info.row_nominals[@backingInt(shape)];
        count += 1;
    }
    return choices[reader.intRangeLessThan(usize, 0, count)];
}

/// Emit a body for a `where`-constrained generic method that actively uses its
/// constrained operation (`==`/`!=`, `Dict.insert`/`Set.contains`, `.to_str()`,
/// or `.to_inspect()`) before returning `result_type`.
fn writeWhereMethodBody(
    self: *Self,
    where_kind: WhereKind,
    arg0: Symbol,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    try self.write("{\n");
    var next_ctx = ctx;
    const tmp = syms.fresh(.value);
    switch (where_kind) {
        .none => unreachable,
        .is_eq => {
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" : Bool\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = ");
            if (reader.boolean()) {
                try self.writeSymbol(arg0);
                try self.write(" == ");
                try self.writeSymbol(arg0);
            } else {
                try self.write("List.contains([");
                try self.writeSymbol(arg0);
                try self.write("], ");
                try self.writeSymbol(arg0);
                try self.write(")");
            }
            try self.write("\n");
            next_ctx = next_ctx.extend(tmp, self.types.bool_id);
        },
        .hash_eq => {
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" : Bool\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = ");
            if (reader.boolean()) {
                try self.write("Dict.contains(Dict.insert(Dict.empty(), ");
                try self.writeSymbol(arg0);
                try self.write(", 1.U64), ");
                try self.writeSymbol(arg0);
                try self.write(")");
            } else {
                try self.write("Set.contains(Set.insert(Set.empty(), ");
                try self.writeSymbol(arg0);
                try self.write("), ");
                try self.writeSymbol(arg0);
                try self.write(")");
            }
            try self.write("\n");
            next_ctx = next_ctx.extend(tmp, self.types.bool_id);
        },
        .to_str => {
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" : Str\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = ");
            try self.writeSymbol(arg0);
            try self.write(".to_str()\n");
            next_ctx = next_ctx.extend(tmp, self.types.str_id);
        },
        .to_inspect => {
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" : Str\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = ");
            try self.writeSymbol(arg0);
            try self.write(".to_inspect()\n");
            next_ctx = next_ctx.extend(tmp, self.types.str_id);
        },
    }
    if (reader.intRangeAtMost(u8, 0, 2) == 0) {
        // Keep the polymorphic `.boxy` `arg0` value live across a mutable
        // `var` join/branch so ARC dismantle joins and `dyn.desc` slot
        // lifetimes are exercised on type-erased values.
        const tv0 = try self.types.makeTypeVar(0);
        const dyn_sym = syms.fresh(.mutable_var);
        try self.writeIndent(2);
        try self.write("var ");
        try self.writeSymbol(dyn_sym);
        try self.write(" = if (");
        if (where_kind == .is_eq or where_kind == .hash_eq) {
            try self.writeSymbol(tmp);
        } else {
            try self.write("Str.is_empty(");
            try self.writeSymbol(tmp);
            try self.write(")");
        }
        try self.write(") (");
        try self.writeSymbol(arg0);
        try self.write(") else (");
        try self.writeSymbol(arg0);
        try self.write(")\n");
        if (reader.boolean()) {
            try self.writeIndent(2);
            try self.write("if ");
            try self.genExpr(self.types.bool_id, next_ctx, 0, visible_methods, reader, syms);
            try self.write(" {\n");
            try self.writeIndent(3);
            try self.writeSymbol(dyn_sym);
            try self.write(" = ");
            try self.writeSymbol(arg0);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("}\n");
        }
        next_ctx = next_ctx.extend(dyn_sym, tv0);
    }
    try self.writeIndent(2);
    try self.genExpr(result_type, next_ctx, fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn writeOpenRecordMethodBody(
    self: *Self,
    rec_sym: Symbol,
    rec_type: TypeId,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const rec = self.types.get(rec_type).record;
    var next_ctx = ctx;
    try self.write("{\n");
    for (self.types.fieldsOf(rec.fields)) |f| {
        const tmp = syms.fresh(.value);
        try self.writeIndent(2);
        try self.writeSymbol(tmp);
        try self.write(" = ");
        try self.writeSymbol(rec_sym);
        try self.write(".");
        try self.writeSymbol(f.name);
        try self.write("\n");
        next_ctx = next_ctx.extend(tmp, f.typ);
    }
    try self.writeIndent(2);
    try self.genExpr(result_type, next_ctx, fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn writeOpenTagUnionMethodBody(
    self: *Self,
    tu_sym: Symbol,
    tu_type: TypeId,
    result_type: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const tu = self.types.get(tu_type).tag_union;
    try self.write("match ");
    try self.writeSymbol(tu_sym);
    try self.write(" {\n");
    for (0..tu.tags.len) |i| {
        const variant = self.types.tags.items[tu.tags.start + i];
        try self.writeIndent(2);
        const arm_ctx = try Patterns.writeTagPattern(&self.types, self.currentOutput(), self.allocator, syms, null, variant, .{}, ctx);
        try self.write(" => ");
        try self.genExpr(result_type, arm_ctx, if (fuel > 0) fuel - 1 else 0, visible_methods, reader, syms);
        try self.write("\n");
    }
    try self.writeIndent(2);
    try self.write("_ => ");
    try self.genExpr(result_type, ctx, if (fuel > 0) fuel - 1 else 0, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn writeOpaqueCtorCall(
    self: *Self,
    def: Types.NominalDef,
    type_args: []const TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const ctor = def.ctor_method.?;
    try self.writeSymbol(def.owner_root);
    try self.write(".");
    try self.writeSymbol(ctor);
    try self.write("(");
    for (type_args, 0..) |arg, i| {
        if (i > 0) try self.write(", ");
        try self.genExpr(arg, ctx, fuel, visible_methods, reader, syms);
    }
    try self.write(")");
}

fn writeOpaqueCtorMethods(self: *Self, module: u8, module_base: u32) std.mem.Allocator.Error!void {
    var syms = SymbolGen.initAt(module_base + ctor_id_offset + 100);
    const info = &self.modules[module];
    try self.writeOpaqueCtorMethod(info.root_nominal, &syms);
    for (info.nested_nominals[0..info.nested_count]) |nom_id| {
        try self.writeOpaqueCtorMethod(nom_id, &syms);
    }
}

fn writeOpaqueCtorMethod(self: *Self, def_id: NominalId, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const def = self.types.nominalDef(def_id);
    const ctor = def.ctor_method orelse return;
    var tv_args: [Types.max_type_vars]TypeId = undefined;
    var param_syms: [Types.max_type_vars]Symbol = undefined;
    var body_ctx = ExprContext.empty();

    for (0..def.type_param_count) |pi| {
        const tv = try self.types.makeTypeVar(@intCast(pi));
        tv_args[pi] = tv;
        const psym = syms.fresh(.value);
        param_syms[pi] = psym;
        body_ctx = body_ctx.extend(psym, tv);
    }
    const result_type = try self.types.makeNominal(def_id, tv_args[0..def.type_param_count]);

    try self.writeIndent(1);
    try self.writeSymbol(ctor);
    try self.write(" : ");
    if (def.type_param_count == 0) {
        try self.write("()");
    } else {
        for (0..def.type_param_count) |pi| {
            if (pi > 0) try self.write(", ");
            try TypeTable.writeTypeVarTo(self.currentOutput(), self.allocator, @intCast(pi));
        }
    }
    try self.write(" -> ");
    try self.writeType(result_type);
    try self.write("\n");

    try self.writeIndent(1);
    try self.writeSymbol(ctor);
    try self.write(" = |");
    for (0..def.type_param_count) |pi| {
        if (pi > 0) try self.write(", ");
        try self.writeSymbol(param_syms[pi]);
    }
    try self.write("| ");
    try Literals.writeZeroFuel(&self.types, self.currentOutput(), self.allocator, syms, result_type, body_ctx, def.module);
    try self.write("\n");
}

fn maybeEmitMutualMethodPair(self: *Self, module_base: u32) std.mem.Allocator.Error!void {
    var sig_win = self.reader.subWindow(method_sig_window_bytes);
    var body_win = self.reader.subWindow(method_body_window_bytes * 2);
    if (self.method_count + 2 > self.methods.len) return;
    // Non-zero exhaustion guard: exhausted FuzzReader reads 0 so skips.
    if (sig_win.intRangeAtMost(u8, 0, 2) == 0) return;

    var syms = SymbolGen.initAt(module_base + mutual_method_id_offset);
    const sym_a = syms.fresh(.function);
    const sym_b = syms.fresh(.function);

    const res_a = self.pickNonEffectfulPoolType(self.current_module, &sig_win);
    const res_b = self.pickNonEffectfulPoolType(self.current_module, &sig_win);
    const has_payload = sig_win.boolean();
    const arity: u8 = if (has_payload) 2 else 1;
    const payload_t: TypeId = if (has_payload) blk: {
        if (sig_win.boolean()) {
            const fn_res = self.pickNonEffectfulPoolType(self.current_module, &sig_win);
            break :blk try self.types.makeFunc(&.{self.types.u64_id}, fn_res, false);
        }
        break :blk self.pickNonEffectfulPoolType(self.current_module, &sig_win);
    } else self.types.u64_id;

    var params_a: [max_method_arity]TypeId = undefined;
    params_a[0] = self.types.u64_id;
    if (has_payload) params_a[1] = payload_t;

    const m_a: Method = .{
        .symbol = sym_a,
        .module = self.current_module,
        .effectful = false,
        .generic_var_count = 0,
        .where_kind = .none,
        .is_recursive = true,
        .has_open_row = false,
        .param_types = params_a,
        .arity = arity,
        .result_type = res_a,
    };
    const m_b: Method = .{
        .symbol = sym_b,
        .module = self.current_module,
        .effectful = false,
        .generic_var_count = 0,
        .where_kind = .none,
        .is_recursive = true,
        .has_open_row = false,
        .param_types = params_a,
        .arity = arity,
        .result_type = res_b,
    };

    // Fix `visible_methods` before generating `m_a`'s body so `genExpr` in
    // base cases never recursively calls `m_a` or `m_b` with fresh fuel.
    const visible_methods = self.method_count;
    self.methods[visible_methods] = m_a;
    self.methods[visible_methods + 1] = m_b;
    self.method_count = visible_methods + 2;

    try self.emitOneMutualMethod(m_a, m_b, visible_methods, &body_win, &syms);
    try self.emitOneMutualMethod(m_b, m_a, visible_methods, &body_win, &syms);
}

fn emitOneMutualMethod(
    self: *Self,
    me: Method,
    peer: Method,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    try self.writeIndent(1);
    try self.writeMethodSymbol(me);
    try self.write(" : ");
    for (0..me.arity) |i| {
        if (i > 0) try self.write(", ");
        try self.types.writeTypeInner(self.currentOutput(), self.allocator, me.param_types[i], true);
    }
    try self.write(" -> ");
    try self.types.writeTypeInner(self.currentOutput(), self.allocator, me.result_type, true);
    try self.write("\n");

    try self.writeIndent(1);
    try self.writeMethodSymbol(me);
    try self.write(" = |");
    var ctx = self.module_values.pure();
    var param_syms: [max_method_arity]Symbol = undefined;
    for (0..me.arity) |i| {
        if (i > 0) try self.write(", ");
        const arg = syms.fresh(.value);
        param_syms[i] = arg;
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, arg, me.param_types[i]);
        ctx = ctx.extend(arg, me.param_types[i]);
    }
    try self.write("| if ");
    try self.writeSymbol(param_syms[0]);
    try self.write(" == 0.U64 {\n");
    try self.writeIndent(2);
    try self.genExpr(me.result_type, ctx, 1, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("} else {\n");
    const next_fuel_sym = syms.fresh(.value);
    try self.writeIndent(2);
    try self.writeSymbol(next_fuel_sym);
    try self.write(" = if U64.is_gt(");
    try self.writeSymbol(param_syms[0]);
    try self.write(", 3.U64) 2.U64 else U64.minus_wrap(");
    try self.writeSymbol(param_syms[0]);
    try self.write(", 1.U64)\n");
    const rec_sym = syms.fresh(.value);
    try self.writeIndent(2);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, rec_sym, peer.result_type);
    try self.write(" = ");
    try self.writeSymbol(self.modules[peer.module].root_symbol);
    try self.write(".");
    try self.writeMethodSymbol(peer);
    try self.write("(");
    try self.writeSymbol(next_fuel_sym);
    if (me.arity >= 2) {
        try self.write(", ");
        if (reader.boolean()) {
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, param_syms[1], me.param_types[1]);
        } else {
            try self.genExpr(me.param_types[1], ctx, 0, visible_methods, reader, syms);
        }
    }
    try self.write(")\n");
    try self.writeIndent(2);
    const rec_ctx = ctx.extend(rec_sym, peer.result_type);
    try self.genExpr(me.result_type, rec_ctx, 1, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}\n");
}

fn maybeEmitMutualTopLevelFuncs(self: *Self, module_base: u32, id_offset: u32) std.mem.Allocator.Error!void {
    var win = self.reader.subWindow(top_value_window_bytes * 2);
    if (self.errors.hasBudget()) return;
    // Non-zero exhaustion guard: exhausted FuzzReader reads 0 so skips.
    if (win.intRangeAtMost(u8, 0, 3) != 1) return;

    var syms = SymbolGen.initAt(module_base + id_offset);
    const f_a = syms.fresh(.function);
    const f_b = syms.fresh(.function);
    const res_a = self.pickNonEffectfulPoolType(self.current_module, &win);
    const res_b = self.pickNonEffectfulPoolType(self.current_module, &win);
    const fn_a_type = try self.types.makeFunc(&.{self.types.u64_id}, res_a, false);
    const fn_b_type = try self.types.makeFunc(&.{self.types.u64_id}, res_b, false);
    const visible_methods = self.method_count;
    const base_ctx = self.module_values.pure();

    try self.emitOneMutualTopLevelFunc(f_a, fn_a_type, res_a, f_b, res_b, base_ctx, visible_methods, &win, &syms);
    try self.emitOneMutualTopLevelFunc(f_b, fn_b_type, res_b, f_a, res_a, base_ctx, visible_methods, &win, &syms);

    self.module_values = self.module_values.extend(f_a, fn_a_type).extend(f_b, fn_b_type);
}

fn emitOneMutualTopLevelFunc(
    self: *Self,
    me_sym: Symbol,
    me_type: TypeId,
    me_res: TypeId,
    peer_sym: Symbol,
    peer_res: TypeId,
    base_ctx: ExprContext,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const fuel_sym = syms.fresh(.value);
    const next_fuel_sym = syms.fresh(.value);
    const rec_sym = syms.fresh(.value);
    const body_ctx = base_ctx.extend(fuel_sym, self.types.u64_id);

    try self.writeSymbol(me_sym);
    try self.write(" : ");
    try self.writeType(me_type);
    try self.write("\n");
    try self.writeSymbol(me_sym);
    try self.write(" = |");
    try self.writeSymbol(fuel_sym);
    try self.write("| if ");
    try self.writeSymbol(fuel_sym);
    try self.write(" == 0.U64 {\n");
    try self.writeIndent(1);
    try self.genExpr(me_res, body_ctx, 1, visible_methods, reader, syms);
    try self.write("\n} else {\n");
    try self.writeIndent(1);
    try self.writeSymbol(next_fuel_sym);
    try self.write(" = if U64.is_gt(");
    try self.writeSymbol(fuel_sym);
    try self.write(", 3.U64) 2.U64 else U64.minus_wrap(");
    try self.writeSymbol(fuel_sym);
    try self.write(", 1.U64)\n");
    try self.writeIndent(1);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, rec_sym, peer_res);
    try self.write(" = ");
    try self.writeSymbol(peer_sym);
    try self.write("(");
    try self.writeSymbol(next_fuel_sym);
    try self.write(")\n");
    try self.writeIndent(1);
    try self.genExpr(me_res, body_ctx.extend(rec_sym, peer_res), 1, visible_methods, reader, syms);
    try self.write("\n}\n");
}

fn writeParamPattern(self: *Self, param_type: TypeId, ctx: ExprContext, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!ExprContext {
    if (!self.types.containsTypeVar(param_type) and self.errors.shouldInjectKind(.wrong_type, self.current_module, reader, 16)) {
        if (self.chooseOtherDestructurableType(param_type, reader)) |written| {
            self.recordTypeError(.{ .wrong_type = .{ .expected = param_type, .written = written } });
            return Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, written, ctx, self.current_module);
        }
    }
    // Avoid destructuring generic type_var params (they aren't destructurable)
    // and avoid destructuring if it would drop a needed type_var from scope.
    if (self.types.isDestructurable(param_type, self.current_module) and !self.types.containsTypeVar(param_type) and reader.boolean()) {
        return self.writeDestructurePatternOrError(param_type, ctx, reader, syms);
    }
    const arg = syms.fresh(.value);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, arg, param_type);
    return ctx.extend(arg, param_type);
}

/// Core expression generator: given an expected `TypeId`, lexical `ctx`, and
/// `fuel`, chooses among:
/// 1. A matching variable in scope (`ctx`);
/// 2. An introduction form determined by the head of `TypeTerm`;
/// 3. An elimination form whose result matches `typ` (method call with
///    unification/instantiation, function-value call, data-driven builtin call,
///    field/tuple access, `if`, `match`, optional field `.? ?? default`).
pub fn genExpr(self: *Self, expected: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.errors.hasBudget()) {
        if (try self.tryInjectExprError(expected, ctx, fuel, visible_methods, reader, syms)) return;
    }
    const typ = self.chooseWrittenType(expected, ctx, reader);
    if (fuel == 0) {
        if (ctx.chooseSymbol(typ, reader)) |sym| {
            if (reader.boolean()) {
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
                return;
            }
        }
        try Literals.writeZeroFuel(&self.types, self.currentOutput(), self.allocator, syms, typ, ctx, self.current_module);
        return;
    }

    // Category choice:
    // 0: variable in scope
    // 1..2: introduction form for head of TypeTerm
    // 3..6: elimination form (method call, builtin call, fn-val call, field/tuple, if, match, block)
    switch (reader.intRangeAtMost(u8, 0, 6)) {
        0 => {
            if (ctx.chooseSymbol(typ, reader)) |sym| {
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
                return;
            }
            try self.writeIntroForm(typ, ctx, fuel - 1, visible_methods, reader, syms);
        },
        1, 2 => try self.writeIntroForm(typ, ctx, fuel - 1, visible_methods, reader, syms),
        3 => {
            // Method call (associated or receiver) or function-value call in scope.
            if (reader.boolean() and try self.writeFuncVarCall(typ, ctx, fuel - 1, visible_methods, reader, syms)) return;
            if (try self.writeMethodCall(typ, ctx, fuel - 1, visible_methods, reader, syms)) return;
            try self.writeIntroForm(typ, ctx, fuel - 1, visible_methods, reader, syms);
        },
        4 => {
            // Data-driven builtin call from `Builtins.zig` (or `List.get` match).
            if (try self.writeBuiltinCall(typ, ctx, fuel - 1, visible_methods, reader, syms)) return;
            try self.writeIntroForm(typ, ctx, fuel - 1, visible_methods, reader, syms);
        },
        5 => {
            // Field access (required `.f` or optional `.?f ?? d`), tuple projection, or `if`.
            switch (reader.intRangeAtMost(u8, 0, 2)) {
                0 => if (try self.writeFieldAccessExpr(typ, ctx, fuel - 1, visible_methods, reader, syms)) return,
                1 => if (try self.writeTupleProjectionExpr(typ, ctx, fuel - 1, visible_methods, reader, syms)) return,
                2 => {
                    try self.writeIfExpr(typ, ctx, fuel - 1, visible_methods, reader, syms);
                    return;
                },
                else => unreachable,
            }
            try self.writeIfExpr(typ, ctx, fuel - 1, visible_methods, reader, syms);
        },
        6 => {
            // `match` elimination (nominal, structural tag union, Try, List, record, tuple, or List.get).
            if (try self.writeMatchElimExpr(typ, ctx, fuel - 1, visible_methods, reader, syms)) return;
            try self.writeIntroForm(typ, ctx, fuel - 1, visible_methods, reader, syms);
        },
        else => unreachable,
    }
}

/// Whether `typ`'s head constructor can be built componentwise in `ctx`
/// (as opposed to `typ` only being inhabited as a whole via a variable in `ctx`).
fn canConstructIntro(self: *const Self, typ: TypeId, ctx: ExprContext) bool {
    return switch (self.types.get(typ)) {
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .dict, .set => true,
        .type_var => false,
        .box_type => |e| self.types.isInhabited(e, ctx),
        .try_type => |tr| self.types.isInhabited(tr.ok, ctx) or self.types.isInhabited(tr.err, ctx),
        .tuple => |r| blk: {
            for (self.types.typesOf(r)) |e| {
                if (!self.types.isInhabited(e, ctx)) break :blk false;
            }
            break :blk true;
        },
        .record => |rec| blk: {
            for (self.types.fieldsOf(rec.fields)) |f| {
                if (!f.optional and !self.types.isInhabited(f.typ, ctx)) break :blk false;
            }
            break :blk true;
        },
        .tag_union => |tu| blk: {
            for (self.types.tagsOf(tu.tags)) |tag| {
                var ok = true;
                for (self.types.typesOf(tag.payloads)) |p| {
                    if (!self.types.isInhabited(p, ctx)) {
                        ok = false;
                        break;
                    }
                }
                if (ok) break :blk true;
            }
            break :blk false;
        },
        .nominal => false,
        .func => |f| blk: {
            var body_ctx = ctx.withEffectful(f.effectful);
            for (self.types.typesOf(f.params)) |p| {
                body_ctx = body_ctx.extend(.{ .kind = .value, .id = 0 }, p);
            }
            break :blk self.types.isInhabited(f.result, body_ctx);
        },
    };
}

/// Type-term-directed introduction form for `typ`.
fn writeIntroForm(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.types.containsTypeVar(typ) and !self.canConstructIntro(typ, ctx)) {
        const sym = ctx.chooseSymbol(typ, reader) orelse ctx.firstOfType(typ).?;
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
        return;
    }
    switch (self.types.get(typ)) {
        .bool => {
            if (fuel > 0 and reader.intRangeAtMost(u8, 0, 1) == 0) {
                const eq_typ = self.pickEqPoolType(self.current_module, reader);
                try self.write("(");
                try self.writeTypedExpr(eq_typ, ctx, fuel - 1, visible_methods, reader, syms);
                try self.write(if (reader.boolean()) ") == (" else ") != (");
                try self.genExpr(eq_typ, ctx, fuel - 1, visible_methods, reader, syms);
                try self.write(")");
                return;
            }
            try Literals.writePrimitiveLiteral(&self.types, self.currentOutput(), self.allocator, reader, typ);
        },
        .str => {
            if (self.errors.shouldInjectKind(.wrong_type_interpolation, self.current_module, reader, 6)) {
                try self.writeWrongTypeInterpolationExpr(ctx, fuel, visible_methods, reader, syms);
                return;
            }
            if (fuel > 0) {
                switch (reader.intRangeAtMost(u8, 0, 4)) {
                    0 => {
                        // `Str.inspect(...)` on an arbitrary concrete type from the pool!
                        const target = self.pickNonEffectfulPoolType(self.current_module, reader);
                        try self.write("Str.inspect(");
                        try self.writeTypedExpr(target, ctx, fuel - 1, visible_methods, reader, syms);
                        try self.write(")");
                        return;
                    },
                    1 => {
                        // `Json.to_str(...)` on an arbitrary JSON-encodable type from the pool!
                        if (Builtins.has_json_to_str) {
                            if (self.pickJsonEncodablePoolType(self.current_module, reader)) |target| {
                                try self.write("Json.to_str(");
                                try self.writeTypedExpr(target, ctx, fuel - 1, visible_methods, reader, syms);
                                try self.write(")");
                                return;
                            }
                        }
                    },
                    2 => {
                        // String interpolation capturing a `Str` local.
                        if (ctx.chooseSymbol(self.types.str_id, reader)) |str_sym| {
                            try self.write("\"");
                            try Literals.writeStringChars(self.currentOutput(), self.allocator, reader, reader.intRangeAtMost(u8, 0, 3));
                            try self.write("${");
                            try self.writeSymbol(str_sym);
                            try self.write("}");
                            try Literals.writeStringChars(self.currentOutput(), self.allocator, reader, reader.intRangeAtMost(u8, 0, 3));
                            try self.write("\"");
                            return;
                        }
                    },
                    else => {},
                }
            }
            try Literals.writePrimitiveLiteral(&self.types, self.currentOutput(), self.allocator, reader, typ);
        },
        .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => {
            try Literals.writePrimitiveLiteral(&self.types, self.currentOutput(), self.allocator, reader, typ);
        },
        .list => |elem| {
            const count = if (self.types.isInhabited(elem, ctx)) reader.intRangeAtMost(usize, 0, 3) else 0;
            try self.write("[");
            for (0..count) |i| {
                if (i > 0) try self.write(", ");
                try self.genExpr(elem, ctx, fuel, visible_methods, reader, syms);
            }
            try self.write("]");
        },
        .box_type => |elem| {
            try self.write("Box.box(");
            try self.genExpr(elem, ctx, fuel, visible_methods, reader, syms);
            try self.write(")");
        },
        .try_type => |tr| {
            const ok_ok = self.types.isInhabited(tr.ok, ctx);
            const err_ok = self.types.isInhabited(tr.err, ctx);
            const emit_ok = if (ok_ok and err_ok) reader.boolean() else ok_ok;
            if (emit_ok) {
                try self.write("Ok(");
                try self.genExpr(tr.ok, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
            } else {
                try self.write("Err(");
                try self.genExpr(tr.err, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
            }
        },
        .dict => |d| {
            if (self.types.isHashableEq(d.key) and self.types.isInhabited(d.key, ctx) and self.types.isInhabited(d.value, ctx) and reader.boolean()) {
                try self.write("Dict.single(");
                if (self.types.get(d.key) == .dict or self.types.get(d.key) == .set) {
                    try self.writeTypedExpr(d.key, ctx, fuel, visible_methods, reader, syms);
                } else {
                    try self.genExpr(d.key, ctx, fuel, visible_methods, reader, syms);
                }
                try self.write(", ");
                try self.genExpr(d.value, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
            } else {
                try self.write("Dict.empty()");
            }
        },
        .set => |elem| {
            if (self.types.isHashableEq(elem) and self.types.isInhabited(elem, ctx) and reader.boolean()) {
                try self.write("Set.single(");
                if (self.types.get(elem) == .dict or self.types.get(elem) == .set) {
                    try self.writeTypedExpr(elem, ctx, fuel, visible_methods, reader, syms);
                } else {
                    try self.genExpr(elem, ctx, fuel, visible_methods, reader, syms);
                }
                try self.write(")");
            } else {
                try self.write("Set.empty()");
            }
        },
        .tuple => |range| {
            try self.write("(");
            for (0..range.len) |i| {
                if (i > 0) try self.write(", ");
                const elem = self.types.types.items[range.start + i];
                try self.genExpr(elem, ctx, fuel, visible_methods, reader, syms);
            }
            try self.write(")");
        },
        .record => |rec| {
            const range = rec.fields;
            // Occasionally emit a record update `{ ..r, f: v }`.
            if (!rec.open and fuel > 0 and reader.intRangeAtMost(u8, 0, 2) == 0) {
                try self.writeRecordUpdateExpr(typ, range, .{}, ctx, fuel - 1, visible_methods, reader, syms);
                return;
            }
            const field_fault = self.errors.chooseFieldFault(self.current_module, self.hasRequiredField(range), reader, 10);
            if (field_fault != .none) {
                try self.writeFaultyRecordLiteral(null, range, .{}, field_fault, ctx, fuel, visible_methods, reader, syms);
                return;
            }
            try self.write("{ ");
            for (0..range.len) |i| {
                if (i > 0) try self.write(", ");
                const field = self.types.fields.items[range.start + i];
                try self.writeSymbol(field.name);
                try self.write(": ");
                if (field.optional) {
                    try self.writeOptionalFieldValue(field.typ, ctx, fuel, visible_methods, reader, syms, false);
                } else {
                    try self.writeRequiredFieldValue(field.typ, ctx, fuel, visible_methods, reader, syms);
                }
            }
            try self.write(" }");
        },
        .tag_union => |tu| {
            var inhabited_indices: [Types.max_tag_variants]usize = undefined;
            var count: usize = 0;
            for (0..tu.tags.len) |i| {
                const tag = self.types.tags.items[tu.tags.start + i];
                var ok = true;
                for (0..tag.payloads.len) |pi| {
                    const ptyp = self.types.types.items[tag.payloads.start + pi];
                    if (!self.types.isInhabited(ptyp, ctx)) {
                        ok = false;
                        break;
                    }
                }
                if (ok) {
                    inhabited_indices[count] = i;
                    count += 1;
                }
            }
            const chosen_idx = inhabited_indices[reader.intRangeLessThan(usize, 0, count)];
            const tag = self.types.tags.items[tu.tags.start + chosen_idx];
            try self.writeTagConstructor(null, tag, .{}, ctx, fuel, visible_methods, reader, syms);
        },
        .nominal => |n| {
            const def = self.types.nominalDef(n.def);
            if (!self.types.canLiftNominal(n.def, self.current_module)) {
                try self.writeOpaqueCtorCall(def, self.types.typesOf(n.type_args), ctx, fuel, visible_methods, reader, syms);
                return;
            }
            const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
            switch (def.kind) {
                .record => |fr| {
                    if (fuel > 0 and reader.intRangeAtMost(u8, 0, 3) == 0) {
                        try self.writeRecordUpdateExpr(typ, fr, subst, ctx, fuel - 1, visible_methods, reader, syms);
                        return;
                    }
                    const field_fault = self.errors.chooseFieldFault(self.current_module, self.hasRequiredField(fr), reader, 10);
                    if (field_fault != .none) {
                        try self.writeFaultyRecordLiteral(n.def, fr, subst, field_fault, ctx, fuel, visible_methods, reader, syms);
                        return;
                    }
                    try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, n.def);
                    try self.write(".{ ");
                    var wrote: usize = 0;
                    for (0..fr.len) |i| {
                        const field = self.types.fields.items[fr.start + i];
                        const ftyp = try self.types.substitute(field.typ, subst);
                        if (field.optional) {
                            // Nominal records may omit, unset (`_`), or supply optional fields.
                            if (!reader.boolean()) continue;
                            if (wrote > 0) try self.write(", ");
                            try self.writeSymbol(field.name);
                            try self.write(": ");
                            try self.writeOptionalFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms, true);
                            wrote += 1;
                        } else {
                            if (wrote > 0) try self.write(", ");
                            try self.writeSymbol(field.name);
                            try self.write(": ");
                            try self.writeRequiredFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms);
                            wrote += 1;
                        }
                    }
                    try self.write(" }");
                },
                .tag_union => |tr| {
                    if (self.errors.shouldInjectKind(.unknown_nominal_tag, self.current_module, reader, 10)) {
                        try self.writeUnknownNominalTagFor(n.def, ctx, fuel, visible_methods, reader, syms);
                        return;
                    }
                    const chosen_idx: usize = if (def.is_recursive and fuel == 0) 0 else blk: {
                        var inhabited_indices: [Types.max_tag_variants]usize = undefined;
                        var count: usize = 0;
                        for (0..tr.len) |i| {
                            const tag = self.types.tags.items[tr.start + i];
                            var ok = true;
                            for (0..tag.payloads.len) |pi| {
                                const raw_ptyp = self.types.types.items[tag.payloads.start + pi];
                                const ptyp = try self.types.substitute(raw_ptyp, subst);
                                if (!self.types.isInhabited(ptyp, ctx)) {
                                    ok = false;
                                    break;
                                }
                            }
                            if (ok) {
                                inhabited_indices[count] = i;
                                count += 1;
                            }
                        }
                        break :blk inhabited_indices[reader.intRangeLessThan(usize, 0, count)];
                    };
                    const next_fuel = if (def.is_recursive and fuel > 0) fuel - 1 else fuel;
                    const tag = self.types.tags.items[tr.start + chosen_idx];
                    try self.writeTagConstructor(n.def, tag, subst, ctx, next_fuel, visible_methods, reader, syms);
                },
            }
        },
        .func => |f| {
            var body_ctx = ctx.withEffectful(f.effectful);
            try self.write("|");
            for (0..f.params.len) |i| {
                if (i > 0) try self.write(", ");
                const ptyp = self.types.types.items[f.params.start + i];
                const sym = syms.fresh(.value);
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, ptyp);
                body_ctx = body_ctx.extend(sym, ptyp);
            }
            try self.write("| ");
            // Bias closures to actively capture outer locals (including refcounted
            // `Str`/`List`/records) when an outer local matches `f.result` or is
            // a `Str` we can combine into the closure body!
            if (ctx.arity > 0 and reader.boolean()) {
                if (ctx.chooseSymbol(f.result, reader)) |captured| {
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, captured, f.result);
                    return;
                }
                if (f.result == self.types.str_id) {
                    if (ctx.chooseSymbol(self.types.str_id, reader)) |captured_str| {
                        try self.write("Str.concat(");
                        try self.writeSymbol(captured_str);
                        try self.write(", ");
                        try self.genExpr(self.types.str_id, body_ctx, if (fuel > 0) fuel - 1 else 0, visible_methods, reader, syms);
                        try self.write(")");
                        return;
                    }
                }
            }
            try self.genExpr(f.result, body_ctx, fuel, visible_methods, reader, syms);
        },
        .type_var => {
            const sym = ctx.chooseSymbol(typ, reader) orelse ctx.firstOfType(typ).?;
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
        },
    }
}

fn writeRecordUpdateExpr(
    self: *Self,
    rec_type: TypeId,
    fields_range: Types.FieldRange,
    subst: Substitution,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    // Prefer direct `{ ..r, f0: v0 }` when a matching record variable `r` is in scope!
    if (ctx.chooseSymbol(rec_type, reader)) |rec_sym| {
        try self.write("{ ..");
        try self.writeSymbol(rec_sym);
    } else {
        try self.write("{ ..(");
        try self.genExpr(rec_type, ctx, fuel, visible_methods, reader, syms);
        try self.write(")");
    }
    const update_idx = reader.intRangeLessThan(usize, 0, fields_range.len);
    const field = self.types.fields.items[fields_range.start + update_idx];
    const ftyp = try self.types.substitute(field.typ, subst);
    try self.write(", ");
    try self.writeSymbol(field.name);
    try self.write(": ");
    if (field.optional) {
        try self.writeOptionalFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms, true);
    } else {
        try self.writeRequiredFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms);
    }
    // Occasionally update a second distinct field too (`{ ..r, f0: v0, f1: v1 }`).
    if (fields_range.len >= 2 and reader.boolean()) {
        const idx2 = (update_idx + 1) % fields_range.len;
        const field2 = self.types.fields.items[fields_range.start + idx2];
        const ftyp2 = try self.types.substitute(field2.typ, subst);
        try self.write(", ");
        try self.writeSymbol(field2.name);
        try self.write(": ");
        if (field2.optional) {
            try self.writeOptionalFieldValue(ftyp2, ctx, fuel, visible_methods, reader, syms, true);
        } else {
            try self.writeRequiredFieldValue(ftyp2, ctx, fuel, visible_methods, reader, syms);
        }
    }
    try self.write(" }");
}

fn writeRequiredFieldValue(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (self.errors.shouldInjectKind(.unset_of_required_field, self.current_module, reader, 12)) {
        self.recordTypeError(.unset_of_required_field);
        try self.write("_");
        return;
    }
    try self.genExpr(typ, ctx, fuel, visible_methods, reader, syms);
}

fn writeOptionalFieldValue(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen, allow_unset: bool) std.mem.Allocator.Error!void {
    if (!self.types.isInhabited(typ, ctx) or (allow_unset and reader.boolean())) {
        try self.write("_");
        return;
    }
    try self.genExpr(typ, ctx, fuel, visible_methods, reader, syms);
}

/// Eliminate a function-typed variable in `ctx` whose result type equals `result_type`.
fn writeFuncVarCall(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    var indices: [Types.max_context_values]usize = undefined;
    var count: usize = 0;
    for (0..ctx.arity) |i| {
        const term = self.types.get(ctx.arg_types[i]);
        if (term != .func) continue;
        if (term.func.effectful and !ctx.effectful) continue;
        if (term.func.result != result_type) continue;
        var all_inhabited = true;
        for (self.types.typesOf(term.func.params)) |p| {
            if (!self.types.isInhabited(p, ctx)) {
                all_inhabited = false;
                break;
            }
        }
        if (!all_inhabited) continue;
        indices[count] = i;
        count += 1;
    }
    if (count == 0) return false;

    const chosen = indices[reader.intRangeLessThan(usize, 0, count)];
    const fn_sym = ctx.args[chosen];
    const fn_typ = ctx.arg_types[chosen];
    const f = self.types.get(fn_typ).func;

    const arity_fault = self.errors.chooseArityFault(self.current_module, f.params.len >= 1, reader, 16);
    if (arity_fault != .none) self.recordTypeError(.wrong_arity);
    const emit_len: usize = if (arity_fault == .too_few) f.params.len - 1 else f.params.len;

    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, fn_sym, fn_typ);
    try self.write("(");
    for (0..emit_len) |i| {
        if (i > 0) try self.write(", ");
        const ptyp = self.types.types.items[f.params.start + i];
        try self.genExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
    }
    if (arity_fault == .too_many) {
        if (emit_len > 0) try self.write(", ");
        const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
    }
    try self.write(")");
    return true;
}

/// Call a visible method (same module or imported earlier module) whose result
/// unifies with `result_type`. Supports both associated (`Mod.f(...)`) and
/// receiver (`recv.f(...)`) syntax as well as generic instantiation.
fn writeMethodCall(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    if (reader.boolean() and try self.writeReceiverMethodCall(result_type, ctx, fuel, visible_methods, reader, syms)) return true;
    return self.writeAssociatedMethodCall(result_type, ctx, fuel, visible_methods, reader, syms, false);
}

const InstantiatedMethod = struct {
    method: Method,
    param_types: [max_method_arity]TypeId,
    result_type: TypeId,
};

fn matchAndInstantiateMethod(
    self: *Self,
    method: Method,
    expected_result: TypeId,
    ctx: ExprContext,
    reader: *FuzzReader,
) std.mem.Allocator.Error!?InstantiatedMethod {
    if (method.effectful and !ctx.effectful) return null;
    if (method.has_open_row) return null;
    if (!self.methodAccessible(method)) return null;

    var subst: Substitution = .{};
    if (!self.types.matchPattern(method.result_type, expected_result, &subst)) return null;

    // Enforce any `where` constraint on type variable 0!
    if (method.where_kind != .none) {
        if (subst.bindings[0]) |bound| {
            if (!self.satisfiesWhere(bound, method.where_kind)) return null;
        } else {
            subst.bindings[0] = self.pickPoolTypeForWhere(self.current_module, method.where_kind, reader) orelse return null;
        }
    }

    // Instantiate any remaining unbound generic variables on the callee.
    for (0..method.generic_var_count) |v| {
        if (subst.bindings[v] == null) {
            subst.bindings[v] = self.pickNonEffectfulPoolType(self.current_module, reader);
        }
    }

    var inst: InstantiatedMethod = .{
        .method = method,
        .param_types = undefined,
        .result_type = expected_result,
    };
    for (0..method.arity) |i| {
        const pt = try self.types.substitute(method.param_types[i], subst);
        if (!self.types.isInhabited(pt, ctx)) return null;
        if (!self.types.isAccessibleFrom(pt, self.current_module, self.current_imports)) return null;
        inst.param_types[i] = pt;
    }
    return inst;
}

pub fn instantiateForDirectCall(self: *Self, method: Method, reader: *FuzzReader) std.mem.Allocator.Error!InstantiatedMethod {
    var subst: Substitution = .{};
    for (0..method.generic_var_count) |v| {
        if (v == 0 and method.where_kind != .none) {
            subst.bindings[v] = self.pickPoolTypeForWhere(self.current_module, method.where_kind, reader) orelse self.types.u64_id;
        } else {
            subst.bindings[v] = self.pickNonEffectfulPoolType(self.current_module, reader);
        }
    }
    var inst: InstantiatedMethod = .{
        .method = method,
        .param_types = undefined,
        .result_type = try self.types.substitute(method.result_type, subst),
    };
    for (0..method.arity) |i| {
        inst.param_types[i] = try self.types.substitute(method.param_types[i], subst);
    }
    return inst;
}

fn methodAccessible(self: *const Self, method: Method) bool {
    if (method.module != self.current_module) {
        if ((self.current_imports & moduleBit(method.module)) == 0) return false;
    }
    if (!self.types.isAccessibleFrom(method.result_type, self.current_module, self.current_imports)) return false;
    for (method.param_types[0..method.arity]) |p| {
        if (!self.types.isAccessibleFrom(p, self.current_module, self.current_imports)) return false;
    }
    return true;
}

fn hasCallableMethod(self: *const Self, result_type: TypeId, allow_effectful: bool, visible_methods: usize) bool {
    for (self.methods[0..visible_methods]) |method| {
        if (method.effectful and !allow_effectful) continue;
        if (method.has_open_row) continue;
        if (!self.methodAccessible(method)) continue;
        var subst: Substitution = .{};
        if (self.types.matchPattern(method.result_type, result_type, &subst)) {
            if (method.where_kind != .none) {
                if (subst.bindings[0]) |bound| {
                    if (!self.satisfiesWhere(bound, method.where_kind)) continue;
                }
            }
            return true;
        }
    }
    return false;
}

pub fn chooseEffectfulMethod(self: *const Self, visible_methods: usize, reader: *FuzzReader) ?Method {
    var indices: [max_methods]usize = undefined;
    var count: usize = 0;
    for (self.methods[0..visible_methods], 0..) |method, idx| {
        if (!method.effectful) continue;
        if (!self.methodAccessible(method)) continue;
        indices[count] = idx;
        count += 1;
    }
    if (count == 0) return null;
    return self.methods[indices[reader.intRangeLessThan(usize, 0, count)]];
}

fn writeAssociatedMethodCall(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen, require_monomorphic_result: bool) std.mem.Allocator.Error!bool {
    var candidates: [max_methods]usize = undefined;
    var count: usize = 0;
    for (self.methods[0..visible_methods], 0..) |method, idx| {
        if (method.effectful and !ctx.effectful) continue;
        if (method.has_open_row) continue;
        if (!self.methodAccessible(method)) continue;
        if (require_monomorphic_result and self.types.collectTypeVars(method.result_type) != 0) continue;
        var subst: Substitution = .{};
        if (self.types.matchPattern(method.result_type, result_type, &subst)) {
            candidates[count] = idx;
            count += 1;
        }
    }
    if (count == 0) return false;

    const chosen = self.methods[candidates[reader.intRangeLessThan(usize, 0, count)]];
    const inst = (try self.matchAndInstantiateMethod(chosen, result_type, ctx, reader)) orelse return false;
    try self.writeAssociatedCallWithTypes(inst.method, inst.param_types[0..inst.method.arity], ctx, fuel, visible_methods, reader, syms);
    return true;
}

pub fn writeAssociatedCallWithTypes(
    self: *Self,
    method: Method,
    param_types: []const TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const arity_fault = self.errors.chooseArityFault(self.current_module, param_types.len >= 1, reader, 16);
    if (arity_fault != .none) self.recordTypeError(.wrong_arity);
    const emit_len: usize = if (arity_fault == .too_few) param_types.len - 1 else param_types.len;

    try self.writeSymbol(self.modules[method.module].root_symbol);
    try self.write(".");
    try self.writeMethodSymbol(method);
    try self.write("(");
    for (param_types[0..emit_len], 0..) |ptyp, i| {
        if (i > 0) try self.write(", ");
        // For bounded recursive methods, ALWAYS pass a small countdown literal `0..3`
        // for param 0 so every recursive call strictly terminates!
        if (method.is_recursive and i == 0) {
            try self.currentOutput().print(self.allocator, "{d}.U64", .{reader.intRangeAtMost(u8, 0, 3)});
            continue;
        }
        if (method.infers_rows) {
            try self.writeTypedExpr(self.chooseRowArgumentType(ptyp, reader), ctx, fuel, visible_methods, reader, syms);
            continue;
        }
        const pvars = self.types.collectTypeVars(method.param_types[i]);
        const needs_typed = (pvars != 0) and !self.types.containsTypeVar(ptyp);
        if (needs_typed) {
            try self.writeTypedExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        } else {
            try self.genExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        }
    }
    if (arity_fault == .too_many) {
        if (emit_len > 0) try self.write(", ");
        const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
    }
    try self.write(")");
}

fn writeReceiverMethodCall(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    const root_type = self.modules[self.current_module].root_type;
    var candidates: [max_methods]usize = undefined;
    var count: usize = 0;
    for (self.methods[0..visible_methods], 0..) |method, idx| {
        if (method.module != self.current_module) continue;
        if (method.effectful and !ctx.effectful) continue;
        if (method.has_open_row or method.is_recursive) continue;
        if (method.arity == 0 or method.param_types[0] != root_type) continue;
        var subst: Substitution = .{};
        if (self.types.matchPattern(method.result_type, result_type, &subst)) {
            candidates[count] = idx;
            count += 1;
        }
    }
    if (count == 0) return false;

    const chosen = self.methods[candidates[reader.intRangeLessThan(usize, 0, count)]];
    const inst = (try self.matchAndInstantiateMethod(chosen, result_type, ctx, reader)) orelse return false;

    const arity_fault = self.errors.chooseArityFault(self.current_module, inst.method.arity >= 2, reader, 16);
    if (arity_fault != .none) self.recordTypeError(.wrong_arity);
    const emit_end: usize = if (arity_fault == .too_few) inst.method.arity - 1 else inst.method.arity;

    try self.writeTypedExpr(root_type, ctx, fuel, visible_methods, reader, syms);
    try self.write(".");
    try self.writeMethodSymbol(inst.method);
    try self.write("(");
    for (1..emit_end) |i| {
        if (i > 1) try self.write(", ");
        const ptyp = inst.param_types[i];
        const pvars = self.types.collectTypeVars(inst.method.param_types[i]);
        if (pvars != 0 and !self.types.containsTypeVar(ptyp)) {
            try self.writeTypedExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        } else {
            try self.genExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        }
    }
    if (arity_fault == .too_many) {
        if (emit_end > 1) try self.write(", ");
        const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
    }
    try self.write(")");
    return true;
}

/// Emit a data-driven builtin call selected from `Builtins.inventory`.
fn writeBuiltinCall(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    if (self.types.get(result_type) == .list and !self.errors.hasBudget() and Builtins.has_list_sublist and reader.intRangeAtMost(u8, 0, 4) == 0) {
        try self.write("List.sublist(");
        try self.writeTypedExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try self.write(", { start: ");
        try self.writeSmallOrBoundaryU64(reader);
        try self.write(", len: ");
        try self.writeSmallOrBoundaryU64(reader);
        try self.write(" })");
        return true;
    }
    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    const matched = (try Builtins.selectMatching(&self.types, result_type, ctx, pool, reader)) orelse return false;

    const arity_fault = self.errors.chooseArityFault(self.current_module, matched.param_len >= 1, reader, 16);
    if (arity_fault != .none) self.recordTypeError(.wrong_arity);
    const emit_len: usize = if (arity_fault == .too_few) matched.param_len - 1 else matched.param_len;

    try self.write(matched.owner);
    try self.write(".");
    try self.write(matched.name);
    try self.write("(");
    for (0..emit_len) |i| {
        if (i > 0) try self.write(", ");
        const ptyp = matched.param_types[i];
        if (matched.param_needs_typed_expr[i]) {
            try self.writeTypedExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        } else {
            try self.genExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
        }
    }
    if (arity_fault == .too_many) {
        if (emit_len > 0) try self.write(", ");
        const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
    }
    try self.write(")");
    return true;
}

fn writeIfExpr(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    try self.write("if ");
    try self.writeParenthesizedExpr(self.types.bool_id, ctx, fuel, visible_methods, reader, syms);
    try self.write(" ");
    try self.writeParenthesizedExpr(result_type, ctx, fuel, visible_methods, reader, syms);
    try self.write(" else ");
    try self.writeParenthesizedExpr(result_type, ctx, fuel, visible_methods, reader, syms);
}

fn writeParenthesizedExpr(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    try self.write("(");
    try self.genExpr(typ, ctx, fuel, visible_methods, reader, syms);
    try self.write(")");
}

/// Emit an expression whose type is explicitly fixed even in an unconstrained
/// position (such as a `match` scrutinee, receiver, or polymorphic builtin arg).
pub fn writeTypedExpr(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    if (ctx.chooseSymbol(typ, reader)) |sym| {
        if (reader.boolean()) {
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
            return;
        }
    }
    if (fuel > 0 and reader.boolean()) {
        if (try self.writeAssociatedMethodCall(typ, ctx, fuel - 1, visible_methods, reader, syms, true)) return;
    }
    if (self.types.containsTypeVar(typ) or self.types.containsOpenRow(typ)) {
        if (ctx.firstOfType(typ)) |sym| {
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, typ);
            return;
        }
        // Non-function local bindings cannot be annotated with free type variables
        // or open rows (`..`) in Roc (`Value Is Not Polymorphic`). For `Try(ok, err)`,
        // ascribe whichever payload side is concrete/closed directly inside `Ok(...)`
        // or `Err(...)` so nested collections like `Dict.single(Dict.empty(), ...)`
        // still receive a concrete type annotation.
        if (self.types.get(typ) == .try_type) {
            const tr = self.types.get(typ).try_type;
            const ok_concrete = !self.types.containsTypeVar(tr.ok) and !self.types.containsOpenRow(tr.ok) and self.types.isInhabited(tr.ok, ctx);
            const err_concrete = !self.types.containsTypeVar(tr.err) and !self.types.containsOpenRow(tr.err) and self.types.isInhabited(tr.err, ctx);
            if (ok_concrete and (!err_concrete or reader.boolean())) {
                try self.write("Ok(");
                try self.writeTypedExpr(tr.ok, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
                return;
            }
            if (err_concrete) {
                try self.write("Err(");
                try self.writeTypedExpr(tr.err, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
                return;
            }
        }
        if (try self.writeTypedDictOrSet(typ, ctx, fuel, visible_methods, reader, syms)) return;
        try self.genExpr(typ, ctx, fuel, visible_methods, reader, syms);
        return;
    }
    try self.writeTypedBlockExpr(typ, ctx, fuel, visible_methods, reader, syms);
}

/// Emit a `Dict` or `Set` in an unconstrained argument position when the outer
/// container cannot be ascribed as a whole (because of a `type_var` or open row
/// in another type argument, e.g. `Dict.values(Dict.single(key, val))` where
/// `val` has a `type_var`). Ascribes the key/element directly via
/// `writeTypedExpr` when it can be pinned concretely or via an in-scope symbol;
/// otherwise emits `Dict.empty()` / `Set.empty()` so `to_hash` never sees an
/// unconstrained key/element type.
fn writeTypedDictOrSet(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    switch (self.types.get(typ)) {
        .dict => |d| {
            const key_pinnable = (!self.types.containsTypeVar(d.key) and !self.types.containsOpenRow(d.key)) or ctx.firstOfType(d.key) != null;
            if (key_pinnable and self.types.isHashableEq(d.key) and self.types.isInhabited(d.key, ctx) and self.types.isInhabited(d.value, ctx) and reader.boolean()) {
                try self.write("Dict.single(");
                try self.writeTypedExpr(d.key, ctx, fuel, visible_methods, reader, syms);
                try self.write(", ");
                try self.writeTypedExpr(d.value, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
            } else {
                try self.write("Dict.empty()");
            }
            return true;
        },
        .set => |elem| {
            const elem_pinnable = (!self.types.containsTypeVar(elem) and !self.types.containsOpenRow(elem)) or ctx.firstOfType(elem) != null;
            if (elem_pinnable and self.types.isHashableEq(elem) and self.types.isInhabited(elem, ctx) and reader.boolean()) {
                try self.write("Set.single(");
                try self.writeTypedExpr(elem, ctx, fuel, visible_methods, reader, syms);
                try self.write(")");
            } else {
                try self.write("Set.empty()");
            }
            return true;
        },
        .bool,
        .str,
        .u8,
        .i8,
        .u16,
        .i16,
        .u32,
        .i32,
        .u64,
        .i64,
        .u128,
        .i128,
        .f32,
        .f64,
        .dec,
        .empty_record,
        .list,
        .try_type,
        .box_type,
        .record,
        .tuple,
        .tag_union,
        .nominal,
        .func,
        .type_var,
        => return false,
    }
}

fn writeTypedBlockExpr(self: *Self, typ: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const tmp = syms.fresh(.value);
    try self.write("{\n");
    try self.writeIndent(2);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, tmp, typ);
    try self.write(" : ");
    try self.writeType(typ);
    try self.write("\n");
    try self.writeIndent(2);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, tmp, typ);
    try self.write(" = ");
    try self.genExpr(typ, ctx, fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(2);
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, tmp, typ);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

/// Eliminate a record or nominal record field whose type matches `result_type`
/// (required `.field` or optional `.?field ?? default`), including error-mode
/// hooks for `.optional_access_of_required_field` and
/// `.required_access_of_optional_field`.
fn writeFieldAccessExpr(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    const Candidate = struct { rec_type: TypeId, field: Symbol, optional: bool };
    var candidates: [64]Candidate = undefined;
    var count: usize = 0;

    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    for (pool) |rec_type| {
        switch (self.types.get(rec_type)) {
            .record => |rec| {
                for (self.types.fieldsOf(rec.fields)) |f| {
                    if (f.typ == result_type and count < candidates.len) {
                        candidates[count] = .{ .rec_type = rec_type, .field = f.name, .optional = f.optional };
                        count += 1;
                    }
                }
            },
            .nominal => |n| {
                if (!self.types.canLiftNominal(n.def, self.current_module)) continue;
                const def = self.types.nominalDef(n.def);
                if (def.kind != .record) continue;
                const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
                const fr = def.kind.record;
                for (0..fr.len) |i| {
                    const f = self.types.fields.items[fr.start + i];
                    const ftyp = try self.types.substitute(f.typ, subst);
                    if (ftyp == result_type and count < candidates.len) {
                        candidates[count] = .{ .rec_type = rec_type, .field = f.name, .optional = f.optional };
                        count += 1;
                    }
                }
            },
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .dict, .set, .tuple, .tag_union, .func, .type_var => {},
        }
    }
    if (count == 0) return false;

    const chosen = candidates[reader.intRangeLessThan(usize, 0, count)];
    if (chosen.optional) {
        if (self.errors.shouldInjectKind(.required_access_of_optional_field, self.current_module, reader, 4)) {
            self.recordTypeError(.required_access_of_optional_field);
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(".");
            try self.writeSymbol(chosen.field);
            return true;
        }
        if (self.errors.shouldInjectKind(.bare_optional_access, self.current_module, reader, 4)) {
            self.recordTypeError(.bare_optional_access);
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(".?");
            try self.writeSymbol(chosen.field);
            return true;
        }
        try self.write("(");
        try self.writeParenthesizedExpr(chosen.rec_type, ctx, fuel, visible_methods, reader, syms);
        try self.write(".?");
        try self.writeSymbol(chosen.field);
        try self.write(" ?? ");
        try self.writeParenthesizedExpr(result_type, ctx, fuel, visible_methods, reader, syms);
        try self.write(")");
    } else {
        if (self.errors.shouldInjectKind(.optional_access_of_required_field, self.current_module, reader, 4)) {
            self.recordTypeError(.optional_access_of_required_field);
            try self.write("(");
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(".?");
            try self.writeSymbol(chosen.field);
            try self.write(" ?? ");
            try self.writeParenthesizedExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(")");
            return true;
        }
        try self.writeParenthesizedExpr(chosen.rec_type, ctx, fuel, visible_methods, reader, syms);
        try self.write(".");
        try self.writeSymbol(chosen.field);
    }
    return true;
}

/// Eliminate a tuple type from the pool or `ctx` whose element at `index` has type `result_type`.
fn writeTupleProjectionExpr(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    const Candidate = struct { tup_type: TypeId, index: usize };
    var candidates: [32]Candidate = undefined;
    var count: usize = 0;

    // Include tuples in `ctx` (also handles generic tuples like `(a0, U64)`!).
    for (0..ctx.arity) |ci| {
        const t = ctx.arg_types[ci];
        if (self.types.get(t) != .tuple) continue;
        for (self.types.typesOf(self.types.get(t).tuple), 0..) |elem, idx| {
            if (elem == result_type and count < candidates.len) {
                candidates[count] = .{ .tup_type = t, .index = idx };
                count += 1;
            }
        }
    }
    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    for (pool) |t| {
        if (self.types.get(t) != .tuple) continue;
        for (self.types.typesOf(self.types.get(t).tuple), 0..) |elem, idx| {
            if (elem == result_type and count < candidates.len) {
                candidates[count] = .{ .tup_type = t, .index = idx };
                count += 1;
            }
        }
    }
    if (count == 0) return false;

    const chosen = candidates[reader.intRangeLessThan(usize, 0, count)];
    try self.writeParenthesizedExpr(chosen.tup_type, ctx, fuel, visible_methods, reader, syms);
    try self.currentOutput().print(self.allocator, ".{d}", .{chosen.index});
    return true;
}

/// Emit a `match` elimination expression over a scrutinee drawn from `ctx` or
/// the module pool: nominal tag union, structural tag union, `Try`, `List`,
/// destructurable record/tuple/nominal, `List.get`, `Dict.get`, `Json.parse`,
/// or primitive literal/guard matches (`U64`, `U8`, `I64`, `Str`, `Bool`).
fn writeMatchElimExpr(self: *Self, result_type: TypeId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    // Occasionally emit `match Json.parse(...)` or `match Dict.get(...)` directly.
    switch (reader.intRangeAtMost(u8, 0, 7)) {
        0 => {
            if (Builtins.has_json_parse) {
                if (self.pickJsonParseablePoolType(self.current_module, reader)) |parsed_type| {
                    const parse_res = syms.fresh(.value);
                    const ok_sym = syms.fresh(.value);
                    try self.write("match {\n");
                    try self.writeIndent(2);
                    try self.writeSymbol(parse_res);
                    try self.write(" : Try(");
                    try self.writeType(parsed_type);
                    try self.write(", [InvalidJson(Str)])\n");
                    try self.writeIndent(2);
                    try self.writeSymbol(parse_res);
                    try self.write(" = Json.parse(");
                    try self.genExpr(self.types.str_id, ctx, 0, visible_methods, reader, syms);
                    try self.write(")\n");
                    try self.writeIndent(2);
                    try self.writeSymbol(parse_res);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("} {\n");
                    try self.writeIndent(2);
                    try self.write("Ok(");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, parsed_type);
                    try self.write(") => ");
                    try self.genExpr(result_type, ctx.extend(ok_sym, parsed_type), fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(2);
                    try self.write("Err(_) => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                }
            }
        },
        1 => {
            // `match Dict.get(dict, key) { Ok(v) => ..., Err(_) => ... }`
            const pool_all = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
            for (pool_all) |t| {
                if (self.types.get(t) == .dict) {
                    const d = self.types.get(t).dict;
                    if (!self.types.isHashableEq(d.key)) continue;
                    const ok_sym = syms.fresh(.value);
                    try self.write("match Dict.get(");
                    try self.writeTypedExpr(t, ctx, fuel, visible_methods, reader, syms);
                    try self.write(", ");
                    try self.writeTypedExpr(d.key, ctx, 0, visible_methods, reader, syms);
                    try self.write(") {\n");
                    try self.writeIndent(2);
                    try self.write("Ok(");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, d.value);
                    try self.write(") => ");
                    try self.genExpr(result_type, ctx.extend(ok_sym, d.value), fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(2);
                    try self.write("Err(_) => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                }
            }
        },
        else => {},
    }

    var scrutinees: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    for (pool) |t| {
        if (self.types.containsEffectfulFunc(t)) continue;
        const ok = switch (self.types.get(t)) {
            .nominal => |n| self.types.canLiftNominal(n.def, self.current_module),
            .tag_union, .try_type, .list, .tuple, .u64, .u8, .i64, .str, .bool => true,
            .record => self.types.isDestructurable(t, self.current_module),
            .i8, .u16, .i16, .u32, .i32, .u128, .i128, .f32, .f64, .dec, .empty_record, .box_type, .dict, .set, .func, .type_var => false,
        };
        if (ok and count < scrutinees.len) {
            scrutinees[count] = t;
            count += 1;
        }
    }
    if (count == 0) return false;

    const scrut_type = scrutinees[reader.intRangeLessThan(usize, 0, count)];
    switch (self.types.get(scrut_type)) {
        .u64, .u8, .i64 => {
            // Literal patterns + alternative literal pattern + match guard + wildcard!
            const bind_sym = syms.fresh(.value);
            const term = self.types.get(scrut_type);
            const lit0 = if (term == .u64) "0.U64" else if (term == .u8) "0.U8" else "0.I64";
            const lit1 = if (term == .u64) "1.U64" else if (term == .u8) "1.U8" else "1.I64";
            const lit2 = if (term == .u64) "2.U64" else if (term == .u8) "2.U8" else "-1.I64";
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            try self.writeIndent(2);
            try self.write(lit0);
            try self.write(" => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write(lit1);
            try self.write(" | ");
            try self.write(lit2);
            try self.write(" => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.writeSymbol(bind_sym);
            try self.write(" if ");
            try self.writeSymbol(bind_sym);
            try self.write(" != ");
            try self.write(lit0);
            try self.write(" => ");
            try self.genExpr(result_type, ctx.extend(bind_sym, scrut_type), fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("_ => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .str => {
            // String literal patterns + alternative pattern + guard + wildcard!
            const bind_sym = syms.fresh(.value);
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            try self.writeIndent(2);
            try self.write("\"\" | \"a\" => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.writeSymbol(bind_sym);
            try self.write(" if Str.is_empty(");
            try self.writeSymbol(bind_sym);
            try self.write(") => ");
            try self.genExpr(result_type, ctx.extend(bind_sym, scrut_type), fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("_ => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .bool => {
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            try self.writeIndent(2);
            try self.write("True => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("False => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .nominal => |n| {
            std.debug.assert(self.types.canLiftNominal(n.def, self.current_module));
            const def = self.types.nominalDef(n.def);
            const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
            switch (def.kind) {
                .tag_union => |tr| {
                    try self.write("match ");
                    try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write(" {\n");
                    const use_alt = tr.len >= 2 and reader.intRangeAtMost(u8, 0, 2) == 0;
                    const use_guard = !use_alt and reader.intRangeAtMost(u8, 0, 2) == 0;
                    const use_nest = reader.boolean();
                    var i: usize = 0;
                    while (i < tr.len) {
                        if (use_alt and i == 0) {
                            // Alternative pattern merging first two nominal tag variants!
                            const v0 = self.types.tags.items[tr.start];
                            const v1 = self.types.tags.items[tr.start + 1];
                            try self.writeIndent(2);
                            try Patterns.writeWildcardTagPattern(&self.types, self.currentOutput(), self.allocator, n.def, v0);
                            try self.write(" | ");
                            try Patterns.writeWildcardTagPattern(&self.types, self.currentOutput(), self.allocator, n.def, v1);
                            try self.write(" => ");
                            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                            try self.write("\n");
                            i += 2;
                            continue;
                        }
                        const variant = self.types.tags.items[tr.start + i];
                        if (use_guard and i == 0) {
                            try self.writeIndent(2);
                            const g_ctx = try Patterns.writeTagPatternEx(&self.types, self.currentOutput(), self.allocator, syms, n.def, variant, subst, ctx, use_nest);
                            try self.write(" if ");
                            try self.genExpr(self.types.bool_id, g_ctx, 0, visible_methods, reader, syms);
                            try self.write(" => ");
                            try self.genExpr(result_type, g_ctx, fuel, visible_methods, reader, syms);
                            try self.write("\n");
                        }
                        try self.writeIndent(2);
                        const arm_ctx = if (self.errors.hasBudget())
                            try self.writeTagPatternOrError(n.def, variant, subst, ctx, reader, syms)
                        else
                            try Patterns.writeTagPatternEx(&self.types, self.currentOutput(), self.allocator, syms, n.def, variant, subst, ctx, use_nest);
                        try self.write(" => ");
                        try self.genExpr(result_type, arm_ctx, fuel, visible_methods, reader, syms);
                        try self.write("\n");
                        i += 1;
                    }
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                },
                .record => {
                    try self.write("match ");
                    try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write(" {\n");
                    try self.writeIndent(2);
                    const arm_ctx = try self.writeDestructurePatternOrError(scrut_type, ctx, reader, syms);
                    try self.write(" => ");
                    try self.genExpr(result_type, arm_ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                },
            }
        },
        .tag_union => |tu| {
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            const use_alt = tu.tags.len >= 2 and reader.intRangeAtMost(u8, 0, 2) == 0;
            const use_guard = !use_alt and reader.intRangeAtMost(u8, 0, 2) == 0;
            const use_nest = reader.boolean();
            var i: usize = 0;
            while (i < tu.tags.len) {
                if (use_alt and i == 0) {
                    const v0 = self.types.tags.items[tu.tags.start];
                    const v1 = self.types.tags.items[tu.tags.start + 1];
                    try self.writeIndent(2);
                    try Patterns.writeWildcardTagPattern(&self.types, self.currentOutput(), self.allocator, null, v0);
                    try self.write(" | ");
                    try Patterns.writeWildcardTagPattern(&self.types, self.currentOutput(), self.allocator, null, v1);
                    try self.write(" => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    i += 2;
                    continue;
                }
                const variant = self.types.tags.items[tu.tags.start + i];
                if (use_guard and i == 0) {
                    try self.writeIndent(2);
                    const g_ctx = try Patterns.writeTagPatternEx(&self.types, self.currentOutput(), self.allocator, syms, null, variant, .{}, ctx, use_nest);
                    try self.write(" if ");
                    try self.genExpr(self.types.bool_id, g_ctx, 0, visible_methods, reader, syms);
                    try self.write(" => ");
                    try self.genExpr(result_type, g_ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                }
                try self.writeIndent(2);
                const arm_ctx = if (self.errors.hasBudget())
                    try self.writeTagPatternOrError(null, variant, .{}, ctx, reader, syms)
                else
                    try Patterns.writeTagPatternEx(&self.types, self.currentOutput(), self.allocator, syms, null, variant, .{}, ctx, use_nest);
                try self.write(" => ");
                try self.genExpr(result_type, arm_ctx, fuel, visible_methods, reader, syms);
                try self.write("\n");
                i += 1;
            }
            if (tu.open) {
                try self.writeIndent(2);
                try self.write("_ => ");
                try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                try self.write("\n");
            }
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .try_type => |tr| {
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            // Optional guarded Ok arm before the unguarded Ok arm.
            if (reader.intRangeAtMost(u8, 0, 2) == 0) {
                const g_sym = syms.fresh(.value);
                const g_ctx = ctx.extend(g_sym, tr.ok);
                try self.writeIndent(2);
                try self.write("Ok(");
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, g_sym, tr.ok);
                try self.write(") if ");
                try self.genExpr(self.types.bool_id, g_ctx, 0, visible_methods, reader, syms);
                try self.write(" => ");
                try self.genExpr(result_type, g_ctx, fuel, visible_methods, reader, syms);
                try self.write("\n");
            }
            // Nested pattern `Ok((a, b))` / `Ok({ r0: a })` when `tr.ok` is destructurable!
            try self.writeIndent(2);
            try self.write("Ok(");
            const ok_ctx = if (Patterns.canNestPattern(&self.types, tr.ok) and reader.boolean())
                try Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, tr.ok, ctx, self.current_module)
            else blk: {
                const ok_sym = syms.fresh(.value);
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, tr.ok);
                break :blk ctx.extend(ok_sym, tr.ok);
            };
            try self.write(") => ");
            try self.genExpr(result_type, ok_ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("Err(");
            const err_ctx = if (Patterns.canNestPattern(&self.types, tr.err) and reader.boolean())
                try Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, tr.err, ctx, self.current_module)
            else blk: {
                const err_sym = syms.fresh(.value);
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, err_sym, tr.err);
                break :blk ctx.extend(err_sym, tr.err);
            };
            try self.write(") => ");
            try self.genExpr(result_type, err_ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .list => |elem| {
            switch (reader.intRangeAtMost(u8, 0, 4)) {
                0 => {
                    // `match List.get(list, idx) { Ok(v) => ..., Err(_) => ... }`
                    const ok_sym = syms.fresh(.value);
                    try self.write("match List.get(");
                    try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write(", ");
                    try self.writeSmallOrBoundaryU64(reader);
                    try self.write(") {\n");
                    try self.writeIndent(2);
                    try self.write("Ok(");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, elem);
                    try self.write(") => ");
                    try self.genExpr(result_type, ctx.extend(ok_sym, elem), fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(2);
                    try self.write("Err(_) => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                },
                1 => if (Builtins.has_list_set and self.types.isInhabited(elem, ctx)) {
                    // `match List.set(list, idx, val) { Ok(v) => ..., Err(_) => ... }`
                    const ok_sym = syms.fresh(.value);
                    try self.write("match List.set(");
                    try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write(", ");
                    try self.writeSmallOrBoundaryU64(reader);
                    try self.write(", ");
                    try self.genExpr(elem, ctx, 0, visible_methods, reader, syms);
                    try self.write(") {\n");
                    try self.writeIndent(2);
                    try self.write("Ok(");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, scrut_type);
                    try self.write(") => ");
                    try self.genExpr(result_type, ctx.extend(ok_sym, scrut_type), fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(2);
                    try self.write("Err(_) => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                },
                2 => if (Builtins.has_list_update) {
                    // `match List.update(list, idx, |item| ...) { Ok(v) => ..., Err(_) => ... }`
                    const ok_sym = syms.fresh(.value);
                    const item_sym = syms.fresh(.value);
                    try self.write("match List.update(");
                    try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write(", ");
                    try self.writeSmallOrBoundaryU64(reader);
                    try self.write(", |");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, item_sym, elem);
                    try self.write("| ");
                    try self.genExpr(elem, ctx.extend(item_sym, elem), 0, visible_methods, reader, syms);
                    try self.write(") {\n");
                    try self.writeIndent(2);
                    try self.write("Ok(");
                    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, ok_sym, scrut_type);
                    try self.write(") => ");
                    try self.genExpr(result_type, ctx.extend(ok_sym, scrut_type), fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(2);
                    try self.write("Err(_) => ");
                    try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
                    try self.write("\n");
                    try self.writeIndent(1);
                    try self.write("}");
                    return true;
                },
                else => {},
            }
            const tail_sym = syms.fresh(.value);
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            // Optional guarded list pattern `[head, .. as tail] if List.len(tail) > 0 => ...`
            if (reader.intRangeAtMost(u8, 0, 2) == 0) {
                const gh_sym = syms.fresh(.value);
                const gt_sym = syms.fresh(.value);
                try self.writeIndent(2);
                try self.write("[");
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, gh_sym, elem);
                try self.write(", .. as ");
                try self.writeSymbol(gt_sym);
                try self.write("] if U64.is_gt(List.len(");
                try self.writeSymbol(gt_sym);
                try self.write("), 0.U64) => ");
                try self.genExpr(result_type, ctx.extend(gh_sym, elem).extend(gt_sym, scrut_type), fuel, visible_methods, reader, syms);
                try self.write("\n");
            }
            try self.writeIndent(2);
            try self.write("[");
            const head_ctx = if (Patterns.canNestPattern(&self.types, elem) and reader.boolean())
                try Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, elem, ctx, self.current_module)
            else blk: {
                const head_sym = syms.fresh(.value);
                try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, head_sym, elem);
                break :blk ctx.extend(head_sym, elem);
            };
            try self.write(", .. as ");
            try self.writeSymbol(tail_sym);
            try self.write("] => ");
            try self.genExpr(result_type, head_ctx.extend(tail_sym, scrut_type), fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(2);
            try self.write("[] => ");
            try self.genExpr(result_type, ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .tuple, .record => {
            try self.write("match ");
            try self.writeTypedExpr(scrut_type, ctx, fuel, visible_methods, reader, syms);
            try self.write(" {\n");
            try self.writeIndent(2);
            const arm_ctx = try self.writeDestructurePatternOrError(scrut_type, ctx, reader, syms);
            try self.write(" => ");
            try self.genExpr(result_type, arm_ctx, fuel, visible_methods, reader, syms);
            try self.write("\n");
            try self.writeIndent(1);
            try self.write("}");
            return true;
        },
        .i8, .u16, .i16, .u32, .i32, .u128, .i128, .f32, .f64, .dec, .empty_record, .box_type, .dict, .set, .func, .type_var => return false,
    }
}

/// Write a pure concrete expression into an external output buffer (used by
/// `BuildWrapperGenerator` for generating call arguments and inspectable roots).
fn writeExternalExpr(
    self: *Self,
    output: *std.ArrayList(u8),
    allocator: std.mem.Allocator,
    reader: *FuzzReader,
    syms: *SymbolGen,
    typ: TypeId,
    fuel: u8,
) std.mem.Allocator.Error!void {
    const empty_ctx = ExprContext.empty();
    if (fuel == 0) {
        try Literals.writeZeroFuel(&self.types, output, allocator, syms, typ, empty_ctx, null);
        return;
    }

    switch (self.types.get(typ)) {
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record => {
            try Literals.writePrimitiveLiteral(&self.types, output, allocator, reader, typ);
        },
        .list => |elem| {
            const count = reader.intRangeAtMost(usize, 0, 2);
            try output.appendSlice(allocator, "[");
            for (0..count) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                try self.writeExternalExpr(output, allocator, reader, syms, elem, fuel - 1);
            }
            try output.appendSlice(allocator, "]");
        },
        .box_type => |elem| {
            try output.appendSlice(allocator, "Box.box(");
            try self.writeExternalExpr(output, allocator, reader, syms, elem, fuel - 1);
            try output.appendSlice(allocator, ")");
        },
        .try_type => |tr| {
            if (reader.boolean()) {
                try output.appendSlice(allocator, "Ok(");
                try self.writeExternalExpr(output, allocator, reader, syms, tr.ok, fuel - 1);
                try output.appendSlice(allocator, ")");
            } else {
                try output.appendSlice(allocator, "Err(");
                try self.writeExternalExpr(output, allocator, reader, syms, tr.err, fuel - 1);
                try output.appendSlice(allocator, ")");
            }
        },
        .dict => |d| {
            if (self.types.isHashableEq(d.key) and reader.boolean()) {
                try output.appendSlice(allocator, "Dict.single(");
                try self.writeExternalExpr(output, allocator, reader, syms, d.key, fuel - 1);
                try output.appendSlice(allocator, ", ");
                try self.writeExternalExpr(output, allocator, reader, syms, d.value, fuel - 1);
                try output.appendSlice(allocator, ")");
            } else {
                try output.appendSlice(allocator, "Dict.empty()");
            }
        },
        .set => |elem| {
            if (self.types.isHashableEq(elem) and reader.boolean()) {
                try output.appendSlice(allocator, "Set.single(");
                try self.writeExternalExpr(output, allocator, reader, syms, elem, fuel - 1);
                try output.appendSlice(allocator, ")");
            } else {
                try output.appendSlice(allocator, "Set.empty()");
            }
        },
        .tuple => |range| {
            try output.appendSlice(allocator, "(");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const elem = self.types.types.items[range.start + i];
                try self.writeExternalExpr(output, allocator, reader, syms, elem, fuel - 1);
            }
            try output.appendSlice(allocator, ")");
        },
        .record => |rec| {
            const range = rec.fields;
            try output.appendSlice(allocator, "{ ");
            for (0..range.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const f = self.types.fields.items[range.start + i];
                try writeSymbolTo(output, allocator, f.name);
                try output.appendSlice(allocator, ": ");
                if (f.optional and reader.boolean()) {
                    try output.appendSlice(allocator, "_");
                } else {
                    try self.writeExternalExpr(output, allocator, reader, syms, f.typ, fuel - 1);
                }
            }
            // When instantiating an open record parameter, occasionally supply
            // an extra field to exercise open-record width polymorphism!
            if (rec.open and reader.boolean()) {
                if (range.len > 0) try output.appendSlice(allocator, ", ");
                try writeSymbolTo(output, allocator, self.shared_fields[max_shared_fields - 1]);
                try output.appendSlice(allocator, ": 1.U64");
            }
            try output.appendSlice(allocator, " }");
        },
        .tag_union => |tu| {
            const idx = reader.intRangeLessThan(usize, 0, tu.tags.len);
            const tag = self.types.tags.items[tu.tags.start + idx];
            try writeSymbolTo(output, allocator, tag.name);
            if (tag.payloads.len > 0) {
                try output.appendSlice(allocator, "(");
                for (0..tag.payloads.len) |pi| {
                    if (pi > 0) try output.appendSlice(allocator, ", ");
                    const ptyp = self.types.types.items[tag.payloads.start + pi];
                    try self.writeExternalExpr(output, allocator, reader, syms, ptyp, fuel - 1);
                }
                try output.appendSlice(allocator, ")");
            }
        },
        .nominal => |n| {
            const def = self.types.nominalDef(n.def);
            if (!self.types.canLiftNominal(n.def, null)) {
                const ctor = def.ctor_method.?;
                try writeSymbolTo(output, allocator, def.owner_root);
                try output.appendSlice(allocator, ".");
                try writeSymbolTo(output, allocator, ctor);
                try output.appendSlice(allocator, "(");
                for (self.types.typesOf(n.type_args), 0..) |arg, i| {
                    if (i > 0) try output.appendSlice(allocator, ", ");
                    try self.writeExternalExpr(output, allocator, reader, syms, arg, fuel - 1);
                }
                try output.appendSlice(allocator, ")");
                return;
            }
            const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
            switch (def.kind) {
                .record => |fr| {
                    try self.types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".{ ");
                    var wrote: usize = 0;
                    for (0..fr.len) |i| {
                        const f = self.types.fields.items[fr.start + i];
                        if (f.optional and !reader.boolean()) continue;
                        if (wrote > 0) try output.appendSlice(allocator, ", ");
                        try writeSymbolTo(output, allocator, f.name);
                        try output.appendSlice(allocator, ": ");
                        if (f.optional and reader.boolean()) {
                            try output.appendSlice(allocator, "_");
                        } else {
                            const ftyp = try self.types.substitute(f.typ, subst);
                            try self.writeExternalExpr(output, allocator, reader, syms, ftyp, fuel - 1);
                        }
                        wrote += 1;
                    }
                    try output.appendSlice(allocator, " }");
                },
                .tag_union => |tr| {
                    const idx = if (def.is_recursive and fuel <= 1) 0 else reader.intRangeLessThan(usize, 0, tr.len);
                    const tag = self.types.tags.items[tr.start + idx];
                    try self.types.writeNominalNameTo(output, allocator, n.def);
                    try output.appendSlice(allocator, ".");
                    try writeSymbolTo(output, allocator, tag.name);
                    if (tag.payloads.len > 0) {
                        try output.appendSlice(allocator, "(");
                        for (0..tag.payloads.len) |pi| {
                            if (pi > 0) try output.appendSlice(allocator, ", ");
                            const raw_ptyp = self.types.types.items[tag.payloads.start + pi];
                            const ptyp = try self.types.substitute(raw_ptyp, subst);
                            try self.writeExternalExpr(output, allocator, reader, syms, ptyp, fuel - 1);
                        }
                        try output.appendSlice(allocator, ")");
                    }
                },
            }
        },
        .func => |f| {
            try output.appendSlice(allocator, "|");
            for (0..f.params.len) |i| {
                if (i > 0) try output.appendSlice(allocator, ", ");
                const ptyp = self.types.types.items[f.params.start + i];
                const sym = syms.fresh(.value);
                try Patterns.writeBindingSymbol(&self.types, output, allocator, sym, ptyp);
            }
            try output.appendSlice(allocator, "| ");
            try self.writeExternalExpr(output, allocator, reader, syms, f.result, fuel - 1);
        },
        .type_var => unreachable,
    }
}

fn chooseWrittenType(self: *Self, expected: TypeId, ctx: ExprContext, reader: *FuzzReader) TypeId {
    if (!self.errors.shouldInjectKind(.wrong_type, self.current_module, reader, 24)) return expected;
    const written = self.chooseOtherPoolType(expected, ctx, reader) orelse return expected;
    self.recordTypeError(.{ .wrong_type = .{ .expected = expected, .written = written } });
    return written;
}

fn chooseOtherPoolType(self: *const Self, expected: TypeId, ctx: ExprContext, reader: *FuzzReader) ?TypeId {
    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    var others: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (pool) |t| {
        if (t == expected) continue;
        if (!ctx.effectful and self.types.containsEffectfulFunc(t)) continue;
        if (!self.types.isInhabited(t, ctx)) continue;
        others[count] = t;
        count += 1;
    }
    if (count == 0) return null;
    return others[reader.intRangeLessThan(usize, 0, count)];
}

fn tryWriteEffectfulTopLevelValue(self: *Self, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!bool {
    const method = self.chooseEffectfulMethod(visible_methods, reader) orelse return false;
    const concrete_res = try self.instantiateForDirectCall(method, reader);
    self.recordTypeError(.effectful_top_level_value);
    try self.writeTopLevelPattern(concrete_res.result_type, reader, syms);
    try self.write(" = ");
    try self.writeAssociatedCallWithTypes(method, concrete_res.param_types[0..method.arity], self.module_values, 1, visible_methods, reader, syms);
    try self.write("\n");
    return true;
}

/// Emit a pair of mutually-referencing top-level values (`v1 = v2`, `v2 = v1`,
/// or wrapped in conditional expressions referencing each other).
fn writeMutualTopLevelValues(self: *Self, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const typ = self.pickNonEffectfulPoolType(self.current_module, reader);
    const v_a = self.errors.freshUndeclared(.value);
    const v_b = self.errors.freshUndeclared(.value);
    const annotated = reader.boolean();
    const wrapped = reader.boolean();
    self.recordTypeError(.mutual_top_level_values);

    if (annotated) {
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_a, typ);
        try self.write(" : ");
        try self.writeType(typ);
        try self.write("\n");
    }
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_a, typ);
    try self.write(" = ");
    if (wrapped) {
        try self.write("if (");
        try self.genExpr(self.types.bool_id, self.module_values, 0, self.method_count, reader, syms);
        try self.write(") (");
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_b, typ);
        try self.write(") else (");
        try Literals.writeZeroFuel(&self.types, self.currentOutput(), self.allocator, syms, typ, self.module_values, self.current_module);
        try self.write(")\n");
    } else {
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_b, typ);
        try self.write("\n");
    }

    if (annotated) {
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_b, typ);
        try self.write(" : ");
        try self.writeType(typ);
        try self.write("\n");
    }
    try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_b, typ);
    try self.write(" = ");
    if (wrapped and reader.boolean()) {
        try self.write("if (");
        try self.genExpr(self.types.bool_id, self.module_values, 0, self.method_count, reader, syms);
        try self.write(") (");
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_a, typ);
        try self.write(") else (");
        try Literals.writeZeroFuel(&self.types, self.currentOutput(), self.allocator, syms, typ, self.module_values, self.current_module);
        try self.write(")\n");
    } else {
        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, v_a, typ);
        try self.write("\n");
    }

    if (annotated) {
        self.module_values = self.module_values.extend(v_a, typ);
    }
}

/// Write a type annotation or, in error mode, inject `.undeclared_type` or
/// `.open_row_mismatch`. Consumes zero bytes when `budget == 0`.
fn writeTypeOrError(self: *Self, typ: TypeId, parens_for_func: bool, reader: *FuzzReader) std.mem.Allocator.Error!void {
    if (self.errors.shouldInjectKind(.undeclared_type, self.current_module, reader, 12)) {
        try self.errors.writeUndeclaredType(self.currentOutput(), self.allocator, reader, self.current_module);
        return;
    }
    if (self.errors.shouldInjectKind(.open_row_mismatch, self.current_module, reader, 12)) {
        try self.errors.writeOpenRowMismatchType(
            self.currentOutput(),
            self.allocator,
            &self.shared_fields,
            &self.shared_tags,
            reader,
            self.current_module,
            parens_for_func,
        );
        return;
    }
    try self.types.writeTypeInner(self.currentOutput(), self.allocator, typ, parens_for_func);
}

/// Expression-level error injection hook called from `genExpr` only when
/// `self.errors.hasBudget()` is true.
fn tryInjectExprError(
    self: *Self,
    expected: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!bool {
    const mod = self.current_module;

    if (self.errors.shouldInjectKind(.undeclared_value, mod, reader, 24)) {
        try self.errors.writeUndeclaredValue(self.currentOutput(), self.allocator, mod);
        return true;
    }
    if (self.errors.shouldInjectKind(.missing_method, mod, reader, 20)) {
        try self.writeMissingMethodExpr(ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    if (self.errors.shouldInjectKind(.unknown_nominal_tag, mod, reader, 20)) {
        try self.writeUnknownNominalTagExpr(ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    if ((expected == self.types.str_id or self.errors.wantsFocus(.wrong_type_interpolation, mod)) and
        self.errors.shouldInjectKind(.wrong_type_interpolation, mod, reader, 8))
    {
        if (expected == self.types.str_id) {
            try self.writeWrongTypeInterpolationExpr(ctx, fuel, visible_methods, reader, syms);
        } else {
            try self.writeWrappedExprError(expected, .wrong_type_interpolation, ctx, fuel, visible_methods, reader, syms);
        }
        return true;
    }
    if (self.errors.wantsFocus(.bare_optional_access, mod) and
        self.errors.shouldInjectKind(.bare_optional_access, mod, reader, 2))
    {
        try self.writeFieldAccessErrorExpr(expected, .bare_optional_access, ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    if (self.errors.wantsFocus(.required_access_of_optional_field, mod) and
        self.errors.shouldInjectKind(.required_access_of_optional_field, mod, reader, 2))
    {
        try self.writeFieldAccessErrorExpr(expected, .required_access_of_optional_field, ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    if (self.errors.wantsFocus(.optional_access_of_required_field, mod) and
        self.errors.shouldInjectKind(.optional_access_of_required_field, mod, reader, 2))
    {
        try self.writeFieldAccessErrorExpr(expected, .optional_access_of_required_field, ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    if (self.errors.shouldInjectKind(.open_row_mismatch, mod, reader, 24)) {
        try self.writeOpenRowMismatchExpr(expected, ctx, fuel, visible_methods, reader, syms);
        return true;
    }
    return false;
}

fn writeWrappedExprError(
    self: *Self,
    expected: TypeId,
    kind: Errors.TypeErrorKind,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const tmp = self.errors.freshUndeclared(.value);
    const sub_fuel = if (fuel > 0) fuel - 1 else 0;
    try self.write("{\n");
    try self.writeIndent(2);
    try self.writeSymbol(tmp);
    try self.write(" = ");
    std.debug.assert(kind == .wrong_type_interpolation);
    try self.writeWrongTypeInterpolationExpr(ctx, sub_fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(2);
    try self.genExpr(expected, ctx, sub_fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn writeFieldAccessErrorExpr(
    self: *Self,
    expected: TypeId,
    kind: Errors.TypeErrorKind,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const want_optional = kind != .optional_access_of_required_field;
    const Candidate = struct { rec_type: TypeId, field: Symbol, field_type: TypeId };
    var exact: [32]Candidate = undefined;
    var exact_count: usize = 0;
    var any: [64]Candidate = undefined;
    var any_count: usize = 0;

    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    for (pool) |rec_type| {
        if (self.types.containsEffectfulFunc(rec_type)) continue;
        switch (self.types.get(rec_type)) {
            .record => |rec| {
                for (self.types.fieldsOf(rec.fields)) |f| {
                    if (f.optional != want_optional) continue;
                    if (f.typ == expected and exact_count < exact.len) {
                        exact[exact_count] = .{ .rec_type = rec_type, .field = f.name, .field_type = f.typ };
                        exact_count += 1;
                    }
                    if (any_count < any.len) {
                        any[any_count] = .{ .rec_type = rec_type, .field = f.name, .field_type = f.typ };
                        any_count += 1;
                    }
                }
            },
            .nominal => |n| {
                if (!self.types.canLiftNominal(n.def, self.current_module)) continue;
                const def = self.types.nominalDef(n.def);
                if (def.kind != .record) continue;
                const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
                const fr = def.kind.record;
                for (0..fr.len) |i| {
                    const f = self.types.fields.items[fr.start + i];
                    if (f.optional != want_optional) continue;
                    const ftyp = try self.types.substitute(f.typ, subst);
                    if (ftyp == expected and exact_count < exact.len) {
                        exact[exact_count] = .{ .rec_type = rec_type, .field = f.name, .field_type = ftyp };
                        exact_count += 1;
                    }
                    if (any_count < any.len) {
                        any[any_count] = .{ .rec_type = rec_type, .field = f.name, .field_type = ftyp };
                        any_count += 1;
                    }
                }
            },
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .dict, .set, .tuple, .tag_union, .func, .type_var => {},
        }
    }

    const sub_fuel = if (fuel > 0) fuel - 1 else 0;
    const direct = exact_count > 0;
    const chosen = if (direct)
        exact[reader.intRangeLessThan(usize, 0, exact_count)]
    else
        any[reader.intRangeLessThan(usize, 0, any_count)];

    switch (kind) {
        .bare_optional_access => self.recordTypeError(.bare_optional_access),
        .required_access_of_optional_field => self.recordTypeError(.required_access_of_optional_field),
        .optional_access_of_required_field => self.recordTypeError(.optional_access_of_required_field),
        .wrong_type, .unset_of_required_field, .effectful_top_level_value, .self_import, .import_cycle, .undeclared_value, .undeclared_type, .missing_method, .wrong_arity, .missing_or_extra_field, .unknown_nominal_tag, .mutual_top_level_values, .wrong_type_interpolation, .open_row_mismatch => unreachable,
    }

    if (!direct) {
        const tmp = self.errors.freshUndeclared(.value);
        try self.write("{\n");
        try self.writeIndent(2);
        try self.writeSymbol(tmp);
        try self.write(" = ");
    }

    switch (kind) {
        .bare_optional_access => {
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(".?");
            try self.writeSymbol(chosen.field);
        },
        .required_access_of_optional_field => {
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(".");
            try self.writeSymbol(chosen.field);
        },
        .optional_access_of_required_field => {
            try self.write("(");
            try self.writeParenthesizedExpr(chosen.rec_type, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(".?");
            try self.writeSymbol(chosen.field);
            try self.write(" ?? ");
            try self.writeParenthesizedExpr(chosen.field_type, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(")");
        },
        .wrong_type, .unset_of_required_field, .effectful_top_level_value, .self_import, .import_cycle, .undeclared_value, .undeclared_type, .missing_method, .wrong_arity, .missing_or_extra_field, .unknown_nominal_tag, .mutual_top_level_values, .wrong_type_interpolation, .open_row_mismatch => unreachable,
    }

    if (!direct) {
        try self.write("\n");
        try self.writeIndent(2);
        try self.genExpr(expected, ctx, sub_fuel, visible_methods, reader, syms);
        try self.write("\n");
        try self.writeIndent(1);
        try self.write("}");
    }
}

fn writeMissingMethodExpr(self: *Self, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    self.recordTypeError(.missing_method);
    const fn_sym = self.errors.freshUndeclared(.function);
    const effectful = ctx.effectful and reader.boolean();
    const sub_fuel = if (fuel > 0) fuel - 1 else 0;

    if (reader.boolean()) {
        const recv_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.writeParenthesizedExpr(recv_type, ctx, sub_fuel, visible_methods, reader, syms);
        try self.write(".");
    } else {
        const nom_id = self.chooseAccessibleNominal(false, reader);
        try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, nom_id);
        try self.write(".");
    }
    try self.writeSymbol(fn_sym);
    if (effectful) try self.write("!");
    try self.write("(");
    const arg_count = reader.intRangeAtMost(usize, 0, 2);
    for (0..arg_count) |i| {
        if (i > 0) try self.write(", ");
        const arg_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.genExpr(arg_type, ctx, sub_fuel, visible_methods, reader, syms);
    }
    try self.write(")");
}

fn writeUnknownNominalTagExpr(self: *Self, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const nom_id = self.chooseAccessibleNominal(true, reader);
    try self.writeUnknownNominalTagFor(nom_id, ctx, fuel, visible_methods, reader, syms);
}

fn writeUnknownNominalTagFor(self: *Self, nom_id: NominalId, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    self.recordTypeError(.unknown_nominal_tag);
    const tag_sym = self.errors.freshUndeclared(.tag);
    try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, nom_id);
    try self.write(".");
    try self.writeSymbol(tag_sym);
    if (reader.boolean()) {
        const sub_fuel = if (fuel > 0) fuel - 1 else 0;
        const arg_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.write("(");
        try self.genExpr(arg_type, ctx, sub_fuel, visible_methods, reader, syms);
        try self.write(")");
    }
}

fn writeWrongTypeInterpolationExpr(self: *Self, ctx: ExprContext, fuel: u8, visible_methods: usize, reader: *FuzzReader, syms: *SymbolGen) std.mem.Allocator.Error!void {
    const wrong_typ = self.chooseOtherPoolType(self.types.str_id, ctx, reader) orelse self.types.u64_id;
    self.recordTypeError(.wrong_type_interpolation);
    const sub_fuel = if (fuel > 0) fuel - 1 else 0;
    try self.write("\"");
    try Literals.writeStringChars(self.currentOutput(), self.allocator, reader, reader.intRangeAtMost(u8, 0, 3));
    try self.write("${");
    try self.genExpr(wrong_typ, ctx, sub_fuel, visible_methods, reader, syms);
    try self.write("}");
    try Literals.writeStringChars(self.currentOutput(), self.allocator, reader, reader.intRangeAtMost(u8, 0, 3));
    try self.write("\"");
}

fn writeOpenRowMismatchExpr(
    self: *Self,
    expected: TypeId,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const tmp = self.errors.freshUndeclared(.value);
    const row_var = self.errors.freshUndeclared(.type_var);
    const sub_fuel = if (fuel > 0) fuel - 1 else 0;
    const flavor = reader.intRangeAtMost(u8, 0, 2);
    self.recordTypeError(.open_row_mismatch);

    try self.write("{\n");
    try self.writeIndent(2);
    try self.writeSymbol(tmp);
    try self.write(" : ");
    switch (flavor) {
        0 => {
            // Open record mismatch against a closed record with conflicting field type & missing field.
            const extra_field = self.errors.freshUndeclared(.field);
            try self.write("{ ");
            try self.writeSymbol(self.shared_fields[0]);
            try self.write(" : Str, ");
            try self.writeSymbol(extra_field);
            try self.write(" : U64, ..");
            try self.writeSymbol(row_var);
            try self.write(" }\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = { ");
            try self.writeSymbol(self.shared_fields[0]);
            try self.write(": ");
            try self.genExpr(self.types.bool_id, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(", ");
            try self.writeSymbol(self.shared_fields[1]);
            try self.write(": ");
            try self.genExpr(self.types.u64_id, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(" }\n");
        },
        1 => {
            // Open tag union mismatch against an incompatible tag payload.
            const extra_tag = self.errors.freshUndeclared(.tag);
            try self.write("[");
            try self.writeSymbol(self.shared_tags[0]);
            try self.write("(Str), ");
            try self.writeSymbol(extra_tag);
            try self.write(", ..");
            try self.writeSymbol(row_var);
            try self.write("]\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = ");
            try self.writeSymbol(self.shared_tags[0]);
            try self.write("(");
            try self.genExpr(self.types.u64_id, ctx, sub_fuel, visible_methods, reader, syms);
            try self.write(")\n");
        },
        2 => {
            // Cross-row unification: same row variable used for both record and tag union rows.
            const arg = self.errors.freshUndeclared(.value);
            try self.write("{ ");
            try self.writeSymbol(self.shared_fields[0]);
            try self.write(" : Bool, ..");
            try self.writeSymbol(row_var);
            try self.write(" } -> [");
            try self.writeSymbol(self.shared_tags[0]);
            try self.write(", ..");
            try self.writeSymbol(row_var);
            try self.write("]\n");
            try self.writeIndent(2);
            try self.writeSymbol(tmp);
            try self.write(" = |");
            try self.writeSymbol(arg);
            try self.write("| ");
            try self.writeSymbol(self.shared_tags[0]);
            try self.write("\n");
        },
        else => unreachable,
    }
    try self.writeIndent(2);
    try self.genExpr(expected, ctx, sub_fuel, visible_methods, reader, syms);
    try self.write("\n");
    try self.writeIndent(1);
    try self.write("}");
}

fn chooseAccessibleNominal(self: *const Self, tag_union_only: bool, reader: *FuzzReader) NominalId {
    var candidates: [max_modules * (1 + max_nested_nominals)]NominalId = undefined;
    var count: usize = 0;

    for (0..self.current_module + 1) |m| {
        if (m != self.current_module and (self.current_imports & moduleBit(m)) == 0) continue;
        const info = &self.modules[m];
        if (!tag_union_only or self.types.nominalDef(info.root_nominal).kind == .tag_union) {
            candidates[count] = info.root_nominal;
            count += 1;
        }
        for (info.nested_nominals[0..info.nested_count]) |nid| {
            if (!tag_union_only or self.types.nominalDef(nid).kind == .tag_union) {
                candidates[count] = nid;
                count += 1;
            }
        }
    }
    return candidates[reader.intRangeLessThan(usize, 0, count)];
}

fn hasRequiredField(self: *const Self, range: Types.FieldRange) bool {
    for (self.types.fieldsOf(range)) |f| {
        if (!f.optional) return true;
    }
    return false;
}

fn writeTagConstructor(
    self: *Self,
    qual_def: ?NominalId,
    tag: TagVariant,
    subst: Substitution,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    const arity_fault = self.errors.chooseArityFault(self.current_module, tag.payloads.len >= 1, reader, 12);
    if (arity_fault != .none) self.recordTypeError(.wrong_arity);

    if (qual_def) |def_id| {
        try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, def_id);
        try self.write(".");
    }
    try self.writeSymbol(tag.name);

    const emit_len: usize = switch (arity_fault) {
        .none => tag.payloads.len,
        .too_few => tag.payloads.len - 1,
        .too_many => tag.payloads.len + 1,
    };
    if (emit_len > 0) {
        try self.write("(");
        for (0..emit_len) |pi| {
            if (pi > 0) try self.write(", ");
            if (pi < tag.payloads.len) {
                const raw_ptyp = self.types.types.items[tag.payloads.start + pi];
                const ptyp = try self.types.substitute(raw_ptyp, subst);
                try self.genExpr(ptyp, ctx, fuel, visible_methods, reader, syms);
            } else {
                const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
                try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
            }
        }
        try self.write(")");
    }
}

fn writeFaultyRecordLiteral(
    self: *Self,
    qual_def: ?NominalId,
    range: Types.FieldRange,
    subst: Substitution,
    fault: Errors.FieldFault,
    ctx: ExprContext,
    fuel: u8,
    visible_methods: usize,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!void {
    self.recordTypeError(.missing_or_extra_field);
    var drop_idx: ?usize = null;
    if (fault == .drop_field) {
        var req_indices: [Types.max_record_fields]usize = undefined;
        var req_count: usize = 0;
        for (0..range.len) |i| {
            if (!self.types.fields.items[range.start + i].optional) {
                req_indices[req_count] = i;
                req_count += 1;
            }
        }
        drop_idx = req_indices[reader.intRangeLessThan(usize, 0, req_count)];
    }

    if (qual_def) |def_id| {
        try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, def_id);
        try self.write(".");
    }
    try self.write("{ ");
    var wrote: usize = 0;
    for (0..range.len) |i| {
        if (drop_idx != null and drop_idx.? == i) continue;
        const field = self.types.fields.items[range.start + i];
        const ftyp = try self.types.substitute(field.typ, subst);
        if (qual_def != null and field.optional and !reader.boolean()) continue;
        if (wrote > 0) try self.write(", ");
        try self.writeSymbol(field.name);
        try self.write(": ");
        if (field.optional) {
            try self.writeOptionalFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms, qual_def != null);
        } else {
            try self.writeRequiredFieldValue(ftyp, ctx, fuel, visible_methods, reader, syms);
        }
        wrote += 1;
    }
    if (fault == .add_extra_field) {
        if (wrote > 0) try self.write(", ");
        const extra_field = self.errors.freshUndeclared(.field);
        const extra_type = self.pickNonEffectfulPoolType(self.current_module, reader);
        try self.writeSymbol(extra_field);
        try self.write(": ");
        try self.genExpr(extra_type, ctx, fuel, visible_methods, reader, syms);
        wrote += 1;
    }
    try self.write(if (wrote > 0) " }" else "}");
}

fn writeDestructurePatternOrError(
    self: *Self,
    typ: TypeId,
    ctx: ExprContext,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    if (self.errors.hasBudget()) {
        switch (self.types.get(typ)) {
            .record => |rec| {
                const range = rec.fields;
                const fault = self.errors.chooseFieldFault(self.current_module, range.len >= 2, reader, 10);
                if (fault != .none) {
                    return self.writeFaultyRecordPattern(null, range, .{}, fault, ctx, reader, syms);
                }
            },
            .nominal => |n| {
                const def = self.types.nominalDef(n.def);
                const subst = Substitution.fromArgs(self.types.typesOf(n.type_args));
                switch (def.kind) {
                    .record => |fr| {
                        const fault = self.errors.chooseFieldFault(self.current_module, fr.len >= 2 and self.hasRequiredField(fr), reader, 10);
                        if (fault != .none) {
                            return self.writeFaultyRecordPattern(n.def, fr, subst, fault, ctx, reader, syms);
                        }
                    },
                    .tag_union => |tr| {
                        std.debug.assert(tr.len == 1);
                        const variant = self.types.tags.items[tr.start];
                        return self.writeTagPatternOrError(n.def, variant, subst, ctx, reader, syms);
                    },
                }
            },
            .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .dict, .set, .tuple, .tag_union, .func, .type_var => {},
        }
    }
    return Patterns.writeDestructurePattern(&self.types, self.currentOutput(), self.allocator, syms, typ, ctx, self.current_module);
}

fn writeFaultyRecordPattern(
    self: *Self,
    qual_def: ?NominalId,
    range: Types.FieldRange,
    subst: Substitution,
    fault: Errors.FieldFault,
    ctx: ExprContext,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    self.recordTypeError(.missing_or_extra_field);
    var drop_idx: ?usize = null;
    if (fault == .drop_field) {
        var req_indices: [Types.max_record_fields]usize = undefined;
        var req_count: usize = 0;
        for (0..range.len) |i| {
            if (!self.types.fields.items[range.start + i].optional) {
                req_indices[req_count] = i;
                req_count += 1;
            }
        }
        drop_idx = req_indices[reader.intRangeLessThan(usize, 0, req_count)];
    }

    var next_ctx = ctx;
    if (qual_def) |def_id| {
        try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, def_id);
        try self.write(".");
    }
    try self.write("{ ");
    var wrote: usize = 0;
    for (0..range.len) |i| {
        if (drop_idx != null and drop_idx.? == i) continue;
        const field = self.types.fields.items[range.start + i];
        if (wrote > 0) try self.write(", ");
        try self.writeSymbol(field.name);
        try self.write(": ");
        if (field.optional) {
            try self.write("_");
        } else {
            const ftyp = try self.types.substitute(field.typ, subst);
            const sym = syms.fresh(.value);
            try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, ftyp);
            next_ctx = next_ctx.extend(sym, ftyp);
        }
        wrote += 1;
    }
    if (fault == .add_extra_field) {
        if (wrote > 0) try self.write(", ");
        try self.writeSymbol(self.errors.freshUndeclared(.field));
        try self.write(": _");
        wrote += 1;
    }
    try self.write(if (wrote > 0) " }" else "}");
    return next_ctx;
}

fn writeTagPatternOrError(
    self: *Self,
    qual_def: ?NominalId,
    variant: TagVariant,
    subst: Substitution,
    ctx: ExprContext,
    reader: *FuzzReader,
    syms: *SymbolGen,
) std.mem.Allocator.Error!ExprContext {
    if (self.errors.hasBudget()) {
        if (qual_def) |def_id| {
            if (self.errors.shouldInjectKind(.unknown_nominal_tag, self.current_module, reader, 12)) {
                self.recordTypeError(.unknown_nominal_tag);
                try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, def_id);
                try self.write(".");
                try self.writeSymbol(self.errors.freshUndeclared(.tag));
                if (reader.boolean()) try self.write("(_)");
                return ctx;
            }
        }
        const arity_fault = self.errors.chooseArityFault(self.current_module, variant.payloads.len >= 1, reader, 12);
        if (arity_fault != .none) {
            self.recordTypeError(.wrong_arity);
            if (qual_def) |def_id| {
                try self.types.writeNominalNameTo(self.currentOutput(), self.allocator, def_id);
                try self.write(".");
            }
            try self.writeSymbol(variant.name);
            var next_ctx = ctx;
            const plen = variant.payloads.len;
            const emitted: usize = switch (arity_fault) {
                .too_few => plen - 1,
                .too_many => plen + 1,
                .none => unreachable,
            };
            if (emitted > 0) {
                try self.write("(");
                for (0..emitted) |i| {
                    if (i > 0) try self.write(", ");
                    if (i < plen) {
                        const raw_ptyp = self.types.types.items[variant.payloads.start + i];
                        const ptyp = try self.types.substitute(raw_ptyp, subst);
                        const sym = syms.fresh(.value);
                        try Patterns.writeBindingSymbol(&self.types, self.currentOutput(), self.allocator, sym, ptyp);
                        next_ctx = next_ctx.extend(sym, ptyp);
                    } else {
                        try self.write("_");
                    }
                }
                try self.write(")");
            }
            return next_ctx;
        }
    }
    return Patterns.writeTagPattern(&self.types, self.currentOutput(), self.allocator, syms, qual_def, variant, subst, ctx);
}

fn chooseOtherDestructurableType(self: *const Self, expected: TypeId, reader: *FuzzReader) ?TypeId {
    const pool = self.modules[self.current_module].pool[0..self.modules[self.current_module].pool_len];
    var others: [max_pool_types]TypeId = undefined;
    var count: usize = 0;
    for (pool) |t| {
        if (t == expected) continue;
        if (!self.types.isDestructurable(t, self.current_module)) continue;
        others[count] = t;
        count += 1;
    }
    if (count == 0) return null;
    return others[reader.intRangeLessThan(usize, 0, count)];
}

fn recordTypeError(self: *Self, err: TypeError) void {
    self.errors.record(self.current_module, self.currentOutput().items.len, err);
}

pub fn writeType(self: *Self, typ: TypeId) std.mem.Allocator.Error!void {
    try self.types.writeTypeTo(self.currentOutput(), self.allocator, typ);
}

fn writeSmallOrBoundaryU64(self: *Self, reader: *FuzzReader) std.mem.Allocator.Error!void {
    if (reader.boolean()) {
        try self.currentOutput().print(self.allocator, "{d}.U64", .{reader.intRangeAtMost(u8, 0, 3)});
    } else {
        try Literals.writePrimitiveLiteral(&self.types, self.currentOutput(), self.allocator, reader, self.types.u64_id);
    }
}

pub fn writeSymbol(self: *Self, symbol: Symbol) std.mem.Allocator.Error!void {
    try writeSymbolTo(self.currentOutput(), self.allocator, symbol);
}

fn writeMethodSymbol(self: *Self, method: Method) std.mem.Allocator.Error!void {
    try self.writeSymbol(method.symbol);
    if (method.effectful) try self.write("!");
}

pub fn writeIndent(self: *Self, count: usize) std.mem.Allocator.Error!void {
    for (0..count) |_| try self.write("    ");
}

pub fn write(self: *Self, text: []const u8) std.mem.Allocator.Error!void {
    try self.currentOutput().appendSlice(self.allocator, text);
}

pub fn currentOutput(self: *Self) *std.ArrayList(u8) {
    return &self.outputs[self.current_module];
}

//! Build-fuzzer app/platform wrapper around the shared typed module generator.
//!
//! Calls main-module methods (instantiating generic methods with concrete types)
//! and scores their results into a `U64` -> `I32` platform entrypoint so `fuzz-build`
//! lowers the generated declarations rather than dead-code-eliminating them.

const std = @import("std");
const roc_target = @import("roc_target");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

const Self = @This();

const Symbol = TypedCodeGenerator.Symbol;
const TypeId = TypedCodeGenerator.TypeId;
const TypeTable = TypedCodeGenerator.TypeTable;
const Method = TypedCodeGenerator.Method;
const Substitution = TypedCodeGenerator.Substitution;
const Patterns = TypedCodeGenerator.Patterns;

const max_called_methods: usize = 12;

pub const build_targets = blk: {
    const values = @typeInfo(roc_target.RocTarget).@"enum".field_values;
    var targets: [values.len]roc_target.RocTarget = undefined;
    for (values, 0..) |value, index| {
        targets[index] = @fromBackingInt(@intCast(value));
    }
    break :blk targets;
};

allocator: std.mem.Allocator,
reader: *FuzzReader,
module: *TypedCodeGenerator,
app_output: std.ArrayList(u8),
platform_output: std.ArrayList(u8),
app_file_name: ?[]u8,
platform_file_name: ?[]u8,
target: roc_target.RocTarget,
symbols: Symbols,

const Symbols = struct {
    app_file: Symbol,
    platform_file: Symbol,
    platform_alias: Symbol,
    app_entry: Symbol,
    platform_entry: Symbol,
};

pub fn init(allocator: std.mem.Allocator, reader: *FuzzReader, module: *TypedCodeGenerator) Self {
    return .{
        .allocator = allocator,
        .reader = reader,
        .module = module,
        .app_output = .empty,
        .platform_output = .empty,
        .app_file_name = null,
        .platform_file_name = null,
        .target = .wasm32,
        .symbols = undefined,
    };
}

pub fn deinit(self: *Self) void {
    self.app_output.deinit(self.allocator);
    self.platform_output.deinit(self.allocator);
    if (self.app_file_name) |name| self.allocator.free(name);
    if (self.platform_file_name) |name| self.allocator.free(name);
}

pub fn getAppOutput(self: *const Self) []const u8 {
    return self.app_output.items;
}

pub fn getPlatformOutput(self: *const Self) []const u8 {
    return self.platform_output.items;
}

pub fn getAppFileName(self: *const Self) []const u8 {
    return self.app_file_name orelse @panic("build fuzzer app file name requested before generation");
}

pub fn getPlatformFileName(self: *const Self) []const u8 {
    return self.platform_file_name orelse @panic("build fuzzer platform file name requested before generation");
}

pub fn getTarget(self: *const Self) roc_target.RocTarget {
    return self.target;
}

pub fn chooseTarget(reader: *FuzzReader) roc_target.RocTarget {
    return build_targets[reader.intRangeLessThan(usize, 0, build_targets.len)];
}

pub fn generate(self: *Self, target: roc_target.RocTarget) std.mem.Allocator.Error!void {
    self.app_output.clearRetainingCapacity();
    self.platform_output.clearRetainingCapacity();

    self.target = target;
    self.symbols = .{
        .app_file = self.module.freshSymbol(.app_file),
        .platform_file = self.module.freshSymbol(.platform_file),
        .platform_alias = self.module.freshSymbol(.package),
        .app_entry = self.module.freshSymbol(.function),
        .platform_entry = self.module.freshSymbol(.function),
    };

    try self.setFileNames();
    try self.writeApp();
    try self.writePlatform();
}

/// Generate a sibling app file sharing the current platform and generated
/// modules, with a fresh filename, platform alias, and body expression.
pub fn generateSiblingApp(self: *Self) std.mem.Allocator.Error!void {
    self.app_output.clearRetainingCapacity();
    self.symbols.app_file = self.module.freshSymbol(.app_file);
    self.symbols.platform_alias = self.module.freshSymbol(.package);
    if (self.app_file_name) |name| self.allocator.free(name);
    self.app_file_name = try std.fmt.allocPrint(self.allocator, "{c}{d}.roc", .{ TypedCodeGenerator.symbolPrefix(self.symbols.app_file.kind), self.symbols.app_file.id });
    try self.writeApp();
}

fn setFileNames(self: *Self) std.mem.Allocator.Error!void {
    if (self.app_file_name) |name| self.allocator.free(name);
    if (self.platform_file_name) |name| self.allocator.free(name);
    self.app_file_name = try std.fmt.allocPrint(self.allocator, "{c}{d}.roc", .{ TypedCodeGenerator.symbolPrefix(self.symbols.app_file.kind), self.symbols.app_file.id });
    self.platform_file_name = try std.fmt.allocPrint(self.allocator, "{c}{d}.roc", .{ TypedCodeGenerator.symbolPrefix(self.symbols.platform_file.kind), self.symbols.platform_file.id });
}

fn writeApp(self: *Self) std.mem.Allocator.Error!void {
    const root_sym = self.module.getRootSymbol();
    const methods = self.module.getMethods();
    const pool = self.module.getMainPool();
    const types = self.module.getTypeTable();

    try self.writeAppText("app [");
    try self.writeAppSymbol(self.symbols.app_entry);
    try self.writeAppText("!] { ");
    try self.writeAppSymbol(self.symbols.platform_alias);
    try self.writeAppText(": platform \"./");
    try self.writeAppText(self.getPlatformFileName());
    try self.writeAppText("\" }\n\nimport ");
    try self.writeAppSymbol(root_sym);
    try self.writeAppText("\n\n");

    try self.writeAppSymbol(self.symbols.app_entry);
    try self.writeAppText("! : {} => I32\n");
    try self.writeAppSymbol(self.symbols.app_entry);
    try self.writeAppText("! = |{}| {\n");

    var acc = self.module.freshSymbol(.value);
    try self.writeAppText("    ");
    try self.writeAppSymbol(acc);
    try self.writeAppText(" : U64\n    ");
    try self.writeAppSymbol(acc);
    try self.writeAppText(" = 0.U64\n");

    const call_count = @min(methods.len, max_called_methods);
    for (0..call_count) |idx| {
        const method = methods[idx];
        // Instantiate generic methods at TWO distinct concrete types so both
        // `.lss` monomorphization and `.boxy` dictionary passing are exercised!
        const inst_count: usize = if (method.generic_var_count > 0) 2 else 1;
        var first_var0: ?TypeId = null;

        for (0..inst_count) |inst_idx| {
            var subst: Substitution = .{};
            for (0..method.generic_var_count) |v| {
                const wk: TypedCodeGenerator.WhereKind = if (v == 0) method.where_kind else .none;
                const avoid: ?TypeId = if (v == 0 and inst_idx == 1) first_var0 else null;
                const chosen = try pickConcreteTypeForWhere(types, pool, wk, avoid, self.reader);
                subst.bindings[v] = chosen;
                if (v == 0 and inst_idx == 0) first_var0 = chosen;
            }
            acc = try self.emitMethodCallAndScore(root_sym, method, subst, acc);
        }
    }

    try self.writeAppText("    U64.to_i32_wrap(");
    try self.writeAppSymbol(acc);
    try self.writeAppText(")\n}\n");
}

fn emitMethodCallAndScore(
    self: *Self,
    root_sym: Symbol,
    method: Method,
    subst: Substitution,
    acc: Symbol,
) std.mem.Allocator.Error!Symbol {
    const types = self.module.getTypeTable();
    const concrete_res = try types.substitute(method.result_type, subst);
    var arg_syms: [TypedCodeGenerator.max_method_arity]Symbol = undefined;
    var arg_types: [TypedCodeGenerator.max_method_arity]TypeId = undefined;

    for (0..method.arity) |pi| {
        const ptyp = try types.substitute(method.param_types[pi], subst);
        arg_types[pi] = ptyp;
        const arg_sym = self.module.freshSymbol(.value);
        arg_syms[pi] = arg_sym;

        if (method.is_recursive and pi == 0) {
            try self.writeAppText("    ");
            try self.writeAppSymbol(arg_sym);
            try self.writeAppText(" : U64\n    ");
            try self.writeAppSymbol(arg_sym);
            try self.app_output.print(self.allocator, " = {d}.U64\n", .{self.reader.intRangeAtMost(u8, 0, 3)});
            continue;
        }

        if (!types.containsOpenRow(ptyp)) {
            try self.writeAppText("    ");
            try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, arg_sym, ptyp);
            try self.writeAppText(" : ");
            try types.writeTypeTo(&self.app_output, self.allocator, ptyp);
            try self.writeAppText("\n");
        }
        try self.writeAppText("    ");
        try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, arg_sym, ptyp);
        try self.writeAppText(" = ");
        try self.module.writePureExprForType(&self.app_output, self.allocator, self.reader, ptyp, 1);
        try self.writeAppText("\n");
    }

    const res_sym = self.module.freshSymbol(.value);
    if (!types.containsOpenRow(concrete_res)) {
        try self.writeAppText("    ");
        try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, res_sym, concrete_res);
        try self.writeAppText(" : ");
        try types.writeTypeTo(&self.app_output, self.allocator, concrete_res);
        try self.writeAppText("\n");
    }
    try self.writeAppText("    ");
    try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, res_sym, concrete_res);
    try self.writeAppText(" = ");
    try self.writeAppSymbol(root_sym);
    try self.writeAppText(".");
    try self.writeAppSymbol(method.symbol);
    if (method.effectful) try self.writeAppText("!");
    try self.writeAppText("(");
    for (0..method.arity) |pi| {
        if (pi > 0) try self.writeAppText(", ");
        try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, arg_syms[pi], arg_types[pi]);
    }
    try self.writeAppText(")\n");

    const part = try self.emitScoreBinding(res_sym, concrete_res, 0);
    const next_acc = self.module.freshSymbol(.value);
    try self.writeAppText("    ");
    try self.writeAppSymbol(next_acc);
    try self.writeAppText(" = U64.plus_wrap(");
    try self.writeAppSymbol(acc);
    try self.writeAppText(", ");
    try self.writeAppSymbol(part);
    try self.writeAppText(")\n");
    return next_acc;
}

/// Bind a `U64` score computed from `sym : typ` so the value is actually
/// consumed (preventing dead-code elimination while staying total and
/// panic-free).
fn emitScoreBinding(self: *Self, sym: Symbol, typ: TypeId, depth: u8) std.mem.Allocator.Error!Symbol {
    const types = self.module.getTypeTable();
    const out = self.module.freshSymbol(.value);

    if (depth >= 4) {
        try self.writeAppText("    ");
        try self.writeAppSymbol(out);
        try self.writeAppText(" = 0.U64\n");
        return out;
    }

    switch (types.get(typ)) {
        .u64 => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = ");
            try self.writeAppSymbol(sym);
            try self.writeAppText("\n");
        },
        .bool => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = if ");
            try self.writeAppSymbol(sym);
            try self.writeAppText(" 1.U64 else 0.U64\n");
        },
        .str => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = Str.count_utf8_bytes(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(")\n");
        },
        .u8 => try self.emitNumScore(out, sym, "0.U8"),
        .i8 => try self.emitNumScore(out, sym, "0.I8"),
        .u16 => try self.emitNumScore(out, sym, "0.U16"),
        .i16 => try self.emitNumScore(out, sym, "0.I16"),
        .u32 => try self.emitNumScore(out, sym, "0.U32"),
        .i32 => try self.emitNumScore(out, sym, "0.I32"),
        .i64 => try self.emitNumScore(out, sym, "0.I64"),
        .u128 => try self.emitNumScore(out, sym, "0.U128"),
        .i128 => try self.emitNumScore(out, sym, "0.I128"),
        .dec => try self.emitNumScore(out, sym, "0.0.Dec"),
        .f32 => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = Str.count_utf8_bytes(F32.to_str(");
            try self.writeAppSymbol(sym);
            try self.writeAppText("))\n");
        },
        .f64 => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = Str.count_utf8_bytes(F64.to_str(");
            try self.writeAppSymbol(sym);
            try self.writeAppText("))\n");
        },
        .empty_record => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = 0.U64\n");
        },
        .list => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = List.len(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(")\n");
        },
        .dict => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = Dict.len(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(")\n");
        },
        .set => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = Set.len(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(")\n");
        },
        .try_type => {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = if Try.is_ok(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(") 1.U64 else 0.U64\n");
        },
        .box_type => |inner| {
            const unboxed = self.module.freshSymbol(.value);
            try self.writeAppText("    ");
            try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, unboxed, inner);
            try self.writeAppText(" = Box.unbox(");
            try self.writeAppSymbol(sym);
            try self.writeAppText(")\n");
            return self.emitScoreBinding(unboxed, inner, depth + 1);
        },
        .tuple => |range| {
            const elem0 = types.types.items[range.start];
            const projected = self.module.freshSymbol(.value);
            try self.writeAppText("    ");
            try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, projected, elem0);
            try self.writeAppText(" = ");
            try self.writeAppSymbol(sym);
            try self.writeAppText(".0\n");
            return self.emitScoreBinding(projected, elem0, depth + 1);
        },
        .record => |rec| {
            var chosen_field: ?TypedCodeGenerator.RecordField = null;
            for (types.fieldsOf(rec.fields)) |f| {
                if (!f.optional) {
                    chosen_field = f;
                    break;
                }
            }
            if (chosen_field) |f| {
                const projected = self.module.freshSymbol(.value);
                try self.writeAppText("    ");
                try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, projected, f.typ);
                try self.writeAppText(" = ");
                try self.writeAppSymbol(sym);
                try self.writeAppText(".");
                try self.writeAppSymbol(f.name);
                try self.writeAppText("\n");
                return self.emitScoreBinding(projected, f.typ, depth + 1);
            }
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = 0.U64\n");
        },
        .tag_union => |tu| {
            try self.writeAppText("    ");
            try self.writeAppSymbol(out);
            try self.writeAppText(" = match ");
            try self.writeAppSymbol(sym);
            try self.writeAppText(" {\n");
            for (0..tu.tags.len) |i| {
                const variant = types.tags.items[tu.tags.start + i];
                try self.writeAppText("        ");
                try self.writeAppSymbol(variant.name);
                if (variant.payloads.len > 0) {
                    try self.writeAppText("(");
                    for (0..variant.payloads.len) |pi| {
                        if (pi > 0) try self.writeAppText(", ");
                        try self.writeAppText("_");
                    }
                    try self.writeAppText(")");
                }
                try self.app_output.print(self.allocator, " => {d}.U64\n", .{i});
            }
            if (tu.open) {
                try self.writeAppText("        _ => 99.U64\n");
            }
            try self.writeAppText("    }\n");
        },
        .nominal => |n| {
            if (!types.canLiftNominal(n.def, null)) {
                try self.writeAppText("    ");
                try self.writeAppSymbol(out);
                try self.writeAppText(" = Str.count_utf8_bytes(Str.inspect(");
                try self.writeAppSymbol(sym);
                try self.writeAppText("))\n");
                return out;
            }
            const def = types.nominalDef(n.def);
            const subst = Substitution.fromArgs(types.typesOf(n.type_args));
            switch (def.kind) {
                .record => |fr| {
                    var chosen_idx: ?usize = null;
                    for (0..fr.len) |i| {
                        if (!types.fields.items[fr.start + i].optional) {
                            chosen_idx = i;
                            break;
                        }
                    }
                    if (chosen_idx) |i| {
                        const f = types.fields.items[fr.start + i];
                        const ftyp = try types.substitute(f.typ, subst);
                        const projected = self.module.freshSymbol(.value);
                        try self.writeAppText("    ");
                        try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, projected, ftyp);
                        try self.writeAppText(" = ");
                        try self.writeAppSymbol(sym);
                        try self.writeAppText(".");
                        try self.writeAppSymbol(f.name);
                        try self.writeAppText("\n");
                        return self.emitScoreBinding(projected, ftyp, depth + 1);
                    }
                    try self.writeAppText("    ");
                    try self.writeAppSymbol(out);
                    try self.writeAppText(" = 0.U64\n");
                },
                .tag_union => |tr| {
                    try self.writeAppText("    ");
                    try self.writeAppSymbol(out);
                    try self.writeAppText(" = match ");
                    try self.writeAppSymbol(sym);
                    try self.writeAppText(" {\n");
                    for (0..tr.len) |i| {
                        const variant = types.tags.items[tr.start + i];
                        try self.writeAppText("        ");
                        try types.writeNominalNameTo(&self.app_output, self.allocator, n.def);
                        try self.writeAppText(".");
                        try self.writeAppSymbol(variant.name);
                        if (variant.payloads.len > 0) {
                            try self.writeAppText("(");
                            for (0..variant.payloads.len) |pi| {
                                if (pi > 0) try self.writeAppText(", ");
                                try self.writeAppText("_");
                            }
                            try self.writeAppText(")");
                        }
                        try self.app_output.print(self.allocator, " => {d}.U64\n", .{i});
                    }
                    try self.writeAppText("    }\n");
                },
            }
        },
        .func => |f| {
            const called = self.module.freshSymbol(.value);
            try self.writeAppText("    ");
            try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, called, f.result);
            try self.writeAppText(" = ");
            try Patterns.writeBindingSymbol(types, &self.app_output, self.allocator, sym, typ);
            try self.writeAppText("(");
            for (0..f.params.len) |pi| {
                if (pi > 0) try self.writeAppText(", ");
                const ptyp = types.types.items[f.params.start + pi];
                try self.module.writePureExprForType(&self.app_output, self.allocator, self.reader, ptyp, 0);
            }
            try self.writeAppText(")\n");
            return self.emitScoreBinding(called, f.result, depth + 1);
        },
        .type_var => unreachable,
    }
    return out;
}

fn emitNumScore(self: *Self, out: Symbol, sym: Symbol, zero_lit: []const u8) std.mem.Allocator.Error!void {
    try self.writeAppText("    ");
    try self.writeAppSymbol(out);
    try self.writeAppText(" = if (");
    try self.writeAppSymbol(sym);
    try self.writeAppText(" == ");
    try self.writeAppText(zero_lit);
    try self.writeAppText(") 0.U64 else 1.U64\n");
}

fn pickConcreteTypeForWhere(
    types: *TypeTable,
    pool: []const TypeId,
    where_kind: TypedCodeGenerator.WhereKind,
    avoid: ?TypeId,
    reader: *FuzzReader,
) std.mem.Allocator.Error!TypeId {
    var buf: [48]TypeId = undefined;
    var count: usize = 0;
    for (pool) |t| {
        if (count >= buf.len) break;
        if (avoid != null and t == avoid.?) continue;
        if (types.containsTypeVar(t) or types.containsEffectfulFunc(t) or types.containsOpenRow(t)) continue;
        const ok = switch (where_kind) {
            .none => true,
            .is_eq => types.isEq(t),
            .hash_eq => types.isHashableEq(t),
            .to_str => types.hasToStr(t),
            .to_inspect => types.hasToInspect(t),
        };
        if (!ok) continue;
        buf[count] = t;
        count += 1;
    }
    if (count > 0) {
        return buf[reader.intRangeLessThan(usize, 0, count)];
    }
    // Guaranteed distinct fallbacks for every `where` constraint so multi-type
    // instantiation always produces two distinct concrete types!
    return switch (where_kind) {
        .to_inspect => blk: {
            const d_t = try types.makeDict(types.str_id, types.u64_id);
            const s_t = try types.makeSet(types.u64_id);
            break :blk if (avoid != null and avoid.? == d_t) s_t else d_t;
        },
        .to_str => if (avoid != null and avoid.? == types.u64_id) types.str_id else types.u64_id,
        .none, .is_eq, .hash_eq => if (avoid != null and avoid.? == types.u64_id) types.str_id else types.u64_id,
    };
}

fn writePlatform(self: *Self) std.mem.Allocator.Error!void {
    try self.writePlatformText("platform \"\"\n    requires {} { ");
    try self.writePlatformSymbol(self.symbols.app_entry);
    try self.writePlatformText("! : {} => I32 }\n    exposes []\n    packages {}\n    provides { \"main\": ");
    try self.writePlatformSymbol(self.symbols.platform_entry);
    try self.writePlatformText("! }\n    targets: {\n        inputs_dir: \"targets/\",\n");
    for (build_targets) |target| {
        try self.writePlatformText("        ");
        try self.writePlatformText(@tagName(target));
        try self.writePlatformText(": { inputs: [app], output: Archive },\n");
    }
    try self.writePlatformText("    }\n\n");
    try self.writePlatformSymbol(self.symbols.platform_entry);
    try self.writePlatformText("! : {} => I32\n");
    try self.writePlatformSymbol(self.symbols.platform_entry);
    try self.writePlatformText("! = ");
    try self.writePlatformSymbol(self.symbols.app_entry);
    try self.writePlatformText("!\n");
}

fn writeAppSymbol(self: *Self, symbol: Symbol) std.mem.Allocator.Error!void {
    try TypedCodeGenerator.writeSymbolTo(&self.app_output, self.allocator, symbol);
}

fn writePlatformSymbol(self: *Self, symbol: Symbol) std.mem.Allocator.Error!void {
    try TypedCodeGenerator.writeSymbolTo(&self.platform_output, self.allocator, symbol);
}

fn writeAppText(self: *Self, text: []const u8) std.mem.Allocator.Error!void {
    try self.app_output.appendSlice(self.allocator, text);
}

fn writePlatformText(self: *Self, text: []const u8) std.mem.Allocator.Error!void {
    try self.platform_output.appendSlice(self.allocator, text);
}

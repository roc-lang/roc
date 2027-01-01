//! Unit tests to verify `CIR.Statement` are correctly stored in `NodeStore`

const std = @import("std");
const testing = std.testing;
const base = @import("base");
const types = @import("types");
const builtins = @import("builtins");

const StringLiteral = base.StringLiteral;
const CIR = @import("../CIR.zig");
const ModuleEnv = @import("../ModuleEnv.zig");
const NodeStore = @import("../NodeStore.zig");
const RocDec = builtins.dec.RocDec;
const CalledVia = base.CalledVia;
const TypeVar = types.Var;
const Ident = base.Ident;
const from_raw_offsets = base.Region.from_raw_offsets;

var rand = std.Random.DefaultPrng.init(1234);

/// Generate a random index of type `T`.
fn rand_idx(comptime T: type) T {
    return @fromBackingInt(@intCast(rand.random().int(u32)));
}

/// Generate a random index of type `T`.
fn rand_idx_u16(comptime T: type) T {
    return @fromBackingInt(@intCast(rand.random().int(u16)));
}

/// Helper to create a `DataSpan` from raw start and length positions.
fn rand_span() base.DataSpan {
    const start = rand.random().int(u32);
    const len = rand.random().int(u30);
    return base.DataSpan{
        .start = start,
        .len = len,
    };
}

/// Generate a random identifier index.
fn rand_ident_idx() Ident.Idx {
    return @bitCast(rand.random().int(u32));
}

/// Checks that the kind, view and per-kind readers of a stored node of the
/// family named `family` ("expr", "pattern", ...) agree with its full decode.
fn expectReadersAgree(comptime family: []const u8, store: *const NodeStore, idx: anytype, decoded: anytype) error{ TestUnexpectedResult, TestExpectedEqual }!void {
    const kind = @field(NodeStore, family ++ "Kind")(store, idx);
    try testing.expectEqual(std.meta.activeTag(decoded), kind);
    const view = @field(NodeStore, family ++ "View")(store, idx);
    inline for (comptime std.enums.values(@TypeOf(kind))) |k| {
        if (kind == k) {
            const variant = @field(decoded, @tagName(k));
            const kind_view = @field(view, @tagName(k));
            try testing.expectEqualDeep(variant, kind_view.decode());
            try testing.expectEqualDeep(variant, @field(NodeStore, family ++ "As")(store, idx, k).?);
            const Variant = @TypeOf(variant);
            if (@typeInfo(Variant) == .@"struct") {
                inline for (comptime std.meta.fieldNames(Variant)) |name| {
                    try testing.expectEqualDeep(@field(variant, name), kind_view.get(@field(std.meta.FieldEnum(Variant), name)));
                }
            }
        }
    }
}

/// Helper to create a random region.
fn rand_region() base.Region {
    const start = rand.random().int(u32);
    var end = rand.random().int(u32);
    while (start > end) {
        end = rand.random().int(u32);
    }
    return from_raw_offsets(start, end);
}

test "NodeStore round trip - Statements" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    var statements = std.ArrayList(CIR.Statement).empty;
    defer statements.deinit(gpa);

    try statements.append(gpa, CIR.Statement{
        .s_decl = .{
            .pattern = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .anno = rand_idx(CIR.Annotation.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_var = .{
            .pattern_idx = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .anno = rand_idx(CIR.Annotation.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_var_uninitialized = .{
            .pattern_idx = rand_idx(CIR.Pattern.Idx),
            .anno = rand_idx(CIR.Annotation.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_reassign = .{
            .pattern_idx = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_expr = .{
            .expr = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_crash = .{
            .msg = rand_idx(StringLiteral.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_dbg = .{
            .expr = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_expect = .{
            .body = rand_idx(CIR.Expr.Idx),
            .kind = .effectful,
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_for = .{
            .kind = .iter,
            .patt = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });
    try statements.append(gpa, CIR.Statement{
        .s_for = .{
            .kind = .stream,
            .patt = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_while = .{
            .cond = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_infinite_loop = .{
            .cond = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_breakable_loop = .{
            .cond = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_return = .{
            .expr = rand_idx(CIR.Expr.Idx),
            .lambda = rand_idx(CIR.Expr.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_import = .{
            .module_name_tok = rand_ident_idx(),
            .qualifier_tok = rand_ident_idx(),
            .alias_tok = rand_ident_idx(),
            .exposes = CIR.ExposedItem.Span{ .span = rand_span() },
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_alias_decl = .{
            .header = rand_idx(CIR.TypeHeader.Idx),
            .anno = rand_idx(CIR.TypeAnno.Idx),
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_nominal_decl = .{
            .header = rand_idx(CIR.TypeHeader.Idx),
            .anno = rand_idx(CIR.TypeAnno.Idx),
            .is_opaque = false,
            .is_non_exhaustive = true,
        },
    });

    try statements.append(gpa, CIR.Statement{
        .s_where_alias_decl = .{
            .header = rand_idx(CIR.TypeHeader.Idx),
            .receiver = rand_idx(CIR.TypeAnno.Idx),
            .where = .{
                .span = rand_span(),
                .owners = .{ .span = rand_span() },
            },
        },
    });

    try statements.append(gpa, CIR.Statement{ .s_type_anno = .{
        .name = rand_ident_idx(),
        .anno = rand_idx(CIR.TypeAnno.Idx),
        .where = null,
    } });

    try statements.append(gpa, CIR.Statement{ .s_type_var_alias = .{
        .alias_name = rand_ident_idx(),
        .type_var_name = rand_ident_idx(),
        .type_var_anno = rand_idx(CIR.TypeAnno.Idx),
    } });

    try statements.append(gpa, CIR.Statement{ .s_runtime_error = .{
        .diagnostic = rand_idx(CIR.Diagnostic.Idx),
    } });

    try statements.append(gpa, CIR.Statement{ .s_break = .{} });

    try statements.append(gpa, CIR.Statement{ .s_continue = .{} });

    for (statements.items, 0..) |stmt, i| {
        const region = from_raw_offsets(@intCast(i * 100), @intCast(i * 100 + 50));
        const idx = try store.addStatement(stmt, region);
        const retrieved = store.getStatement(idx);

        try testing.expectEqualDeep(stmt, retrieved);
        try expectReadersAgree("statement", &store, idx, retrieved);
    }

    const actual_test_count = statements.items.len;
    if (actual_test_count < NodeStore.MODULEENV_STATEMENT_NODE_COUNT) {
        return error.IncompleteStatementTestCoverage;
    }
}

test "NodeStore round trip - Expressions" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    var expressions = std.ArrayList(CIR.Expr).empty;
    defer expressions.deinit(gpa);

    try expressions.append(gpa, CIR.Expr{
        .e_num = .{
            .value = .{ .bytes = @bitCast(@as(i128, 42)), .kind = .i128 },
            .kind = .i128,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_frac_f32 = .{ .value = rand.random().float(f32), .has_suffix = false },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_frac_f64 = .{ .value = rand.random().float(f64), .has_suffix = false },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_dec = .{
            .value = RocDec{ .num = 314 },
            .has_suffix = false,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_dec_small = .{
            .value = .{
                .numerator = rand.random().int(i16),
                .denominator_power_of_ten = rand.random().int(u8),
            },
            .has_suffix = false,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_num_from_numeral = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_typed_int = .{
            .value = .{ .bytes = @bitCast(@as(i128, 42)), .kind = .i128 },
            .type_name = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_typed_frac = .{
            .value = .{ .bytes = @bitCast(@as(i128, 314)), .kind = .i128 },
            .type_name = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_typed_num_from_numeral = .{
            .type_name = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_str_segment = .{
            .literal = rand_idx(StringLiteral.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_str = .{
            .span = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_interpolation = .{
            .first = rand_idx(CIR.Expr.Idx),
            .parts = CIR.Expr.Span{ .span = rand_span() },
            .method_name_region = rand_region(),
            .constraint_fn_var = rand_idx(types.Var),
            .assembler_fn_var = rand_idx(types.Var),
            .dispatcher_var = rand_idx(types.Var),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_bytes_literal = .{
            .literal = rand_idx(StringLiteral.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_local = .{
            .pattern_idx = rand_idx(CIR.Pattern.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_external = .{
            .module_idx = rand_idx_u16(CIR.Import.Idx),
            .target_node_idx = rand.random().int(u16),
            .ident_idx = rand_ident_idx(),
            .region = rand_region(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_associated_local = .{
            .type_node_idx = rand.random().int(u32),
            .type_ident = rand_ident_idx(),
            .item_ident = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_associated = .{
            .module_idx = rand_idx_u16(CIR.Import.Idx),
            .type_node_idx = rand.random().int(u32),
            .type_ident = rand_ident_idx(),
            .item_ident = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_associated_resolved = .{
            .module_identity = rand_idx(base.ModuleIdentity.Idx),
            .target_node_idx = rand.random().int(u32),
            .target_def_idx = rand_idx(CIR.Def.Idx),
            .source_ident = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lookup_required = .{
            .requires_idx = ModuleEnv.RequiredType.SafeList.Idx.fromU32(rand.random().int(u32)),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_list = .{
            .elems = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_tuple = .{
            .elems = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_tuple_access = .{
            .tuple = rand_idx(CIR.Expr.Idx),
            .elem_index = rand.random().int(u32) % 10,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_match = CIR.Expr.Match{
            .cond = rand_idx(CIR.Expr.Idx),
            .branches = CIR.Expr.Match.Branch.Span{ .span = rand_span() },
            .exhaustive = rand_idx(TypeVar),
            .is_try_suffix = false,
            .skip_exhaustiveness = false,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_if = .{
            .branches = CIR.Expr.IfBranch.Span{ .span = rand_span() },
            .final_else = rand_idx(CIR.Expr.Idx),
            .origin = .source,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_call = .{
            .func = rand_idx(CIR.Expr.Idx),
            .args = CIR.Expr.Span{ .span = rand_span() },
            .called_via = CalledVia.apply,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_record = .{
            .fields = CIR.RecordField.Span{ .span = rand_span() },
            .unsets = CIR.UnsetField.Span{ .span = rand_span() },
            .ext = null,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_empty_list = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_block = .{
            .stmts = CIR.Statement.Span{ .span = rand_span() },
            .final_expr = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_tag = .{
            .name = rand_ident_idx(),
            .args = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_nominal = .{
            .nominal_type_decl = rand_idx(CIR.Statement.Idx),
            .backing_expr = rand_idx(CIR.Expr.Idx),
            .backing_type = .tag,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_zero_argument_tag = .{
            .closure_name = rand_ident_idx(),
            .variant_var = rand_idx(TypeVar),
            .ext_var = rand_idx(TypeVar),
            .name = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_closure = .{
            .lambda_idx = rand_idx(CIR.Expr.Idx),
            .captures = CIR.Expr.Capture.Span{ .span = rand_span() },
            .tag_name = rand_ident_idx(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_lambda = .{
            .args = CIR.Pattern.Span{ .span = rand_span() },
            .body = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_binop = CIR.Expr.Binop.init(
            .add,
            rand_idx(CIR.Expr.Idx),
            rand_idx(CIR.Expr.Idx),
        ),
    });
    try expressions.append(gpa, CIR.Expr{
        .e_unary_minus = CIR.Expr.UnaryMinus.init(rand_idx(CIR.Expr.Idx)),
    });
    try expressions.append(gpa, CIR.Expr{
        .e_field_access = .{
            .receiver = rand_idx(CIR.Expr.Idx),
            .segments = .{
                .start = rand_idx(CIR.Expr.FieldAccessSegment.Idx),
                .len = @max(rand.random().int(u30), 1),
            },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_method_call = .{
            .receiver = rand_idx(CIR.Expr.Idx),
            .method_name = rand_ident_idx(),
            .method_name_region = rand_region(),
            .args = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_dispatch_call = .{
            .receiver = rand_idx(CIR.Expr.Idx),
            .method_name = rand_ident_idx(),
            .method_name_region = rand_region(),
            .args = CIR.Expr.Span{ .span = rand_span() },
            .constraint_fn_var = rand_idx(types.Var),
            .surface_origin = .{ .binop = .add },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_structural_eq = .{
            .lhs = rand_idx(CIR.Expr.Idx),
            .rhs = rand_idx(CIR.Expr.Idx),
            .negated = rand.random().boolean(),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_structural_hash = .{
            .value = rand_idx(CIR.Expr.Idx),
            .hasher = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_method_eq = .{
            .lhs = rand_idx(CIR.Expr.Idx),
            .rhs = rand_idx(CIR.Expr.Idx),
            .negated = rand.random().boolean(),
            .constraint_fn_var = rand_idx(types.Var),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_type_method_call = .{
            .type_dispatch_stmt = rand_idx(CIR.Statement.Idx),
            .method_name = rand_ident_idx(),
            .method_name_region = rand_region(),
            .args = CIR.Expr.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_type_dispatch_call = .{
            .owner = .{ .statement = rand_idx(CIR.Statement.Idx) },
            .method_name = rand_ident_idx(),
            .method_name_region = rand_region(),
            .args = CIR.Expr.Span{ .span = rand_span() },
            .constraint_fn_var = rand_idx(types.Var),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_type_dispatch_call = .{
            .owner = .{ .dispatcher = rand_idx(types.Var) },
            .method_name = rand_ident_idx(),
            .method_name_region = rand_region(),
            .args = CIR.Expr.Span{ .span = rand_span() },
            .constraint_fn_var = rand_idx(types.Var),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_runtime_error = .{
            .diagnostic = rand_idx(CIR.Diagnostic.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_crash = .{
            .msg = rand_idx(StringLiteral.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_dbg = .{
            .expr = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_expect_err = .{
            .expr = rand_idx(CIR.Expr.Idx),
            .snippet = rand_idx(StringLiteral.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_empty_record = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_expect = .{
            .body = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_nominal_external = .{
            .module = .{ .import = rand_idx_u16(CIR.Import.Idx) },
            .target_node_idx = rand.random().int(u16),
            .backing_expr = rand_idx(CIR.Expr.Idx),
            .backing_type = .tag,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_deferred_import_ref = .{
            .ref = rand_idx_u16(ModuleEnv.DeferredImportRef.Idx),
            .backing = null,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_deferred_import_ref = .{
            .ref = rand_idx_u16(ModuleEnv.DeferredImportRef.Idx),
            .backing = .{ .expr = rand_idx(CIR.Expr.Idx), .ty = .tag },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_ellipsis = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_anno_only = .{
            .ident = rand_ident_idx(),
            .kind = .unsupported_generated_method,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_derived_method = .{
            .ident = rand_ident_idx(),
            .kind = .encoder,
            .owner = rand_idx(CIR.Statement.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_hosted_lambda = .{
            .symbol_name = rand_ident_idx(),
            .args = CIR.Pattern.Span{ .span = rand_span() },
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_return = .{
            .expr = rand_idx(CIR.Expr.Idx),
            .lambda = rand_idx(CIR.Expr.Idx),
            .context = .return_expr,
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_break = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_continue = .{},
    });
    try expressions.append(gpa, CIR.Expr{
        .e_for = .{
            .kind = .iter,
            .patt = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_for = .{
            .kind = .stream,
            .patt = rand_idx(CIR.Pattern.Idx),
            .expr = rand_idx(CIR.Expr.Idx),
            .body = rand_idx(CIR.Expr.Idx),
        },
    });
    try expressions.append(gpa, CIR.Expr{
        .e_run_low_level = .{
            .op = .str_count_utf8_bytes,
            .args = .{ .span = .{ .start = rand.random().int(u32), .len = rand.random().int(u32) } },
        },
    });

    for (expressions.items, 0..) |expr, i| {
        const region = from_raw_offsets(@intCast(i * 100), @intCast(i * 100 + 50));
        const idx = try store.addExpr(expr, region);
        const retrieved = store.getExpr(idx);

        try testing.expectEqualDeep(expr, retrieved);
        try expectReadersAgree("expr", &store, idx, retrieved);
    }

    const actual_test_count = expressions.items.len;
    if (actual_test_count < NodeStore.MODULEENV_EXPR_NODE_COUNT) {
        return error.IncompleteExpressionTestCoverage;
    }
}

test "NodeStore mixed field-access path preserves segment order, modes, and regions" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    const expected_segments = [_]CIR.Expr.FieldAccessSegment{
        .{ .name = @bitCast(@as(u32, 11)), .mode = .required },
        .{ .name = @bitCast(@as(u32, 22)), .mode = .optional },
        .{ .name = @bitCast(@as(u32, 33)), .mode = .required },
    };
    const expected_regions = [_]base.Region{
        from_raw_offsets(10, 14),
        from_raw_offsets(14, 21),
        from_raw_offsets(21, 29),
    };

    // A path builder owns only its reserved node tail. Rolling one back must
    // leave unrelated index spans untouched.
    const sentinel_expr: CIR.Expr.Idx = @fromBackingInt(@intCast(0x1234_5678));
    const prefix = try store.appendExprSpan(&.{sentinel_expr});
    const abandoned = try store.startFieldAccessPath(2);
    _ = store.appendFieldAccessPathSegmentAssumeCapacity(abandoned, .{
        .name = @bitCast(@as(u32, 99)),
        .mode = .optional,
    }, from_raw_offsets(1, 2));
    store.rollbackFieldAccessPath(abandoned);
    try testing.expectEqualSlices(CIR.Expr.Idx, &.{sentinel_expr}, store.sliceExpr(prefix));

    // Canon consumes the flat AST in source order, and CIR retains that order
    // directly in the contiguous node range.
    const builder = try store.startFieldAccessPath(expected_segments.len);
    for (expected_segments, expected_regions) |segment, region| {
        _ = store.appendFieldAccessPathSegmentAssumeCapacity(builder, segment, region);
    }
    const segments = store.finishFieldAccessPath(builder);
    try testing.expectEqualSlices(CIR.Expr.Idx, &.{sentinel_expr}, store.sliceExpr(prefix));

    const expected_expr = CIR.Expr{ .e_field_access = .{
        .receiver = @fromBackingInt(@intCast(41)),
        .segments = segments,
    } };
    const expr_idx = try store.addExpr(expected_expr, from_raw_offsets(2, 29));
    try testing.expectEqualDeep(expected_expr, store.getExpr(expr_idx));

    try testing.expectEqual(@as(u32, expected_segments.len), segments.len);
    for (expected_segments, expected_regions, 0..) |expected_segment, expected_region, position| {
        const segment_idx = store.fieldAccessSegmentAt(segments, @intCast(position));
        try testing.expectEqualDeep(expected_segment, store.getFieldAccessSegment(segment_idx));
        try testing.expectEqualDeep(expected_region, store.getFieldAccessSegmentRegion(segment_idx));
    }

    var cloned = try store.clone(gpa);
    defer cloned.deinit();
    try testing.expectEqualDeep(expected_expr, cloned.getExpr(expr_idx));
    for (expected_segments, expected_regions, 0..) |expected_segment, expected_region, position| {
        const segment_idx = cloned.fieldAccessSegmentAt(segments, @intCast(position));
        try testing.expectEqualDeep(expected_segment, cloned.getFieldAccessSegment(segment_idx));
        try testing.expectEqualDeep(expected_region, cloned.getFieldAccessSegmentRegion(segment_idx));
    }

    try cloned.ensureScratch();
    try testing.expectEqual(@as(u32, 0), cloned.scratchExprTop());
}

test "NodeStore round trip - Diagnostics" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    var diagnostics = std.ArrayList(CIR.Diagnostic).empty;
    defer diagnostics.deinit(gpa);

    // Test all diagnostic types to ensure complete coverage
    try diagnostics.append(gpa, CIR.Diagnostic{
        .not_implemented = .{
            .feature = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .invalid_num_literal = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .ident_already_in_scope = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .crash_expects_string = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .ident_not_in_scope = .{
            .ident = rand_ident_idx(),
            .suggestion = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .read_uninitialized_var = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .self_referential_definition = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .recursive_value = .{
            .ident = rand_ident_idx(),
            .pattern = rand_idx(CIR.Pattern.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .circular_value_definition = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .local_reference_before_definition = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .mutually_recursive_local_definitions = .{
            .ident1 = rand_ident_idx(),
            .ident2 = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .erroneous_value_use = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .erroneous_value_expr = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .qualified_ident_does_not_exist = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .invalid_top_level_statement = .{
            .stmt = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .invalid_associated_statement = .{
            .stmt = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .expr_not_canonicalized = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .expr_syntax_error = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .unreachable_string_pattern_capture = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .pattern_arg_invalid = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .pattern_not_canonicalized = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .if_expr_without_else = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_update_call_target_immutable = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_captured_by_function = .{
            .ident = rand_ident_idx(),
            .constant = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_captured_by_method = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_update_call_target_field = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_update_call_target_not_binding = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_across_function_boundary = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .shadowing_warning = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_redeclared = .{
            .name = rand_ident_idx(),
            .redeclared_region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .undeclared_type = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .undeclared_type_var = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_alias_but_needed_nominal = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .malformed_type_annotation = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .malformed_where_clause = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .where_clause_not_allowed_in_type_decl = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .open_ext_not_allowed_in_type_decl = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .unnamed_field_not_allowed_in_structural_record = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .optional_field_cannot_have_default = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .unnamed_field_cannot_have_default = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .default_not_allowed_in_structural_record = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .default_not_allowed_on_local_type_decl = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .record_default_reference_cycle = .{
            .field_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_module_missing_matching_type = .{
            .module_name = rand_ident_idx(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_module_has_alias_not_nominal = .{
            .module_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .default_app_missing_main = .{
            .module_name = rand_ident_idx(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .module_name_reserved = .{
            .module_name = rand_ident_idx(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .default_app_wrong_arity = .{
            .arity = 2,
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .cannot_import_default_app = .{
            .module_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_name_case_mismatch = .{
            .module_name = rand_ident_idx(),
            .type_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .module_header_deprecated = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .roc_version_mismatch = .{
            .pinned = rand_ident_idx(),
            .running = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .redundant_expose_main_type = .{
            .type_name = rand_ident_idx(),
            .module_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .invalid_main_type_rename_in_exposing = .{
            .type_name = rand_ident_idx(),
            .alias = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .unused_variable = .{
            .ident = rand_ident_idx(),
            .binder = .variable,
            .region = rand_region(),
        },
    });
    try diagnostics.append(gpa, CIR.Diagnostic{
        .unused_variable = .{
            .ident = rand_ident_idx(),
            .binder = .shorthand_record_field,
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .used_underscore_variable = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_alias_redeclared = .{
            .name = rand_ident_idx(),
            .original_region = rand_region(),
            .redeclared_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .nominal_type_redeclared = .{
            .name = rand_ident_idx(),
            .original_region = rand_region(),
            .redeclared_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_shadowed_warning = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .builtin_type_shadowed_warning = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .builtin_import_conflict = .{
            .name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_parameter_conflict = .{
            .name = rand_ident_idx(),
            .parameter_name = rand_ident_idx(),
            .region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .duplicate_record_field = .{
            .field_name = rand_ident_idx(),
            .duplicate_region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .duplicate_pattern_binder = .{
            .ident = rand_ident_idx(),
            .duplicate_region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .duplicate_tag = .{
            .tag_name = rand_ident_idx(),
            .duplicate_region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .f64_pattern_literal = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_var_starting_with_dollar = .{
            .name = rand_ident_idx(),
            .suggested_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .where_alias_constraint_not_on_receiver = .{
            .receiver_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .underscore_in_type_declaration = .{
            .declared = rand.random().enumValue(CIR.DeclaredTypeKind),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .empty_tuple = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .exposed_but_not_implemented = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .provided_value_is_required = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .redundant_exposed = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
            .original_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .module_not_found = .{
            .module_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .value_not_exposed = .{
            .module_name = rand_ident_idx(),
            .value_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_not_exposed = .{
            .module_name = rand_ident_idx(),
            .type_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .private_type_in_exposed_type = .{
            .exposed_type = rand_ident_idx(),
            .private_type = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .private_type_in_exposed_field = .{
            .exposed_type = rand_ident_idx(),
            .field_name = rand_ident_idx(),
            .private_type = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .module_not_imported = .{
            .module_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .public_type_not_defined = .{
            .import_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .nested_type_not_found = .{
            .parent_name = rand_ident_idx(),
            .nested_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .internal_builtin_type = .{
            .parent_name = rand_ident_idx(),
            .nested_name = rand_ident_idx(),
            .kind = .http_header,
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .nested_value_not_found = .{
            .parent_name = rand_ident_idx(),
            .nested_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .record_builder_map2_not_found = .{
            .type_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .derived_traversal_ambiguous = .{
            .type_name = rand_ident_idx(),
            .method_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .derived_traversal_unsupported = .{
            .type_name = rand_ident_idx(),
            .method_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .too_many_exports = .{
            .count = rand.random().int(u32),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .type_from_missing_module = .{
            .module_name = rand_ident_idx(),
            .type_name = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .break_outside_loop = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .continue_outside_loop = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .effectful_expect_not_top_level = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .infinite_loop_never_exits = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .trailing_try_suffix = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .unreachable_code = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .return_outside_fn = .{
            .region = rand_region(),
            .context = .return_statement,
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .control_flow_in_expect = .{
            .region = rand_region(),
            .kind = .try_suffix,
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_reassigned_in_expect = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
            .declaration_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .mutually_recursive_type_aliases = .{
            .name = rand_ident_idx(),
            .other_name = rand_ident_idx(),
            .region = rand_region(),
            .other_region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .deprecated_number_suffix = .{
            .suffix = rand_idx(StringLiteral.Idx),
            .suggested = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .file_import_not_found = .{
            .path = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .file_import_io_error = .{
            .path = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .file_import_absolute_path = .{
            .path = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .file_import_not_utf8 = .{
            .path = rand_idx(StringLiteral.Idx),
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .range_op_chained = .{
            .region = rand_region(),
        },
    });

    try diagnostics.append(gpa, CIR.Diagnostic{
        .binding_name_does_not_match_mutability = .{
            .ident = rand_ident_idx(),
            .mutability = .mutable,
            .region = rand_region(),
        },
    });
    try diagnostics.append(gpa, CIR.Diagnostic{
        .binding_name_does_not_match_mutability = .{
            .ident = rand_ident_idx(),
            .mutability = .immutable,
            .region = rand_region(),
        },
    });
    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_in_binder_pattern = .{
            .ident = rand_ident_idx(),
            .position = .match_branch,
            .region = rand_region(),
        },
    });
    try diagnostics.append(gpa, CIR.Diagnostic{
        .var_in_binder_pattern = .{
            .ident = rand_ident_idx(),
            .position = .for_loop,
            .region = rand_region(),
        },
    });
    try diagnostics.append(gpa, CIR.Diagnostic{
        .punned_field_needs_var = .{
            .ident = rand_ident_idx(),
            .region = rand_region(),
        },
    });

    // Test the round-trip for all diagnostics
    for (diagnostics.items) |diagnostic| {
        const idx = try store.addDiagnostic(diagnostic);
        const retrieved = store.getDiagnostic(idx);

        try testing.expectEqualDeep(diagnostic, retrieved);
    }

    const actual_test_count = diagnostics.items.len;
    if (actual_test_count < NodeStore.MODULEENV_DIAGNOSTIC_NODE_COUNT) {
        return error.IncompleteDiagnosticTestCoverage;
    }
}

test "NodeStore round trip - TypeAnno" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    var type_annos = std.ArrayList(CIR.TypeAnno).empty;
    defer type_annos.deinit(gpa);

    // Test all TypeAnno variants to ensure complete coverage
    try type_annos.append(gpa, CIR.TypeAnno{
        .apply = .{
            .name = rand_ident_idx(),
            .base = .{ .builtin = .dec },
            .args = CIR.TypeAnno.Span{ .span = rand_span() },
        },
    });
    try type_annos.append(gpa, CIR.TypeAnno{
        .apply = .{
            .name = rand_ident_idx(),
            .base = .{ .local = .{ .decl_idx = @fromBackingInt(@intCast(10)) } },
            .args = CIR.TypeAnno.Span{ .span = rand_span() },
        },
    });
    try type_annos.append(gpa, CIR.TypeAnno{
        .apply = .{
            .name = rand_ident_idx(),
            .base = .{ .external = .{
                .module_idx = rand_idx(CIR.Import.Idx),
                .target_node_idx = rand.random().int(u16),
            } },
            .args = CIR.TypeAnno.Span{ .span = rand_span() },
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .rigid_var = .{
            .name = rand_ident_idx(),
        },
    });
    try type_annos.append(gpa, CIR.TypeAnno{
        .rigid_var_lookup = .{
            .ref = rand_idx(CIR.TypeAnno.Idx),
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .underscore = {},
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .lookup = .{
            .name = rand_ident_idx(),
            .base = .{ .builtin = .dec },
        },
    });
    try type_annos.append(gpa, CIR.TypeAnno{
        .lookup = .{
            .name = rand_ident_idx(),
            .base = .{ .local = .{ .decl_idx = @fromBackingInt(@intCast(10)) } },
        },
    });
    try type_annos.append(gpa, CIR.TypeAnno{
        .lookup = .{
            .name = rand_ident_idx(),
            .base = .{ .external = .{
                .module_idx = rand_idx(CIR.Import.Idx),
                .target_node_idx = rand.random().int(u16),
            } },
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .tag_union = .{
            .tags = CIR.TypeAnno.Span{ .span = rand_span() },
            .ext = rand_idx(CIR.TypeAnno.Idx),
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .tag = .{
            .name = rand_ident_idx(),
            .args = CIR.TypeAnno.Span{ .span = rand_span() },
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .tuple = .{
            .elems = CIR.TypeAnno.Span{ .span = rand_span() },
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .record = .{
            .fields = CIR.TypeAnno.RecordField.Span{ .span = rand_span() },
            .ext = null,
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .@"fn" = .{
            .args = CIR.TypeAnno.Span{ .span = rand_span() },
            .ret = rand_idx(CIR.TypeAnno.Idx),
            .effectful = rand.random().boolean(),
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .parens = .{
            .anno = rand_idx(CIR.TypeAnno.Idx),
        },
    });

    try type_annos.append(gpa, CIR.TypeAnno{
        .malformed = .{
            .diagnostic = rand_idx(CIR.Diagnostic.Idx),
        },
    });

    // Test the round-trip for all type annotations
    for (type_annos.items, 0..) |type_anno, i| {
        const region = from_raw_offsets(@intCast(i * 100), @intCast(i * 100 + 50));
        const idx = try store.addTypeAnno(type_anno, region);
        const retrieved = store.getTypeAnno(idx);

        try testing.expectEqualDeep(type_anno, retrieved);
        try expectReadersAgree("typeAnno", &store, idx, retrieved);
    }

    // We have extra tests for:
    // * apply -> 2
    // * lookup -> 2
    const extra_test_count = 4;

    const actual_test_count = type_annos.items.len;
    if (actual_test_count - extra_test_count < NodeStore.MODULEENV_TYPE_ANNO_NODE_COUNT) {
        return error.IncompleteTypeAnnoTestCoverage;
    }
}

test "NodeStore round trip - annotation record field optionality" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    const fields = [_]CIR.TypeAnno.RecordField{
        .{
            .name = @bitCast(@as(u32, 1)),
            .ty = @fromBackingInt(@intCast(2)),
            .is_optional = false,
            .is_unnamed = false,
        },
        .{
            .name = @bitCast(@as(u32, 3)),
            .ty = @fromBackingInt(@intCast(4)),
            .is_optional = true,
            .is_unnamed = false,
        },
        .{
            .name = @bitCast(@as(u32, 5)),
            .ty = @fromBackingInt(@intCast(6)),
            .is_optional = false,
            .is_unnamed = true,
        },
    };

    for (fields, 0..) |field, i| {
        const idx = try store.addAnnoRecordField(field, from_raw_offsets(@intCast(i * 10), @intCast(i * 10 + 5)));
        try testing.expectEqualDeep(field, store.getAnnoRecordField(idx));
    }
}

test "NodeStore round trip - Pattern" {
    const gpa = testing.allocator;

    var store = try NodeStore.init(gpa);
    defer store.deinit();

    var patterns = std.ArrayList(CIR.Pattern).empty;
    defer patterns.deinit(gpa);

    // Test all Pattern variants to ensure complete coverage
    try patterns.append(gpa, CIR.Pattern{
        .assign = .{
            .ident = rand_ident_idx(),
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .var_assign = .{
            .ident = rand_ident_idx(),
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .as = .{
            .pattern = rand_idx(CIR.Pattern.Idx),
            .ident = rand_ident_idx(),
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .applied_tag = .{
            .name = rand_ident_idx(),
            .args = CIR.Pattern.Span{ .span = rand_span() },
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .nominal = .{
            .nominal_type_decl = rand_idx(CIR.Statement.Idx),
            .backing_pattern = rand_idx(CIR.Pattern.Idx),
            .backing_type = .tag,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .nominal_external = .{
            .module = .{ .import = rand_idx_u16(CIR.Import.Idx) },
            .target_node_idx = rand.random().int(u16),
            .backing_pattern = rand_idx(CIR.Pattern.Idx),
            .backing_type = .tag,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .deferred_import_ref = .{
            .ref = rand_idx_u16(ModuleEnv.DeferredImportRef.Idx),
            .backing_pattern = rand_idx(CIR.Pattern.Idx),
            .backing_type = .tag,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .record_destructure = .{
            .destructs = CIR.Pattern.RecordDestruct.Span{ .span = rand_span() },
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .list = .{
            .patterns = CIR.Pattern.Span{ .span = rand_span() },
            .rest_info = .{ .index = rand.random().int(u32), .pattern = rand_idx(CIR.Pattern.Idx) },
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .tuple = .{
            .patterns = CIR.Pattern.Span{ .span = rand_span() },
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .num_literal = .{
            .value = CIR.IntValue{
                .bytes = @bitCast(rand.random().int(i128)),
                .kind = .i128,
            },
            .kind = .int_unbound,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .small_dec_literal = .{
            .value = .{
                .numerator = rand.random().int(i16),
                .denominator_power_of_ten = rand.random().int(u8),
            },
            .has_suffix = true,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .dec_literal = .{
            .value = RocDec.fromU64(rand.random().int(u64)),
            .has_suffix = false,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .str_literal = .{
            .literal = rand_idx(StringLiteral.Idx),
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .str_interpolation = .{
            .prefix = rand_idx(StringLiteral.Idx),
            .steps = CIR.Pattern.StrPatternStep.Span{ .span = rand_span() },
            .end = .tail,
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .frac_f32_literal = .{
            .value = rand.random().float(f32),
        },
    });
    try patterns.append(gpa, CIR.Pattern{
        .frac_f64_literal = .{
            .value = rand.random().float(f64),
        },
    });
    try patterns.append(gpa, CIR.Pattern{ .num_from_numeral_literal = .{} });
    try patterns.append(gpa, CIR.Pattern{ .underscore = {} });
    try patterns.append(gpa, CIR.Pattern{
        .runtime_error = .{
            .diagnostic = rand_idx(CIR.Diagnostic.Idx),
        },
    });

    // Test the round-trip for all patterns with their original regions
    var regions = @as([NodeStore.MODULEENV_PATTERN_NODE_COUNT]base.Region, @splat(undefined));
    for (&regions) |*region| {
        region.* = rand_region();
    }

    for (patterns.items, regions) |pattern, region| {
        const idx = try store.addPattern(pattern, region);
        const retrieved = store.getPattern(idx);

        try testing.expectEqualDeep(pattern, retrieved);
        try expectReadersAgree("pattern", &store, idx, retrieved);

        // Also verify the region was stored correctly
        const stored_region = store.getRegionAt(@fromBackingInt(@intCast(@backingInt(idx))));
        try testing.expectEqualDeep(region, stored_region);
    }

    const actual_test_count = patterns.items.len;
    if (actual_test_count < NodeStore.MODULEENV_PATTERN_NODE_COUNT) {
        return error.IncompletePatternTestCoverage;
    }
}

test "SurfaceOrigin encode/decode round-trips" {
    const SurfaceOrigin = CIR.Expr.SurfaceOrigin;
    // Every unit form.
    const unit_origins = [_]SurfaceOrigin{ .method_call, .unary_minus };
    for (unit_origins) |origin| {
        try testing.expectEqual(
            origin,
            NodeStore.decodeSurfaceOrigin(NodeStore.encodeSurfaceOrigin(origin)),
        );
    }
    // Every binop form.
    inline for (@typeInfo(CIR.Expr.Binop.Op).@"enum".field_values) |field_value| {
        const op: CIR.Expr.Binop.Op = @fromBackingInt(@intCast(field_value));
        const origin = SurfaceOrigin{ .binop = op };
        try testing.expectEqual(
            origin,
            NodeStore.decodeSurfaceOrigin(NodeStore.encodeSurfaceOrigin(origin)),
        );
    }
}

test "where clause span records canonical rigid ownership by annotation scope" {
    const gpa = testing.allocator;
    var store = try NodeStore.init(gpa);
    defer store.deinit();

    const name: base.Ident.Idx = @bitCast(@as(u32, 1));
    const method_name: base.Ident.Idx = @bitCast(@as(u32, 2));
    const outer = try store.addTypeAnno(.{ .rigid_var = .{ .name = name } }, base.Region.zero());
    const item = try store.addTypeAnno(.{ .rigid_var = .{ .name = name } }, base.Region.zero());
    const detached = try store.addTypeAnno(.{ .rigid_var = .{ .name = name } }, base.Region.zero());
    const enclosing = try store.addTypeAnno(.{ .rigid_var = .{ .name = name } }, base.Region.zero());
    const outer_ref = try store.addTypeAnno(.{ .rigid_var_lookup = .{ .ref = outer } }, base.Region.zero());
    const item_ref = try store.addTypeAnno(.{ .rigid_var_lookup = .{ .ref = item } }, base.Region.zero());
    const detached_ref = try store.addTypeAnno(.{ .rigid_var_lookup = .{ .ref = detached } }, base.Region.zero());
    const enclosing_ref = try store.addTypeAnno(.{ .rigid_var_lookup = .{ .ref = enclosing } }, base.Region.zero());
    const no_args = CIR.TypeAnno.Span{ .span = base.DataSpan.empty() };

    const outer_method = try store.addWhereClause(.{ .w_method = .{
        .var_ = outer_ref,
        .method_name = method_name,
        .anno = try store.addTypeAnno(.{ .@"fn" = .{
            .args = no_args,
            .ret = item,
            .effectful = false,
        } }, base.Region.zero()),
    } }, base.Region.zero());
    try store.addScratchWhereClause(outer_method);
    const item_method = try store.addWhereClause(.{ .w_method = .{
        .var_ = item_ref,
        .method_name = method_name,
        .anno = try store.addTypeAnno(.{ .@"fn" = .{
            .args = no_args,
            .ret = outer_ref,
            .effectful = false,
        } }, base.Region.zero()),
    } }, base.Region.zero());
    try store.addScratchWhereClause(item_method);
    const detached_method = try store.addWhereClause(.{ .w_method = .{
        .var_ = detached,
        .method_name = method_name,
        .anno = try store.addTypeAnno(.{ .@"fn" = .{
            .args = no_args,
            .ret = detached_ref,
            .effectful = false,
        } }, base.Region.zero()),
    } }, base.Region.zero());
    try store.addScratchWhereClause(detached_method);
    const enclosing_method = try store.addWhereClause(.{ .w_method = .{
        .var_ = enclosing_ref,
        .method_name = method_name,
        .anno = try store.addTypeAnno(.{ .@"fn" = .{
            .args = no_args,
            .ret = outer_ref,
            .effectful = false,
        } }, base.Region.zero()),
    } }, base.Region.zero());
    try store.addScratchWhereClause(enclosing_method);

    const where = try store.whereClauseSpanFrom(0, &.{outer});
    const owners = store.sliceWhereClauseOwners(where);
    try testing.expectEqual(@as(usize, 4), owners.len);

    try testing.expectEqual(@backingInt(outer), owners[0].rigid_var);
    try testing.expect(owners[0].owned_by_annotation);
    try testing.expectEqualSlices(CIR.WhereClause.Idx, &.{outer_method}, store.sliceWhereClausesForOwner(owners[0]));

    try testing.expectEqual(@backingInt(item), owners[1].rigid_var);
    try testing.expect(owners[1].owned_by_annotation);
    try testing.expectEqualSlices(CIR.WhereClause.Idx, &.{item_method}, store.sliceWhereClausesForOwner(owners[1]));

    try testing.expectEqual(@backingInt(detached), owners[2].rigid_var);
    try testing.expect(!owners[2].owned_by_annotation);
    try testing.expectEqualSlices(CIR.WhereClause.Idx, &.{detached_method}, store.sliceWhereClausesForOwner(owners[2]));

    try testing.expectEqual(@backingInt(enclosing), owners[3].rigid_var);
    try testing.expect(!owners[3].owned_by_annotation);
    try testing.expectEqualSlices(CIR.WhereClause.Idx, &.{enclosing_method}, store.sliceWhereClausesForOwner(owners[3]));

    var cloned = try store.clone(gpa);
    defer cloned.deinit();
    const cloned_owners = cloned.sliceWhereClauseOwners(where);
    try testing.expectEqualSlices(NodeStore.WhereClauseOwnerData, owners, cloned_owners);
    try testing.expectEqualSlices(CIR.WhereClause.Idx, &.{item_method}, cloned.sliceWhereClausesForOwner(cloned_owners[1]));
}

test "field access paths are direct contiguous node ranges" {
    const gpa = testing.allocator;
    var store = try NodeStore.init(gpa);
    defer store.deinit();

    const receiver = try store.addExpr(.{ .e_empty_record = .{} }, from_raw_offsets(0, 2));
    const index_data_len = store.index_data.len();
    const builder = try store.startFieldAccessPath(3);
    var finished = false;
    errdefer if (!finished) store.rollbackFieldAccessPath(builder);

    const expected_names = [_]u32{ 11, 12, 13 };
    const expected_modes = [_]CIR.Expr.FieldAccessMode{ .required, .optional, .required };
    const expected_regions = [_]base.Region{
        from_raw_offsets(2, 4),
        from_raw_offsets(4, 7),
        from_raw_offsets(7, 9),
    };
    for (expected_names, expected_modes, expected_regions) |name, mode, region| {
        _ = store.appendFieldAccessPathSegmentAssumeCapacity(builder, .{
            .name = @bitCast(name),
            .mode = mode,
        }, region);
    }

    const segments = store.finishFieldAccessPath(builder);
    const access_idx = try store.addExpr(.{ .e_field_access = .{
        .receiver = receiver,
        .segments = segments,
    } }, from_raw_offsets(0, 9));
    finished = true;

    try testing.expectEqual(@as(u32, 3), segments.len);
    try testing.expectEqual(index_data_len, store.index_data.len());
    try testing.expectEqual(@backingInt(segments.start) + segments.len, @backingInt(access_idx));

    for (expected_names, expected_modes, expected_regions, 0..) |name, mode, region, position| {
        const segment_idx = store.fieldAccessSegmentAt(segments, @intCast(position));
        try testing.expectEqual(
            @backingInt(segments.start) + @as(u32, @intCast(position)),
            @backingInt(segment_idx),
        );
        const segment = store.getFieldAccessSegment(segment_idx);
        try testing.expectEqual(name, @as(u32, @bitCast(segment.name)));
        try testing.expectEqual(mode, segment.mode);
        try testing.expectEqualDeep(region, store.getFieldAccessSegmentRegion(segment_idx));
    }

    const access_expr = store.getExpr(access_idx);
    if (access_expr != .e_field_access) return error.ExpectedFieldAccess;
    const access = access_expr.e_field_access;
    try testing.expectEqual(receiver, access.receiver);
    try testing.expectEqualDeep(segments, access.segments);
}

test "field access path rollback removes every partial auxiliary node" {
    const gpa = testing.allocator;
    var store = try NodeStore.init(gpa);
    defer store.deinit();

    _ = try store.addExpr(.{ .e_empty_record = .{} }, from_raw_offsets(0, 2));
    const nodes_before = store.nodes.len();
    const regions_before = store.regions.len();
    const index_data_before = store.index_data.len();

    const builder = try store.startFieldAccessPath(3);
    _ = store.appendFieldAccessPathSegmentAssumeCapacity(builder, .{
        .name = @bitCast(@as(u32, 21)),
        .mode = .optional,
    }, from_raw_offsets(2, 5));
    _ = store.appendFieldAccessPathSegmentAssumeCapacity(builder, .{
        .name = @bitCast(@as(u32, 22)),
        .mode = .required,
    }, from_raw_offsets(5, 7));
    store.rollbackFieldAccessPath(builder);

    try testing.expectEqual(nodes_before, store.nodes.len());
    try testing.expectEqual(regions_before, store.regions.len());
    try testing.expectEqual(index_data_before, store.index_data.len());
}

test "write occurrences preserve binding identity and token regions across CIR copies" {
    const gpa = testing.allocator;
    var original = try NodeStore.init(gpa);
    defer original.deinit();
    try testing.expectEqual(@as(usize, 0), original.write_occurrences.capacity);
    try testing.expectEqual(@as(usize, 12), @sizeOf(NodeStore.WriteOccurrence));

    const declaration = from_raw_offsets(4, 6);
    const pattern = try original.addPattern(.{ .var_assign = .{ .ident = rand_ident_idx() } }, declaration);
    try original.recordWriteOccurrence(pattern, from_raw_offsets(20, 22));
    try original.recordWriteOccurrence(pattern, from_raw_offsets(43, 45));

    var cloned = try original.clone(gpa);
    defer cloned.deinit();
    try testing.expectEqualDeep(original.write_occurrences.items(), cloned.write_occurrences.items());
    try testing.expectEqualDeep(declaration, cloned.getPatternRegion(pattern));

    var writer = @import("collections").CompactWriter.init();
    defer writer.deinit(gpa);
    const serialized = try writer.appendAlloc(gpa, NodeStore.Serialized);
    try serialized.serialize(&original, gpa, &writer);
    const buffer = try gpa.alignedAlloc(u8, .@"16", @intCast(writer.total_bytes));
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);
    const stored: *const NodeStore.Serialized = @ptrCast(@alignCast(buffer.ptr));
    const restored = stored.deserializeInto(@intFromPtr(buffer.ptr), gpa);
    try testing.expectEqualDeep(original.write_occurrences.items(), restored.write_occurrences.items());
    try testing.expectEqualDeep(declaration, restored.getPatternRegion(pattern));
    for (restored.write_occurrences.items()) |write| {
        try testing.expectEqual(pattern, write.pattern_idx);
        try testing.expectEqualDeep(from_raw_offsets(write.start, write.end), write.region());
    }

    // A loaded store grows its region column by copying it, and keeps
    // reading source write metadata from the serialized bytes.
    var loaded = stored.deserializeInto(@intFromPtr(buffer.ptr), gpa);
    defer loaded.deinit();
    _ = try loaded.regions.append(gpa, declaration);
    try testing.expect(loaded.regions.capacity != 0);
    try testing.expectEqualDeep(original.write_occurrences.items(), loaded.write_occurrences.items());
    try testing.expectEqualDeep(declaration, loaded.getPatternRegion(pattern));
}

//! Tests for import validation during the canonicalization phase.
//!
//! This module contains unit tests that verify the correct validation
//! of import statements, including handling of missing modules, unexposed
//! types and values, and proper resolution of valid imports during
//! the canonicalization process.

const std = @import("std");
const build_options = @import("build_options");
const Allocator = std.mem.Allocator;
const base = @import("base");
const parse = @import("parse");

const Can = @import("../Can.zig");
const ModuleEnv = @import("../ModuleEnv.zig");
const CIR = @import("../CIR.zig");
const BuiltinTestContext = @import("./BuiltinTestContext.zig").BuiltinTestContext;
const ImportResolution = @import("../ImportResolution.zig");

const CoreCtx = @import("ctx").CoreCtx;
const testing = std.testing;
const expectEqual = testing.expectEqual;

fn expectNoZeroTargetExternalLookup(env: *const ModuleEnv) error{TestUnexpectedResult}!void {
    var raw_node_idx: u32 = CIR.Node.first_idx;
    while (raw_node_idx < env.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(raw_node_idx));
        if (env.store.nodes.get(node_idx).tag != .expr_external_lookup) continue;

        const expr_idx: CIR.Expr.Idx = @fromBackingInt(@intCast(raw_node_idx));
        const expr = env.store.getExpr(expr_idx);
        if (expr != .e_lookup_external) return error.TestUnexpectedResult;
        try testing.expect(expr.e_lookup_external.target_node_idx != 0);
    }
}

// Helper function to parse and canonicalize source code
fn parseAndCanonicalizeSource(
    allocator: std.mem.Allocator,
    source: []const u8,
) Allocator.Error!struct {
    parse_env: *ModuleEnv,
    ast: *parse.AST,
    can: *Can,
    builtin_ctx: BuiltinTestContext,
} {
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const parse_env = try allocator.create(ModuleEnv);
    // Note: We pass allocator for both gpa and arena since the ModuleEnv
    // will be cleaned up by the caller
    parse_env.* = try ModuleEnv.init(allocator, source);

    const ast = try parse.file(allocator, &parse_env.common);

    // Initialize CIR fields
    try parse_env.initCIRFields("Test");

    var builtin_ctx = try BuiltinTestContext.init(allocator);
    errdefer builtin_ctx.deinit();

    const can = try allocator.create(Can);
    can.* = try Can.initModule(roc_ctx, parse_env, ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_ctx.builtin_module.env,
            .builtin_indices = builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });

    return .{
        .parse_env = parse_env,
        .ast = ast,
        .can = can,
        .builtin_ctx = builtin_ctx,
    };
}

/// Drain a canonicalized module's deferred import references against the same
/// module environments the test set up as its imports.
fn drainImports(
    allocator: Allocator,
    env: *ModuleEnv,
    module_envs: *const std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),
) Allocator.Error!void {
    var imports = std.ArrayList(ImportResolution.ResolvedImport).empty;
    defer imports.deinit(allocator);
    var it = module_envs.iterator();
    while (it.next()) |entry| {
        try imports.append(allocator, .{
            .import_name = env.getIdent(entry.key_ptr.*),
            .resolution = .{ .available = .{
                .module_env = entry.value_ptr.env,
                .selected_type_decl = entry.value_ptr.statement_idx,
            } },
        });
    }
    try ImportResolution.resolveDeferredFileImports(env, .skip);
    try ImportResolution.resolveDeferredImports(env, .{ .imports = .{ .explicit = imports.items }, .read = .source });
}

test "file imports reject absolute paths before recording dependencies" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    const source =
        \\import "/tmp/data.txt" as data : Str
        \\
        \\main = data
    ;

    var result = try parseAndCanonicalizeSource(allocator, source);
    defer {
        result.can.deinit();
        allocator.destroy(result.can);
        result.builtin_ctx.deinit();
        result.ast.deinit();
        result.parse_env.deinit();
        allocator.destroy(result.parse_env);
    }

    try result.can.canonicalizeFile();

    const diagnostics = try result.parse_env.getDiagnostics();
    defer allocator.free(diagnostics);

    var found_absolute_path = false;
    for (diagnostics) |diagnostic| {
        if (diagnostic == .file_import_absolute_path) {
            found_absolute_path = true;
            try testing.expectEqualStrings("/tmp/data.txt", result.parse_env.getString(diagnostic.file_import_absolute_path.path));
        } else if (diagnostic == .file_import_not_found or diagnostic == .file_import_io_error) {
            return error.UnexpectedFileImportReadDiagnostic;
        }
    }

    try testing.expect(found_absolute_path);
    try expectEqual(@as(usize, 0), result.parse_env.file_dependencies.items().len);
}

test "import validation - mix of MODULE NOT FOUND, TYPE NOT EXPOSED, VALUE NOT EXPOSED, and working imports" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    // First, create some module environments with exposed items
    // Create module environment for "Json" module
    const json_env = try allocator.create(ModuleEnv);
    json_env.* = try ModuleEnv.init(allocator, "");
    defer {
        json_env.deinit();
        allocator.destroy(json_env);
    }
    // Add exposed items to Json module
    const Ident = base.Ident;
    const decode_idx = try json_env.common.idents.insert(allocator, Ident.for_text("decode"));
    try json_env.setExposedValueNodeIndexById(decode_idx, 1);
    const encode_idx = try json_env.common.idents.insert(allocator, Ident.for_text("encode"));
    try json_env.setExposedValueNodeIndexById(encode_idx, 2);
    const json_error_idx = try json_env.common.idents.insert(allocator, Ident.for_text("JsonError"));
    try json_env.setExposedTypeNodeIndexById(json_error_idx, 3);
    const decode_problem_idx = try json_env.common.idents.insert(allocator, Ident.for_text("DecodeProblem"));
    try json_env.setExposedTypeNodeIndexById(decode_problem_idx, 4);

    // Create module environment for "Utils" module
    const utils_env = try allocator.create(ModuleEnv);
    utils_env.* = try ModuleEnv.init(allocator, "");
    defer {
        utils_env.deinit();
        allocator.destroy(utils_env);
    }
    // Add exposed items to Utils module
    const map_idx = try utils_env.common.idents.insert(allocator, Ident.for_text("map"));
    try utils_env.setExposedValueNodeIndexById(map_idx, 1);
    const filter_idx = try utils_env.common.idents.insert(allocator, Ident.for_text("filter"));
    try utils_env.setExposedValueNodeIndexById(filter_idx, 2);
    const result_idx = try utils_env.common.idents.insert(allocator, Ident.for_text("Try"));
    try utils_env.setExposedTypeNodeIndexById(result_idx, 3);
    // Parse source code with various import statements
    const source =
        \\# Import from existing module with valid items
        \\import DataJson exposing [decode, JsonError]
        \\
        \\# Import from existing module with some invalid items
        \\import Utils exposing [map, doesNotExist, Try, InvalidType]
        \\
        \\# Import from non-existent module
        \\import NonExistent exposing [something, SomeType]
        \\
        \\# Valid import with all exposed items
        \\import DataJson exposing [encode, DecodeProblem]
        \\
        \\main = "test"
    ;
    // Parse the source
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const parse_env = try allocator.create(ModuleEnv);
    parse_env.* = try ModuleEnv.init(allocator, source);
    defer {
        parse_env.deinit();
        allocator.destroy(parse_env);
    }
    const ast = try parse.file(allocator, &parse_env.common);
    defer ast.deinit();
    // Initialize CIR fields
    try parse_env.initCIRFields("Test");

    // Now create module_envs using parse_env's ident store
    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();
    const json_module_ident = try parse_env.common.idents.insert(allocator, Ident.for_text("DataJson"));
    const json_qualified_ident = try json_env.common.insertIdent(json_env.gpa, Ident.for_text("DataJson"));
    try module_envs.put(json_module_ident, .{ .env = json_env, .qualified_type_ident = json_qualified_ident, .import_identity = .{ .module = json_module_ident } });
    const utils_module_ident = try parse_env.common.idents.insert(allocator, Ident.for_text("Utils"));
    const utils_qualified_ident = try utils_env.common.insertIdent(utils_env.gpa, Ident.for_text("Utils"));
    try module_envs.put(utils_module_ident, .{ .env = utils_env, .qualified_type_ident = utils_qualified_ident, .import_identity = .{ .module = utils_module_ident } });

    // Canonicalize with module validation
    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    var can = try Can.initModule(roc_ctx, parse_env, ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_ctx.builtin_module.env,
            .builtin_indices = builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer can.deinit();
    try can.canonicalizeFile();
    try drainImports(allocator, parse_env, &module_envs);
    // Collect all diagnostics
    var module_not_found_count: u32 = 0;
    var value_not_exposed_count: u32 = 0;
    var type_not_exposed_count: u32 = 0;
    var found_does_not_exist = false;
    var found_invalid_type = false;
    var found_non_existent = false;
    const diagnostics = try parse_env.getDiagnostics();
    defer allocator.free(diagnostics);
    for (diagnostics) |diagnostic| {
        if (diagnostic == .module_not_found) {
            const d = diagnostic.module_not_found;
            module_not_found_count += 1;
            const module_name = parse_env.getIdent(d.module_name);
            if (std.mem.eql(u8, module_name, "NonExistent")) {
                found_non_existent = true;
            }
        } else if (diagnostic == .value_not_exposed) {
            const d = diagnostic.value_not_exposed;
            value_not_exposed_count += 1;
            const value_name = parse_env.getIdent(d.value_name);
            if (std.mem.eql(u8, value_name, "doesNotExist")) {
                found_does_not_exist = true;
            }
        } else if (diagnostic == .type_not_exposed) {
            const d = diagnostic.type_not_exposed;
            type_not_exposed_count += 1;
            const type_name = parse_env.getIdent(d.type_name);
            if (std.mem.eql(u8, type_name, "InvalidType")) {
                found_invalid_type = true;
            }
        }
    }
    // Verify we got the expected errors
    try expectEqual(@as(u32, 1), module_not_found_count); // NonExistent module
    try expectEqual(@as(u32, 1), value_not_exposed_count); // doesNotExist
    try expectEqual(@as(u32, 1), type_not_exposed_count); // InvalidType
    try expectEqual(true, found_non_existent);
    try expectEqual(true, found_does_not_exist);
    try expectEqual(true, found_invalid_type);
    // Verify that valid imports didn't generate errors
    // The imports for decode, JsonError, map, Try, encode, and DecodeProblem should all work
}

test "import validation - type module associated values are importable via exposing" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    const Ident = base.Ident;

    // A type module whose associated values should be importable via
    // `import FooBar exposing [square]`. Its associated items are exposed under
    // the qualified `FooBar.square` form (which also powers qualified access),
    // so the importer must resolve the bare `exposing` name to that form.
    const foobar_source =
        \\FooBar :: {}.{
        \\    square : U64 -> U64
        \\    square = |x| x * x
        \\
        \\    cube : U64 -> U64
        \\    cube = |x| x * x * x
        \\}
    ;
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const foobar_env = try allocator.create(ModuleEnv);
    foobar_env.* = try ModuleEnv.init(allocator, foobar_source);
    defer {
        foobar_env.deinit();
        allocator.destroy(foobar_env);
    }
    const foobar_ast = try parse.file(allocator, &foobar_env.common);
    defer foobar_ast.deinit();
    try foobar_env.initCIRFields("FooBar");

    var foobar_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer foobar_builtin_ctx.deinit();

    var foobar_can = try Can.initModule(roc_ctx, foobar_env, foobar_ast, foobar_builtin_ctx.canInitContext());
    defer foobar_can.deinit();
    try foobar_can.canonicalizeFile();

    // Now canonicalize an importer that uses an exposed associated value.
    const importer_source =
        \\import FooBar exposing [square]
        \\
        \\main = square(12)
    ;
    const importer_env = try allocator.create(ModuleEnv);
    importer_env.* = try ModuleEnv.init(allocator, importer_source);
    defer {
        importer_env.deinit();
        allocator.destroy(importer_env);
    }
    const importer_ast = try parse.file(allocator, &importer_env.common);
    defer importer_ast.deinit();
    try importer_env.initCIRFields("Importer");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();
    const foobar_module_ident = try importer_env.common.idents.insert(allocator, Ident.for_text("FooBar"));
    const foobar_qualified_ident = try foobar_env.common.insertIdent(foobar_env.gpa, Ident.for_text("FooBar"));
    try module_envs.put(foobar_module_ident, .{ .env = foobar_env, .qualified_type_ident = foobar_qualified_ident, .import_identity = .{ .module = foobar_module_ident } });

    var importer_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer importer_builtin_ctx.deinit();

    var importer_can = try Can.initModule(roc_ctx, importer_env, importer_ast, .{
        .builtin_types = .{
            .builtin_module_env = importer_builtin_ctx.builtin_module.env,
            .builtin_indices = importer_builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer importer_can.deinit();
    try importer_can.canonicalizeFile();
    try drainImports(allocator, importer_env, &module_envs);

    // The exposed associated value must resolve cleanly: no "value not exposed"
    // at the import, and no unresolved reference where `square` is used.
    const diagnostics = try importer_env.getDiagnostics();
    defer allocator.free(diagnostics);
    for (diagnostics) |diagnostic| {
        if (diagnostic == .value_not_exposed) {
            const d = diagnostic.value_not_exposed;
            std.debug.print("unexpected VALUE NOT EXPOSED for {s}\n", .{importer_env.getIdent(d.value_name)});
            return error.UnexpectedValueNotExposed;
        } else if (diagnostic == .qualified_ident_does_not_exist) {
            const d = diagnostic.qualified_ident_does_not_exist;
            std.debug.print("unexpected unresolved ident {s}\n", .{importer_env.getIdent(d.ident)});
            return error.UnexpectedUnresolvedIdent;
        } else if (diagnostic == .ident_not_in_scope) {
            const d = diagnostic.ident_not_in_scope;
            std.debug.print("unexpected ident not in scope {s}\n", .{importer_env.getIdent(d.ident)});
            return error.UnexpectedIdentNotInScope;
        }
    }
}

test "import validation - exposed nested type associated function resolves via short name (issue 9697)" {
    // repro for https://github.com/roc-lang/roc/issues/9697
    //
    // A nested type imported via `import Chess exposing [Square]` must let its
    // associated function be called through the exposed short name, exactly the
    // way the fully qualified `Chess.Square.create` already works. The exposed
    // `Square` resolves fine as a *type*; the bug is that `Square.create` (a
    // static-dispatch lookup of the nested type's associated value) is reported
    // as "does not exist".
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    const Ident = base.Ident;

    const chess_source =
        \\Chess :: {}.{
        \\    Square :: { rank : U8, file : U8 }.{
        \\        create = |{ rank, file }| { { rank, file } }
        \\    }
        \\    to_rank = |{ rank }| rank
        \\    to_file = |{ file }| file
        \\}
    ;
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const chess_env = try allocator.create(ModuleEnv);
    chess_env.* = try ModuleEnv.init(allocator, chess_source);
    defer {
        chess_env.deinit();
        allocator.destroy(chess_env);
    }
    const chess_ast = try parse.file(allocator, &chess_env.common);
    defer chess_ast.deinit();
    try chess_env.initCIRFields("Chess");

    var chess_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer chess_builtin_ctx.deinit();

    var chess_can = try Can.initModule(roc_ctx, chess_env, chess_ast, chess_builtin_ctx.canInitContext());
    defer chess_can.deinit();
    try chess_can.canonicalizeFile();

    const importer_source =
        \\import Chess exposing [Square]
        \\
        \\main = Square.create({ rank: 3, file: 5 })
    ;
    const importer_env = try allocator.create(ModuleEnv);
    importer_env.* = try ModuleEnv.init(allocator, importer_source);
    defer {
        importer_env.deinit();
        allocator.destroy(importer_env);
    }
    const importer_ast = try parse.file(allocator, &importer_env.common);
    defer importer_ast.deinit();
    try importer_env.initCIRFields("Importer");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();
    const chess_module_ident = try importer_env.common.idents.insert(allocator, Ident.for_text("Chess"));
    const chess_qualified_ident = try chess_env.common.insertIdent(chess_env.gpa, Ident.for_text("Chess"));
    try module_envs.put(chess_module_ident, .{ .env = chess_env, .qualified_type_ident = chess_qualified_ident, .import_identity = .{ .module = chess_module_ident } });

    var importer_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer importer_builtin_ctx.deinit();

    var importer_can = try Can.initModule(roc_ctx, importer_env, importer_ast, .{
        .builtin_types = .{
            .builtin_module_env = importer_builtin_ctx.builtin_module.env,
            .builtin_indices = importer_builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer importer_can.deinit();
    try importer_can.canonicalizeFile();
    try drainImports(allocator, importer_env, &module_envs);

    // The associated function reached through the exposed short name must
    // resolve. Any of these diagnostics on the importer means `Square.create`
    // failed to resolve.
    const diagnostics = try importer_env.getDiagnostics();
    defer allocator.free(diagnostics);
    for (diagnostics) |diagnostic| {
        if (diagnostic == .qualified_ident_does_not_exist) {
            const d = diagnostic.qualified_ident_does_not_exist;
            std.debug.print("unexpected unresolved qualified ident: {s}\n", .{importer_env.getIdent(d.ident)});
            return error.UnexpectedUnresolvedIdent;
        } else if (diagnostic == .nested_value_not_found) {
            const d = diagnostic.nested_value_not_found;
            std.debug.print("unexpected nested value not found: {s}.{s}\n", .{ importer_env.getIdent(d.parent_name), importer_env.getIdent(d.nested_name) });
            return error.UnexpectedNestedValueNotFound;
        } else if (diagnostic == .nested_type_not_found) {
            const d = diagnostic.nested_type_not_found;
            std.debug.print("unexpected nested type not found: {s}.{s}\n", .{ importer_env.getIdent(d.parent_name), importer_env.getIdent(d.nested_name) });
            return error.UnexpectedNestedTypeNotFound;
        } else if (diagnostic == .value_not_exposed) {
            const d = diagnostic.value_not_exposed;
            std.debug.print("unexpected value not exposed: {s}\n", .{importer_env.getIdent(d.value_name)});
            return error.UnexpectedValueNotExposed;
        } else if (diagnostic == .type_not_exposed) {
            const d = diagnostic.type_not_exposed;
            std.debug.print("unexpected type not exposed: {s}\n", .{importer_env.getIdent(d.type_name)});
            return error.UnexpectedTypeNotExposed;
        } else if (diagnostic == .ident_not_in_scope) {
            const d = diagnostic.ident_not_in_scope;
            std.debug.print("unexpected ident not in scope: {s}\n", .{importer_env.getIdent(d.ident)});
            return error.UnexpectedIdentNotInScope;
        }
    }
}

test "issue 11270: exposed names are members and cannot replace the imported type" {
    const shape_source = "Shape :: {}.{ area : U64 -> U64\narea = |x| x\n}";
    for ([_][]const u8{ "Shape", "pf.Shape" }) |import_name| {
        const cases = [_]struct { clause: []const u8, expected: ?std.meta.Tag(@import("../Diagnostic.zig").Diagnostic) }{
            .{ .clause = " exposing [Shape]", .expected = .redundant_expose_main_type },
            .{ .clause = " exposing [Shape, area]", .expected = .redundant_expose_main_type },
            .{ .clause = " exposing [area]", .expected = null },
            .{ .clause = " exposing [Shape.*]", .expected = null },
            .{ .clause = " exposing [Shape as Inner]", .expected = .type_not_exposed },
            .{ .clause = " as S exposing [area]", .expected = null },
        };
        for (cases) |case| {
            const source = try std.fmt.allocPrint(testing.allocator, "import {s}{s}\nmain = 1\n", .{ import_name, case.clause });
            defer testing.allocator.free(source);
            try checkMainNameExposure(shape_source, source, import_name, case.expected);
        }
    }
    const nested_source = "Shape :: {}.{ Shape : {}\narea : U64 -> U64\narea = |x| x\n}";
    try checkMainNameExposure(nested_source, "import Shape exposing [Shape]\nmain = 1", "Shape", .type_redeclared);
    try checkMainNameExposure(nested_source, "import Shape exposing [Shape as Inner]\nmain : Inner\nmain = {}", "Shape", null);
    try checkMainNameExposure("module [Shape]\nShape : {}", "import Shape exposing [Shape]\nmain : Shape\nmain = {}", "Shape", null);
}

const MainNameExposureTestError = std.mem.Allocator.Error || error{
    UnexpectedDiagnostic,
    TestExpectedEqual,
    TestUnexpectedResult,
};

fn checkMainNameExposure(
    shape_source: []const u8,
    importer_source: []const u8,
    import_name: []const u8,
    expected: ?std.meta.Tag(@import("../Diagnostic.zig").Diagnostic),
) MainNameExposureTestError!void {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    const Ident = base.Ident;

    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const shape_env = try allocator.create(ModuleEnv);
    shape_env.* = try ModuleEnv.init(allocator, shape_source);
    defer {
        shape_env.deinit();
        allocator.destroy(shape_env);
    }
    const shape_ast = try parse.file(allocator, &shape_env.common);
    defer shape_ast.deinit();
    try shape_env.initCIRFields("Shape");

    var shape_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer shape_builtin_ctx.deinit();

    var shape_can = try Can.initModule(roc_ctx, shape_env, shape_ast, shape_builtin_ctx.canInitContext());
    defer shape_can.deinit();
    try shape_can.canonicalizeFile();

    const importer_env = try allocator.create(ModuleEnv);
    importer_env.* = try ModuleEnv.init(allocator, importer_source);
    defer {
        importer_env.deinit();
        allocator.destroy(importer_env);
    }
    const importer_ast = try parse.file(allocator, &importer_env.common);
    defer importer_ast.deinit();
    try importer_env.initCIRFields("Importer");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();
    const shape_module_ident = try importer_env.common.idents.insert(allocator, Ident.for_text(import_name));
    const shape_qualified_ident = try shape_env.common.insertIdent(shape_env.gpa, Ident.for_text("Shape"));
    try module_envs.put(shape_module_ident, .{ .env = shape_env, .qualified_type_ident = shape_qualified_ident, .import_identity = .{ .module = shape_module_ident } });

    var importer_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer importer_builtin_ctx.deinit();

    var importer_can = try Can.initModule(roc_ctx, importer_env, importer_ast, .{
        .builtin_types = .{
            .builtin_module_env = importer_builtin_ctx.builtin_module.env,
            .builtin_indices = importer_builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer importer_can.deinit();
    try importer_can.canonicalizeFile();
    try drainImports(allocator, importer_env, &module_envs);

    const diagnostics = try importer_env.getDiagnostics();
    defer allocator.free(diagnostics);
    var count: usize = 0;
    for (diagnostics) |diagnostic| {
        if (expected) |tag| {
            if (std.meta.activeTag(diagnostic) == tag) {
                count += 1;
                if (tag == .redundant_expose_main_type or tag == .type_redeclared) {
                    var report = try importer_env.diagnosticToReport(diagnostic, allocator, "Importer.roc");
                    defer report.deinit();
                    try testing.expect(report.severity == .runtime_error);
                }
                const region = diagnostic.toRegion();
                try testing.expectEqualStrings(if (tag == .type_not_exposed) "Shape as Inner" else "Shape", importer_source[region.start.offset..region.end.offset]);
                continue;
            }
        }
        if (diagnostic == .module_header_deprecated) continue;
        std.debug.print("unexpected diagnostic: {s}\n", .{@tagName(diagnostic)});
        return error.UnexpectedDiagnostic;
    }
    try testing.expectEqual(@as(usize, if (expected != null) 1 else 0), count);
}

test "aliased package-qualified import resolves before the import statement" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const lib_source =
        \\Lib := [].{
        \\    Thing : { value : Str }
        \\    make : Str -> Lib.Thing
        \\    make = |value| { value: value }
        \\}
    ;
    var lib_env = try ModuleEnv.init(allocator, lib_source);
    defer lib_env.deinit();
    try lib_env.initCIRFields("Lib");

    const lib_ast = try parse.file(allocator, &lib_env.common);
    defer lib_ast.deinit();

    var lib_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer lib_builtin_ctx.deinit();
    var lib_can = try Can.initModule(roc_ctx, &lib_env, lib_ast, lib_builtin_ctx.canInitContext());
    defer lib_can.deinit();
    try lib_can.canonicalizeFile();

    const lib_type_ident = lib_env.common.findIdent("Lib").?;
    const lib_type_node = lib_env.getExposedTypeNodeIndexById(lib_type_ident).?;

    const app_source =
        \\App := [].{
        \\    wrap = |value| L.make(value)
        \\}
        \\
        \\import pf.Lib as L
    ;
    var app_env = try ModuleEnv.init(allocator, app_source);
    defer app_env.deinit();
    try app_env.initCIRFields("App");

    const app_ast = try parse.file(allocator, &app_env.common);
    defer app_ast.deinit();

    const lib_ident = try app_env.insertIdent(base.Ident.for_text("Lib"));
    const qualified_lib_ident = try app_env.insertIdent(base.Ident.for_text("pf.Lib"));
    const imported_lib = Can.AutoImportedType{
        .env = &lib_env,
        .statement_idx = @fromBackingInt(@intCast(lib_type_node)),
        .qualified_type_ident = lib_ident,
        .import_identity = .{ .module = qualified_lib_ident },
    };
    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();
    try module_envs.put(lib_ident, imported_lib);
    try module_envs.put(qualified_lib_ident, imported_lib);

    var app_builtin_ctx = try BuiltinTestContext.init(allocator);
    defer app_builtin_ctx.deinit();
    var app_can = try Can.initModule(roc_ctx, &app_env, app_ast, .{
        .builtin_types = .{
            .builtin_module_env = app_builtin_ctx.builtin_module.env,
            .builtin_indices = app_builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer app_can.deinit();
    try app_can.canonicalizeFile();
    try drainImports(allocator, &app_env, &module_envs);

    const make_ident = try app_env.insertIdent(base.Ident.for_text("make"));
    var found_make_lookup = false;
    var raw_node_idx: u32 = CIR.Node.first_idx;
    while (raw_node_idx < app_env.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(raw_node_idx));
        if (app_env.store.nodes.get(node_idx).tag != .expr_external_lookup) continue;

        const external = app_env.store.getExpr(@fromBackingInt(@intCast(raw_node_idx))).e_lookup_external;
        if (!external.ident_idx.eql(make_ident)) continue;

        const import_name_idx = app_env.imports.imports.items()[@backingInt(external.module_idx)];
        try testing.expectEqualStrings("pf.Lib", app_env.getString(import_name_idx));
        found_make_lookup = true;
    }
    try testing.expect(found_make_lookup);
}

test "unresolved exposed value is not imported as external lookup target zero" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    const Ident = base.Ident;

    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const a_source =
        \\T := [].{
        \\    f = |x| x
        \\}
    ;

    var a_env = try ModuleEnv.init(allocator, a_source);
    defer a_env.deinit();
    try a_env.initCIRFields("A");

    const a_ast = try parse.file(allocator, &a_env.common);
    defer a_ast.deinit();

    var a_can = try Can.initModule(roc_ctx, &a_env, a_ast, builtin_ctx.canInitContext());
    defer a_can.deinit();
    try a_can.canonicalizeFile();

    const a_diagnostics = try a_env.getDiagnostics();
    defer allocator.free(a_diagnostics);
    if (a_diagnostics.len != 0) return error.UnexpectedImportDiagnostic;

    const importer_source =
        \\import A
        \\
        \\main = A.f({})
    ;

    var importer_env = try ModuleEnv.init(allocator, importer_source);
    defer importer_env.deinit();
    try importer_env.initCIRFields("Importer");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();

    const a_import_ident = try importer_env.insertIdent(Ident.for_text("A"));
    const a_qualified_ident = try a_env.insertIdent(Ident.for_text("A"));
    try module_envs.put(a_import_ident, .{
        .env = &a_env,
        .qualified_type_ident = a_qualified_ident,
        .import_identity = .{ .module = a_import_ident },
    });

    const importer_ast = try parse.file(allocator, &importer_env.common);
    defer importer_ast.deinit();

    var importer_can = try Can.initModule(roc_ctx, &importer_env, importer_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_ctx.builtin_module.env,
            .builtin_indices = builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer importer_can.deinit();
    try importer_can.canonicalizeFile();
    try drainImports(allocator, &importer_env, &module_envs);

    var found_missing_f = false;
    const importer_diagnostics = try importer_env.getDiagnostics();
    defer allocator.free(importer_diagnostics);
    for (importer_diagnostics) |diagnostic| {
        if (diagnostic == .nested_value_not_found) {
            const d = diagnostic.nested_value_not_found;
            if (std.mem.eql(u8, importer_env.getIdent(d.parent_name), "A") and
                std.mem.eql(u8, importer_env.getIdent(d.nested_name), "f"))
            {
                found_missing_f = true;
            }
        }
    }
    try testing.expect(found_missing_f);
    try expectNoZeroTargetExternalLookup(&importer_env);
}

test "import validation - no module_envs provided" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    // Parse source code with import statements
    const source =
        \\import DataJson exposing [decode, JsonError]
        \\
        \\main = "test"
    ;
    // Let's do it manually instead of using the helper to isolate the issue
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const parse_env = try allocator.create(ModuleEnv);
    parse_env.* = try ModuleEnv.init(allocator, source);
    defer {
        parse_env.deinit();
        allocator.destroy(parse_env);
    }
    const ast = try parse.file(allocator, &parse_env.common);
    defer ast.deinit();
    // Initialize CIR fields
    try parse_env.initCIRFields("Test");
    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();

    // Create czer without any explicit import envs
    var can = try Can.initModule(roc_ctx, parse_env, ast, builtin_ctx.canInitContext());
    defer can.deinit();
    try can.canonicalizeFile();
    const diagnostics = try parse_env.getDiagnostics();
    defer allocator.free(diagnostics);
    for (diagnostics) |diagnostic| {
        try testing.expect(diagnostic == .module_not_found);
    }
}

test "import interner - Import.Idx functionality" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();
    // Parse source code with multiple imports, including duplicates
    const source =
        \\import List
        \\import Dict
        \\import List  # Duplicate - should get same Import.Idx
        \\import Json.Decode
        \\import Set
        \\import Json.Decode  # Another duplicate
        \\
        \\main = "test"
    ;
    // Parse and canonicalize without module validation to focus on Import.Idx
    var result = try parseAndCanonicalizeSource(allocator, source);
    defer {
        result.can.deinit();
        allocator.destroy(result.can);
        result.builtin_ctx.deinit();
        result.ast.deinit();
        result.parse_env.deinit();
        allocator.destroy(result.parse_env);
    }
    try result.can.canonicalizeFile();
    // Check that the explicit user imports are deduplicated.
    // Builtin is also present as an implicit compiler-owned import.
    var explicit_import_count: usize = 0;
    // Verify each unique module has an Import.Idx by checking the imports list
    var found_list = false;
    var found_dict = false;
    var found_json_decode = false;
    var found_set = false;
    for (result.parse_env.imports.imports.items()) |import_string_idx| {
        const module_name = result.parse_env.getString(import_string_idx);
        if (CIR.Import.isCompilerBuiltinImportName(module_name)) continue;

        explicit_import_count += 1;
        if (std.mem.eql(u8, module_name, "List")) {
            found_list = true;
        } else if (std.mem.eql(u8, module_name, "Dict")) {
            found_dict = true;
        } else if (std.mem.eql(u8, module_name, "Json")) {
            found_json_decode = true;
        } else if (std.mem.eql(u8, module_name, "Set")) {
            found_set = true;
        }
    }
    try expectEqual(@as(usize, 4), explicit_import_count);
    // Verify all expected modules were found
    try expectEqual(true, found_list);
    try expectEqual(true, found_dict);
    try expectEqual(true, found_json_decode);
    try expectEqual(true, found_set);
}

test "import interner - many imports keep stable module identity keys" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    const import_count = 320;

    var source = std.ArrayList(u8).empty;
    defer source.deinit(allocator);

    for (0..import_count) |i| {
        const line = try std.fmt.allocPrint(allocator, "import T{d}\n", .{i});
        defer allocator.free(line);
        try source.appendSlice(allocator, line);
    }
    try source.appendSlice(allocator, "\nmain = \"test\"\n");

    var result = try parseAndCanonicalizeSource(allocator, source.items);
    defer {
        result.can.deinit();
        allocator.destroy(result.can);
        result.builtin_ctx.deinit();
        result.ast.deinit();
        result.parse_env.deinit();
        allocator.destroy(result.parse_env);
    }

    try result.can.canonicalizeFile();

    var explicit_import_count: usize = 0;
    for (result.parse_env.imports.imports.items()) |import_string_idx| {
        const module_name = result.parse_env.getString(import_string_idx);
        if (CIR.Import.isCompilerBuiltinImportName(module_name)) continue;

        explicit_import_count += 1;
        try testing.expect(std.mem.startsWith(u8, module_name, "T"));
    }

    try expectEqual(@as(usize, import_count), explicit_import_count);
}

test "imported type-module tag through an alias target names the alias" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const imported_source =
        \\Other := {}.{ Alias : [Tag] }
    ;

    var imported_env = try ModuleEnv.init(allocator, imported_source);
    defer imported_env.deinit();
    try imported_env.initCIRFields("Other");

    const imported_ast = try parse.file(allocator, &imported_env.common);
    defer imported_ast.deinit();

    var imported_can = try Can.initModule(roc_ctx, &imported_env, imported_ast, builtin_ctx.canInitContext());
    defer imported_can.deinit();
    try imported_can.canonicalizeFile();

    const source =
        \\import Other exposing [Alias]
        \\
        \\bad = Alias.Tag
    ;

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Main");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();

    const other_ident = try env.insertIdent(base.Ident.for_text("Other"));
    const other_qualified_ident = try imported_env.insertIdent(base.Ident.for_text("Other"));
    try module_envs.put(other_ident, .{
        .env = &imported_env,
        .qualified_type_ident = other_qualified_ident,
        .import_identity = .{ .module = other_ident },
    });

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();

    var can = try Can.initModule(roc_ctx, &env, ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_ctx.builtin_module.env,
            .builtin_indices = builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer can.deinit();
    try can.canonicalizeFile();
    try drainImports(allocator, &env, &module_envs);

    const diagnostics = try env.getDiagnostics();
    defer allocator.free(diagnostics);

    // Checking resolves the alias to the type it names and reports an alias
    // that names no nominal type, so canonicalization records the alias.
    for (diagnostics) |diagnostic| {
        if (diagnostic == .type_alias_but_needed_nominal or
            diagnostic == .type_not_exposed) return error.UnexpectedDiagnostic;
    }

    const defs = env.store.sliceDefs(env.top_level_value_defs);
    try testing.expectEqual(@as(usize, 1), defs.len);
    const bad = env.store.getExpr(env.store.getDef(defs[0]).expr);
    try testing.expect(bad == .e_nominal_external);
    const target_stmt: CIR.Statement.Idx = @fromBackingInt(@intCast(bad.e_nominal_external.target_node_idx));
    try testing.expect(imported_env.store.getStatement(target_stmt) == .s_alias_decl);
}

test "issue 13262: qualified type lookup rejects a private sibling alias" {
    const allocator = testing.allocator;
    const ctx = CoreCtx.testing(allocator, allocator);
    var builtins = try BuiltinTestContext.init(allocator);
    defer builtins.deinit();

    const shape_source =
        \\Shape := {}.{
        \\    Details := {}.{ Member : U8 }
        \\    Public : Details
        \\}
        \\Hidden : Shape.Details
    ;
    var shape = try ModuleEnv.init(allocator, shape_source);
    defer shape.deinit();
    try shape.initCIRFields("Shape");
    const shape_ast = try parse.file(allocator, &shape.common);
    defer shape_ast.deinit();
    var shape_can = try Can.initModule(ctx, &shape, shape_ast, builtins.canInitContext());
    defer shape_can.deinit();
    try shape_can.canonicalizeFile();
    try shape.ensureContentIdentity(&.{});
    try testing.expect(shape.module_kind == .type_module);
    const shape_diags = try shape.getDiagnostics();
    defer allocator.free(shape_diags);
    try testing.expectEqual(@as(usize, 0), shape_diags.len);
    for ([_][]const u8{ "Hidden", "Shape.Hidden" }) |key| {
        if (shape.common.findIdent(key)) |ident| {
            try testing.expect(shape.getExposedTypeNodeIndexById(ident) == null);
        }
    }

    const importer_source =
        \\import Shape
        \\Allowed : Shape.Public.Member
        \\Selected : Shape.Hidden
        \\Indirect : Shape.Hidden.Member
    ;
    var importer = try ModuleEnv.init(allocator, importer_source);
    defer importer.deinit();
    try importer.initCIRFields("Importer");
    const importer_ast = try parse.file(allocator, &importer.common);
    defer importer_ast.deinit();
    var importer_can = try Can.initModule(ctx, &importer, importer_ast, builtins.canInitContext());
    defer importer_can.deinit();
    try importer_can.canonicalizeFile();
    try ImportResolution.resolveDeferredImports(&importer, .{ .read = .source, .imports = .{ .explicit = &.{
        .{ .import_name = "Shape", .resolution = .{ .available = .{ .module_env = &shape } } },
    } } });

    const diagnostics = try importer.getDiagnostics();
    defer allocator.free(diagnostics);
    try testing.expectEqual(@as(usize, 2), diagnostics.len);
    for (diagnostics, [_][]const u8{ "Hidden", "Hidden.Member" }) |diagnostic, missing| {
        try testing.expect(diagnostic == .type_not_exposed);
        const diag = diagnostic.type_not_exposed;
        try testing.expectEqualStrings("Shape", importer.getIdent(diag.module_name));
        try testing.expectEqualStrings(missing, importer.getIdent(diag.type_name));
    }
}

test "imported nested associated types resolve by qualified export key" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    var builtin_ctx = try BuiltinTestContext.init(allocator);
    defer builtin_ctx.deinit();
    const roc_ctx = CoreCtx.testing(allocator, allocator);

    const imported_source =
        \\A := [A].{
        \\    Inner := [AInner]
        \\}
        \\
        \\B := [B].{
        \\    Inner := [BInner]
        \\}
    ;

    var imported_env = try ModuleEnv.init(allocator, imported_source);
    defer imported_env.deinit();
    try imported_env.initCIRFields("Types");

    const imported_ast = try parse.file(allocator, &imported_env.common);
    defer imported_ast.deinit();

    var imported_can = try Can.initModule(roc_ctx, &imported_env, imported_ast, builtin_ctx.canInitContext());
    defer imported_can.deinit();
    try imported_can.canonicalizeFile();

    const source =
        \\import Types
        \\
        \\a : Types.A.Inner
        \\a = Types.A.Inner.AInner
        \\
        \\b : Types.B.Inner
        \\b = Types.B.Inner.BInner
    ;

    var env = try ModuleEnv.init(allocator, source);
    defer env.deinit();
    try env.initCIRFields("Main");

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(allocator);
    defer module_envs.deinit();

    const types_ident = try env.insertIdent(base.Ident.for_text("Types"));
    const types_qualified_ident = try imported_env.insertIdent(base.Ident.for_text("Types"));
    try module_envs.put(types_ident, .{
        .env = &imported_env,
        .qualified_type_ident = types_qualified_ident,
        .import_identity = .{ .module = types_ident },
    });

    const ast = try parse.file(allocator, &env.common);
    defer ast.deinit();

    var can = try Can.initModule(roc_ctx, &env, ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_ctx.builtin_module.env,
            .builtin_indices = builtin_ctx.builtin_indices,
        },
        .is_entry_module = true,
    });
    defer can.deinit();
    try can.canonicalizeFile();
    try drainImports(allocator, &env, &module_envs);

    const diagnostics = try env.getDiagnostics();
    defer allocator.free(diagnostics);

    for (diagnostics) |diagnostic| {
        if (diagnostic == .type_not_exposed or
            diagnostic == .type_from_missing_module or
            diagnostic == .module_not_imported or
            diagnostic == .undeclared_type or
            diagnostic == .type_alias_but_needed_nominal or
            diagnostic == .qualified_ident_does_not_exist) return error.UnexpectedDiagnostic;
    }
}

test "export count safety - ensures safe u16 casting" {
    var gpa_state = std.heap.DebugAllocator(.{ .safety = true, .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer std.debug.assert(build_options.debugGpaOk(gpa_state.deinit()));
    const allocator = gpa_state.allocator();

    // This test verifies that we check export counts to ensure safe casting to u16
    // The check triggers when exposed_items.len >= maxInt(u16) (65535)
    // This leaves 0 available as a potential sentinel value if needed
    // Verify the threshold is what we expect
    try expectEqual(@as(u32, 65535), std.math.maxInt(u16));
    // Test the diagnostic for exactly maxInt(u16) exports
    var env1 = try ModuleEnv.init(allocator, "");
    defer env1.deinit();
    try env1.initCIRFields("Test");
    const diag_at_limit = CIR.Diagnostic{
        .too_many_exports = .{
            .count = 65535, // Exactly at the limit
            .region = base.Region{ .start = .{ .offset = 0 }, .end = .{ .offset = 10 } },
        },
    };
    const diag_idx1 = try env1.store.addDiagnostic(diag_at_limit);
    const retrieved1 = env1.store.getDiagnostic(diag_idx1);
    if (retrieved1 != .too_many_exports) return error.UnexpectedDiagnostic;
    try expectEqual(@as(u32, 65535), retrieved1.too_many_exports.count);
    // Test the diagnostic for exceeding the limit
    var env2 = try ModuleEnv.init(allocator, "");
    defer env2.deinit();
    try env2.initCIRFields("Test");
    const diag_over_limit = CIR.Diagnostic{
        .too_many_exports = .{
            .count = 70000, // Well over the limit
            .region = base.Region{ .start = .{ .offset = 0 }, .end = .{ .offset = 10 } },
        },
    };
    const diag_idx2 = try env2.store.addDiagnostic(diag_over_limit);
    const retrieved2 = env2.store.getDiagnostic(diag_idx2);
    if (retrieved2 != .too_many_exports) return error.UnexpectedDiagnostic;
    try expectEqual(@as(u32, 70000), retrieved2.too_many_exports.count);
    // Demonstrate that values under the limit can be safely cast to u16
    const safe_count: u32 = 65534; // Just under the limit
    const casted: u16 = @intCast(safe_count); // This is safe
    try expectEqual(@as(u16, 65534), casted);
    // The actual runtime check in createExposedScope ensures that we never
    // attempt to cast values >= 65535 to u16, preventing overflow
}

//! Test environment for canonicalization testing, providing utilities to parse, canonicalize, and inspect Roc expressions.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const types = @import("types");
const Var = types.Var;
const parse = @import("parse");
const can_mod = @import("can");
const CIR = @import("can").CIR;
const DependencyGraph = @import("can").DependencyGraph;
const Can = @import("can").Can;
const ModuleEnv = @import("can").ModuleEnv;
const CoreCtx = @import("can").CoreCtx;
const builtin_static = @import("can").BuiltinStatic;

const Check = @import("../Check.zig");
const TypedCIR = @import("../typed_cir.zig");
const report_mod = @import("../report.zig");
const reporting = @import("reporting");

const testing = std.testing;
// Allocators was removed in Zig 0.16 migration

const compiled_builtins = @import("compiled_builtins");

/// Errors that can occur while constructing or using a check test environment.
pub const TestEnvError = Allocator.Error || error{ WriteFailed, TestExpectedEqual, TestUnexpectedResult };

gpa: std.mem.Allocator,
module_env: *ModuleEnv,
parse_ast: *parse.AST,
can: *Can,
checker: Check,
type_writer: types.TypeWriter,

module_envs: std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType),

// Static Builtin module view (created per test, cleaned up in deinit)
builtin_module: builtin_static.BuiltinModuleView,
// Whether this TestEnv owns the builtin_module and should deinit it
owns_builtin_module: bool,
/// Heap-allocated source buffer owned by this TestEnv (if any)
owned_source: ?[]u8 = null,
published_owns_module_env: bool = false,
/// Whether the module published its interface before its bodies were checked.
published_early: bool,
/// Every module env reachable through this module's imports (not including
/// this module itself). A module that imports this one hands these to the
/// checker as owner modules, the way the build hands a module every checked
/// artifact available through its imports.
transitive_envs: []const *const ModuleEnv = &.{},

/// Test environment for canonicalization testing, providing a convenient wrapper around ModuleEnv, AST, and Can.
const TestEnv = @This();

/// What checking leaves the module's type store as: sealed, as every
/// compiler caller of the checker leaves it, or open, for a test that drives
/// solver machinery on the checked module or builds solver state in it.
const StoreAfterCheck = enum { sealed, open };

/// Check a module whose imports are completely checked. Returns whether it
/// published its interface before its bodies were checked.
fn runChecker(checker: *Check, comptime store_after_check: StoreAfterCheck) Allocator.Error!bool {
    const published_early = try checker.checkInterface();
    try checker.checkBodies(false);
    switch (store_after_check) {
        .sealed => try checker.finishFile(),
        .open => try checker.finishChecking(),
    }
    return published_early;
}

/// Initialize where the provided source is an entire file
///
/// Accepts another module that should already be can'd and type checked, and will
/// add that module as an import to this module.
/// IMPORTANT: This reuses the Builtin module from the imported module to ensure
/// type variables from auto-imported types (Bool, Try, Str) are shared across modules.
pub fn initWithImport(module_name: []const u8, source: []const u8, other_module_name: []const u8, other_test_env: *const TestEnv) Allocator.Error!TestEnv {
    return initWithImportLeaving(module_name, source, other_module_name, other_test_env, .sealed);
}

/// `initWithImport` leaving this module's type store open (see `StoreAfterCheck`).
pub fn initWithImportOpen(module_name: []const u8, source: []const u8, other_module_name: []const u8, other_test_env: *const TestEnv) Allocator.Error!TestEnv {
    return initWithImportLeaving(module_name, source, other_module_name, other_test_env, .open);
}

/// Modules emptied of everything their own checking may still change, leaving
/// each one's identity and what it published, so an importer that reads
/// anything else fails instead of finding it.
const HiddenModules = struct {
    gpa: std.mem.Allocator,
    envs: []const *const ModuleEnv,
    others: []ModuleEnv,

    fn hide(gpa: std.mem.Allocator, envs: []const *const ModuleEnv) Allocator.Error!HiddenModules {
        const others = try gpa.alloc(ModuleEnv, envs.len);
        errdefer gpa.free(others);
        var made: usize = 0;
        errdefer for (others[0..made]) |*other| other.deinit();
        for (others) |*other| {
            other.* = try ModuleEnv.init(gpa, "");
            made += 1;
        }
        const hidden = HiddenModules{ .gpa = gpa, .envs = envs, .others = others };
        hidden.swap();
        return hidden;
    }

    fn restore(self: *HiddenModules) void {
        self.swap();
        for (self.others) |*other| other.deinit();
        self.gpa.free(self.others);
    }

    /// Exchange each module with the one held for it. A module listed twice is
    /// exchanged once.
    fn swap(self: *const HiddenModules) void {
        for (self.envs, 0..) |env, index| {
            const listed_before = for (self.envs[0..index]) |earlier| {
                if (earlier == env) break true;
            } else false;
            if (env.module_role == .builtin or listed_before) continue;
            const module = @constCast(env);
            std.mem.swap(ModuleEnv, module, &self.others[index]);
            // Exchanged back, so these stay with the module.
            inline for (.{
                "module_name",
                "module_kind",
                "module_role",
                "self_module_identity",
                "content_identity",
                "checking_dependency",
            }) |field| {
                std.mem.swap(@FieldType(ModuleEnv, field), &@field(module, field), &@field(self.others[index], field));
            }
        }
    }
};

fn initWithImportLeaving(
    module_name: []const u8,
    source: []const u8,
    other_module_name: []const u8,
    other_test_env: *const TestEnv,
    comptime store_after_check: StoreAfterCheck,
) Allocator.Error!TestEnv {
    const gpa = std.testing.allocator;

    const roc_ctx = CoreCtx.testing(gpa, gpa);

    // Allocate our ModuleEnv and Can on the heap
    // so we can keep them around for testing purposes...
    // this is an unusual setup, but helps us with testing
    const module_env: *ModuleEnv = try gpa.create(ModuleEnv);
    errdefer gpa.destroy(module_env);

    const can = try gpa.create(Can);
    errdefer gpa.destroy(can);

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(gpa);

    std.debug.assert(!std.mem.eql(u8, module_name, other_module_name));

    // Reuse the Builtin module from the imported module
    // This ensures type variables for auto-imported types (Bool, Try, Str) are shared
    const builtin_indices = compiled_builtins.builtinIndices(CIR);
    const builtin_env = other_test_env.builtin_module.env;

    // Initialize the module_env so we can use its ident store
    module_env.* = try ModuleEnv.init(gpa, source);
    errdefer module_env.deinit();

    module_env.common.source = source;
    module_env.module_name = module_name;
    module_env.display_module_name_idx = try module_env.insertIdent(base.Ident.for_text(module_name));
    try module_env.common.calcLineStarts(gpa);

    // Put the other module in the env map using module_env's ident store
    const other_module_ident = try module_env.insertIdent(base.Ident.for_text(other_module_name));

    // For type modules, look up the exposed type statement index
    // The type name matches the module name for type modules
    const statement_idx = blk: {
        if (other_test_env.module_env.module_kind == .type_module) {
            // Type modules expose their main type under the module name
            const type_ident = other_test_env.module_env.common.findIdent(other_module_name);
            if (type_ident) |ident| {
                if (other_test_env.module_env.getExposedTypeNodeIndexById(ident)) |node_idx| {
                    // The node index IS the statement index for type declarations
                    break :blk @as(CIR.Statement.Idx, @fromBackingInt(@intCast(node_idx)));
                }
            }
        }
        break :blk null;
    };

    // For user modules, the qualified name is just the module name itself
    // Note: Insert into module_env (calling module), not other_test_env.module_env (target module)
    // since Ident.Idx values are not transferable between stores.
    const other_qualified_ident = try module_env.insertIdent(base.Ident.for_text(other_module_name));
    try module_envs.put(other_module_ident, .{
        .env = other_test_env.module_env,
        .statement_idx = statement_idx,
        .qualified_type_ident = other_qualified_ident,
        .import_identity = .{ .module = other_module_ident },
    });

    // Parse the AST
    const parse_ast = try parse.file(gpa, &module_env.common);
    errdefer parse_ast.deinit();
    parse_ast.store.emptyScratch();

    // Canonicalize
    try module_env.initCIRFields(module_name);

    can.* = try Can.initModule(roc_ctx, module_env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_env,
            .builtin_indices = builtin_indices,
        },
        .is_entry_module = true,
    });
    errdefer can.deinit();

    try can.canonicalizeFile();
    // Note: We skip validateForChecking() in unit tests since tests may not be valid
    // type modules. The validation is for real modules that will be imported.

    // Get Bool, Try, and Str statement indices from the IMPORTED modules (not copied!)
    const bool_stmt_in_bool_module = builtin_indices.bool_type;
    const try_stmt_in_result_module = builtin_indices.try_type;
    const str_stmt_in_builtin_module = builtin_indices.str_type;

    const module_builtin_ctx: Check.BuiltinContext = .{
        .bool_stmt = bool_stmt_in_bool_module,
        .try_stmt = try_stmt_in_result_module,
        .str_stmt = str_stmt_in_builtin_module,
        .builtin_module = other_test_env.builtin_module.env,
        .builtin_indices = builtin_indices,
    };

    // Build imported_envs array
    // Always include the builtin module for auto-imported types (Bool, Str, etc.)
    var imported_envs = try std.ArrayList(*const ModuleEnv).initCapacity(gpa, 2);
    defer imported_envs.deinit(gpa);

    // Add builtin module unconditionally (needed for auto-imported types)
    try imported_envs.append(gpa, other_test_env.builtin_module.env);

    // Process explicit imports
    const import_count = module_env.imports.imports.items().len;
    for (module_env.imports.imports.items()[0..import_count]) |str_idx| {
        const import_name = module_env.getString(str_idx);
        if (std.mem.eql(u8, import_name, other_module_name)) {
            // Cross-module import - append the other test module's env
            try imported_envs.append(gpa, other_test_env.module_env);
        }
    }

    // Resolve imports - map each import to its index in imported_envs
    module_env.imports.clearResolvedModules();
    try module_env.imports.resolveImportsByExactModuleName(module_env, imported_envs.items);

    // Modules reachable through the imported module own types that can appear
    // in this module (for example through a re-exported alias), so they are
    // available to the checker as owner modules.
    const transitive_envs = try gpa.alloc(*const ModuleEnv, other_test_env.transitive_envs.len + 1);
    errdefer gpa.free(transitive_envs);
    transitive_envs[0] = other_test_env.module_env;
    @memcpy(transitive_envs[1..], other_test_env.transitive_envs);

    // Settle this module's deferred references into its imports before any
    // checking reads them.
    try can_mod.resolveDeferredFileImports(module_env, .skip);
    // This and checking read an imported module only through what it published,
    // so everything else is out of reach until its bodies' facts are needed.
    var hidden: ?HiddenModules = try HiddenModules.hide(gpa, transitive_envs);
    defer if (hidden) |*modules| modules.restore();
    try can_mod.resolveDeferredImports(module_env, .{
        .imports = .{ .resolved_store = imported_envs.items },
        .reachable_envs = transitive_envs,
    });

    // Type Check - Pass all imported modules
    var checker = try Check.initWithOwnerModules(
        gpa,
        &module_env.types,
        module_env,
        imported_envs.items,
        transitive_envs,
        &module_envs,
        module_builtin_ctx,
    );
    checker.fixupTypeWriter();
    errdefer checker.deinit();

    const published_early = try checker.checkInterface();
    try checker.checkBodies(false);
    hidden.?.restore();
    hidden = null;
    switch (store_after_check) {
        .sealed => try checker.finishFile(),
        .open => try checker.finishChecking(),
    }
    _ = try checker.problems.flushAllPendingStaticExhaustiveness();

    var type_writer = try module_env.initTypeWriter();
    errdefer type_writer.deinit();

    return TestEnv{
        .gpa = gpa,
        .module_env = module_env,
        .parse_ast = parse_ast,
        .can = can,
        .checker = checker,
        .type_writer = type_writer,
        .module_envs = module_envs,
        .builtin_module = other_test_env.builtin_module,
        .owns_builtin_module = false, // Borrowed from other_test_env
        .published_early = published_early,
        .transitive_envs = transitive_envs,
    };
}

/// Initialize where the provided source is an entire file
pub fn init(module_name: []const u8, source: []const u8) TestEnvError!TestEnv {
    return initWithExecutableRootNames(module_name, source, &.{});
}

/// Check a platform-owned type module using the production hosted transform.
pub fn initHosted(module_name: []const u8, source: []const u8) TestEnvError!TestEnv {
    return initConfigured(module_name, source, &.{}, true, .sealed);
}

/// `init` leaving the module's type store open (see `StoreAfterCheck`).
pub fn initOpen(module_name: []const u8, source: []const u8) TestEnvError!TestEnv {
    return initConfigured(module_name, source, &.{}, false, .open);
}

/// Initialize a source file and mark selected top-level defs as executable
/// zero-arg roots for checker validation.
pub fn initWithExecutableRootNames(module_name: []const u8, source: []const u8, explicit_root_names: []const []const u8) TestEnvError!TestEnv {
    return initConfigured(module_name, source, explicit_root_names, false, .sealed);
}

/// Check a whole file with generalization scopes given no rank deeper than
/// `deepest_rank`, so a test reaches the nesting limit (`Rank.deepest` in
/// every compiler build) with a few nested definitions.
pub fn initWithDeepestRank(module_name: []const u8, source: []const u8, deepest_rank: types.Rank) TestEnvError!TestEnv {
    return initConfiguredWithDeepestRank(std.testing.allocator, module_name, source, &.{}, false, .sealed, deepest_rank, .effectful, null);
}

/// `init` with every compilation allocation made through `gpa`, so a test
/// can count the allocations checking a file performs.
pub fn initWithAllocator(gpa: std.mem.Allocator, module_name: []const u8, source: []const u8) TestEnvError!TestEnv {
    return initConfiguredWithDeepestRank(gpa, module_name, source, &.{}, false, .sealed, .deepest, .effectful, null);
}

/// The allocations type-checking alone made, apart from loading Builtin,
/// parsing and canonicalizing.
pub const CheckAllocations = struct {
    /// Allocations requested, not counting resizes.
    calls: usize,
    /// Bytes requested by allocations and by resizes that grew memory.
    bytes: usize,
};

/// Where `initCountingCheckAllocations` reads its counts from and writes
/// what checking made.
const CheckCounter = struct {
    counter: *const std.testing.FailingAllocator,
    out: *CheckAllocations,
};

/// `init` with every compilation allocation made through `counter`, writing
/// to `out` the allocations type-checking made.
pub fn initCountingCheckAllocations(
    counter: *std.testing.FailingAllocator,
    module_name: []const u8,
    source: []const u8,
    out: *CheckAllocations,
) TestEnvError!TestEnv {
    return initConfiguredWithDeepestRank(counter.allocator(), module_name, source, &.{}, false, .sealed, .deepest, .effectful, .{ .counter = counter, .out = out });
}

/// `init` with every top-level `expect` recording its intermediate values
/// (design.md "Expect Failure Diagrams").
pub fn initDiagrammed(module_name: []const u8, source: []const u8) TestEnvError!TestEnv {
    return initConfiguredWithDeepestRank(std.testing.allocator, module_name, source, &.{}, false, .sealed, .deepest, .every, null);
}

fn initConfigured(
    module_name: []const u8,
    source: []const u8,
    explicit_root_names: []const []const u8,
    hosted: bool,
    comptime store_after_check: StoreAfterCheck,
) TestEnvError!TestEnv {
    return initConfiguredWithDeepestRank(std.testing.allocator, module_name, source, explicit_root_names, hosted, store_after_check, .deepest, .effectful, null);
}

fn initConfiguredWithDeepestRank(
    gpa: std.mem.Allocator,
    module_name: []const u8,
    source: []const u8,
    explicit_root_names: []const []const u8,
    hosted: bool,
    comptime store_after_check: StoreAfterCheck,
    deepest_rank: types.Rank,
    expect_diagrams: ModuleEnv.ExpectDiagrams,
    check_counter: ?CheckCounter,
) TestEnvError!TestEnv {
    const roc_ctx = CoreCtx.testing(gpa, gpa);

    // Allocate our ModuleEnv and Can on the heap
    // so we can keep them around for testing purposes...
    // this is an unusual setup, but helps us with testing
    const module_env: *ModuleEnv = try gpa.create(ModuleEnv);
    errdefer gpa.destroy(module_env);

    const can = try gpa.create(Can);
    errdefer gpa.destroy(can);

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(gpa);

    // Load Builtin module once - Bool, Try, and Str are all types within this module
    const builtin_indices = compiled_builtins.builtinIndices(CIR);
    var builtin_module = try builtin_static.moduleView(gpa, compiled_builtins.builtin_bin[0..], "Builtin", compiled_builtins.builtin_source);
    errdefer builtin_module.deinit();

    // Initialize the ModuleEnv with the CommonEnv
    module_env.* = try ModuleEnv.init(gpa, source);
    errdefer module_env.deinit();

    module_env.common.source = source;
    module_env.module_name = module_name;
    module_env.display_module_name_idx = try module_env.insertIdent(base.Ident.for_text(module_name));
    try module_env.common.calcLineStarts(gpa);

    // Parse the AST
    const parse_ast = try parse.file(gpa, &module_env.common);
    errdefer parse_ast.deinit();
    parse_ast.store.emptyScratch();

    // Canonicalize
    try module_env.initCIRFields(module_name);

    can.* = try Can.initModule(roc_ctx, module_env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module.env,
            .builtin_indices = builtin_indices,
        },
        .expect_diagrams = expect_diagrams,
        .is_entry_module = true,
    });
    errdefer can.deinit();

    try can.canonicalizeFile();
    // Note: We skip validateForChecking() in unit tests since tests may not be valid
    // type modules. The validation is for real modules that will be imported.

    if (hosted) try can_mod.HostedCompiler.replaceAnnoOnlyWithHosted(module_env);

    // Get Bool, Try, and Str statement indices from the IMPORTED modules (not copied!)
    const bool_stmt_in_bool_module = builtin_indices.bool_type;
    const try_stmt_in_result_module = builtin_indices.try_type;
    const str_stmt_in_builtin_module = builtin_indices.str_type;

    const module_builtin_ctx: Check.BuiltinContext = .{
        .bool_stmt = bool_stmt_in_bool_module,
        .try_stmt = try_stmt_in_result_module,
        .str_stmt = str_stmt_in_builtin_module,
        .builtin_module = builtin_module.env,
        .builtin_indices = builtin_indices,
    };

    // Build imported_envs array
    // Always include the builtin module for auto-imported types (Bool, Str, etc.)
    var imported_envs = try std.ArrayList(*const ModuleEnv).initCapacity(gpa, 2);
    defer imported_envs.deinit(gpa);

    // Add builtin module unconditionally (needed for auto-imported types)
    try imported_envs.append(gpa, builtin_module.env);

    // Resolve imports - map each import to its index in imported_envs
    module_env.imports.clearResolvedModules();
    try module_env.imports.resolveImportsByExactModuleName(module_env, imported_envs.items);

    // Settle this module's deferred references into its imports before any
    // checking reads them.
    try can_mod.resolveDeferredFileImports(module_env, .skip);
    try can_mod.resolveDeferredImports(module_env, .{
        .imports = .{ .resolved_store = imported_envs.items },
    });

    const check_start: CheckAllocations = if (check_counter) |c|
        .{ .calls = c.counter.allocations, .bytes = c.counter.allocated_bytes }
    else
        .{ .calls = 0, .bytes = 0 };

    // Type Check - Pass the imported modules in other_modules parameter
    var checker = try Check.init(
        gpa,
        &module_env.types,
        module_env,
        imported_envs.items,
        &module_envs,
        module_builtin_ctx,
    );
    checker.fixupTypeWriter();
    for (explicit_root_names) |root_name| {
        const root_def_idx = can.explicitRootDefByName(root_name) orelse return error.TestUnexpectedResult;
        try checker.addExecutableRootDef(root_def_idx);
    }
    errdefer checker.deinit();
    checker.env_pool.deepest_rank = deepest_rank;

    const published_early = try runChecker(&checker, store_after_check);
    _ = try checker.problems.flushAllPendingStaticExhaustiveness();
    if (check_counter) |c| c.out.* = .{
        .calls = c.counter.allocations - check_start.calls,
        .bytes = c.counter.allocated_bytes - check_start.bytes,
    };

    var type_writer = try module_env.initTypeWriter();
    errdefer type_writer.deinit();

    return TestEnv{
        .gpa = gpa,
        .module_env = module_env,
        .parse_ast = parse_ast,
        .can = can,
        .checker = checker,
        .type_writer = type_writer,
        .module_envs = module_envs,
        .builtin_module = builtin_module,
        .owns_builtin_module = true, // We own this module
        .published_early = published_early,
    };
}

/// Canonicalize a source module without type checking and count module-not-found diagnostics.
pub fn countModuleNotFoundDiagnosticsAfterCanonicalization(module_name: []const u8, source: []const u8) TestEnvError!usize {
    const gpa = std.testing.allocator;

    var module_env = try ModuleEnv.init(gpa, source);
    defer module_env.deinit();

    module_env.common.source = source;
    module_env.module_name = module_name;
    module_env.display_module_name_idx = try module_env.insertIdent(base.Ident.for_text(module_name));
    try module_env.common.calcLineStarts(gpa);

    const parse_ast = try parse.file(gpa, &module_env.common);
    defer parse_ast.deinit();
    parse_ast.store.emptyScratch();

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(gpa);
    defer module_envs.deinit();

    const builtin_indices = compiled_builtins.builtinIndices(CIR);
    var builtin_module = try builtin_static.moduleView(gpa, compiled_builtins.builtin_bin[0..], "Builtin", compiled_builtins.builtin_source);
    defer builtin_module.deinit();

    try module_env.initCIRFields(module_name);

    const roc_ctx = CoreCtx.testing(gpa, gpa);
    var czer = try Can.initModule(roc_ctx, &module_env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module.env,
            .builtin_indices = builtin_indices,
        },
        .is_entry_module = true,
    });
    defer czer.deinit();

    try czer.canonicalizeFile();

    // Whether a name denotes a module is settled by import resolution, so this
    // count comes from the drain with no imports available.
    try can_mod.resolveDeferredFileImports(&module_env, .skip);
    try can_mod.resolveDeferredImports(&module_env, .{ .imports = .{ .explicit = &.{} } });

    const diagnostics = try module_env.getDiagnostics();
    defer gpa.free(diagnostics);

    var module_not_found_count: usize = 0;
    for (diagnostics) |diag| {
        if (diag == .module_not_found) {
            module_not_found_count += 1;
        }
    }

    return module_not_found_count;
}

/// Initialize where the provided source a single expression
pub fn initExpr(module_name: []const u8, comptime source_expr: []const u8) TestEnvError!TestEnv {
    return initExprLeaving(module_name, source_expr, .sealed);
}

/// `initExpr` leaving the module's type store open (see `StoreAfterCheck`).
pub fn initExprOpen(module_name: []const u8, comptime source_expr: []const u8) TestEnvError!TestEnv {
    return initExprLeaving(module_name, source_expr, .open);
}

fn initExprLeaving(module_name: []const u8, comptime source_expr: []const u8, comptime store_after_check: StoreAfterCheck) TestEnvError!TestEnv {
    const gpa = std.testing.allocator;

    const source_wrapper =
        \\main =
    ;

    const total_len = source_wrapper.len + 1 + source_expr.len;
    var source = try gpa.alloc(u8, total_len);
    errdefer gpa.free(source);

    std.mem.copyForwards(u8, source[0..source_wrapper.len], source_wrapper);
    source[source_wrapper.len] = ' ';
    std.mem.copyForwards(u8, source[source_wrapper.len + 1 ..], source_expr);

    var test_env = try TestEnv.initConfigured(module_name, source, &.{}, false, store_after_check);
    test_env.owned_source = source;
    return test_env;
}

pub fn deinit(self: *TestEnv) void {
    self.can.deinit();
    self.gpa.destroy(self.can);
    self.parse_ast.deinit();

    self.checker.deinit();
    self.type_writer.deinit();

    // ModuleEnv.deinit calls self.common.deinit() to clean up CommonEnv's internals
    // Since common is now a value field, we don't need to free it separately
    if (!self.published_owns_module_env) {
        self.module_env.deinit();
        self.gpa.destroy(self.module_env);
        if (self.owned_source) |buffer| {
            self.gpa.free(buffer);
        }
    }

    self.module_envs.deinit();
    if (self.transitive_envs.len > 0) self.gpa.free(self.transitive_envs);

    // Clean up loaded Builtin module (only if we own it)
    if (self.owns_builtin_module) {
        self.builtin_module.deinit();
    }
}

/// Transfer ownership of the published checked module into a typed-CIR source module.
pub fn takePublishedSourceModule(self: *TestEnv) TypedCIR.Modules.SourceModule {
    self.published_owns_module_env = true;
    const owned_source = self.owned_source;
    self.owned_source = null;
    return .{ .owned_checked = .{
        .env = self.module_env,
        .owned_source = owned_source,
    } };
}

/// Get the inferred type of the last declaration and compare it to the provided
/// expected type string.
///
/// Also assert that there were no problems processing the source code.
pub fn assertDefType(self: *TestEnv, target_def_name: []const u8, expected: []const u8) TestEnvError!void {
    return self.assertDefTypeOptions(target_def_name, expected, .{ .allow_type_errors = false });
}

/// Allocate the rendered inferred type of a named top-level definition.
/// Dynamic invariant generators use this to compare two independently checked
/// modules without baking one generated program's type strings into the test.
pub fn allocDefType(self: *TestEnv, allocator: Allocator, target_def_name: []const u8) TestEnvError![]u8 {
    const def_var = try self.findDefVar(target_def_name);
    try self.type_writer.write(def_var, .wrap);
    return allocator.dupe(u8, self.type_writer.get());
}

/// Count compilation-blocking type problems, excluding warning reports.
/// Generated rejection tests use this instead of the raw problem-list length
/// so a `LITERAL DEFAULTED` warning cannot masquerade as the expected error.
pub fn typeProblemCount(self: *TestEnv) TestEnvError!usize {
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var count: usize = 0;
    for (self.checker.problems.problems.items) |problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();
        count += @intFromBool(report.severity.isError());
    }
    return count;
}

/// Get the inferred type of the last declaration and compare it to the provided
/// expected type string.
///
/// Also assert that there were no problems processing the source code.
pub fn assertDefTypeOptions(self: *TestEnv, target_def_name: []const u8, expected: []const u8, comptime options: struct { allow_type_errors: bool, allow_can_errors: bool = false }) TestEnvError!void {
    try self.assertNoParseProblems();
    if (!options.allow_can_errors) {
        try self.assertNoCanProblems();
    }
    if (!options.allow_type_errors) {
        try self.assertNoTypeProblems();
    }

    if (self.module_env.all_defs.span.len == 0) {
        std.debug.print("Expected module to have at least one top-level def, but it has none\n", .{});
        return error.TestUnexpectedResult;
    }

    const def_var = try self.findDefVar(target_def_name);
    try self.type_writer.write(def_var, .wrap);
    try testing.expectEqualStrings(expected, self.type_writer.get());
}

/// The body of the named top-level definition whose pattern is a plain name.
/// Recovery tests navigate from it to observe what checking left in a
/// rejected program.
pub fn defExpr(self: *const TestEnv, target_def_name: []const u8) TestEnvError!CIR.Expr.Idx {
    const idents = self.module_env.getIdentStoreConst();
    for (self.module_env.store.sliceDefs(self.module_env.all_defs)) |def_idx| {
        const def = self.module_env.store.getDef(def_idx);
        const pattern = self.module_env.store.getPattern(def.pattern);
        if (pattern != .assign) continue;
        if (std.mem.eql(u8, target_def_name, idents.getText(pattern.assign.ident))) return def.expr;
    }
    std.debug.print("Expected a top-level def named '{s}'\n", .{target_def_name});
    return error.TestUnexpectedResult;
}

/// The statement at `stmt_index` in the block body of the named top-level
/// lambda definition.
pub fn lambdaBodyStatement(self: *const TestEnv, target_def_name: []const u8, stmt_index: usize) TestEnvError!CIR.Statement {
    const store = &self.module_env.store;
    const lambda = store.getExpr(try self.defExpr(target_def_name));
    try testing.expect(lambda == .e_lambda);
    const body = store.getExpr(lambda.e_lambda.body);
    try testing.expect(body == .e_block);
    const stmts = store.sliceStatements(body.e_block.stmts);
    try testing.expect(stmt_index < stmts.len);
    return store.getStatement(stmts[stmt_index]);
}

/// The final expression of the block that is a top-level lambda's body.
pub fn lambdaBodyFinalExpr(self: *const TestEnv, target_def_name: []const u8) TestEnvError!CIR.Expr {
    const store = &self.module_env.store;
    const lambda = store.getExpr(try self.defExpr(target_def_name));
    try testing.expect(lambda == .e_lambda);
    const body = store.getExpr(lambda.e_lambda.body);
    try testing.expect(body == .e_block);
    return store.getExpr(body.e_block.final_expr);
}

fn findDefVar(self: *const TestEnv, target_def_name: []const u8) TestEnvError!Var {
    const idents = self.module_env.getIdentStoreConst();
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    var binders: std.ArrayList(CIR.Pattern.Idx) = .empty;
    defer binders.deinit(self.gpa);
    var scratch: std.ArrayList(CIR.Pattern.Idx) = .empty;
    defer scratch.deinit(self.gpa);
    for (defs_slice) |def_idx| {
        const def = self.module_env.store.getDef(def_idx);
        if (self.module_env.store.getPattern(def.pattern) == .assign) {
            const def_name = idents.getText(self.module_env.store.getPattern(def.pattern).assign.ident);
            if (std.mem.eql(u8, target_def_name, def_name)) {
                return ModuleEnv.varFrom(def_idx);
            }
            continue;
        }
        // A destructuring def binds several names; each name's var is its
        // binder pattern's var.
        binders.clearRetainingCapacity();
        try DependencyGraph.appendPatternBinders(self.module_env, def.pattern, &binders, &scratch, self.gpa);
        for (binders.items) |binder| {
            const ident = switch (self.module_env.store.getPattern(binder)) {
                .assign => |assign| assign.ident,
                .var_assign => |assign| assign.ident,
                .as => |as_pattern| as_pattern.ident,
                .applied_tag,
                .nominal,
                .nominal_external,
                .record_destructure,
                .list,
                .tuple,
                .str_interpolation,
                .num_literal,
                .num_from_numeral_literal,
                .small_dec_literal,
                .dec_literal,
                .frac_f32_literal,
                .frac_f64_literal,
                .str_literal,
                .underscore,
                .runtime_error,
                => unreachable, // appendPatternBinders collects only assign, var_assign and as patterns
                .deferred_import_ref => std.debug.panic("compiler invariant violated: deferred import reference pattern reached a stage that runs after import resolution", .{}),
            };
            if (std.mem.eql(u8, target_def_name, idents.getText(ident))) {
                return ModuleEnv.varFrom(binder);
            }
        }
    }

    // Not found: list the module's def names so typos are obvious.
    std.debug.print("No top-level def named '{s}'. This module's defs are:", .{target_def_name});
    for (defs_slice) |def_idx| {
        const def = self.module_env.store.getDef(def_idx);
        const ptrn = self.module_env.store.getPattern(def.pattern);
        if (ptrn == .assign) std.debug.print(" '{s}'", .{idents.getText(ptrn.assign.ident)});
    }
    std.debug.print("\n", .{});
    return error.TestUnexpectedResult;
}

/// Get the inferred type of the last declaration and compare it to the provided
/// expected type string.
///
/// Also assert that there were no problems processing the source code.
pub fn assertLastDefType(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoErrors();

    try testing.expect(self.module_env.all_defs.span.len > 0);
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    const last_def_idx = defs_slice[defs_slice.len - 1];
    const last_def_var = ModuleEnv.varFrom(last_def_idx);

    try self.type_writer.write(last_def_var, .wrap);
    try testing.expectEqualStrings(expected, self.type_writer.get());
}

/// Like `assertLastDefType`, but canonicalization must report exactly the
/// diagnostics `expected_can_diagnostics`, in order, and type checking must
/// report no problems.
pub fn assertLastDefTypeWithCanDiagnostics(
    self: *TestEnv,
    expected: []const u8,
    expected_can_diagnostics: []const std.meta.Tag(CIR.Diagnostic),
) TestEnvError!void {
    try self.assertNoParseProblems();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);
    try testing.expectEqual(expected_can_diagnostics.len, diagnostics.len);
    for (diagnostics, expected_can_diagnostics) |diagnostic, expected_tag| {
        try testing.expectEqual(expected_tag, std.meta.activeTag(diagnostic));
    }
    try testing.expectEqual(@as(usize, 0), self.checker.problems.problems.items.len);

    try testing.expect(self.module_env.all_defs.span.len > 0);
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    const last_def_idx = defs_slice[defs_slice.len - 1];
    const last_def_var = ModuleEnv.varFrom(last_def_idx);

    try self.type_writer.write(last_def_var, .wrap);
    try testing.expectEqualStrings(expected, self.type_writer.get());
}

/// Like `assertLastDefType`, but the module must also produce warning-severity
/// type problems—and ONLY warnings—whose report titles match
/// `expected_warning_titles` exactly, in order. (Plain pass-mode fails on ANY
/// problem, warnings included, so warning-producing tests must declare their
/// warnings here rather than silently tolerate them.)
pub fn assertLastDefTypeWithWarnings(
    self: *TestEnv,
    expected: []const u8,
    expected_warning_titles: []const []const u8,
) TestEnvError!void {
    try self.assertNoParseProblems();
    try self.assertNoCanProblems();
    try self.assertOnlyTypeWarnings(expected_warning_titles);

    try testing.expect(self.module_env.all_defs.span.len > 0);
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    const last_def_idx = defs_slice[defs_slice.len - 1];
    const last_def_var = ModuleEnv.varFrom(last_def_idx);

    try self.type_writer.write(last_def_var, .wrap);
    try testing.expectEqualStrings(expected, self.type_writer.get());
}

/// Construct a ReportBuilder wired to this TestEnv's allocator, module env,
/// checker snapshots and problems. All test call sites are
/// identical, so this single helper avoids repeating the nine arguments.
fn initReportBuilder(self: *TestEnv) Allocator.Error!report_mod.ReportBuilder {
    return report_mod.ReportBuilder.init(
        self.gpa,
        self.module_env,
        self.module_env,
        &self.checker.snapshots,
        &self.checker.problems,
        "test",
        &.{},
        &self.checker.import_mapping,
        null,
    );
}

/// Assert that every type problem is warning-severity and that the rendered
/// titles match `expected_titles` exactly, in order. Any error-severity
/// problem (or a count/title mismatch) fails the assertion.
fn assertOnlyTypeWarnings(self: *TestEnv, expected_titles: []const []const u8) TestEnvError!void {
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    try testing.expectEqual(expected_titles.len, self.checker.problems.problems.items.len);
    for (self.checker.problems.problems.items, 0..) |problem, i| {
        var report = try report_builder.build(problem);
        defer report.deinit();

        try testing.expectEqualStrings(expected_titles[i], report.title);
        try testing.expectEqual(.warning, report.severity);
    }
}

/// Assert that the last definition's type contains the given substring
pub fn assertLastDefTypeContains(self: *TestEnv, expected_substring: []const u8) TestEnvError!void {
    try self.assertNoErrors();

    try testing.expect(self.module_env.all_defs.span.len > 0);
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    const last_def_idx = defs_slice[defs_slice.len - 1];
    const last_def_var = ModuleEnv.varFrom(last_def_idx);

    try self.type_writer.write(last_def_var, .wrap);
    const type_str = self.type_writer.get();
    if (std.mem.find(u8, type_str, expected_substring) == null) {
        std.debug.print("Expected type to contain '{s}', but got: {s}\n", .{ expected_substring, type_str });
        return error.TestExpectedEqual;
    }
}

/// Get the inferred type descriptor of the last declaration
///
/// Also assert that there were no problems processing the source code.
pub fn getLastExprType(self: *TestEnv) TestEnvError!types.Descriptor {
    try self.assertNoParseProblems();
    // try self.assertNoCanProblems();
    try self.assertNoTypeProblems();

    try testing.expect(self.module_env.all_defs.span.len > 0);
    const defs_slice = self.module_env.store.sliceDefs(self.module_env.all_defs);
    const last_def_idx = defs_slice[defs_slice.len - 1];

    return self.module_env.types.resolveVar(ModuleEnv.varFrom(last_def_idx)).desc;
}

/// Assert the checker-owned validity bit for a local nominal declaration.
pub fn assertNominalDeclValidity(self: *TestEnv, name: []const u8, expected: bool) TestEnvError!void {
    for (self.module_env.store.sliceStatements(self.module_env.all_statements)) |stmt_idx| {
        const stmt = self.module_env.store.getStatement(stmt_idx);
        if (stmt != .s_nominal_decl) continue;
        const nominal = stmt.s_nominal_decl;
        const header = self.module_env.store.getTypeHeader(nominal.header);
        if (!std.mem.eql(u8, self.module_env.getIdent(header.relative_name), name)) continue;

        const decl_idx = self.module_env.types.lookupNominalDeclByKey(
            self.module_env.selfModuleIdentity(),
            @backingInt(stmt_idx),
        ) orelse return error.TestUnexpectedResult;
        try testing.expectEqual(expected, self.module_env.types.getNominalDecl(decl_idx).isValid());
        return;
    }
    return error.TestUnexpectedResult;
}

/// Assert that there were no parse, canonicalization, or type checking errors.
pub fn assertNoErrors(self: *TestEnv) TestEnvError!void {
    try self.assertNoParseProblems();
    try self.assertNoCanProblems();
    try self.assertNoTypeProblems();
}

/// Assert that there was a single type error when checking the input. Assert
/// that the title of the type error matches the expected title.
pub fn assertOneTypeError(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();
    // try self.assertNoCanProblems();

    // Assert 1 problem
    try testing.expectEqual(1, self.checker.problems.problems.items.len);
    const problem = self.checker.problems.problems.items[0];

    // Assert the rendered problem matches the expected problem
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report = try report_builder.build(problem);
    defer report.deinit();

    try testing.expectEqualStrings(expected, report.title);
}

/// Assert that checking produced exactly one warning with the expected title.
pub fn assertOneTypeWarning(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();
    try self.assertNoCanProblems();
    try self.assertOnlyTypeWarnings(&.{expected});
}

/// A type declaration and the type its name shadows, by 1-based source lines.
pub const ShadowedTypeLines = struct {
    name: []const u8,
    line: u32,
    original_line: u32,
};

/// Assert that the only reports are type shadowing warnings, and exactly the
/// expected ones in the order they are reported.
pub fn assertOnlyTypesShadowed(self: *TestEnv, expected: []const ShadowedTypeLines) TestEnvError!void {
    try self.assertNoParseProblems();
    try self.assertNoTypeProblems();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);

    var found: usize = 0;
    for (diagnostics) |diagnostic| {
        if (diagnostic == .type_shadowed_warning and found < expected.len) {
            const warning = diagnostic.type_shadowed_warning;
            const actual = ShadowedTypeLines{
                .name = self.module_env.getIdent(warning.name),
                .line = self.module_env.calcRegionInfo(warning.region).start_line_idx + 1,
                .original_line = self.module_env.calcRegionInfo(warning.original_region).start_line_idx + 1,
            };
            try testing.expectEqualDeep(expected[found], actual);
            found += 1;
            continue;
        }
        std.debug.print("unexpected diagnostic: {s}\n", .{@tagName(diagnostic)});
        return error.TestUnexpectedResult;
    }
    try testing.expectEqual(expected.len, found);
}

/// A 1-based source span: line plus inclusive start column and exclusive end
/// column, all on that one line.
pub const SourceSpan = struct {
    line: u32,
    start_column: u32,
    end_column: u32,
};

/// Assert that there was a single type error with the expected title, and that
/// the first source region its report highlights lies within `within` (so the
/// diagnostic points at the expected expression, whatever its exact wording).
pub fn assertOneTypeErrorHighlightsWithin(self: *TestEnv, expected_title: []const u8, within: SourceSpan) TestEnvError!void {
    try self.assertNoParseProblems();

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    if (self.checker.problems.problems.items.len != 1) {
        std.debug.print("expected exactly one type problem, but found {d}:\n", .{self.checker.problems.problems.items.len});
        for (self.checker.problems.problems.items) |problem| {
            var report = try report_builder.build(problem);
            defer report.deinit();

            var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
            defer report_buf.deinit();

            try renderReportToMarkdownBuffer(&report_buf, &report);
            std.debug.print("{s}\n", .{report_buf.items});
        }
        return error.TestUnexpectedResult;
    }

    var report = try report_builder.build(self.checker.problems.problems.items[0]);
    defer report.deinit();

    try testing.expectEqualStrings(expected_title, report.title);

    const highlighted: SourceSpan = for (report.document.elements.items) |element| {
        if (element == .source_code_region) {
            const region = element.source_code_region;
            break .{
                .line = region.start_line,
                .start_column = region.start_column,
                .end_column = if (region.end_line == region.start_line) region.end_column else std.math.maxInt(u32),
            };
        }
        if (element == .source_code_with_underlines and element.source_code_with_underlines.underline_regions.len > 0) {
            const region = element.source_code_with_underlines.underline_regions[0];
            break .{
                .line = region.start_line,
                .start_column = region.start_column,
                .end_column = if (region.end_line == region.start_line) region.end_column else std.math.maxInt(u32),
            };
        }
    } else {
        std.debug.print("expected the report to highlight a source region, but it highlights none\n", .{});
        return error.TestUnexpectedResult;
    };

    if (highlighted.line != within.line or
        highlighted.start_column < within.start_column or
        highlighted.end_column > within.end_column)
    {
        std.debug.print(
            "expected the report to highlight within line {d}, columns {d}-{d}, but it highlights line {d}, columns {d}-{d}\n",
            .{ within.line, within.start_column, within.end_column, highlighted.line, highlighted.start_column, highlighted.end_column },
        );
        return error.TestUnexpectedResult;
    }
}

/// Assert that checking produced a single problem (error or warning) and that
/// at least one of the source regions its report highlights, in any position
/// within the report, lies within `within`. Unlike
/// `assertOneTypeErrorHighlightsWithin`, this does not constrain the title or
/// require the match to be the report's first highlight.
pub fn assertOneTypeProblemAlsoHighlightsWithin(self: *TestEnv, within: SourceSpan) TestEnvError!void {
    try self.assertNoParseProblems();

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    if (self.checker.problems.problems.items.len != 1) {
        std.debug.print("expected exactly one type problem, but found {d}\n", .{self.checker.problems.problems.items.len});
        return error.TestUnexpectedResult;
    }

    var report = try report_builder.build(self.checker.problems.problems.items[0]);
    defer report.deinit();

    if (elementsHighlightWithin(report.document.elements.items, within)) return;

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();
    try renderReportToMarkdownBuffer(&report_buf, &report);
    std.debug.print(
        "expected the report to highlight a region within line {d}, columns {d}-{d}, but it does not:\n{s}\n",
        .{ within.line, within.start_column, within.end_column, report_buf.items },
    );
    return error.TestUnexpectedResult;
}

fn spanWithin(start_line: u32, start_column: u32, end_line: u32, end_column: u32, within: SourceSpan) bool {
    return start_line == within.line and end_line == within.line and
        start_column >= within.start_column and end_column <= within.end_column;
}

fn elementsHighlightWithin(elements: []const reporting.DocumentElement, within: SourceSpan) bool {
    for (elements) |element| {
        switch (element) {
            .source_code_region => |r| if (spanWithin(r.start_line, r.start_column, r.end_line, r.end_column, within)) return true,
            .source_code_with_underlines => |u| for (u.underline_regions) |r| {
                if (spanWithin(r.start_line, r.start_column, r.end_line, r.end_column, within)) return true;
            },
            .source_code_multi_region => |m| for (m.regions) |r| {
                if (spanWithin(r.start_line, r.start_column, r.end_line, r.end_column, within)) return true;
            },
            .vertical_stack, .horizontal_concat => |children| if (elementsHighlightWithin(children, within)) return true,
            .text,
            .annotated,
            .line_break,
            .indent,
            .space,
            .horizontal_rule,
            .annotation_start,
            .annotation_end,
            .raw,
            .reflowing_text,
            .link,
            .source_location,
            => {},
        }
    }
    return false;
}

/// Assert that checking produced a single problem (error or warning) with the
/// expected title, and that its rendered message contains `expected_substring`.
pub fn assertOneTypeProblemMsgContains(self: *TestEnv, expected_title: []const u8, expected_substring: []const u8) TestEnvError!void {
    const rendered = try self.allocOneTypeProblemMsg(expected_title);
    defer self.gpa.free(rendered);

    if (std.mem.find(u8, rendered, expected_substring) == null) {
        std.debug.print("expected the report to contain:\n{s}\nbut it was:\n{s}\n", .{ expected_substring, rendered });
        return error.TestUnexpectedResult;
    }
}

/// Render the sole type problem, checking its title. The caller owns the text.
pub fn allocOneTypeProblemMsg(self: *TestEnv, expected_title: []const u8) TestEnvError![]u8 {
    try testing.expectEqual(1, self.checker.problems.problems.items.len);
    return self.allocTypeProblemMsgAt(0, expected_title);
}

/// Render the type problem at `index`, checking its title. The caller owns the
/// text.
pub fn allocTypeProblemMsgAt(self: *TestEnv, index: usize, expected_title: []const u8) TestEnvError![]u8 {
    try self.assertNoParseProblems();

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report = try report_builder.build(self.checker.problems.problems.items[index]);
    defer report.deinit();

    try testing.expectEqualStrings(expected_title, report.title);

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    try renderReportToMarkdownBuffer(&report_buf, &report);
    return report_buf.toOwnedSlice();
}

/// Render the sole type error, checking its title. Warnings may accompany it.
/// The caller owns the text.
pub fn allocOneTypeErrorMsg(self: *TestEnv, expected_title: []const u8) TestEnvError![]u8 {
    try self.assertNoParseProblems();

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var rendered: ?[]u8 = null;
    errdefer if (rendered) |text| self.gpa.free(text);
    for (self.checker.problems.problems.items) |problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();
        if (report.severity == .warning) continue;

        try testing.expectEqualStrings(expected_title, report.title);
        try testing.expect(rendered == null);
        var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
        defer report_buf.deinit();
        try renderReportToMarkdownBuffer(&report_buf, &report);
        rendered = try report_buf.toOwnedSlice();
    }
    try testing.expect(rendered != null);
    return rendered.?;
}

/// Assert that there was a single type error when checking the input. Assert
/// that the title of the type error matches the expected title.
pub fn assertOneTypeErrorMsg(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();
    // try self.assertNoCanProblems();

    // Assert 1 problem
    try testing.expectEqual(1, self.checker.problems.problems.items.len);
    const problem = self.checker.problems.problems.items[0];

    // Assert the rendered problem matches the expected problem
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report = try report_builder.build(problem);
    defer report.deinit();

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    try renderReportToMarkdownBuffer(&report_buf, &report);

    try testing.expectEqualStrings(expected, report_buf.items);
}

/// Assert that checking produced exactly the expected problems (errors AND
/// warnings), in order, each matching its expected rendered message exactly.
pub fn assertTypeErrorMsgs(self: *TestEnv, expected: []const []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    try testing.expectEqual(expected.len, self.checker.problems.problems.items.len);

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    for (expected, self.checker.problems.problems.items) |expected_msg, problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();

        var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
        defer report_buf.deinit();

        try renderReportToMarkdownBuffer(&report_buf, &report);

        try testing.expectEqualStrings(expected_msg, report_buf.items);
    }
}

/// Assert that checking produced exactly as many problems (errors AND
/// warnings) as `expected` lists, and that each one's rendered report contains
/// the text listed for it, in order.
pub fn assertTypeErrorsContain(self: *TestEnv, expected: []const []const u8) TestEnvError!void {
    try self.assertNoParseProblems();
    try testing.expectEqual(expected.len, self.checker.problems.problems.items.len);

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();
    for (expected, self.checker.problems.problems.items) |expected_text, problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();
        var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
        defer report_buf.deinit();
        try renderReportToMarkdownBuffer(&report_buf, &report);
        if (std.mem.find(u8, report_buf.items, expected_text) == null) {
            try testing.expectEqualStrings(expected_text, report_buf.items);
        }
    }
}

/// Assert that checking produced exactly the expected problems (errors AND
/// warnings), in order, each building a report with the expected title.
pub fn assertTypeErrorTitles(self: *TestEnv, expected: []const []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    try testing.expectEqual(expected.len, self.checker.problems.problems.items.len);

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    for (expected, self.checker.problems.problems.items) |expected_title, problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();

        try testing.expectEqualStrings(expected_title, report.title);
    }
}

/// Assert that no type problem's rendered report prints the erroneous type,
/// which renders as the word `Error`. An erroneous value already owns its
/// report, so no report relates it to anything else.
pub fn assertNoReportRendersErrorType(self: *TestEnv) TestEnvError!void {
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    for (self.checker.problems.problems.items) |problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();
        try renderReportToMarkdownBuffer(&report_buf, &report);

        const text = report_buf.items;
        var start: usize = 0;
        while (std.mem.findPos(u8, text, start, "Error")) |at| {
            const end = at + "Error".len;
            const before_ok = at == 0 or !isIdentByte(text[at - 1]);
            const after_ok = end == text.len or !isIdentByte(text[end]);
            if (before_ok and after_ok) {
                std.debug.print("report renders the erroneous type:\n{s}\n", .{text});
                return error.TestUnexpectedResult;
            }
            start = end;
        }
    }
}

fn isIdentByte(byte: u8) bool {
    return std.ascii.isAlphanumeric(byte) or byte == '_';
}

/// Assert that canonicalization produced exactly one diagnostic with the expected title.
pub fn assertOneCanError(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);

    try testing.expectEqual(@as(usize, 1), diagnostics.len);
    var report = try self.module_env.diagnosticToReport(diagnostics[0], self.gpa, self.module_env.module_name);
    defer report.deinit();

    try testing.expectEqualStrings(expected, report.title);
}

/// Assert that canonicalization produced exactly the expected diagnostics, in
/// order, each matching its expected title.
pub fn assertCanErrors(self: *TestEnv, expected: []const []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);

    try testing.expectEqual(expected.len, diagnostics.len);
    for (expected, diagnostics) |expected_title, diagnostic| {
        var report = try self.module_env.diagnosticToReport(diagnostic, self.gpa, self.module_env.module_name);
        defer report.deinit();

        try testing.expectEqualStrings(expected_title, report.title);
    }
}

/// Assert that canonicalization produced exactly one diagnostic with the expected rendered message.
pub fn assertOneCanErrorMsg(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);

    try testing.expectEqual(@as(usize, 1), diagnostics.len);
    var report = try self.module_env.diagnosticToReport(diagnostics[0], self.gpa, self.module_env.module_name);
    defer report.deinit();

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    try renderReportToMarkdownBuffer(&report_buf, &report);
    try testing.expectEqualStrings(expected, report_buf.items);
}

/// Assert that at least one type problem with the expected title was
/// reported (other problems may also be present).
pub fn assertHasTypeError(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var found_titles = try std.array_list.Managed(u8).initCapacity(self.gpa, 64);
    defer found_titles.deinit();

    for (self.checker.problems.problems.items) |problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();

        if (std.mem.eql(u8, report.title, expected)) return;
        try found_titles.appendSlice(report.title);
        try found_titles.append('\n');
    }

    std.debug.print("expected a type problem titled \"{s}\" but found only:\n{s}", .{ expected, found_titles.items });
    return error.TestUnexpectedResult;
}

/// Assert that the first type error matches the expected title (allows multiple errors).
pub fn assertFirstTypeError(self: *TestEnv, expected: []const u8) TestEnvError!void {
    try self.assertNoParseProblems();

    // Assert at least 1 problem
    try testing.expect(self.checker.problems.problems.items.len >= 1);
    const problem = self.checker.problems.problems.items[0];

    // Assert the rendered problem matches the expected problem
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report = try report_builder.build(problem);
    defer report.deinit();

    try testing.expectEqualStrings(expected, report.title);
}

fn renderReportToMarkdownBuffer(buf: *std.array_list.Managed(u8), report: anytype) (Allocator.Error || error{WriteFailed})!void {
    buf.clearRetainingCapacity();
    var unmanaged = buf.moveToUnmanaged();
    defer buf.* = unmanaged.toManaged(buf.allocator);

    var writer_alloc = std.Io.Writer.Allocating.fromArrayList(buf.allocator, &unmanaged);
    defer unmanaged = writer_alloc.toArrayList();

    report.render(&writer_alloc.writer, .markdown) catch |err| switch (err) {
        error.WriteFailed => return error.OutOfMemory,
        error.OutOfMemory => return err,
    };
}

fn assertNoParseProblems(self: *TestEnv) TestEnvError!void {
    if (self.parse_ast.hasErrors()) {
        var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
        defer report_buf.deinit();

        for (self.parse_ast.tokenize_diagnostics.items) |tok_diag| {
            var report = try self.parse_ast.tokenizeDiagnosticToReport(tok_diag, self.gpa, null);
            defer report.deinit();

            try renderReportToMarkdownBuffer(&report_buf, &report);
            try testing.expectEqualStrings("EXPECTED NO ERROR", report_buf.items);
        }

        for (self.parse_ast.parse_diagnostics.items) |diag| {
            var report = try self.parse_ast.parseDiagnosticToReport(&self.module_env.common, diag, self.gpa, self.module_env.module_name);
            defer report.deinit();

            try renderReportToMarkdownBuffer(&report_buf, &report);
            try testing.expectEqualStrings("EXPECTED NO ERROR", report_buf.items);
        }
    }
}

fn assertNoCanProblems(self: *TestEnv) TestEnvError!void {
    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    const diagnostics = try self.module_env.getDiagnostics();
    defer self.gpa.free(diagnostics);

    for (diagnostics) |d| {
        var report = try self.module_env.diagnosticToReport(d, self.gpa, self.module_env.module_name);
        defer report.deinit();

        try renderReportToMarkdownBuffer(&report_buf, &report);

        // Ignore "Missing `main!` Function" error - it's expected in test modules
        if (std.mem.find(u8, report_buf.items, "Missing `main!` Function") != null) {
            continue;
        }

        try testing.expectEqualStrings("EXPECTED NO ERROR", report_buf.items);
    }
}

fn assertNoTypeProblems(self: *TestEnv) TestEnvError!void {
    var report_builder = try self.initReportBuilder();
    defer report_builder.deinit();

    var report_buf = try std.array_list.Managed(u8).initCapacity(self.gpa, 256);
    defer report_buf.deinit();

    for (self.checker.problems.problems.items) |problem| {
        var report = try report_builder.build(problem);
        defer report.deinit();

        try renderReportToMarkdownBuffer(&report_buf, &report);
        try testing.expectEqualStrings("EXPECTED NO ERROR", report_buf.items);
    }

    try testing.expectEqual(0, self.checker.problems.problems.items.len);
}

/// The CIR node holding the type of the method this module defines under
/// `name`, for tests that reach a method by the name its source declares.
pub fn methodTypeNode(self: *const TestEnv, name: []const u8) ?CIR.Node.Idx {
    for (self.module_env.method_defs.entries.items()) |entry| {
        const text = self.module_env.getIdentStoreConst().getText(entry.key.methodIdent());
        if (std.mem.eql(u8, name, text)) return entry.value.type_node_idx;
    }
    return null;
}

/// This module's import of `module_name`, for tests that reach an import by
/// the name its source spells.
pub fn importIndex(self: *const TestEnv, module_name: []const u8) ?CIR.Import.Idx {
    for (self.module_env.imports.imports.items(), 0..) |str_idx, i| {
        if (std.mem.eql(u8, self.module_env.getString(str_idx), module_name)) return @fromBackingInt(@intCast(i));
    }
    return null;
}

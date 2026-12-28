//! CompletionBuilder - centralized completion item building.
//!
//! This module provides a builder pattern for constructing LSP completion items.
//! It handles deduplication, type formatting, and completion item creation for:
//! - Local variables and function definitions
//! - Module names and module members
//! - Type names (for type annotations)
//! - Record fields (for dot access)
//! - Methods (for static dispatch)

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const can = @import("can");
const types = @import("types");
const compile = @import("compile");

const completion_handler = @import("../handlers/completion.zig");
const builtin_completion = @import("builtins.zig");
const scope_map = @import("../scope_map.zig");
const module_lookup = @import("../module_lookup.zig");
const doc_comments = @import("../doc_comments.zig");

const Allocator = std.mem.Allocator;
const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const BuildEnv = compile.BuildEnv;
const DebugFlags = @import("../debug.zig").DebugFlags;
const BuildEnvHandle = @import("../build_env_handle.zig").BuildEnvHandle;

const CompletionItem = completion_handler.CompletionItem;
const CompletionItemKind = completion_handler.CompletionItemKind;

/// Debug-only count of definitions and statements examined while resolving
/// the type and documentation of each completed method.
pub var method_resolution_visits: usize = 0;

fn countMethodResolutionVisit() void {
    if (builtin.mode == .debug) _ = @atomicRmw(usize, &method_resolution_visits, .Add, 1, .monotonic);
}

const MethodOwnerLookup = struct {
    owner: CIR.Statement.Idx,
    type_name: []const u8,
    origin_module: base.ModuleIdentity.Idx,
    builtin_origin: bool,
};

fn patternIdent(pattern: CIR.Pattern) ?base.Ident.Idx {
    return switch (pattern) {
        inline .assign, .var_assign, .as => |p| p.ident,
        .applied_tag,
        .nominal,
        .nominal_external,
        .record_destructure,
        .list,
        .tuple,
        .num_literal,
        .frac_f32_literal,
        .frac_f64_literal,
        .small_dec_literal,
        .dec_literal,
        .num_from_numeral_literal,
        .str_literal,
        .str_interpolation,
        .underscore,
        .runtime_error,
        => null,
        .deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference pattern reached a stage that runs after import resolution", .{}),
    };
}

fn completionKindForExpr(expr: CIR.Expr) u32 {
    const tag = std.meta.activeTag(expr);
    return if (tag == .e_closure or tag == .e_lambda or tag == .e_hosted_lambda)
        @backingInt(CompletionItemKind.function)
    else
        @backingInt(CompletionItemKind.variable);
}

/// Builder for constructing completion item lists.
/// Handles deduplication and provides methods for adding different types of completions.
pub const CompletionBuilder = struct {
    allocator: Allocator,
    /// Allocates the accepted items and every string they hold. Owned by the
    /// request, which frees them together once the response is sent.
    strings: Allocator,
    std_io: ?std.Io = null,
    items: *std.ArrayList(CompletionItem),
    /// Accepted labels, borrowing the copies in `strings`.
    seen_labels: std.StringHashMapUnmanaged(void) = .empty,
    builtin_module_env: ?*ModuleEnv,
    /// Scope bindings owned by the native document build or a single-module embedder.
    scopes: union(enum) {
        document: *BuildEnvHandle,
        module: struct { env: *ModuleEnv, bindings: []const scope_map.Binding },
    },
    debug: DebugFlags = .{},
    log_file: ?std.Io.File = null,

    /// Initialize a new CompletionBuilder with debug logging. `items` and all
    /// strings in it are allocated from `strings`.
    pub fn initWithDebug(
        allocator: Allocator,
        strings: Allocator,
        std_io: std.Io,
        items: *std.ArrayList(CompletionItem),
        builtin_module_env: ?*ModuleEnv,
        module_handle: *BuildEnvHandle,
        debug: DebugFlags,
        log_file: ?std.Io.File,
    ) CompletionBuilder {
        return .{
            .allocator = allocator,
            .strings = strings,
            .std_io = std_io,
            .items = items,
            .builtin_module_env = builtin_module_env,
            .scopes = .{ .document = module_handle },
            .debug = debug,
            .log_file = log_file,
        };
    }

    /// Clean up resources used by the builder.
    pub fn deinit(self: *CompletionBuilder) void {
        self.seen_labels.deinit(self.allocator);
    }

    /// The scope bindings of the document module `module_env`.
    pub fn scopeBindings(self: *CompletionBuilder, module_env: *ModuleEnv) Allocator.Error![]const scope_map.Binding {
        return switch (self.scopes) {
            .document => |handle| handle.scopeBindings(module_env),
            .module => |module| blk: {
                std.debug.assert(module.env == module_env);
                break :blk module.bindings;
            },
        };
    }

    fn logDebug(self: *CompletionBuilder, comptime fmt: []const u8, args: anytype) void {
        if (!self.debug.completion) return;
        const std_io = self.std_io orelse return;
        var log_file = self.log_file orelse return;
        var buffer: [256]u8 = undefined;
        const msg = std.fmt.bufPrint(&buffer, fmt, args) catch return;
        log_file.writeStreamingAll(std_io, msg) catch return;
        log_file.writeStreamingAll(std_io, "\n") catch {};
        log_file.sync(std_io) catch {};
    }

    /// Add a completion item, returning true if it was added (not a duplicate).
    ///
    /// The item's optional strings must be allocated from `strings`; the label
    /// may be borrowed, since an accepted label is copied there.
    pub fn addItem(self: *CompletionBuilder, item: CompletionItem) Allocator.Error!bool {
        const gop = try self.seen_labels.getOrPut(self.allocator, item.label);
        if (gop.found_existing) return false;
        errdefer self.seen_labels.removeByPtr(gop.key_ptr);

        const owned_label = try self.strings.dupe(u8, item.label);
        gop.key_ptr.* = owned_label;

        var stored_item = item;
        stored_item.label = owned_label;
        try self.items.append(self.strings, stored_item);
        return true;
    }

    // Module Name Completions

    /// Add module name completions from all loaded packages/modules in BuildEnv.
    pub fn addModuleNameCompletionsFromEnv(self: *CompletionBuilder, env: *BuildEnv) Allocator.Error!void {
        // Surface builtin modules (Str, List, etc.) even when they are not
        // present in coordinator state. This keeps completions available while
        // preserving real backing data for members/types.
        try self.addBuiltinModuleNameCompletions();

        const coord = env.coordinator orelse return;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |module_state| {
                const name = module_state.name;
                if (name.len == 0) continue;

                _ = try self.addItem(.{
                    .label = name,
                    .kind = @backingInt(CompletionItemKind.module),
                    .detail = null,
                });
            }
        }
    }

    /// Add module name completions from the current module's import statements.
    pub fn addModuleNameCompletions(self: *CompletionBuilder, module_env: *ModuleEnv) Allocator.Error!void {
        // Add imported module names from import statements
        const import_statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (import_statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            if (stmt == .s_import) {
                const import_stmt = stmt.s_import;
                // Use alias if available, otherwise use the module name
                const name_idx = import_stmt.alias_tok orelse import_stmt.module_name_tok;
                const name = module_env.common.idents.getText(name_idx);

                if (name.len > 0) {
                    _ = try self.addItem(.{
                        .label = name,
                        .kind = @backingInt(CompletionItemKind.module),
                        .detail = null,
                    });
                }
            }
        }
    }

    // Module Member Completions

    /// Add completions for members of a specific module (e.g., Str.concat).
    pub fn addModuleMemberCompletions(
        self: *CompletionBuilder,
        env: *BuildEnv,
        module_name: []const u8,
        module_env_opt: ?*ModuleEnv,
    ) Allocator.Error!void {
        // Builtins are backed by a single Builtin module env. Treat builtin type
        // names (Str, List, etc.) as top-level modules for member completions.
        if (builtin_completion.isBuiltinType(module_name)) {
            const builtin_env = env.builtin_modules.builtin_module.env;
            try self.addModuleMemberCompletionsFromModuleEnv(builtin_env, module_name);
            try self.addTagCompletionsForNominalType(builtin_env, module_name, .other_module);
        }

        // Try to find the module in imported modules.
        if (env.findModuleByName(module_name)) |module_state| {
            if (module_state.moduleEnv()) |imported_env| {
                try self.addModuleMemberCompletionsFromModuleEnv(imported_env, module_name);
            }
            return;
        }

        // Fall back to local module env for nominal type associated values.
        // Don't require module_name to match module_env.module_name - this
        // handles Record2.ttt where Record2 is a nominal type in the current module.
        if (module_env_opt) |module_env| {
            try self.addModuleMemberCompletionsFromModuleEnv(module_env, module_name);
        }
    }

    /// Add builtin module name completions (Str, List, Bool, etc.).
    fn addBuiltinModuleNameCompletions(self: *CompletionBuilder) Allocator.Error!void {
        // We use the builtin type list as module names, because builtin modules
        // are surfaced as top-level namespaces for completion.
        for (builtin_completion.BUILTIN_TYPES) |builtin_name| {
            _ = try self.addItem(.{
                .label = builtin_name,
                .kind = @backingInt(CompletionItemKind.module),
                .detail = null,
            });
        }
    }

    /// Add module member completions from a specific ModuleEnv.
    pub fn addModuleMemberCompletionsFromModuleEnv(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        module_name: []const u8,
    ) Allocator.Error!void {
        var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
        defer if (type_writer) |*tw| tw.deinit();

        const exposed = &module_env.common.exposed_items;
        var iter = exposed.iterator();
        while (iter.next()) |exp_entry| {
            const ident_idx: base.Ident.Idx = @bitCast(exp_entry.ident_idx);
            const name = module_env.common.idents.getText(ident_idx);
            if (name.len == 0) continue;

            const without_module = stripModulePrefix(name, module_env.module_name);
            const label = blk: {
                // Module exports can be qualified (Module.member) or unqualified (member).
                // Prefer matching the actual module name to avoid leaking unrelated items,
                // but allow unqualified names when we are completing the module itself.
                const dot_index = std.mem.findScalar(u8, without_module, '.');
                if (dot_index == null) {
                    if (!std.mem.eql(u8, module_env.module_name, module_name)) continue;
                    break :blk without_module;
                }

                if (!std.mem.startsWith(u8, without_module, module_name)) continue;
                if (without_module.len <= module_name.len or without_module[module_name.len] != '.') continue;

                const remainder = without_module[module_name.len + 1 ..];
                break :blk firstSegment(remainder);
            };
            if (label.len == 0) continue;

            // An uppercase member is a type nested in the module. Its kind
            // comes from the declaration the type's own exposed entry targets;
            // entries for anything nested deeper inside it are skipped.
            const kind: u32 = if (std.ascii.isUpper(label[0])) kind: {
                if (@intFromPtr(label.ptr) + label.len != @intFromPtr(name.ptr) + name.len) continue;
                const type_node = exp_entry.target.typeDeclNode() orelse continue;
                const type_stmt: CIR.Statement.Idx = @fromBackingInt(@intCast(type_node));
                const type_decl = module_lookup.getTypeDecl(module_env.store.getSourceStatement(type_stmt)) orelse
                    base.invariant("compiler invariant violated: an exposed type's target is not a type declaration", .{});
                break :kind @backingInt(type_decl.kind.completionKind());
            } else @backingInt(CompletionItemKind.function);

            var detail: ?[]const u8 = null;
            var documentation: ?[]const u8 = null;
            if (type_writer) |*tw| {
                if (module_env.common.getValueNodeIndexById(self.allocator, ident_idx)) |node_idx| {
                    if (module_env.store.isDefNode(node_idx)) {
                        const def_idx: CIR.Def.Idx = @fromBackingInt(@intCast(node_idx));
                        const def = module_env.store.getDef(def_idx);
                        const type_var = ModuleEnv.varFrom(def.pattern);
                        // Type formatting is best-effort; missing type info is acceptable
                        tw.write(type_var, .one_line) catch |err| switch (err) {
                            error.OutOfMemory => return error.OutOfMemory,
                            error.WriteFailed => {},
                        };
                        const type_str = tw.get();
                        if (type_str.len > 0) {
                            detail = try self.strings.dupe(u8, type_str);
                        }
                        tw.reset();

                        documentation = try doc_comments.extractDocForDef(
                            self.strings,
                            module_env.common.source,
                            &module_env.store,
                            def,
                        );
                    }
                }
            }

            const added = try self.addItem(.{
                .label = label,
                .kind = kind,
                .detail = detail,
                .documentation = documentation,
            });
            if (added) {} else {}
        }
    }

    /// Add completions for members under a qualified namespace chain.
    ///
    /// This handles nested nominal/module-like chains that are represented in
    /// CIR as fully qualified identifiers, e.g. `pkg.MyType.Sub.ta` while the
    /// cursor chain is `MyType.Sub.`.
    pub fn addNamespaceMemberCompletions(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        namespace_chain: []const u8,
    ) Allocator.Error!bool {
        var added_any = false;

        // Types declared under the namespace.
        const type_statements = module_env.store.sliceStatements(module_env.all_statements);
        for (type_statements) |stmt_idx| {
            const type_decl = module_lookup.getTypeDecl(module_env.store.getSourceStatement(stmt_idx)) orelse continue;
            const full_name = module_env.getIdentText(module_env.store.getTypeHeader(type_decl.header).name);
            const label = namespaceMemberLabel(full_name, namespace_chain) orelse continue;
            // Only a type declared directly under the namespace; a deeper one
            // is reached through the type it is nested in.
            if (label.len == 0 or @intFromPtr(label.ptr) + label.len != @intFromPtr(full_name.ptr) + full_name.len) continue;

            if (try self.addItem(.{ .label = label, .kind = @backingInt(type_decl.kind.completionKind()), .detail = null })) {
                added_any = true;
            }
        }

        // Top-level defs.
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);
            const ident_idx = module_lookup.extractIdentFromPattern(&module_env.store, def.pattern) orelse continue;
            const full_name = module_env.getIdentText(ident_idx);
            const label = namespaceMemberLabel(full_name, namespace_chain) orelse continue;
            // An uppercase label is a type, added from its declaration above.
            if (label.len == 0 or std.ascii.isUpper(label[0])) continue;

            if (try self.addItem(.{ .label = label, .kind = @backingInt(CompletionItemKind.field), .detail = null })) {
                added_any = true;
            }
        }

        // Statement-bound defs (app-style declarations).
        const statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const parts = getStatementParts(stmt);
            const pattern_idx = parts.pattern orelse continue;
            const ident_idx = module_lookup.extractIdentFromPattern(&module_env.store, pattern_idx) orelse continue;
            const full_name = module_env.getIdentText(ident_idx);
            const label = namespaceMemberLabel(full_name, namespace_chain) orelse continue;
            // An uppercase label is a type, added from its declaration above.
            if (label.len == 0 or std.ascii.isUpper(label[0])) continue;

            if (try self.addItem(.{ .label = label, .kind = @backingInt(CompletionItemKind.field), .detail = null })) {
                added_any = true;
            }
        }

        return added_any;
    }

    // Type Completions

    /// Add type completions for type annotation context.
    pub fn addTypeCompletions(self: *CompletionBuilder, module_env: *ModuleEnv) Allocator.Error!void {
        try self.addTypeNamesFromModuleEnv(module_env);
    }

    /// Add type completions from all modules in BuildEnv.
    pub fn addTypeCompletionsFromEnv(self: *CompletionBuilder, env: *BuildEnv) Allocator.Error!void {
        const coord = env.coordinator orelse return;
        var pkg_it = coord.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*module_state| {
                if (module_state.moduleEnv()) |module_env| {
                    try self.addTypeNamesFromModuleEnv(module_env);
                }
            }
        }
    }

    /// Add type names (aliases, nominals and where aliases) from a ModuleEnv.
    fn addTypeNamesFromModuleEnv(self: *CompletionBuilder, module_env: *ModuleEnv) Allocator.Error!void {
        const statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const type_decl = module_lookup.getTypeDecl(stmt) orelse continue;
            const header = module_env.store.getTypeHeader(type_decl.header);
            const name = module_env.getIdentText(header.name);
            if (name.len == 0) continue;

            const documentation = try doc_comments.extractDocForStatement(
                self.strings,
                module_env.common.source,
                &module_env.store,
                stmt,
                stmt_idx,
            );

            _ = try self.addItem(.{
                .label = name,
                .kind = @backingInt(type_decl.kind.completionKind()),
                .detail = null,
                .documentation = documentation,
            });
        }
    }

    // Local Completions

    /// Add local definition completions (variables, functions in scope at
    /// `scope_offset`).
    pub fn addLocalCompletions(self: *CompletionBuilder, module_env: *ModuleEnv, scope_offset: u32) Allocator.Error!void {
        // Initialize type writer for formatting types
        var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
        defer if (type_writer) |*tw| tw.deinit();

        const bindings = try self.scopeBindings(module_env);

        // Add local variables in scope
        for (bindings) |binding| {
            if (!scope_map.ScopeMap.isVisibleAt(binding, scope_offset)) continue;

            const name = module_env.getIdentText(binding.ident);
            if (name.len == 0) continue;

            const label = lastSegment(name);
            if (label.len == 0) continue;

            // Determine kind - parameters and local variables
            const kind: u32 = @backingInt(CompletionItemKind.variable);

            // Get type information for the binding
            var detail: ?[]const u8 = null;
            if (type_writer) |*tw| {
                const type_var = ModuleEnv.varFrom(binding.pattern_idx);
                // Type formatting is best-effort; missing type info is acceptable
                tw.write(type_var, .one_line) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.WriteFailed => {},
                };
                const type_str = tw.get();
                if (type_str.len > 0) {
                    detail = try self.strings.dupe(u8, type_str);
                }
                tw.reset();
            }

            const documentation = try doc_comments.extractDocForBinding(
                self.strings,
                module_env.common.source,
                &module_env.store,
                binding.owner,
            );

            _ = try self.addItem(.{
                .label = label,
                .kind = kind,
                .detail = detail,
                .documentation = documentation,
            });
        }

        // Add definitions from all_defs (top-level)
        const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
        for (defs_slice) |def_idx| {
            const def = module_env.store.getDef(def_idx);
            const pattern = module_env.store.getSourcePattern(def.pattern);

            const ident_idx = patternIdent(pattern) orelse continue;

            const name = module_env.getIdentText(ident_idx);
            if (name.len == 0) continue;
            if (std.mem.findScalar(u8, name, '.') != null) continue;

            // Determine completion kind based on the expression type
            const expr = module_env.store.getSourceExpr(def.expr);
            const kind = completionKindForExpr(expr);

            // Get type information for the definition
            var detail: ?[]const u8 = null;
            if (type_writer) |*tw| {
                const type_var = ModuleEnv.varFrom(def.pattern);
                // Type formatting is best-effort; missing type info is acceptable
                tw.write(type_var, .one_line) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.WriteFailed => {},
                };
                const type_str = tw.get();
                if (type_str.len > 0) {
                    detail = try self.strings.dupe(u8, type_str);
                }
                tw.reset();
            }

            const documentation = try doc_comments.extractDocForDef(
                self.strings,
                module_env.common.source,
                &module_env.store,
                def,
            );

            _ = try self.addItem(.{
                .label = name,
                .kind = kind,
                .detail = detail,
                .documentation = documentation,
            });
        }

        // Also check statements (apps use statements for definitions)
        const local_statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (local_statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            const stmt_parts = getStatementParts(stmt);

            if (stmt_parts.pattern) |pattern_idx| {
                const pattern = module_env.store.getSourcePattern(pattern_idx);

                const ident_idx = patternIdent(pattern) orelse continue;

                const name = module_env.getIdentText(ident_idx);
                if (name.len == 0) continue;
                if (std.mem.findScalar(u8, name, '.') != null) continue;

                // Determine completion kind
                var kind: u32 = @backingInt(CompletionItemKind.variable);
                if (stmt_parts.expr) |expr_idx| {
                    const expr = module_env.store.getSourceExpr(expr_idx);
                    kind = completionKindForExpr(expr);
                }

                // Get type information
                var detail: ?[]const u8 = null;
                if (type_writer) |*tw| {
                    const type_var = ModuleEnv.varFrom(pattern_idx);
                    // Type formatting is best-effort; missing type info is acceptable
                    tw.write(type_var, .one_line) catch |err| switch (err) {
                        error.OutOfMemory => return error.OutOfMemory,
                        error.WriteFailed => {},
                    };
                    const type_str = tw.get();
                    if (type_str.len > 0) {
                        detail = try self.strings.dupe(u8, type_str);
                    }
                    tw.reset();
                }

                const documentation = try doc_comments.extractDocForStatement(
                    self.strings,
                    module_env.common.source,
                    &module_env.store,
                    stmt,
                    stmt_idx,
                );

                _ = try self.addItem(.{
                    .label = name,
                    .kind = kind,
                    .detail = detail,
                    .documentation = documentation,
                });
            }
        }
    }

    // Record Field Completions

    /// How the access a field is offered for is written so far.
    pub const FieldAccess = enum {
        /// `value.`, which every field can follow
        dot,
        /// `value.?`, which only an optional field can follow
        dot_question,
    };

    /// Extract and add record fields from a type variable.
    pub fn addFieldsFromTypeVar(self: *CompletionBuilder, module_env: *ModuleEnv, type_var: types.Var, access: FieldAccess) Allocator.Error!void {
        const type_store = &module_env.types;

        var resolved = type_store.resolveVar(type_var);
        var content = resolved.desc.content;

        self.logDebug("addFieldsFromTypeVar: type_var={}, content tag={s}", .{ type_var, @tagName(content) });

        var steps: usize = 0;
        while (true) : (steps += 1) {
            if (steps > 8) break;

            if (content.unwrapRecord()) |record| {
                self.logDebug("addFieldsFromTypeVar: found record after resolve", .{});
                try self.addFieldsFromRecord(module_env, record, access);
                return;
            }

            if (std.meta.activeTag(content) == .alias) {
                const backing_var = type_store.getAliasBackingVar(content.alias);
                resolved = type_store.resolveVar(backing_var);
                content = resolved.desc.content;
                continue;
            }
            if (std.meta.activeTag(content) != .structure or std.meta.activeTag(content.structure) != .nominal_type) break;

            // Row/tuple structure is declaration data: unwrap through the
            // declaration's backing template (formals appear as rigid vars).
            const decl_idx = type_store.lookupNominalDecl(content.structure.nominal_type) orelse break;
            const decl = type_store.getNominalDecl(decl_idx);
            if (!decl.isValid()) break;
            resolved = type_store.resolveVar(decl.backing);
            content = resolved.desc.content;
            continue;
        }

        // Try to get record fields, handling aliases that wrap records
        try self.addFieldsFromContent(module_env, content, access, 0);
    }

    /// Extract and add tuple element index completions from a type variable.
    /// For tuple types, adds completions like "0", "1", "2" for each element.
    pub fn addTupleIndexCompletions(self: *CompletionBuilder, module_env: *ModuleEnv, type_var: types.Var) Allocator.Error!void {
        const type_store = &module_env.types;

        var resolved = type_store.resolveVar(type_var);
        var content = resolved.desc.content;

        var steps: usize = 0;
        while (true) : (steps += 1) {
            if (steps > 8) break;

            if (std.meta.activeTag(content) == .structure) {
                const flat_type = content.structure;
                if (std.meta.activeTag(flat_type) == .tuple) {
                    const tuple = flat_type.tuple;
                    const elem_vars = type_store.sliceVars(tuple.elems);

                    var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
                    defer if (type_writer) |*tw| tw.deinit();

                    for (elem_vars, 0..) |elem_var, i| {
                        var detail: ?[]const u8 = null;
                        if (type_writer) |*tw| {
                            // Type formatting is best-effort; missing type info is acceptable
                            tw.write(elem_var, .one_line) catch |err| switch (err) {
                                error.OutOfMemory => return error.OutOfMemory,
                                error.WriteFailed => {},
                            };
                            const type_str = tw.get();
                            if (type_str.len > 0) {
                                detail = try self.strings.dupe(u8, type_str);
                            }
                            tw.reset();
                        }

                        // Use a stack buffer; addItem duplicates accepted labels.
                        var label_buf: [32]u8 = undefined;
                        const label = std.fmt.bufPrint(&label_buf, "{d}", .{i}) catch continue;
                        const added = try self.addItem(.{
                            .label = label,
                            .kind = @backingInt(CompletionItemKind.field),
                            .detail = detail,
                        });
                        if (added) {} else {}
                    }
                    return;
                }
                if (std.meta.activeTag(flat_type) == .nominal_type) {
                    const nominal = flat_type.nominal_type;
                    // Row/tuple structure is declaration data: unwrap
                    // through the declaration's backing template
                    // (formals appear as rigid vars).
                    const decl_idx = type_store.lookupNominalDecl(nominal) orelse break;
                    const decl = type_store.getNominalDecl(decl_idx);
                    if (!decl.isValid()) break;
                    resolved = type_store.resolveVar(decl.backing);
                    content = resolved.desc.content;
                    continue;
                }
                break;
            }
            if (std.meta.activeTag(content) == .alias) {
                const backing_var = type_store.getAliasBackingVar(content.alias);
                resolved = type_store.resolveVar(backing_var);
                content = resolved.desc.content;
                continue;
            }
            break;
        }
    }

    /// Recursively extract fields from type content, unwrapping aliases.
    fn addFieldsFromContent(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        content: types.Content,
        access: FieldAccess,
        depth: usize,
    ) Allocator.Error!void {
        const type_store = &module_env.types;

        self.logDebug("addFieldsFromContent: content tag={s}", .{@tagName(content)});

        if (depth > 16) return;

        // Check if this is directly a record
        if (content.unwrapRecord()) |record| {
            self.logDebug("addFieldsFromContent: found record!", .{});
            try self.addFieldsFromRecord(module_env, record, access);
            return;
        }

        // Check if this is an alias (e.g., a type alias wrapping a record)
        switch (content) {
            .alias => |alias| {
                self.logDebug("addFieldsFromContent: unwrapping alias", .{});
                // Get the backing type of the alias
                const backing_var = type_store.getAliasBackingVar(alias);
                const backing_resolved = type_store.resolveVar(backing_var);
                try self.addFieldsFromContent(module_env, backing_resolved.desc.content, access, depth + 1);
            },
            .structure => |flat_type| {
                self.logDebug("addFieldsFromContent: structure, flat_type tag={s}", .{@tagName(flat_type)});
            },
            .flex, .rigid, .field_presence, .err => {
                self.logDebug("addFieldsFromContent: not a record or alias, tag={s}", .{@tagName(content)});
            },
        }
    }

    /// Add completion items for fields in a record type.
    fn addFieldsFromRecord(self: *CompletionBuilder, module_env: *ModuleEnv, record: types.Record, access: FieldAccess) Allocator.Error!void {
        const type_store = &module_env.types;

        // Get the record fields
        const fields_slice = type_store.getRecordFieldsSlice(record.fields);
        const field_names = fields_slice.items(.name);
        const field_presences = fields_slice.items(.presence);

        self.logDebug("addFieldsFromRecord: record.fields={}, fields_slice.len={}, field_names.len={d}", .{ record.fields, fields_slice.len, field_names.len });

        // Initialize type writer for formatting field types
        var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
        defer if (type_writer) |*tw| tw.deinit();

        // Iterate over record fields
        for (field_names, field_presences) |field_name_idx, field_presence| {
            const field_name = module_env.getIdentText(field_name_idx);
            self.logDebug("addFieldsFromRecord: field '{s}'", .{field_name});
            if (field_name.len == 0) continue;

            const optional = fieldPresenceIsOptional(type_store, field_presence);
            if (access == .dot_question and !optional) continue;

            const field_var = field_presence.typeVar();

            // Get field type for detail
            var detail: ?[]const u8 = null;
            if (type_writer) |*tw| {
                // Type formatting is best-effort; missing type info is acceptable
                tw.write(field_var, .one_line) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.WriteFailed => {},
                };
                const type_str = tw.get();
                if (type_str.len > 0) {
                    detail = try self.strings.dupe(u8, type_str);
                }
                tw.reset();
            }

            const insert_text = if (optional and access == .dot)
                try std.fmt.allocPrint(self.strings, "?{s}", .{field_name})
            else
                null;

            _ = try self.addItem(.{
                .label = field_name,
                .kind = @backingInt(CompletionItemKind.field),
                .detail = detail,
                .insertText = insert_text,
            });
        }
    }

    fn fieldPresenceIsOptional(type_store: *const types.Store, presence: types.RecordField.Presence) bool {
        const presence_var = presence.presenceVar() orelse return false;
        return switch (type_store.resolveVar(presence_var).desc.content) {
            .field_presence => |kind| switch (kind) {
                .optional => true,
                .required, .defaulted => false,
            },
            .flex, .rigid, .alias, .structure, .err => false,
        };
    }

    // Method Completions

    /// Extract methods available for a type variable and add them as completions.
    pub fn addMethodsFromTypeVar(self: *CompletionBuilder, module_env: *ModuleEnv, type_var: types.Var) Allocator.Error!void {
        const type_store = &module_env.types;

        self.logDebug("addMethodsFromTypeVar: type_var={}", .{type_var});
        var resolved = type_store.resolveVar(type_var);
        var content = resolved.desc.content;

        var steps: usize = 0;
        while (true) : (steps += 1) {
            if (steps > 8) {
                self.logDebug("addMethodsFromTypeVar: hit step limit", .{});
                break;
            }

            const method_owner_opt: ?MethodOwnerLookup = if (std.meta.activeTag(content) == .alias)
                if (content.alias.source_decl.toOptional()) |source_decl| .{
                    .owner = @fromBackingInt(@intCast(source_decl)),
                    .type_name = module_env.getIdentText(content.alias.ident.ident_idx),
                    .origin_module = content.alias.origin_module,
                    .builtin_origin = content.alias.source_decl.originIsBuiltin(),
                } else null
            else if (std.meta.activeTag(content) == .structure and std.meta.activeTag(content.structure) == .nominal_type)
                if (content.structure.nominal_type.sourceDeclOptional()) |source_decl| .{
                    .owner = @fromBackingInt(@intCast(source_decl)),
                    .type_name = module_env.getIdentText(content.structure.nominal_type.ident.ident_idx),
                    .origin_module = content.structure.nominal_type.origin_module,
                    .builtin_origin = content.structure.nominal_type.originIsBuiltin(),
                } else null
            else
                null;

            if (method_owner_opt) |method_owner| {
                self.logDebug("addMethodsFromTypeVar: owner={} name={s}", .{ method_owner.owner, method_owner.type_name });

                // The owner is a statement of the module that declares the
                // type: the builtin module for a builtin type, the imported
                // module for an imported one.
                const owner_env = if (method_owner.builtin_origin)
                    self.builtin_module_env
                else
                    module_lookup.moduleEnvForIdentity(self.module_handle.envPtr(), module_env, method_owner.origin_module);
                if (owner_env) |env| try self.addMethodsForOwnerInEnv(env, method_owner);
            }

            switch (content) {
                inline .flex, .rigid => |flex| {
                    self.logDebug("addMethodsFromTypeVar: flex constraints", .{});
                    // Extract method names from flex constraints
                    try self.addMethodsFromConstraints(module_env, flex.constraints);
                    break;
                },
                .alias => |alias| {
                    self.logDebug("addMethodsFromTypeVar: alias unwrap", .{});
                    const backing_var = type_store.getAliasBackingVar(alias);
                    resolved = type_store.resolveVar(backing_var);
                    content = resolved.desc.content;
                    continue;
                },
                .structure, .field_presence, .err => break,
            }
        }
    }

    /// Extract method names from static dispatch constraints and add them as completions.
    fn addMethodsFromConstraints(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        constraints: types.StaticDispatchConstraint.SafeList.Range,
    ) Allocator.Error!void {
        if (constraints.isEmpty()) {
            self.logDebug("addMethodsFromConstraints: empty", .{});
            return;
        }

        const constraints_slice = module_env.types.sliceStaticDispatchConstraints(constraints);
        self.logDebug("addMethodsFromConstraints: count={d}", .{constraints_slice.len});
        var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
        defer if (type_writer) |*tw| tw.deinit();
        for (constraints_slice) |constraint| {
            const method_name = module_env.getIdentText(constraint.fn_name);

            if (method_name.len == 0) continue;

            // Try to get detail from the constraint's function type
            var detail: ?[]const u8 = null;
            if (type_writer) |*tw| {
                // Type formatting is best-effort; missing type info is acceptable
                tw.write(constraint.fn_var, .one_line) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.WriteFailed => {},
                };
                const type_str = tw.get();
                if (type_str.len > 0) {
                    detail = try self.strings.dupe(u8, type_str);
                }
                tw.reset();
            }

            _ = try self.addItem(.{
                .label = method_name,
                .kind = @backingInt(CompletionItemKind.method),
                .detail = detail,
            });
        }
    }

    /// Add the methods of one source declaration owner. Canonicalization
    /// finalizes the method tables sorted by owner, so the owner's methods are
    /// one contiguous run, and the definition table holds each method's
    /// definition at the same position as its qualified name.
    fn addMethodsForOwnerInEnv(self: *CompletionBuilder, module_env: *ModuleEnv, method_owner: MethodOwnerLookup) Allocator.Error!void {
        var type_writer: ?types.TypeWriter = try module_env.initTypeWriter();
        defer if (type_writer) |*tw| tw.deinit();

        const type_name = method_owner.type_name;

        std.debug.assert(module_env.method_idents.sorted and module_env.method_defs.sorted);
        const ident_entries = module_env.method_idents.entries.items();
        const def_entries = module_env.method_defs.entries.items();
        std.debug.assert(ident_entries.len == def_entries.len);

        const owner_bits = @backingInt(method_owner.owner);
        const first = std.sort.lowerBound(ModuleEnv.MethodIdents.Entry, ident_entries, owner_bits, ownerOrder);
        for (ident_entries[first..], def_entries[first..]) |entry, def_entry| {
            if (entry.key.owner != method_owner.owner) break;
            std.debug.assert(entry.key.order(def_entry.key) == .eq);

            const method_name = module_env.getIdentText(entry.key.methodIdent());
            if (method_name.len == 0) continue;

            countMethodResolutionVisit();
            const def = module_env.store.getDef(def_entry.value.def_idx);

            var detail: ?[]const u8 = null;
            if (type_writer) |*tw| {
                // Type formatting is best-effort; missing type info is acceptable
                tw.write(ModuleEnv.varFrom(def.pattern), .one_line) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.WriteFailed => {},
                };
                const type_str = tw.get();
                if (type_str.len > 0) {
                    detail = try self.strings.dupe(u8, type_str);
                }
                tw.reset();
            }

            // If we couldn't get the type signature, at least show which type it's from
            if (detail == null and type_name.len > 0 and module_env.getIdentText(entry.value).len > 0) {
                detail = try std.fmt.allocPrint(self.strings, "method on {s}", .{type_name});
            }

            const documentation = try doc_comments.extractDocForDef(
                self.strings,
                module_env.common.source,
                &module_env.store,
                def,
            );

            _ = try self.addItem(.{
                .label = method_name,
                .kind = @backingInt(CompletionItemKind.method),
                .detail = detail,
                .documentation = documentation,
            });
        }
    }

    fn ownerOrder(owner_bits: u32, entry: ModuleEnv.MethodIdents.Entry) std.math.Order {
        return std.math.order(owner_bits, @backingInt(entry.key.owner));
    }

    // Tag Union Completions

    /// Add tag completions for a nominal type (e.g., `Color.` → `Red`, `Green`, `Blue`).
    /// Entry point for `TypeName.` completion on nominal types.
    /// An opaque type's tags are only offered in the module that declares it.
    pub fn addTagCompletionsForNominalType(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        type_name: []const u8,
        requested_from: enum { declaring_module, other_module },
    ) Allocator.Error!void {
        // Search all_statements for s_nominal_decl matching type_name
        const statements_slice = module_env.store.sliceStatements(module_env.all_statements);
        for (statements_slice) |stmt_idx| {
            const stmt = module_env.store.getSourceStatement(stmt_idx);
            if (std.meta.activeTag(stmt) != .s_nominal_decl) continue;
            const nom_decl = stmt.s_nominal_decl;
            const header = module_env.store.getTypeHeader(nom_decl.header);
            const rel_name = module_env.getIdentText(header.relative_name);

            // A type nested in its module's own type is named through it, as
            // in `Builtin.Bool`.
            if (!std.mem.eql(u8, rel_name, type_name) and
                !std.mem.eql(u8, stripModulePrefix(rel_name, module_env.module_name), type_name)) continue;

            if (nom_decl.is_opaque and requested_from == .other_module) return;

            // Get the backing type annotation
            const anno = module_env.store.getTypeAnno(nom_decl.anno);
            return self.addTagsFromTypeAnno(module_env, anno);
        }
    }

    /// Extracts tags from a type annotation (handles tag_union directly).
    fn addTagsFromTypeAnno(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
        anno: CIR.TypeAnno,
    ) Allocator.Error!void {
        if (std.meta.activeTag(anno) != .tag_union) return;
        const tags_slice = module_env.store.sliceTypeAnnos(anno.tag_union.tags);
        for (tags_slice) |tag_anno_idx| {
            const tag_anno = module_env.store.getTypeAnno(tag_anno_idx);
            if (std.meta.activeTag(tag_anno) != .tag) continue;
            const tag = tag_anno.tag;
            const tag_name = module_env.getIdentText(tag.name);
            if (tag_name.len == 0) continue;

            // Show the tag signature (e.g. "SubVal(Str)") as detail
            const detail = try self.formatTagSignature(module_env, tag_name, tag.args);

            _ = try self.addItem(.{
                .label = tag_name,
                .kind = @backingInt(CompletionItemKind.enum_member),
                .detail = detail,
            });
        }
    }

    /// Format a tag signature like "SubVal(Str)" or "Cons(a, List(a))".
    /// Returns null for tags with no arguments.
    fn formatTagSignature(self: *CompletionBuilder, module_env: *ModuleEnv, tag_name: []const u8, args: CIR.TypeAnno.Span) Allocator.Error!?[]const u8 {
        const args_slice = module_env.store.sliceTypeAnnos(args);
        if (args_slice.len == 0) return null;

        return try self.formatTagSignatureInner(module_env, tag_name, args_slice);
    }

    fn formatTagSignatureInner(self: *CompletionBuilder, module_env: *ModuleEnv, tag_name: []const u8, args_slice: []const CIR.TypeAnno.Idx) Allocator.Error![]const u8 {
        var buf: std.ArrayList(u8) = .empty;
        errdefer buf.deinit(self.strings);
        try buf.appendSlice(self.strings, tag_name);
        try buf.append(self.strings, '(');
        for (args_slice, 0..) |arg_idx, i| {
            if (i > 0) try buf.appendSlice(self.strings, ", ");
            const arg_anno = module_env.store.getTypeAnno(arg_idx);
            try self.writeTypeAnno(&buf, module_env, arg_anno);
        }
        try buf.append(self.strings, ')');
        return try buf.toOwnedSlice(self.strings);
    }

    /// Write a human-readable representation of a TypeAnno to a buffer.
    fn writeTypeAnno(self: *CompletionBuilder, buf: *std.ArrayList(u8), module_env: *ModuleEnv, anno: CIR.TypeAnno) Allocator.Error!void {
        const alloc = self.strings;
        switch (anno) {
            .lookup => |t| {
                const name = module_env.getIdentText(t.name);
                try buf.appendSlice(alloc, stripBuiltinPrefix(name));
            },
            .rigid_var => |t| {
                try buf.appendSlice(alloc, module_env.getIdentText(t.name));
            },
            .rigid_var_lookup => |t| {
                const ref_anno = module_env.store.getTypeAnno(t.ref);
                try self.writeTypeAnno(buf, module_env, ref_anno);
            },
            .apply => |a| {
                const name = module_env.getIdentText(a.name);
                try buf.appendSlice(alloc, stripBuiltinPrefix(name));
                const apply_args = module_env.store.sliceTypeAnnos(a.args);
                if (apply_args.len > 0) {
                    try buf.append(alloc, '(');
                    for (apply_args, 0..) |arg_idx, i| {
                        if (i > 0) try buf.appendSlice(alloc, ", ");
                        const arg_anno = module_env.store.getTypeAnno(arg_idx);
                        try self.writeTypeAnno(buf, module_env, arg_anno);
                    }
                    try buf.append(alloc, ')');
                }
            },
            .tag_union => |tu| {
                try buf.append(alloc, '[');
                const tags = module_env.store.sliceTypeAnnos(tu.tags);
                for (tags, 0..) |tag_idx, i| {
                    if (i > 0) try buf.appendSlice(alloc, ", ");
                    const tag_anno = module_env.store.getTypeAnno(tag_idx);
                    try self.writeTypeAnno(buf, module_env, tag_anno);
                }
                try buf.append(alloc, ']');
            },
            .tag => |t| {
                try buf.appendSlice(alloc, module_env.getIdentText(t.name));
                const tag_args = module_env.store.sliceTypeAnnos(t.args);
                if (tag_args.len > 0) {
                    try buf.append(alloc, '(');
                    for (tag_args, 0..) |arg_idx, i| {
                        if (i > 0) try buf.appendSlice(alloc, ", ");
                        const arg_anno = module_env.store.getTypeAnno(arg_idx);
                        try self.writeTypeAnno(buf, module_env, arg_anno);
                    }
                    try buf.append(alloc, ')');
                }
            },
            .tuple => |t| {
                try buf.append(alloc, '(');
                const elems = module_env.store.sliceTypeAnnos(t.elems);
                for (elems, 0..) |elem_idx, i| {
                    if (i > 0) try buf.appendSlice(alloc, ", ");
                    const elem_anno = module_env.store.getTypeAnno(elem_idx);
                    try self.writeTypeAnno(buf, module_env, elem_anno);
                }
                try buf.append(alloc, ')');
            },
            .record => |r| {
                try buf.append(alloc, '{');
                const fields = module_env.store.sliceAnnoRecordFields(r.fields);
                for (fields, 0..) |field_idx, i| {
                    if (i > 0) try buf.appendSlice(alloc, ", ");
                    const field = module_env.store.getAnnoRecordField(field_idx);
                    try buf.appendSlice(alloc, module_env.getIdentText(field.name));
                    try buf.appendSlice(alloc, ": ");
                    const field_anno = module_env.store.getTypeAnno(field.ty);
                    try self.writeTypeAnno(buf, module_env, field_anno);
                }
                try buf.append(alloc, '}');
            },
            .@"fn" => |f| {
                const fn_args = module_env.store.sliceTypeAnnos(f.args);
                for (fn_args, 0..) |arg_idx, i| {
                    if (i > 0) try buf.appendSlice(alloc, ", ");
                    const arg_anno = module_env.store.getTypeAnno(arg_idx);
                    try self.writeTypeAnno(buf, module_env, arg_anno);
                }
                try buf.appendSlice(alloc, if (f.effectful) " => " else " -> ");
                const ret_anno = module_env.store.getTypeAnno(f.ret);
                try self.writeTypeAnno(buf, module_env, ret_anno);
            },
            .parens => |p| {
                try buf.append(alloc, '(');
                const inner = module_env.store.getTypeAnno(p.anno);
                try self.writeTypeAnno(buf, module_env, inner);
                try buf.append(alloc, ')');
            },
            .underscore => try buf.append(alloc, '_'),
            .malformed => try buf.appendSlice(alloc, "?"),
        }
    }

    /// Add ambient/structural tag completions from the module's type store.
    /// These are tags that appear in expression context without qualification.
    pub fn addAmbientTagCompletions(
        self: *CompletionBuilder,
        module_env: *ModuleEnv,
    ) Allocator.Error!void {
        // Iterate all tags in the type store
        const tag_names = module_env.types.tags.field(.name);
        for (tag_names) |name_idx| {
            const tag_name = module_env.getIdentText(name_idx);
            if (tag_name.len == 0) continue;

            _ = try self.addItem(.{
                .label = tag_name,
                .kind = @backingInt(CompletionItemKind.enum_member),
                .detail = null,
            });
        }
    }
};

// Helper Functions

/// Strip "Builtin." and "Num." prefixes for display (e.g. "Builtin.Str" → "Str", "Num.U64" → "U64").
fn stripBuiltinPrefix(name: []const u8) []const u8 {
    if (std.mem.startsWith(u8, name, "Builtin.")) {
        const without_builtin = name[8..];
        if (std.mem.startsWith(u8, without_builtin, "Num.")) {
            return without_builtin[4..];
        }
        return without_builtin;
    }
    if (std.mem.startsWith(u8, name, "Num.")) {
        return name[4..];
    }
    return name;
}

/// Strip module prefix from a name.
fn stripModulePrefix(name: []const u8, module_name: []const u8) []const u8 {
    var i: usize = 0;
    while (i < name.len) {
        const seg_start = i;
        const dot_idx = std.mem.findScalarPos(u8, name, seg_start, '.') orelse name.len;
        const seg = name[seg_start..dot_idx];

        if (std.mem.eql(u8, seg, module_name)) {
            if (dot_idx < name.len) return name[dot_idx + 1 ..];
            return "";
        }

        if (dot_idx == name.len) break;
        i = dot_idx + 1;
    }

    return name;
}

/// Get the first segment of a dotted name.
fn firstSegment(name: []const u8) []const u8 {
    const dot_idx = std.mem.findScalar(u8, name, '.') orelse name.len;
    return name[0..dot_idx];
}

/// Get the last segment of a dotted name.
fn lastSegment(name: []const u8) []const u8 {
    const dot_idx = std.mem.findScalarLast(u8, name, '.') orelse return name;
    if (dot_idx + 1 >= name.len) return name;
    return name[dot_idx + 1 ..];
}

/// Extract the immediate child label under `namespace_chain` from a full name.
///
/// Examples:
/// - full: `MyType.Sub.ta`, chain: `MyType.Sub` => `ta`
/// - full: `pkg.MyType.Sub.ta`, chain: `MyType.Sub` => `ta`
fn namespaceMemberLabel(full_name: []const u8, namespace_chain: []const u8) ?[]const u8 {
    if (namespace_chain.len == 0) return null;

    // Direct match: `MyType.Sub.<member>`
    if (std.mem.startsWith(u8, full_name, namespace_chain) and
        full_name.len > namespace_chain.len and
        full_name[namespace_chain.len] == '.')
    {
        const remainder = full_name[namespace_chain.len + 1 ..];
        if (remainder.len == 0) return null;
        return firstSegment(remainder);
    }

    // Qualified match: `<module>.MyType.Sub.<member>`
    var i: usize = 0;
    while (i < full_name.len) : (i += 1) {
        if (full_name[i] != '.') continue;
        const start = i + 1;
        if (start >= full_name.len) break;
        if (start + namespace_chain.len >= full_name.len) break;
        if (!std.mem.eql(u8, full_name[start .. start + namespace_chain.len], namespace_chain)) continue;
        if (full_name[start + namespace_chain.len] != '.') continue;

        const remainder_start = start + namespace_chain.len + 1;
        if (remainder_start >= full_name.len) return null;
        return firstSegment(full_name[remainder_start..]);
    }

    return null;
}

/// Parts extracted from a statement for common processing.
const StatementParts = struct {
    pattern: ?CIR.Pattern.Idx,
    expr: ?CIR.Expr.Idx,
    expr2: ?CIR.Expr.Idx,
};

/// Extract common parts from a statement.
fn getStatementParts(stmt: CIR.Statement) StatementParts {
    return switch (stmt) {
        .s_decl => |decl| .{ .pattern = decl.pattern, .expr = decl.expr, .expr2 = null },
        .s_var => |var_stmt| .{ .pattern = var_stmt.pattern_idx, .expr = var_stmt.expr, .expr2 = null },
        .s_var_uninitialized => |var_stmt| .{ .pattern = var_stmt.pattern_idx, .expr = null, .expr2 = null },
        .s_reassign => |reassign| .{ .pattern = null, .expr = reassign.expr, .expr2 = null },
        .s_for => |for_stmt| .{ .pattern = for_stmt.patt, .expr = for_stmt.expr, .expr2 = for_stmt.body },
        .s_while => |while_stmt| .{ .pattern = null, .expr = while_stmt.cond, .expr2 = while_stmt.body },
        .s_infinite_loop => |while_stmt| .{ .pattern = null, .expr = while_stmt.cond, .expr2 = while_stmt.body },
        .s_breakable_loop => |while_stmt| .{ .pattern = null, .expr = while_stmt.cond, .expr2 = while_stmt.body },
        .s_expr => |expr_stmt| .{ .pattern = null, .expr = expr_stmt.expr, .expr2 = null },
        .s_expect => |expect_stmt| .{ .pattern = null, .expr = expect_stmt.body, .expr2 = null },
        .s_dbg => |dbg_stmt| .{ .pattern = null, .expr = dbg_stmt.expr, .expr2 = null },
        .s_return => |return_stmt| .{ .pattern = null, .expr = return_stmt.expr, .expr2 = null },
        .s_crash => .{ .pattern = null, .expr = null, .expr2 = null },
        .s_import, .s_alias_decl, .s_nominal_decl, .s_where_alias_decl, .s_break, .s_type_anno, .s_type_var_alias, .s_runtime_error => .{ .pattern = null, .expr = null, .expr2 = null },
    };
}

// Tests

test "stripModulePrefix" {
    const testing = std.testing;

    try testing.expectEqualStrings("to_str", stripModulePrefix("Basic.to_str", "Basic"));
    try testing.expectEqualStrings("to_str", stripModulePrefix("MyModule.Basic.to_str", "Basic"));
    try testing.expectEqualStrings("Basic.to_str", stripModulePrefix("Basic.to_str", "Other"));
    try testing.expectEqualStrings("", stripModulePrefix("Basic", "Basic"));
    try testing.expectEqualStrings("foo", stripModulePrefix("foo", "Basic"));
}

test "firstSegment" {
    const testing = std.testing;

    try testing.expectEqualStrings("Basic", firstSegment("Basic.to_str"));
    try testing.expectEqualStrings("foo", firstSegment("foo"));
    try testing.expectEqualStrings("A", firstSegment("A.B.C"));
    try testing.expectEqualStrings("", firstSegment(""));
}

test "lastSegment" {
    const testing = std.testing;

    try testing.expectEqualStrings("to_str", lastSegment("Basic.to_str"));
    try testing.expectEqualStrings("foo", lastSegment("foo"));
    try testing.expectEqualStrings("C", lastSegment("A.B.C"));
    try testing.expectEqualStrings("", lastSegment(""));
}

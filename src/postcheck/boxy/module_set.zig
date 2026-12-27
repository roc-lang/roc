//! The checked modules one or more `.boxy` programs lower, with what the
//! programs read about the modules alone. An evaluation that lowers one set
//! of modules once per level of its compile-time roots registers them once,
//! so the setup of each program costs what that program lowers
//! (design.md "Compile-Time Evaluation Strategy").

const std = @import("std");
const collections = @import("collections");
const base = @import("base");
const check = @import("check");
const can = @import("can");
const lir_core = @import("lir_core");

const Common = @import("../common.zig");
const lower = @import("lower.zig");
const types = @import("types.zig");

const Allocator = std.mem.Allocator;
const checked = check.CheckedModule;
const checked_names = check.CheckedNames;
const ExprId = check.CheckedBodies.ExprId;
const LIR = lir_core.LIR;
const LirProgram = lir_core.Program;

const ModuleIndex = types.ModuleIndex;
const invariant = types.invariant;
const BinderKey = lower.BinderKey;
const ExprKey = lower.ExprKey;
const HostedEntry = lower.HostedEntry;
const OmittedDefault = lower.OmittedDefault;
const TemplateKey = lower.TemplateKey;

/// A record construction's omitted field, by its label in its module's names.
const OmittedLabel = struct { module: ModuleIndex, expr: ExprId, label: checked_names.RecordFieldLabelId };

/// A polymorphic constant, by its module's checked key and its root.
const ConstantKey = struct { module: [32]u8, constant: u32 };

/// A compile-time root, by its module in the set.
pub const RootKey = struct { module: ModuleIndex, root: checked.ComptimeRootId };

/// A checked type of one module of the set.
pub const CheckedTypeKey = struct { module: ModuleIndex, ty: checked.CheckedTypeId };

/// See the file comment. One program at a time reads a set: what a program
/// asks for first is indexed then.
pub const ModuleSet = struct {
    allocator: Allocator,
    modules: types.Modules,
    /// The module declaring platform requirements, when one does.
    platform: ?ModuleIndex = null,
    /// The modules solving platform requirements.
    solvers: std.ArrayList(ModuleIndex) = .empty,
    builtin: ?ModuleIndex = null,
    /// The declared type of `Builtin.Hasher`, once asked for.
    hasher: ?CheckedTypeKey = null,
    /// The templates the Builtin module registers as methods of `List`,
    /// collected on first use (`isListMethod`).
    list_methods: ?std.AutoHashMapUnmanaged(TemplateKey, void) = null,
    /// The `constant_instance` roots of each polymorphic constant, in module
    /// then root order, over the first `instance_modules` modules.
    constant_instances: std.AutoHashMapUnmanaged(ConstantKey, std.ArrayList(RootKey)) = .empty,
    instance_modules: usize = 0,
    /// What a lowered program names its modules by, once a program is
    /// lowered (`prepareOutput`).
    output: ?Output = null,
    /// Body metadata is indexed only when a consumer asks about that module.
    /// Imported code called only by symbol needs no local body lookup tables.
    body_indexed: std.ArrayList(bool) = .empty,
    /// The generalized-local scope a lambda or closure expression owns.
    local_scopes: std.AutoHashMapUnmanaged(ExprKey, checked.DispatchScopeId) = .empty,
    /// The lambda and closure expressions local procedures bind.
    local_procs: std.AutoHashMapUnmanaged(ExprKey, void) = .empty,
    /// Each local procedure by the binder that binds it.
    local_proc_bindings: std.AutoHashMapUnmanaged(BinderKey, checked.LocalProcedureBinding) = .empty,
    /// Method declarations are immutable callables, unlike ordinary closures.
    local_method_bindings: std.AutoHashMapUnmanaged(ExprKey, checked.LocalProcedureBinding) = .empty,
    /// The nested procedure site of each lambda and closure expression.
    sites_by_expr: std.AutoHashMapUnmanaged(ExprKey, u32) = .empty,
    /// The first nested procedure site each default expression owns: a
    /// default's sites are scanned together, after every template's.
    default_first_sites: std.AutoHashMapUnmanaged(ExprKey, u32) = .empty,
    /// The default a record construction that omits a field materializes.
    omitted_defaults: std.AutoHashMapUnmanaged(OmittedLabel, OmittedDefault) = .empty,

    const Output = struct {
        /// The source files and lowering modules, which every program of the
        /// set reads.
        tables: *LirProgram.ModuleTables,
        /// The source file of each module, by module index.
        source_files: []const u32,
        lowering_module_ids: []const LIR.LoweringModuleId,
        /// The host binding of each hosted procedure template.
        hosted: std.AutoHashMapUnmanaged(TemplateKey, HostedEntry),

        fn deinit(self: *Output, allocator: Allocator) void {
            self.tables.release();
            allocator.free(self.source_files);
            allocator.free(self.lowering_module_ids);
            self.hosted.deinit(allocator);
        }
    };

    /// A set of no modules. `link_names` names the modules of a module unit's
    /// link.
    pub fn createEmpty(allocator: Allocator, link_names: ?*const types.ModuleNames) Allocator.Error!*ModuleSet {
        const self = try allocator.create(ModuleSet);
        self.* = .{ .allocator = allocator, .modules = .{ .allocator = allocator, .link_names = link_names } };
        return self;
    }

    /// The modules of `modules`, the root first.
    pub fn create(allocator: Allocator, modules: Common.CheckedModules, link_names: ?*const types.ModuleNames) Allocator.Error!*ModuleSet {
        const self = try createEmpty(allocator, link_names);
        errdefer self.destroy();
        _ = try self.addModule(&checked.importedView(modules.root.module));
        for (modules.imports) |*imported| _ = try self.addModule(imported);
        for (modules.root.relation_modules) |*relation| {
            try self.modules.relations.append(allocator, try self.addModule(relation));
        }
        return self;
    }

    pub fn destroy(self: *ModuleSet) void {
        const allocator = self.allocator;
        self.modules.deinit();
        self.solvers.deinit(allocator);
        if (self.list_methods) |*methods| methods.deinit(allocator);
        var instances = self.constant_instances.valueIterator();
        while (instances.next()) |roots| roots.deinit(allocator);
        self.constant_instances.deinit(allocator);
        if (self.output) |*output| output.deinit(allocator);
        self.body_indexed.deinit(allocator);
        self.local_scopes.deinit(allocator);
        self.local_procs.deinit(allocator);
        self.local_proc_bindings.deinit(allocator);
        self.local_method_bindings.deinit(allocator);
        self.sites_by_expr.deinit(allocator);
        self.default_first_sites.deinit(allocator);
        self.omitted_defaults.deinit(allocator);
        allocator.destroy(self);
    }

    /// Register the module of `added` unless the set holds it.
    pub fn addModule(self: *ModuleSet, added: *const checked.ImportedModuleView) Allocator.Error!ModuleIndex {
        const allocator = self.allocator;
        try self.body_indexed.ensureUnusedCapacity(allocator, 1);
        try self.solvers.ensureUnusedCapacity(allocator, 1);
        const index = try self.modules.add(added);
        if (@backingInt(index) < self.body_indexed.items.len) return index;
        self.body_indexed.appendAssumeCapacity(false);
        base.dev_diagnostics.countTestWork(.boxy_registered_modules, 1);
        if (self.platform == null and added.platform_type_inputs.requirements.items().len != 0) self.platform = index;
        if (added.platform_requirement_solutions.solutions.items().len != 0) self.solvers.appendAssumeCapacity(index);
        if (self.builtin == null and added.module_env.module_role == .builtin) self.builtin = index;
        return index;
    }

    /// Read the root module's view again for a program lowered after the
    /// evaluation completed values of `modules`' root.
    pub fn refreshRoot(self: *ModuleSet, modules: Common.CheckedModules) void {
        const root = &self.modules.views.items[0];
        std.debug.assert(root.key.eql(modules.root.module.key.digest()));
        root.view = checked.importedView(modules.root.module);
    }

    fn view(self: *const ModuleSet, index: ModuleIndex) *const types.ModuleView {
        return self.modules.get(index);
    }

    /// Give the set's modules what a lowered program names them by.
    pub fn prepareOutput(self: *ModuleSet, input: lower.Input) Allocator.Error!*const Output {
        if (self.output == null) self.output = try self.buildOutput(input);
        return &self.output.?;
    }

    fn buildOutput(self: *ModuleSet, input: lower.Input) Allocator.Error!Output {
        const allocator = self.allocator;
        const count = self.modules.views.items.len;
        const order = try allocator.alloc(u32, count);
        defer allocator.free(order);
        for (order, 0..) |*slot, index| slot.* = @intCast(index);
        std.mem.sort(u32, order, &self.modules, struct {
            fn lessThan(modules: *const types.Modules, a: u32, b: u32) bool {
                return std.mem.order(u8, &modules.views.items[a].link_name, &modules.views.items[b].link_name) == .lt;
            }
        }.lessThan);
        const source_files = try allocator.alloc(u32, count);
        errdefer allocator.free(source_files);
        const lowering_module_ids = try allocator.alloc(LIR.LoweringModuleId, count);
        errdefer allocator.free(lowering_module_ids);
        const files = try allocator.alloc(base.SourceFileEntry, count);
        defer allocator.free(files);
        const keys = try allocator.alloc(checked.ModuleId, count);
        defer allocator.free(keys);
        const failure_identities = try allocator.alloc([32]u8, count);
        defer allocator.free(failure_identities);
        for (order, files, keys, failure_identities, 0..) |module_position, *file, *key, *failure_identity, position| {
            const module = &self.modules.views.items[module_position];
            file.* = .{
                .name = module.view.module_env.module_name,
                // Persisted unit metadata must be identical across checkouts.
                // In-process programs keep current workspace names for reporting;
                // cached unit locations rebind through module_identity instead.
                .qualified_name = switch (input.unit) {
                    .module => if (input.compile_time) module.view.module_env.qualifiedModuleName() else module.view.module_env.module_name,
                    .program => module.view.module_env.qualifiedModuleName(),
                },
                .module_identity = module.link_name,
            };
            key.* = module.key;
            // A module unit's object outlives the compilation that built it, and
            // its key covers each module's link name but not its checked key.
            failure_identity.* = switch (input.unit) {
                .module => module.link_name,
                .program => module.key.bytes,
            };
            source_files[module_position] = @intCast(position);
            lowering_module_ids[module_position] = @fromBackingInt(@intCast(position));
        }
        const tables = try LirProgram.ModuleTables.buildNamed(allocator, files, keys, failure_identities);
        errdefer tables.release();
        return .{
            .tables = tables,
            .source_files = source_files,
            .lowering_module_ids = lowering_module_ids,
            .hosted = try self.bindHosted(input),
        };
    }

    /// Bind every hosted procedure in scope to its external symbol and dispatch
    /// slot: the platform header's hosted section, in order, when a platform is
    /// in scope; otherwise every declaration in a stable order.
    fn bindHosted(self: *const ModuleSet, input: lower.Input) Allocator.Error!std.AutoHashMapUnmanaged(TemplateKey, HostedEntry) {
        const allocator = self.allocator;
        var hosted: std.AutoHashMapUnmanaged(TemplateKey, HostedEntry) = .empty;
        errdefer hosted.deinit(allocator);
        const unit_bindings = switch (input.unit) {
            .program => null,
            .module => |unit| unit.hosted_bindings,
        };
        if (unit_bindings) |bindings| {
            const root = &self.modules.views.items[0];
            for (root.view.hosted_procs.procs.items()) |proc| {
                try hosted.put(allocator, .{ .module = root.index, .template = proc.template.template }, .{
                    .symbol = root.nameStore().externalSymbolNameText(proc.external_symbol_name),
                    .dispatch_index = null,
                });
            }
            for (bindings) |binding| {
                hosted.getPtr(.{ .module = root.index, .template = binding.template }).?.* = .{
                    .symbol = binding.symbol,
                    .dispatch_index = binding.dispatch_index,
                };
            }
            return hosted;
        }
        const DefKey = struct { module: ModuleIndex, def: u32 };
        var by_def: std.AutoHashMapUnmanaged(DefKey, TemplateKey) = .empty;
        defer by_def.deinit(allocator);
        const Ordered = struct { key: TemplateKey, order: []const u8, def: u32, digest: [32]u8 };
        var ordered: std.ArrayList(Ordered) = .empty;
        defer ordered.deinit(allocator);
        var platform: ?*const types.ModuleView = null;
        for (self.modules.views.items) |*module| {
            if (module.view.module_identity.kind == .platform) platform = module;
            for (module.view.hosted_procs.procs.items()) |proc| {
                const owner = self.modules.byKey(.{ .bytes = proc.template.artifact.bytes });
                const key: TemplateKey = .{ .module = owner.index, .template = proc.template.template };
                try hosted.put(allocator, key, .{
                    .symbol = module.view.canonical_names.externalSymbolNameText(proc.external_symbol_name),
                    .dispatch_index = null,
                });
                try by_def.put(allocator, .{ .module = module.index, .def = @backingInt(proc.def_idx) }, key);
                try ordered.append(allocator, .{ .key = key, .order = proc.orderKey(module.view.hosted_procs), .def = @backingInt(proc.def_idx), .digest = module.key.bytes });
            }
        }
        if (platform) |module| {
            for (module.view.hosted_bindings.bindings.items(), 0..) |binding, index| {
                const target = switch (input.unit) {
                    .program => self.modules.byKey(binding.target_checked_module),
                    // A unit binds the hosted functions of the modules it lowers;
                    // a binding of another module's function is that module's
                    // unit's.
                    .module => self.modules.find(binding.target_checked_module) orelse continue,
                };
                const key = by_def.get(.{ .module = target.index, .def = @backingInt(binding.target_def) }) orelse
                    invariant("a hosted section names a function with no hosted declaration in scope");
                hosted.getPtr(key).?.* = .{
                    .symbol = module.view.canonical_names.externalSymbolNameText(binding.external_symbol_name),
                    .dispatch_index = @intCast(index),
                };
            }
            return hosted;
        }
        std.mem.sort(Ordered, ordered.items, {}, struct {
            fn lessThan(_: void, a: Ordered, b: Ordered) bool {
                return switch (std.mem.order(u8, a.order, b.order)) {
                    .lt => true,
                    .gt => false,
                    .eq => if (a.def != b.def) a.def < b.def else std.mem.order(u8, &a.digest, &b.digest) == .lt,
                };
            }
        }.lessThan);
        for (ordered.items, 0..) |item, index| hosted.getPtr(item.key).?.dispatch_index = @intCast(index);
        return hosted;
    }

    /// The Builtin module, which declares every builtin owner's methods.
    pub fn builtinModule(self: *const ModuleSet) *const types.ModuleView {
        return self.view(self.builtin orelse invariant("a program reaches a builtin owner's method without the Builtin module"));
    }

    /// Whether the Builtin module registers `key` as a method of `List`.
    pub fn isListMethod(self: *ModuleSet, key: TemplateKey) Allocator.Error!bool {
        if (self.list_methods == null) {
            var methods: std.AutoHashMapUnmanaged(TemplateKey, void) = .empty;
            errdefer methods.deinit(self.allocator);
            for (self.builtinModule().view.method_registry.entries.items()) |entry| {
                switch (entry.key.owner) {
                    .builtin => |owner| if (owner != .list) continue,
                    .nominal => continue,
                }
                const method = entry.target orelse continue;
                const ref = switch (method.kind) {
                    .procedure => |procedure| procedure.template,
                    .local_proc, .structural, .callable_binding => continue,
                };
                const owner_view = self.modules.byKey(.{ .bytes = ref.artifact.bytes });
                try methods.put(self.allocator, .{ .module = owner_view.index, .template = ref.template }, {});
            }
            self.list_methods = methods;
        }
        return self.list_methods.?.contains(key);
    }

    /// The nominal its declaring module names `Builtin.Hasher`, as
    /// checking's builtin type table names it.
    pub fn hasherType(self: *ModuleSet) CheckedTypeKey {
        if (self.hasher) |known| return known;
        const qualified = can.CIR.builtinTypeSpec("hasher_type").qualified_name;
        for (self.modules.views.items) |*module| {
            const env = module.view.module_env;
            const ident = env.common.findIdent(qualified) orelse continue;
            for (module.types().nominal_declarations) |declaration| {
                if (declaration.source_statement >= env.store.nodes.len()) continue;
                const node: can.CIR.Node.Idx = @fromBackingInt(@intCast(declaration.source_statement));
                if (env.store.nodes.get(node).tag != .statement_nominal_decl) continue;
                const statement_idx: can.CIR.Statement.Idx = @fromBackingInt(@intCast(declaration.source_statement));
                const header = switch (env.store.statementKind(statement_idx)) {
                    .s_nominal_decl => env.store.statementView(statement_idx).s_nominal_decl.get(.header),
                    .s_decl, .s_var, .s_var_uninitialized, .s_reassign, .s_crash, .s_dbg, .s_expr, .s_expect, .s_for, .s_while, .s_infinite_loop, .s_breakable_loop, .s_break, .s_return, .s_import, .s_alias_decl, .s_where_alias_decl, .s_type_anno, .s_type_var_alias, .s_runtime_error => continue,
                };
                if (!env.store.getTypeHeader(header).name.eql(ident)) continue;
                self.hasher = .{ .module = module.index, .ty = declaration.declaration_root };
                return self.hasher.?;
            }
        }
        invariant("no module of the program declares Builtin.Hasher, which every program imports");
    }

    /// Every module's `constant_instance` roots of the polymorphic constant
    /// `constant` of the module with checked key `module`.
    pub fn constantInstances(self: *ModuleSet, module: [32]u8, constant: u32) Allocator.Error![]const RootKey {
        while (self.instance_modules < self.modules.views.items.len) : (self.instance_modules += 1) {
            const holder = &self.modules.views.items[self.instance_modules];
            for (holder.view.compile_time_roots.roots.items()) |root| {
                const argument = root.literal_argument orelse continue;
                if (argument.site.kind != .constant_instance) continue;
                const entry = try self.constant_instances.getOrPut(self.allocator, .{ .module = argument.site.module.bytes, .constant = argument.site.node });
                if (!entry.found_existing) entry.value_ptr.* = .empty;
                try entry.value_ptr.append(self.allocator, .{ .module = holder.index, .root = root.id });
            }
        }
        const roots = self.constant_instances.getPtr(.{ .module = module, .constant = constant }) orelse return &.{};
        return roots.items;
    }

    /// Index the checked producer's exact scope, capture, local-procedure and
    /// omitted-default records once when their module is demanded. A missing
    /// lookup means the producer has no such record, never an unbuilt index.
    pub fn indexBody(self: *ModuleSet, module_index: ModuleIndex) Allocator.Error!void {
        const module_slot = @backingInt(module_index);
        if (self.body_indexed.items[module_slot]) return;
        const allocator = self.allocator;
        const module = self.view(module_index);
        const bodies = module.bodies();
        try bodies.demandIndex();
        for (module.view.checked_procedure_templates.dispatch_scopes.items(), 0..) |scope, index| {
            const id: checked.DispatchScopeId = @fromBackingInt(@intCast(index));
            try self.local_scopes.put(allocator, .{ .module = module.index, .expr = scope.checked_expr }, id);
            switch (bodies.exprDataKind(scope.checked_expr)) {
                .closure => try self.local_scopes.put(allocator, .{ .module = module.index, .expr = bodies.exprDataOf(scope.checked_expr, .closure).lambda }, id),
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
            }
        }
        for (module.view.nested_proc_sites.sites.items(), 0..) |site, site_index| {
            switch (site.owner) {
                .default_root => |default_expr| {
                    const first = try self.default_first_sites.getOrPut(allocator, .{ .module = module.index, .expr = default_expr });
                    if (!first.found_existing) first.value_ptr.* = @intCast(site_index);
                },
                .template => {},
            }
            const site_expr = site.checked_expr.get() orelse continue;
            try self.sites_by_expr.put(allocator, .{ .module = module.index, .expr = site_expr }, @intCast(site_index));
            // A closure's site is also its lambda's, which names its worker.
            const site_data = module.bodies().exprData(site_expr);
            if (site_data == .closure) try self.sites_by_expr.put(allocator, .{ .module = module.index, .expr = site_data.closure.lambda }, @intCast(site_index));
        }
        for (bodies.recordOmittedDefaults(), 0..) |source_omitted, omission| {
            const omitted = bodies.recordOmittedDefault(source_omitted);
            try self.omitted_defaults.put(allocator, .{ .module = module.index, .expr = omitted.expr, .label = omitted.field_name }, .{ .default = omitted.default, .omission = @intCast(omission) });
        }
        // A method of a type declared in a function body is a local
        // procedure its dispatches call, each at its own instantiation.
        for (module.view.method_registry.entries.items()) |entry| {
            const target = entry.target orelse continue;
            switch (target.kind) {
                .local_proc => |local| {
                    try self.local_procs.put(allocator, .{ .module = module.index, .expr = local.expr }, {});
                    try self.local_proc_bindings.put(allocator, .{ .module = module.index, .binder = local.binder }, .{ .binder = local.binder, .expr = local.expr, .dispatch_scope = local.dispatch_scope });
                    const binding: checked.LocalProcedureBinding = .{ .binder = local.binder, .expr = local.expr, .dispatch_scope = local.dispatch_scope };
                    try self.local_method_bindings.put(allocator, .{ .module = module.index, .expr = local.expr }, binding);
                    switch (bodies.exprDataKind(local.expr)) {
                        .closure => {
                            const closure = bodies.exprDataOf(local.expr, .closure);
                            try self.local_procs.put(allocator, .{ .module = module.index, .expr = closure.lambda }, {});
                            try self.local_method_bindings.put(allocator, .{ .module = module.index, .expr = closure.lambda }, binding);
                        },
                        .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
                    }
                },
                .procedure, .structural, .callable_binding => {},
            }
        }
        // A local procedure's uses all reach it through its binding, so its
        // own scheme's arguments are passed per call.
        var resolved_refs_2 = module.view.resolved_value_refs.iterator();
        while (resolved_refs_2.next()) |record| {
            const local = switch (record.ref) {
                .local_proc => |local| local,
                .local_param, .local_value, .local_mutable_version, .pattern_binder, .selected_hoisted_const, .top_level_const, .imported_const, .top_level_proc, .imported_proc, .hosted_proc, .platform_required_declaration, .platform_required_checked_error, .platform_required_const, .platform_required_proc, .promoted_top_level_proc => continue,
            };
            try self.local_procs.put(allocator, .{ .module = module.index, .expr = local.expr }, {});
            try self.local_proc_bindings.put(allocator, .{ .module = module.index, .binder = local.binder }, local);
            switch (bodies.exprDataKind(local.expr)) {
                .closure => try self.local_procs.put(allocator, .{ .module = module.index, .expr = bodies.exprDataOf(local.expr, .closure).lambda }, {}),
                .numeral, .str_segment, .str, .bytes_literal, .lookup_local, .lookup_external, .lookup_required, .list, .empty_list, .tuple, .match_, .if_, .call, .record, .empty_record, .block, .tag, .nominal, .zero_argument_tag, .lambda, .binop, .unary_minus, .field_access, .dispatch_call, .interpolation, .structural_eq, .structural_hash, .method_eq, .type_dispatch_call, .tuple_access, .runtime_error, .crash, .dbg, .expect_err, .expect, .ellipsis, .anno_only, .break_, .return_, .for_, .hosted_lambda, .run_low_level => {},
            }
        }
        self.body_indexed.items[module_slot] = true;
        base.dev_diagnostics.countTestWork(.boxy_body_index_prepared_modules, 1);
        base.dev_diagnostics.countTestWork(.boxy_body_index_rows, module.view.checked_procedure_templates.dispatch_scopes.items().len +
            module.view.nested_proc_sites.sites.items().len + bodies.recordOmittedDefaults().len +
            module.view.method_registry.entries.items().len + module.view.resolved_value_refs.len());
    }

    /// The generalized-local scope expression `expr` of `module` owns.
    pub fn localScope(self: *ModuleSet, module: ModuleIndex, expr: ExprId) Allocator.Error!?checked.DispatchScopeId {
        try self.indexBody(module);
        return self.local_scopes.get(.{ .module = module, .expr = expr });
    }

    /// The local procedure `binder` of `module` binds.
    pub fn localProcBinding(self: *ModuleSet, module: ModuleIndex, binder: check.CheckedBodies.BinderId) Allocator.Error!?checked.LocalProcedureBinding {
        try self.indexBody(module);
        return self.local_proc_bindings.get(.{ .module = module, .binder = binder });
    }

    /// The method declaration whose callable is expression `expr` of `module`.
    pub fn localMethodBinding(self: *ModuleSet, module: ModuleIndex, expr: ExprId) Allocator.Error!?checked.LocalProcedureBinding {
        try self.indexBody(module);
        return self.local_method_bindings.get(.{ .module = module, .expr = expr });
    }

    /// The nested procedure site of lambda or closure expression `expr` of
    /// `module`.
    pub fn nestedProcSite(self: *ModuleSet, module: ModuleIndex, expr: ExprId) Allocator.Error!?u32 {
        try self.indexBody(module);
        return self.sites_by_expr.get(.{ .module = module, .expr = expr });
    }

    /// The first nested procedure site default expression `expr` of `module`
    /// owns.
    pub fn defaultFirstSite(self: *ModuleSet, module: ModuleIndex, expr: ExprId) Allocator.Error!?u32 {
        try self.indexBody(module);
        return self.default_first_sites.get(.{ .module = module, .expr = expr });
    }

    /// Whether a local procedure binds lambda or closure expression `expr` of
    /// `module`.
    pub fn isLocalProc(self: *ModuleSet, module: ModuleIndex, expr: ExprId) Allocator.Error!bool {
        try self.indexBody(module);
        return self.local_procs.contains(.{ .module = module, .expr = expr });
    }

    /// The default record construction `expr` of `module` gives the field
    /// labelled `label` that it omits.
    pub fn omittedDefault(self: *ModuleSet, module: ModuleIndex, expr: ExprId, label: []const u8) Allocator.Error!?OmittedDefault {
        try self.indexBody(module);
        const id = self.view(module).nameStore().lookupRecordFieldLabel(label) orelse return null;
        return self.omitted_defaults.get(.{ .module = module, .expr = expr, .label = id });
    }
};

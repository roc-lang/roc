//! The compile-time producers each compile-time root's evaluation reads,
//! computed from the checked modules alone (design.md "Dependency-Ordered
//! Compile-Time Evaluation"), for an evaluator that lowers no Solved program
//! before it schedules the roots: the `.boxy` compile-time evaluator.
//!
//! A root's evaluation runs its wrapper template and every checked template
//! the wrapper reaches: through its value references, through the method
//! targets its dispatch plans and its uses' evidence name, nested evidence
//! included, and through the bodies of constants holding function values,
//! which a program restores by lowering them inline, in any module of the
//! program. The compile-time values those templates read, and the literal
//! argument roots their edges demand, name the roots the evaluation depends
//! on. A reference inside a function value the evaluation never calls is
//! still walked, so the graph over-approximates what any one evaluation
//! reads, as the Solved program's graph does.
//!
//! What a template reads is one row of the graph, however many roots reach
//! it, so the graph is as large as the checked code it is computed from.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const check = @import("check");
const lir = @import("lir");

const Allocator = std.mem.Allocator;
const checked = check.CheckedArtifact;
const canonical = check.CanonicalNames;
const static_dispatch = check.StaticDispatchRegistry;

/// One compile-time root an evaluation completes: its owning module's
/// position in the finalization's module list, and its checked identity.
pub const Root = struct {
    module: u32,
    root: checked.ComptimeRootId,
    request: checked.RootRequest,
};

/// What each root's evaluation reads. The first `root_count` rows are the
/// roots'; the rest are shared: what one template reads, or what every
/// instance of a polymorphic constant is. A root's reads are the roots
/// reached from its row through shared rows.
pub const Graph = struct {
    root_count: usize,
    /// Where each row starts in `reads`, then their count.
    starts: []const u32,
    /// Each row's reads, in ascending order.
    reads: []const Read,

    pub fn deinit(self: *Graph, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.reads);
        self.* = undefined;
    }

    /// The reads of row `node`.
    pub fn row(self: *const Graph, node: usize) []const Read {
        return self.reads[self.starts[node]..self.starts[node + 1]];
    }
};

const RootKey = struct { module: [32]u8, root: checked.ComptimeRootId };

/// A polymorphic constant, by its module and root, as the module `module`
/// holds instance roots of it.
const InstanceKey = struct { module: [32]u8, constant_module: [32]u8, constant: checked.ComptimeRootId };

/// A root whose value a row reads, or a shared row whose reads it has too.
/// `through_wrapper` means that the reference to a root also reaches the
/// root's own template: the reader has the reads of the root's row too, as
/// well as its value.
pub const Read = struct {
    node: u32,
    through_wrapper: bool = false,

    fn lessThan(_: void, a: Read, b: Read) bool {
        return a.node < b.node;
    }
};

/// A template of one listed module.
pub const TemplateKey = struct { module: u32, template: canonical.CheckedProcedureTemplateId };

/// The node of a shared row, once met.
const SharedNode = enum(u32) { _ };
const SharedNodeColumn = collections.OptionalIndexColumn(SharedNode);

/// A row several roots or templates read.
const Shared = union(enum) {
    /// What the template's body reads (`Walker.walkTemplate`).
    template: TemplateKey,
    /// What the dispatch targets the template's body passes along read
    /// (`Walker.walkTemplateEvidence`).
    evidence: TemplateKey,
    /// Every instance root one module holds of one polymorphic constant: a
    /// position in `Walker.instances`.
    instances: u32,
};

/// Where a walk of the templates starts: a checked template, or a listed
/// module's top-level procedure binding.
pub const Start = union(enum) {
    template: canonical.ProcedureTemplateRef,
    binding: struct { module: u32, binding: checked.TopLevelProcedureBindingRef },
};

/// Every template `starts` reach over `modules` through the references a
/// root's evaluation follows (`build`), each once, in no particular order.
/// Like a root's dependencies, the set over-approximates what a run of the
/// program calls: a reference inside a function value the program never
/// calls is still followed.
pub fn reachTemplates(allocator: Allocator, modules: []const *const checked.CheckedModuleArtifact, starts: []const Start) Allocator.Error![]TemplateKey {
    var walker = try Walker.init(allocator, modules, &.{});
    defer walker.deinit();
    var out = std.ArrayList(TemplateKey).empty;
    errdefer out.deinit(allocator);
    for (starts) |start| switch (start) {
        .template => |ref| try walker.pushTemplate(ref),
        .binding => |binding| try walker.topLevelBinding(binding.module, binding.binding),
    };
    while (walker.pending.pop()) |next| switch (next) {
        .template => |key| {
            if (walker.nodeOf(next) != null) continue;
            try walker.setNode(next, @fromBackingInt(@as(u32, @intCast(out.items.len))));
            try out.append(allocator, key);
            try walker.walkTemplate(key);
        },
        .evidence, .instances => base.invariant("a walk of the templates starting from templates reached a constant's instance root", .{}),
    };
    return try out.toOwnedSlice(allocator);
}

/// Build the graph of `roots` over `modules`, the artifacts the finalization
/// completes. A value a root reads that no listed root produces was completed
/// earlier (an import finalized before this program, or a root this
/// finalization does not evaluate), so it depends on nothing here.
pub fn build(allocator: Allocator, modules: []const *const checked.CheckedModuleArtifact, roots: []const Root) Allocator.Error!Graph {
    var walker = try Walker.init(allocator, modules, roots);
    defer walker.deinit();
    return try buildGraph(allocator, &walker, roots);
}

fn buildGraph(allocator: Allocator, walker: *Walker, roots: []const Root) Allocator.Error!Graph {
    var starts = std.ArrayList(u32).empty;
    defer starts.deinit(allocator);
    var reads = std.ArrayList(Read).empty;
    defer reads.deinit(allocator);
    // The shared rows, in node order. A row can name rows not yet met,
    // which follow it.
    var shared = std.ArrayList(Shared).empty;
    defer shared.deinit(allocator);
    for (roots) |root| {
        try starts.append(allocator, @intCast(reads.items.len));
        try walker.walkRoot(root);
        try walker.takeRow(roots.len, &shared, &reads);
    }
    var next: usize = 0;
    while (next < shared.items.len) : (next += 1) {
        try starts.append(allocator, @intCast(reads.items.len));
        switch (shared.items[next]) {
            .template => |key| try walker.walkTemplate(key),
            .evidence => |key| try walker.walkTemplateEvidence(key),
            .instances => |position| for (walker.instances.items[position].items) |ordinal| try walker.reads.append(allocator, .{ .node = ordinal }),
        }
        try walker.takeRow(roots.len, &shared, &reads);
    }
    try starts.append(allocator, @intCast(reads.items.len));
    const owned_starts = try starts.toOwnedSlice(allocator);
    errdefer allocator.free(owned_starts);
    return .{ .root_count = roots.len, .starts = owned_starts, .reads = try reads.toOwnedSlice(allocator) };
}

/// Lists what one row of the graph reads: the roots (`reads`), and the
/// shared rows (`pending`).
pub const Walker = struct {
    allocator: Allocator,
    modules: []const checked.ImportedModuleView,
    owns_module_views: bool = false,
    /// The first listed module of each checked identity.
    by_key: std.AutoHashMapUnmanaged([32]u8, u32),
    root_ordinals: std.AutoHashMapUnmanaged(RootKey, u32),
    /// The position in `instances` of the listed instance roots each module
    /// holds of each polymorphic constant.
    instance_positions: std.AutoHashMapUnmanaged(InstanceKey, u32),
    /// Each group of instance roots one module holds of one polymorphic
    /// constant, ascending.
    instances: std.ArrayList(std.ArrayList(u32)),
    /// The node of each row of `instances`.
    instance_nodes: SharedNodeColumn,
    /// Per module, the node of each of its templates' rows.
    template_nodes: []SharedNodeColumn,
    /// The node of each template's evidence row.
    evidence_nodes: std.AutoHashMapUnmanaged(TemplateKey, SharedNode) = .empty,
    /// Per module, the row that last reached each of its evidence nodes.
    visited_nodes: [][]u32,
    /// Per module, the row that last reached each of its generated codec
    /// derivations.
    visited_derivations: [][]u32,
    /// Evidence stamps belong to one row: two templates can share evidence,
    /// and each row must include all its references.
    evidence_visit: u32 = 0,
    pending: std.ArrayList(Shared) = .empty,
    reads: std.ArrayList(Read) = .empty,
    /// The evidence nodes of one module still to walk (`drainNodes`).
    nodes: std.ArrayList(static_dispatch.EvidenceNodeId) = .empty,
    derivations: std.ArrayList(static_dispatch.GeneratedCodecDerivationId) = .empty,

    /// A walker over `modules` for `roots`, owning the views it makes of
    /// them.
    pub fn init(allocator: Allocator, modules: []const *const checked.CheckedModuleArtifact, roots: []const Root) Allocator.Error!Walker {
        const views = try allocator.alloc(checked.ImportedModuleView, modules.len);
        errdefer allocator.free(views);
        for (modules, views) |module, *view| view.* = checked.importedView(module);
        var walker = try initViews(allocator, views, roots);
        walker.owns_module_views = true;
        return walker;
    }

    /// A walker over the caller's module views, which must outlive it, for
    /// `roots`.
    pub fn initViews(allocator: Allocator, modules: []const checked.ImportedModuleView, roots: []const Root) Allocator.Error!Walker {
        var by_key = std.AutoHashMapUnmanaged([32]u8, u32).empty;
        errdefer by_key.deinit(allocator);
        for (modules, 0..) |module, index| {
            const entry = try by_key.getOrPut(allocator, module.key.digest().bytes);
            if (!entry.found_existing) entry.value_ptr.* = @intCast(index);
        }
        var root_ordinals = std.AutoHashMapUnmanaged(RootKey, u32).empty;
        errdefer root_ordinals.deinit(allocator);
        var instance_positions = std.AutoHashMapUnmanaged(InstanceKey, u32).empty;
        errdefer instance_positions.deinit(allocator);
        var instances = std.ArrayList(std.ArrayList(u32)).empty;
        errdefer deinitInstances(allocator, &instances);
        for (roots, 0..) |root, ordinal| {
            const module_key = modules[root.module].key.digest().bytes;
            const entry = try root_ordinals.getOrPut(allocator, .{ .module = module_key, .root = root.root });
            // A root listed again is read as its first listing.
            if (entry.found_existing) continue;
            entry.value_ptr.* = @intCast(ordinal);
            const argument = modules[root.module].compile_time_roots.root(root.root).literal_argument orelse continue;
            if (argument.site.kind != .constant_instance) continue;
            try instances.ensureUnusedCapacity(allocator, 1);
            const position = try instance_positions.getOrPut(allocator, .{ .module = module_key, .constant_module = argument.site.module.bytes, .constant = argument.site.constantRoot() });
            if (!position.found_existing) {
                position.value_ptr.* = @intCast(instances.items.len);
                instances.appendAssumeCapacity(.empty);
            }
            try instances.items[position.value_ptr.*].append(allocator, @intCast(ordinal));
        }
        var instance_nodes = try SharedNodeColumn.initFilled(allocator, instances.items.len);
        errdefer instance_nodes.deinit(allocator);
        const template_nodes = try allocator.alloc(SharedNodeColumn, modules.len);
        var template_columns: usize = 0;
        errdefer freeColumns(allocator, template_nodes, template_columns);
        for (modules, template_nodes) |*module, *nodes| {
            nodes.* = try SharedNodeColumn.initFilled(allocator, module.checked_procedure_templates.templates.items().len);
            template_columns += 1;
        }
        const visited_nodes = try walkStamps(allocator, modules, struct {
            fn count(module: *const checked.ImportedModuleView) usize {
                return module.static_dispatch_plans.evidence_nodes.items().len;
            }
        }.count);
        errdefer freeStamps(allocator, visited_nodes);
        const visited_derivations = try walkStamps(allocator, modules, struct {
            fn count(module: *const checked.ImportedModuleView) usize {
                return module.static_dispatch_plans.generated_codec_derivations.items().len;
            }
        }.count);
        errdefer freeStamps(allocator, visited_derivations);
        return .{ .allocator = allocator, .modules = modules, .by_key = by_key, .root_ordinals = root_ordinals, .instance_positions = instance_positions, .instances = instances, .instance_nodes = instance_nodes, .template_nodes = template_nodes, .visited_nodes = visited_nodes, .visited_derivations = visited_derivations };
    }

    fn deinitInstances(allocator: Allocator, instances: *std.ArrayList(std.ArrayList(u32))) void {
        for (instances.items) |*roots| roots.deinit(allocator);
        instances.deinit(allocator);
    }

    fn freeColumns(allocator: Allocator, columns: []SharedNodeColumn, count: usize) void {
        for (columns[0..count]) |*column| column.deinit(allocator);
        allocator.free(columns);
    }

    /// Per module, a zeroed walk stamp per item `count` counts.
    fn walkStamps(allocator: Allocator, modules: []const checked.ImportedModuleView, count: fn (*const checked.ImportedModuleView) usize) Allocator.Error![][]u32 {
        const out = try allocator.alloc([]u32, modules.len);
        var allocated: usize = 0;
        errdefer {
            for (out[0..allocated]) |items| allocator.free(items);
            allocator.free(out);
        }
        for (modules, out) |*module, *items| {
            items.* = try allocator.alloc(u32, count(module));
            @memset(items.*, 0);
            allocated += 1;
        }
        return out;
    }

    fn freeStamps(allocator: Allocator, out: [][]u32) void {
        for (out) |items| allocator.free(items);
        allocator.free(out);
    }

    /// Frees what the walker owns.
    pub fn deinit(self: *Walker) void {
        if (self.owns_module_views) self.allocator.free(self.modules);
        freeColumns(self.allocator, self.template_nodes, self.template_nodes.len);
        self.instance_nodes.deinit(self.allocator);
        freeStamps(self.allocator, self.visited_nodes);
        freeStamps(self.allocator, self.visited_derivations);
        self.evidence_nodes.deinit(self.allocator);
        self.nodes.deinit(self.allocator);
        self.derivations.deinit(self.allocator);
        self.root_ordinals.deinit(self.allocator);
        self.instance_positions.deinit(self.allocator);
        deinitInstances(self.allocator, &self.instances);
        self.by_key.deinit(self.allocator);
        self.pending.deinit(self.allocator);
        self.reads.deinit(self.allocator);
    }

    /// List what `root`'s wrapper and literal edge read.
    fn walkRoot(self: *Walker, root: Root) Allocator.Error!void {
        const wrapper = root.request.procedure_template orelse
            base.invariant("compile-time finalization invariant violated: a compile-time root has no checked wrapper template", .{});
        try self.pushTemplate(wrapper);
        if (self.modules[root.module].compile_time_roots.root(root.root).literal_argument) |argument| switch (argument.site.kind) {
            .numeral, .quote, .interpolation => try self.walkLiteralEdge(root.module, argument.edge),
            .constant_instance => try self.walkConstantInstance(root.module, argument),
        };
    }

    /// Append the row the last walk listed to `out`, each read once, in
    /// ascending order, and clear it. Shared rows are nodes from
    /// `root_count`; one met for the first time takes the next, and joins
    /// `shared`.
    fn takeRow(self: *Walker, root_count: usize, shared: *std.ArrayList(Shared), out: *std.ArrayList(Read)) Allocator.Error!void {
        for (self.pending.items) |row| {
            const node = self.nodeOf(row) orelse node: {
                const node: SharedNode = @fromBackingInt(@as(u32, @intCast(root_count + shared.items.len)));
                try shared.append(self.allocator, row);
                try self.setNode(row, node);
                break :node node;
            };
            try self.reads.append(self.allocator, .{ .node = @backingInt(node) });
        }
        std.sort.pdq(Read, self.reads.items, {}, Read.lessThan);
        const start = out.items.len;
        for (self.reads.items) |read| {
            if (out.items.len != start and out.items[out.items.len - 1].node == read.node) {
                if (read.through_wrapper) out.items[out.items.len - 1].through_wrapper = true;
            } else try out.append(self.allocator, read);
        }
        self.pending.clearRetainingCapacity();
        self.reads.clearRetainingCapacity();
    }

    /// The node `row` was given when it was first met.
    fn nodeOf(self: *const Walker, row: Shared) ?SharedNode {
        return switch (row) {
            .template => |key| self.templateNodes(key).get(@backingInt(key.template)),
            .evidence => |key| self.evidence_nodes.get(key),
            .instances => |position| self.instance_nodes.get(position),
        };
    }

    fn setNode(self: *Walker, row: Shared, node: SharedNode) Allocator.Error!void {
        switch (row) {
            .template => |key| self.templateNodes(key).set(@backingInt(key.template), node),
            .evidence => |key| try self.evidence_nodes.put(self.allocator, key, node),
            .instances => |position| self.instance_nodes.set(position, node),
        }
    }

    fn templateNodes(self: *const Walker, key: TemplateKey) *SharedNodeColumn {
        if (@backingInt(key.template) >= self.modules[key.module].checked_procedure_templates.templates.items().len) base.invariant("compile-time finalization invariant violated: a compile-time dependency named an unknown procedure template", .{});
        return &self.template_nodes[key.module];
    }

    /// The first listed module with checked identity `key`, if listed.
    pub fn moduleOf(self: *const Walker, key: canonical.CheckedModuleDigest) ?u32 {
        return self.by_key.get(key.bytes);
    }

    /// A dispatch to a method bound to a computed callable reads the root
    /// that evaluates the callable.
    /// A polymorphic binding is read as the instance the dispatch's edge
    /// names (design.md "Polymorphic Constants"); its own root is never
    /// evaluated.
    fn readCallableBinding(self: *Walker, binding: static_dispatch.CallableBindingTarget) Allocator.Error!void {
        const module = self.moduleOf(binding.module) orelse return;
        const root = self.modules[module].callable_eval_templates.templates[@backingInt(binding.template)].root;
        if (self.modules[module].entry_wrappers.lookupByRoot(root)) |wrapper| if (self.modules[module].checked_procedure_templates.isPolymorphicConstantWrapper(wrapper.template.template)) return;
        try self.readRoot(module, root);
    }

    /// A polymorphic constant's instance root `argument` of `module`: its
    /// evaluation runs the constant's entry wrapper at the instance's type,
    /// in the frames its edge enters. When the edge's scheme is the
    /// constant's own and the edge names its arguments (a use or a
    /// dispatch), the wrapper's body reads exactly the other instances the
    /// edge supplies, the ones it forwards (`mk(empty)` for
    /// `wrap = mk(empty)`). Otherwise the frame derives the instances of the
    /// other polymorphic constants the wrapper's scheme requires from its
    /// types (a canonical instance's sealed types, or the frames of the
    /// scheme requiring this instance), and checking made a root in
    /// `module` for each: the root reads every instance `module` holds of
    /// each such constant, which includes that one. Constants require one
    /// another only as their definitions read one another, which checking
    /// keeps acyclic, so these reads close no cycle.
    ///
    /// The scheme a derived instance's edge instantiates only supplies its
    /// frame: none of that scheme's body runs, and none of the values it
    /// reads are read, so the root walks only the dispatch targets its
    /// body passes along (`walkTemplateEvidence`).
    fn walkConstantInstance(self: *Walker, module: u32, argument: checked.LiteralArgumentRoot) Allocator.Error!void {
        const site_module = self.moduleOf(argument.site.module) orelse return;
        const wrapper = self.rootWrapper(site_module, argument.site.constantRoot()) orelse return;
        try self.pending.append(self.allocator, .{ .template = wrapper });
        const callee = self.edgeCallee(module, argument.edge);
        const own_frame = if (callee) |key| key.module == wrapper.module and key.template == wrapper.template else false;
        if (own_frame) switch (argument.edge) {
            .use, .pattern_base, .node => {
                for (self.modules[module].checked_procedure_templates.literalEdgeArgs(argument.edge)) |arg| switch (arg) {
                    .root => |id| try self.readRoot(module, id),
                    .forwarded, .unbound => {},
                };
                return;
            },
            .canonical, .requirement, .literal, .omission => {},
        } else if (callee) |key| try self.pending.append(self.allocator, .{ .evidence = key });
        const module_key = self.modules[module].key.digest().bytes;
        const templates = self.modules[wrapper.module].checked_procedure_templates;
        for (templates.templateLiteralRequirements(&templates.templates.items()[@backingInt(wrapper.template)])) |requirement| {
            if (requirement.site.kind != .constant_instance) continue;
            if (requirement.site.module.eql(argument.site.module) and requirement.site.node == argument.site.node) continue;
            const instances = self.instance_positions.get(.{ .module = module_key, .constant_module = requirement.site.module.bytes, .constant = requirement.site.constantRoot() }) orelse continue;
            try self.pending.append(self.allocator, .{ .instances = instances });
        }
    }

    /// The dispatch targets template `key`'s body supplies to the calls it
    /// makes, and the targets of its dispatch plans, without the values it
    /// reads: what a frame of the template passes to the schemes its edges
    /// enter, as `walkTemplate` walks them.
    fn walkTemplateEvidence(self: *Walker, key: TemplateKey) Allocator.Error!void {
        self.evidence_visit += 1;
        const module = self.modules[key.module];
        const template = module.checked_procedure_templates.get(key.template);
        const refs = template.resolved_value_refs;
        for (module.resolved_value_refs.template_refs.items()[refs.start..][0..refs.len]) |ref_id| {
            const record = module.resolved_value_refs.get(ref_id);
            if (module.static_dispatch_plans.siteEvidence(record.expr)) |evidence| {
                try self.walkEntries(key.module, evidence);
                try self.drainNodes(key.module);
            }
        }
        const plans = module.static_dispatch_plans;
        const plan_span = template.static_dispatch_plans;
        for (plans.template_refs.items()[plan_span.start..][0..plan_span.len]) |plan_id| {
            const plan = plans.plans.items()[@backingInt(plan_id)];
            switch (plan.resolution) {
                .direct_closed, .direct_parametric => |direct| try self.nodes.append(self.allocator, direct.evidence),
                .structural => if (plan.generated_codec_derivation.get()) |id| try self.derivations.append(self.allocator, id),
                .evidence_dependent, .checked_error, .@"unreachable", .direct_pending => {},
            }
            try self.drainNodes(key.module);
        }
    }

    /// The template of a listed module that `ref` names.
    fn templateKey(self: *const Walker, ref: canonical.ProcedureTemplateRef) ?TemplateKey {
        return .{ .module = self.moduleOf(ref.artifact) orelse return null, .template = ref.template };
    }

    /// The entry wrapper of `module`'s compile-time root `root`.
    fn rootWrapper(self: *const Walker, module: u32, root: checked.ComptimeRootId) ?TemplateKey {
        const wrapper = self.modules[module].entry_wrappers.lookupByRoot(root) orelse return null;
        return self.templateKey(wrapper.template);
    }

    /// The template whose scheme literal edge `edge` of `module`
    /// instantiates, when a listed module holds it.
    fn edgeCallee(self: *const Walker, module: u32, edge: checked.LiteralEdge) ?TemplateKey {
        const artifact = self.modules[module];
        return switch (edge) {
            // A construction's omission instantiates a default's scheme,
            // which no template holds.
            .literal, .omission => null,
            .canonical => |template| .{ .module = module, .template = template },
            .requirement => |requirement| .{ .module = module, .template = requirement.template },
            .node => |id| switch (artifact.static_dispatch_plans.evidenceNode(id).target.kind) {
                .procedure => |procedure| self.templateKey(procedure.template),
                .callable_binding => |binding| blk: {
                    const binding_module = self.moduleOf(binding.module) orelse break :blk null;
                    break :blk self.rootWrapper(binding_module, self.modules[binding_module].callable_eval_templates.templates[@backingInt(binding.template)].root);
                },
                .local_proc, .structural => null,
            },
            .use, .pattern_base => blk: {
                const expr = edge.useExpr(artifact.compile_time_roots);
                const ref_id = artifact.resolved_value_refs.lookupIdByExpr(expr) orelse break :blk null;
                break :blk switch (artifact.resolved_value_refs.ref(ref_id)) {
                    .top_level_const, .imported_const => |const_use| self.constWrapper(const_use),
                    .selected_hoisted_const => |selected| self.constWrapper(selected.const_use),
                    .platform_required_const => |required| self.constWrapper(required.const_use),
                    .top_level_proc, .imported_proc, .promoted_top_level_proc => |proc_use| self.procedureCallee(proc_use),
                    .platform_required_proc => |required| self.procedureCallee(required.procedure),
                    .hosted_proc, .local_param, .local_value, .local_mutable_version, .pattern_binder, .local_proc, .platform_required_declaration, .platform_required_checked_error => null,
                };
            },
        };
    }

    /// The entry wrapper of the constant `const_use` reads.
    fn constWrapper(self: *const Walker, const_use: checked.ConstUseTemplate) ?TemplateKey {
        const module = self.moduleOf(const_use.const_ref.artifact) orelse return null;
        const artifact = self.modules[module];
        const root: checked.ComptimeRootId = switch (const_use.const_ref.owner) {
            .top_level_binding => |top_level| artifact.compile_time_roots.lookupIdByPattern(top_level.pattern) orelse return null,
            .hoisted_root => |hoisted| (artifact.hoisted_constants.lookupByRoot(hoisted.root) orelse return null).root,
        };
        return self.rootWrapper(module, root);
    }

    /// The template a use of a procedure binding instantiates: the
    /// procedure, or a computed callable's entry wrapper.
    fn procedureCallee(self: *const Walker, proc_use: checked.ProcedureUseTemplate) ?TemplateKey {
        const module: u32, const binding: checked.TopLevelProcedureBindingRef = switch (proc_use.binding) {
            .top_level => |top_level| .{ self.moduleOf(top_level.artifact) orelse return null, top_level.binding },
            .imported => |imported| blk: {
                const module = self.moduleOf(imported.artifact) orelse return null;
                const entry = self.modules[module].top_level_values.lookupByDef(imported.def) orelse return null;
                break :blk switch (entry.value) {
                    .procedure_binding => |procedure_binding| .{ module, procedure_binding },
                    .const_ref => |const_ref| return self.constWrapper(.{ .const_ref = const_ref, .requested_source_ty_payload = proc_use.source_fn_ty_payload }),
                };
            },
            .platform_required => |required| .{ self.moduleOf(required.artifact) orelse return null, required.procedure_binding },
            .hosted => return null,
        };
        return switch (self.modules[module].top_level_procedure_bindings.get(binding).body) {
            .direct_template => |direct| switch (direct.template) {
                .checked => |template| self.templateKey(template),
                .lifted, .synthetic => null,
            },
            .callable_eval_template => |template_id| self.rootWrapper(module, self.modules[module].callable_eval_templates.templates[@backingInt(template_id)].root),
            .checked_error => null,
        };
    }

    fn pushTemplate(self: *Walker, ref: canonical.ProcedureTemplateRef) Allocator.Error!void {
        const module = self.moduleOf(ref.artifact) orelse return;
        try self.pending.append(self.allocator, .{ .template = .{ .module = module, .template = ref.template } });
    }

    /// List what template `key`'s body reads.
    fn walkTemplate(self: *Walker, key: TemplateKey) Allocator.Error!void {
        self.evidence_visit += 1;
        const module = self.modules[key.module];
        const template = module.checked_procedure_templates.get(key.template);
        const refs = template.resolved_value_refs;
        const end = refs.start + refs.len;
        if (end > module.resolved_value_refs.template_refs.items().len) base.invariant("compile-time finalization invariant violated: a template's value reference span is outside its checked table", .{});
        for (module.resolved_value_refs.template_refs.items()[refs.start..end]) |ref_id| {
            const raw = @backingInt(ref_id);
            if (raw >= module.resolved_value_refs.len()) base.invariant("compile-time finalization invariant violated: a value reference id is outside its checked table", .{});
            const record = module.resolved_value_refs.get(@fromBackingInt(@intCast(raw)));
            try self.walkRef(record.ref);
            if (module.static_dispatch_plans.siteEvidence(record.expr)) |evidence| {
                try self.walkEntries(key.module, evidence);
                try self.drainNodes(key.module);
            }
        }
        const plans = module.static_dispatch_plans;
        const plan_span = template.static_dispatch_plans;
        if (plan_span.start + plan_span.len > plans.template_refs.items().len) base.invariant("compile-time finalization invariant violated: a template's dispatch plan span is outside its checked table", .{});
        for (plans.template_refs.items()[plan_span.start..][0..plan_span.len]) |plan_id| {
            const plan = plans.plans.items()[@backingInt(plan_id)];
            switch (plan.resolution) {
                .direct_closed, .direct_parametric => |direct| try self.nodes.append(self.allocator, direct.evidence),
                .structural => if (plan.generated_codec_derivation.get()) |id| try self.derivations.append(self.allocator, id),
                .evidence_dependent, .checked_error, .@"unreachable", .direct_pending => {},
            }
            try self.drainNodes(key.module);
        }
        // The literal argument roots the template's edges read (design.md
        // "Literal Arguments").
        for (module.checked_procedure_templates.templateLiteralArgumentDemand(&template)) |root| try self.readRoot(key.module, root);
    }

    /// Walk the evidence nodes queued for `module` (`nodes`) and the
    /// generated codec derivations queued for it (`derivations`): each
    /// procedure target is a template the evaluation reaches, and each
    /// node's nested evidence names further targets.
    pub fn drainNodes(self: *Walker, module: u32) Allocator.Error!void {
        const plans = self.modules[module].static_dispatch_plans;
        while (self.nodes.items.len != 0 or self.derivations.items.len != 0) {
            if (self.derivations.pop()) |id| {
                const stamps_of = self.visited_derivations[module];
                if (stamps_of[@backingInt(id)] == self.evidence_visit) continue;
                stamps_of[@backingInt(id)] = self.evidence_visit;
                const derivation = plans.generated_codec_derivations.items()[@backingInt(id)];
                for (derivation.callsSlice(plans)) |call| switch (call.resolution) {
                    .callable => |node| try self.nodes.append(self.allocator, node),
                    .structural => |nested| try self.derivations.append(self.allocator, nested),
                    // The enclosing definition's evidence supplies the target,
                    // and that evidence is reached from its own sites.
                    .pending, .checked_error, .forwarded => {},
                };
                continue;
            }
            const id = self.nodes.pop().?;
            const stamps_of = self.visited_nodes[module];
            if (stamps_of[@backingInt(id)] == self.evidence_visit) continue;
            stamps_of[@backingInt(id)] = self.evidence_visit;
            const node = plans.evidenceNode(id);
            switch (node.target.kind) {
                .procedure => |procedure| try self.pushTemplate(procedure.template),
                .callable_binding => |binding| try self.readCallableBinding(binding),
                .local_proc, .structural => {},
            }
            switch (node.nested) {
                .resolved => try self.walkEntries(module, plans.nestedEvidence(node)),
                .through_alias => try self.walkEntries(module, plans.aliasScopeEvidence(node)),
                .recursive => |repeated| try self.nodes.append(self.allocator, repeated),
                .from_callable => {},
            }
        }
    }

    /// Queue the evidence nodes and derivations `evidence` resolves to.
    fn walkEntries(self: *Walker, module: u32, evidence: []const static_dispatch.CheckedEvidence) Allocator.Error!void {
        const plans = self.modules[module].static_dispatch_plans;
        for (evidence) |entry| {
            try self.walkResolution(entry.resolution);
            const contracts = entry.callable_contracts;
            for (plans.evidence_refs.items()[contracts.start..][0..contracts.len]) |contract| try self.walkResolution(contract.resolution);
        }
    }

    fn walkResolution(self: *Walker, resolution: static_dispatch.CheckedEvidence.Resolution) Allocator.Error!void {
        switch (resolution) {
            .direct => |nested| try self.nodes.append(self.allocator, nested),
            .structural => |structural| if (structural.generated_codec_derivation) |id| try self.derivations.append(self.allocator, id),
            .constraint, .from_callable, .from_scheme, .checked_error, .unreachable_value => {},
        }
    }

    /// Walk the scheme a literal argument root's edge instantiates: the
    /// root's body converts the literal in that scheme's frames.
    fn walkLiteralEdge(self: *Walker, module: u32, edge: checked.LiteralEdge) Allocator.Error!void {
        const artifact = self.modules[module];
        switch (edge) {
            .literal => {},
            .node => |id| switch (artifact.static_dispatch_plans.evidenceNode(id).target.kind) {
                .procedure => |procedure| try self.pushTemplate(procedure.template),
                .callable_binding => |binding| try self.readCallableBinding(binding),
                .local_proc, .structural => {},
            },
            .use, .pattern_base => {
                const expr = edge.useExpr(artifact.compile_time_roots);
                const ref_id = artifact.resolved_value_refs.lookupIdByExpr(expr) orelse return;
                try self.walkRef(artifact.resolved_value_refs.ref(ref_id));
            },
            .requirement => |requirement| try self.pushTemplate(artifact.checked_procedure_templates.templateRef(artifact.key.digest(), requirement.template)),
            .canonical => |template| try self.pushTemplate(artifact.checked_procedure_templates.templateRef(artifact.key.digest(), template)),
            // A construction's omission instantiates the default's scheme:
            // walk the default's own refs, in the module declaring it.
            .omission => |omission| {
                const default = artifact.checked_procedure_templates.omissionDefault(omission);
                const declaring = self.modules[self.moduleOf(default.artifact) orelse return];
                const refs = declaring.checked_procedure_templates.defaultScheme(default.expr_node).value_refs;
                for (declaring.resolved_value_refs.template_refs.items()[refs.start..][0..refs.len]) |ref_id| try self.walkRef(declaring.resolved_value_refs.get(ref_id).ref);
            },
        }
    }

    fn walkRef(self: *Walker, ref: checked.ResolvedValueRef) Allocator.Error!void {
        switch (ref) {
            .top_level_const, .imported_const => |const_use| try self.constUse(const_use),
            .selected_hoisted_const => |selected| try self.constUse(selected.const_use),
            .platform_required_const => |required| try self.constUse(required.const_use),
            .top_level_proc, .imported_proc, .hosted_proc, .promoted_top_level_proc => |proc_use| try self.procedureUse(proc_use),
            .platform_required_proc => |required| try self.procedureUse(required.procedure),
            .local_param,
            .local_value,
            .local_mutable_version,
            .pattern_binder,
            .local_proc,
            .platform_required_declaration,
            .platform_required_checked_error,
            => {},
        }
    }

    fn constUse(self: *Walker, const_use: checked.ConstUseTemplate) Allocator.Error!void {
        const const_ref = const_use.const_ref;
        const module = self.moduleOf(const_ref.artifact) orelse return;
        const artifact = self.modules[module];
        switch (artifact.const_templates.get(const_ref).state) {
            // A declaration with no implementation evaluates nothing.
            .unimplemented => return,
            // A polymorphic constant is read as the instance its use's edge
            // names, a root the reader's template demands (design.md
            // "Polymorphic Constants"); its own root is never evaluated.
            .eval_template => |eval| {
                if (artifact.checked_procedure_templates.isPolymorphicConstantWrapper(eval.entry_template.template)) return;
                // Publication seals a constant's body and its entry wrapper
                // from the same root (`sealConstEvalTemplatesForRoots`).
                // Its row therefore walks exactly the template a reader
                // reaches, including when restoring a value holding a function.
                const root = artifact.checked_const_bodies.get(eval.body).root;
                if (self.producer(module, root)) |ordinal| {
                    try self.reads.append(self.allocator, .{ .node = ordinal, .through_wrapper = true });
                } else try self.pushTemplate(eval.entry_template);
            },
            .stored_const => |stored| try self.readRoot(module, stored.root),
            .reserved => switch (const_ref.owner) {
                .top_level_binding => |top| try self.readRoot(module, artifact.compile_time_roots.lookupIdByPattern(top.pattern) orelse return),
                .hoisted_root => |hoisted| try self.readRoot(module, hoisted.root),
            },
        }
    }

    fn procedureUse(self: *Walker, proc_use: checked.ProcedureUseTemplate) Allocator.Error!void {
        switch (proc_use.binding) {
            .top_level => |top_level| try self.topLevelBinding(self.moduleOf(top_level.artifact) orelse return, top_level.binding),
            .imported => |imported| {
                const module = self.moduleOf(imported.artifact) orelse return;
                const entry = self.modules[module].top_level_values.lookupByDef(imported.def) orelse return;
                switch (entry.value) {
                    .procedure_binding => |procedure_binding| try self.topLevelBinding(module, procedure_binding),
                    .const_ref => |const_ref| try self.constUse(.{ .const_ref = const_ref, .requested_source_ty_payload = proc_use.source_fn_ty_payload }),
                }
            },
            .hosted => {},
            // The app's top-level procedure binding the requirement is
            // bound to, in the app artifact the reference names: what the
            // lowering calls for the requirement.
            .platform_required => |required| try self.topLevelBinding(self.moduleOf(required.artifact) orelse return, required.procedure_binding),
        }
    }

    fn topLevelBinding(self: *Walker, module: u32, binding: checked.TopLevelProcedureBindingRef) Allocator.Error!void {
        const artifact = self.modules[module];
        switch (artifact.top_level_procedure_bindings.get(binding).body) {
            .direct_template => |direct| switch (direct.template) {
                .checked => |template| try self.pushTemplate(template),
                .lifted, .synthetic => base.invariant("compile-time finalization invariant violated: a checked procedure dependency named a post-check template", .{}),
            },
            .callable_eval_template => |template_id| {
                const root = artifact.callable_eval_templates.templates[@backingInt(template_id)].root;
                // A polymorphic binding is read as the instance its use's
                // edge names (design.md "Polymorphic Constants").
                if (artifact.entry_wrappers.lookupByRoot(root)) |wrapper| if (artifact.checked_procedure_templates.isPolymorphicConstantWrapper(wrapper.template.template)) return;
                try self.readRoot(module, root);
            },
            .checked_error => {},
        }
    }

    /// Record a read of the root's value alone (not its initializer).
    fn readRoot(self: *Walker, module: u32, root: checked.ComptimeRootId) Allocator.Error!void {
        if (self.producer(module, root)) |ordinal| try self.reads.append(self.allocator, .{ .node = ordinal });
    }

    fn producer(self: *const Walker, module: u32, root: checked.ComptimeRootId) ?u32 {
        return self.root_ordinals.get(.{ .module = self.modules[module].key.digest().bytes, .root = root });
    }
};

/// Whether a root's value holds a function value anywhere in its type: in
/// a component, a list item, a box payload, a nominal's argument or
/// backing. Such a root has no compile-time value slot, and a `.boxy`
/// program storing it keeps what reading function values takes (design.md
/// "Stored Function Values"). `modules` lists the artifacts `root.module`
/// indexes; `program` is every module of the program the root is evaluated
/// in, which holds each nominal's declaring module. `memo` remembers the
/// answer for each value type across the roots of one program.
pub fn rootHoldsFunction(
    allocator: Allocator,
    memo: *FunctionTypeMemo,
    modules: []const *const checked.CheckedModuleArtifact,
    program: lir.CheckedPipeline.CheckedModuleSet,
    root: Root,
) Allocator.Error!bool {
    const artifact = modules[root.module];
    if (artifact.compile_time_roots.root(root.root).kind == .callable_binding) return true;
    const own_types = artifact.typesView();
    // The root's checked type is its wrapper's function type; its value is
    // the wrapper's result.
    const value_type = switch (own_types.payload(root.request.checked_type)) {
        .function => |function| function.ret,
        .pending, .field_kind, .err, .flex, .rigid, .alias, .record, .tuple, .nominal, .empty_record, .tag_union, .empty_tag_union => base.invariant("compile-time finalization invariant violated: a compile-time root's checked type is not a function type", .{}),
    };
    const key: FunctionTypeMemo.Key = .{ .key = artifact.key.digest().bytes, .ty = value_type };
    const entry = try memo.answers.getOrPut(allocator, key);
    if (!entry.found_existing) {
        errdefer memo.answers.removeByPtr(entry.key_ptr);
        entry.value_ptr.* = try typeHoldsFunction(allocator, program, key.key, &own_types, value_type);
    }
    return entry.value_ptr.*;
}

/// `rootHoldsFunction`'s answers by value type. A module key names one
/// checked type store, which does not change once checked, so an answer
/// holds for every root of a program whose value has that type.
pub const FunctionTypeMemo = struct {
    answers: std.AutoHashMapUnmanaged(Key, bool) = .empty,

    const Key = struct { key: [32]u8, ty: checked.CheckedTypeId };

    pub fn deinit(self: *FunctionTypeMemo, allocator: Allocator) void {
        self.answers.deinit(allocator);
        self.* = undefined;
    }
};

fn typeHoldsFunction(
    allocator: Allocator,
    program: lir.CheckedPipeline.CheckedModuleSet,
    start_key: [32]u8,
    start_types: *const checked.CheckedTypeStoreView,
    start: checked.CheckedTypeId,
) Allocator.Error!bool {
    const Pending = struct { key: [32]u8, types: checked.CheckedTypeStoreView, ty: checked.CheckedTypeId };
    const Seen = struct { key: [32]u8, ty: checked.CheckedTypeId };
    var seen = std.AutoHashMapUnmanaged(Seen, void).empty;
    defer seen.deinit(allocator);
    var pending = std.ArrayList(Pending).empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, .{ .key = start_key, .types = start_types.*, .ty = start });
    while (pending.pop()) |item| {
        const seen_entry = try seen.getOrPut(allocator, .{ .key = item.key, .ty = item.ty });
        if (seen_entry.found_existing) continue;
        switch (item.types.payload(item.ty)) {
            .function => return true,
            .pending, .field_kind, .err, .flex, .rigid, .empty_record, .empty_tag_union => {},
            .alias => |alias| {
                try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = alias.backing });
                for (alias.args) |arg| try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = arg });
            },
            .record => |record| {
                for (0..record.fields.len()) |field_index| {
                    const field = record.fields.get(field_index);
                    try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = field.ty });
                }
                try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = record.ext });
            },
            .tuple => |items| for (items) |elem| try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = elem }),
            .tag_union => |tag_union| {
                for (0..tag_union.tags.len()) |tag_index| {
                    const tag = tag_union.tags.get(tag_index);
                    for (tag.args) |arg| try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = arg });
                }
                try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = tag_union.ext });
            },
            .nominal => |nominal| {
                for (nominal.args) |arg| try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = arg });
                // The declaration's backing, in the declaring module's own
                // store: its formals are walked as the arguments above.
                switch (nominal.representation) {
                    .builtin => |builtin_nominal| switch (checked.builtinRuntimeEncoding(builtin_nominal)) {
                        // A tag-union parse spec is encoded as a function.
                        .parse_tag_union_spec => return true,
                        .primitive, .bool_tag_union, .try_nominal, .list, .box, .fields, .field => {},
                        .declared_backing => {
                            const declaration = item.types.builtinNominalDeclaration(builtin_nominal) orelse
                                base.invariant("compile-time finalization invariant violated: a module has no declaration for a builtin with a declared backing", .{});
                            try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = declaration.backing });
                        },
                    },
                    .local_declaration => |declaration_id| try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = item.types.nominalDeclarationById(declaration_id).backing }),
                    .imported_declaration => |imported| {
                        const declaring = program.moduleByKey(imported.artifact) orelse
                            base.invariant("compile-time finalization invariant violated: a nominal type's declaring module is not in the program", .{});
                        try pending.append(allocator, .{ .key = imported.artifact.bytes, .types = declaring.checked_types, .ty = declaring.checked_types.nominalDeclarationById(imported.declaration).backing });
                    },
                    // A nominal published as a box payload capability is
                    // declared in its module like any other: its value is
                    // its backing's.
                    .local_box_payload_capability => {
                        const declaration = item.types.nominalDeclarationForPayload(nominal) orelse
                            base.invariant("compile-time finalization invariant violated: a box payload capability names a nominal its module does not declare", .{});
                        try pending.append(allocator, .{ .key = item.key, .types = item.types, .ty = declaration.backing });
                    },
                    // The capability names its nominal in the declaring
                    // module's own names.
                    .imported_box_payload_capability => |imported| {
                        const declaring = program.moduleByKey(imported.artifact) orelse
                            base.invariant("compile-time finalization invariant violated: a nominal type's declaring module is not in the program", .{});
                        const declaration = declaring.checked_types.nominalDeclaration(declaring.interface_capabilities.boxPayloadCapability(imported.capability).nominal) orelse
                            base.invariant("compile-time finalization invariant violated: a box payload capability names a nominal its module does not declare", .{});
                        try pending.append(allocator, .{ .key = imported.artifact.bytes, .types = declaring.checked_types, .ty = declaration.backing });
                    },
                    .opaque_without_backing => {},
                }
            },
        }
    }
    return false;
}

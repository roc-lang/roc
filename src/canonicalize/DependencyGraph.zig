//! Dependency Graph and SCC computation for top-level definitions
//!
//! This module provides dependency analysis for top-level definitions to enable
//! proper evaluation ordering. It computes Strongly Connected Components (SCCs)
//! using Tarjan's algorithm and provides a topologically sorted evaluation order.
//!
//! NOTE: This handles ALL top-level definitions including:
//! - Regular top-level definitions (e.g., `foo = 42`)
//! - Associated items (e.g., `TypeName.item_name = 5` from `TypeName := T.{ item_name = 5 }`)
//!
//! Associated items are definitions nested under nominal type declarations and have
//! qualified names. They are stored in `all_defs` alongside regular top-level defs.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const types = @import("types");
const CIR = @import("CIR.zig");
const ModuleEnv = @import("ModuleEnv.zig");
const default_omissions = @import("default_omissions.zig");
const Var = types.Var;

/// Represents a directed graph of dependencies between top-level definitions.
/// Edges point from dependent to dependency (A -> B means A depends on B).
pub const DependencyGraph = struct {
    /// All defs in the graph
    nodes: []const CIR.Def.Idx,
    /// Each def's first position in `nodes`.
    positions: collections.DenseMap(CIR.Def.Idx, u32),
    /// Edges in the order they were added, until `finish` groups them.
    added: std.ArrayList(AddedEdge),
    /// After `finish`, the dependencies of `nodes[i]` are
    /// `dependencies[dependency_starts[i]..dependency_starts[i + 1]]`, in the
    /// order they were added.
    dependency_starts: []u32,
    dependencies: []CIR.Def.Idx,

    allocator: std.mem.Allocator,

    const AddedEdge = struct {
        from_position: u32,
        to: CIR.Def.Idx,
    };

    pub fn init(allocator: std.mem.Allocator, defs: []const CIR.Def.Idx) std.mem.Allocator.Error!DependencyGraph {
        var positions = collections.DenseMap(CIR.Def.Idx, u32).init(allocator);
        errdefer positions.deinit();
        for (defs, 0..) |def_idx, position| {
            const gop = try positions.getOrPut(def_idx);
            if (!gop.found_existing) gop.value_ptr.* = std.math.cast(u32, position) orelse return error.OutOfMemory;
        }
        return DependencyGraph{
            .nodes = defs,
            .positions = positions,
            .added = .empty,
            .dependency_starts = &.{},
            .dependencies = &.{},
            .allocator = allocator,
        };
    }

    pub fn deinit(self: *DependencyGraph) void {
        self.positions.deinit();
        self.added.deinit(self.allocator);
        self.allocator.free(self.dependency_starts);
        self.allocator.free(self.dependencies);
    }

    /// Add an edge: from_def depends on to_def
    pub fn addEdge(self: *DependencyGraph, from_def: CIR.Def.Idx, to_def: CIR.Def.Idx) std.mem.Allocator.Error!void {
        const from_position = self.positions.get(from_def) orelse
            base.invariant("dependency graph edge from a def outside the graph", .{});
        try self.added.append(self.allocator, .{ .from_position = from_position, .to = to_def });
    }

    /// Group the added edges by dependent. Dependencies are read only after this.
    pub fn finish(self: *DependencyGraph) std.mem.Allocator.Error!void {
        const starts = try self.allocator.alloc(u32, self.nodes.len + 1);
        errdefer self.allocator.free(starts);
        const dependencies = try self.allocator.alloc(CIR.Def.Idx, self.added.items.len);
        errdefer self.allocator.free(dependencies);
        if (std.math.cast(u32, self.added.items.len) == null) return error.OutOfMemory;

        @memset(starts, 0);
        for (self.added.items) |edge| starts[edge.from_position + 1] += 1;
        for (1..starts.len) |position| starts[position] += starts[position - 1];
        for (self.added.items) |edge| {
            dependencies[starts[edge.from_position]] = edge.to;
            starts[edge.from_position] += 1;
        }
        // Each start advanced to the next node's; shift them back.
        var position = self.nodes.len;
        while (position > 0) : (position -= 1) starts[position] = starts[position - 1];
        starts[0] = 0;

        self.allocator.free(self.dependency_starts);
        self.allocator.free(self.dependencies);
        self.dependency_starts = starts;
        self.dependencies = dependencies;
        self.added.clearAndFree(self.allocator);
    }

    /// Get dependencies of a def
    pub fn getDependencies(self: *const DependencyGraph, def: CIR.Def.Idx) []const CIR.Def.Idx {
        std.debug.assert(self.added.items.len == 0);
        const position = self.positions.get(def) orelse return &.{};
        if (self.dependency_starts.len == 0) return &.{};
        return self.dependencies[self.dependency_starts[position]..self.dependency_starts[position + 1]];
    }
};

/// A Strongly Connected Component (SCC) in the dependency graph.
/// Contains one or more definitions that may be mutually recursive.
pub const SCC = struct {
    /// Definitions in this SCC
    defs: []CIR.Def.Idx,

    /// True if this SCC contains recursion (size > 1 or has self-loop)
    is_recursive: bool,

    pub const Idx = enum(u32) { _ };
};

/// One exact edge from the dependency analysis that produced an evaluation
/// order. Edges point from dependent to dependency.
pub const Dependency = struct {
    dependent: CIR.Def.Idx,
    dependency: CIR.Def.Idx,

    pub const SafeList = collections.SafeList(@This());
};

/// One dispatch whose method target checking selected, available to
/// strict-demand analysis. `fn_var` is the exact raw callable variable for
/// this dispatch edge; scheme-use pairs map generalized source constraints to
/// these selected instantiations at their forcing call sites.
pub const ResolvedDispatchTarget = struct {
    fn_var: Var,
    /// The dispatch this one was derived for (a component of a derived
    /// method, comparison, or hash), whose demand includes this one's.
    parent_fn_var: collections.OptionalId(Var),
    /// The expression that introduced the dispatch. A derived comparison or
    /// hash selects no method of its own, so its component dispatches are
    /// found through the expression they serve.
    intro_expr: collections.OptionalId(CIR.Expr.Idx),
    target: Target,

    pub const Target = union(enum) {
        /// A method defined in this module.
        local: CIR.Def.Idx,
        /// A method defined in another module. Imports are acyclic, so its
        /// body cannot demand this module's values; `invokes` is its module's
        /// record of whether calling it can invoke a function value it does
        /// not name.
        foreign: struct { invokes: bool },
    };
};

comptime {
    std.debug.assert(@sizeOf(ResolvedDispatchTarget) == 20);
}

/// A lookup naming a definition of another module.
pub const ForeignCallee = union(enum) {
    external: @FieldType(CIR.Expr, "e_lookup_external"),
    associated: @FieldType(CIR.Expr, "e_lookup_associated_resolved"),
};

/// What checking knows about functions defined in other modules.
pub const ForeignCallees = struct {
    context: *const anyopaque,
    /// Whether calling the foreign function `callee` names can invoke a
    /// function value it does not name. A lookup that names a value rather
    /// than a function is a call of whatever function that value holds.
    invokes: *const fn (context: *const anyopaque, callee: ForeignCallee) std.mem.Allocator.Error!bool,
};

/// The checked strict-demand relation, and the module's functions whose
/// calls can invoke a function value they do not name (design.md "Function
/// Values In Strict Demand"), in ascending order.
pub const CheckedDemand = struct {
    graph: DependencyGraph,
    invoking_defs: std.ArrayList(CIR.Def.Idx),

    pub fn deinit(self: *CheckedDemand, allocator: std.mem.Allocator) void {
        self.graph.deinit();
        self.invoking_defs.deinit(allocator);
    }
};

/// The computed evaluation order for all definitions in a module.
/// SCCs are arranged in topological order (dependencies come before dependents).
pub const EvaluationOrder = struct {
    /// SCCs in topologically sorted order
    /// (dependencies come before dependents)
    sccs: []SCC,

    allocator: std.mem.Allocator,

    pub fn deinit(self: *EvaluationOrder) void {
        for (self.sccs) |scc| {
            self.allocator.free(scc.defs);
        }
        self.allocator.free(self.sccs);
    }
};

/// The order in which type checking processes a module's top-level defs,
/// together with each group's direct name dependencies. Groups are indexed by
/// their position in `sccs`; every dependency index is smaller than the index
/// of the group that depends on it.
pub const CheckOrder = struct {
    /// Binding groups in deterministic topological order
    /// (dependencies come before dependents).
    sccs: []SCC,

    /// Offsets into `group_dependencies`: the direct name dependencies of
    /// group `g` are `group_dependencies[group_dependency_starts[g]..group_dependency_starts[g + 1]]`.
    group_dependency_starts: []u32,

    /// Every group's direct name dependencies (other groups only, each listed
    /// once), in ascending group order within each group's range.
    group_dependencies: []u32,

    allocator: std.mem.Allocator,

    /// The groups that `group_index` names directly, in ascending order.
    pub fn dependenciesOf(self: *const CheckOrder, group_index: u32) []const u32 {
        return self.group_dependencies[self.group_dependency_starts[group_index]..self.group_dependency_starts[group_index + 1]];
    }

    pub fn deinit(self: *CheckOrder) void {
        for (self.sccs) |scc| {
            self.allocator.free(scc.defs);
        }
        self.allocator.free(self.sccs);
        self.allocator.free(self.group_dependency_starts);
        self.allocator.free(self.group_dependencies);
    }
};

/// Collect the graph's exact edges in deterministic order for downstream
/// consumers that need the strict top-level demand relation.
pub fn collectDependencies(
    graph: *const DependencyGraph,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!Dependency.SafeList {
    var dependencies = try Dependency.SafeList.initCapacity(allocator, graph.nodes.len);
    errdefer dependencies.deinit(allocator);

    for (graph.nodes) |dependent| {
        for (graph.getDependencies(dependent)) |dependency| {
            _ = try dependencies.append(allocator, .{
                .dependent = dependent,
                .dependency = dependency,
            });
        }
    }

    const DependencySort = struct {
        fn lessThan(_: void, a: Dependency, b: Dependency) bool {
            const a_dependent = @backingInt(a.dependent);
            const b_dependent = @backingInt(b.dependent);
            if (a_dependent != b_dependent) return a_dependent < b_dependent;
            return @backingInt(a.dependency) < @backingInt(b.dependency);
        }
    };
    std.mem.sort(Dependency, dependencies.items(), {}, DependencySort.lessThan);

    var unique_len: usize = 0;
    for (dependencies.items()) |dependency| {
        if (unique_len != 0) {
            const previous = dependencies.items()[unique_len - 1];
            if (previous.dependent == dependency.dependent and previous.dependency == dependency.dependency) continue;
        }
        dependencies.items()[unique_len] = dependency;
        unique_len += 1;
    }
    dependencies.shrinkRetainingCapacity(unique_len);

    return dependencies;
}

/// Whether a sorted exact dependency set contains one edge.
pub fn hasDependency(
    dependencies: []const Dependency,
    dependent: CIR.Def.Idx,
    dependency: CIR.Def.Idx,
) bool {
    const dependent_raw = @backingInt(dependent);
    const dependency_raw = @backingInt(dependency);
    var low: usize = 0;
    var high: usize = dependencies.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        const candidate = dependencies[mid];
        const candidate_dependent = @backingInt(candidate.dependent);
        const candidate_dependency = @backingInt(candidate.dependency);
        if (candidate_dependent < dependent_raw or
            (candidate_dependent == dependent_raw and candidate_dependency < dependency_raw))
        {
            low = mid + 1;
        } else {
            high = mid;
        }
    }
    if (low == dependencies.len) return false;
    const candidate = dependencies[low];
    return candidate.dependent == dependent and candidate.dependency == dependency;
}

const DemandSummary = struct {
    deps: std.AutoHashMapUnmanaged(CIR.Def.Idx, void) = .{},
    /// Lambdas whose summarized graph deps this demand also has. A callee's
    /// deps are reached through its summary rather than copied into every
    /// caller's, so a call chain's summaries stay the size of each body's
    /// direct demands; `DemandAnalyzer.expandDeps` collects the transitive set
    /// once per def that needs its edges.
    deps_from: std.AutoHashMapUnmanaged(CIR.Expr.Idx, void) = .{},
    called_patterns: std.AutoHashMapUnmanaged(CIR.Pattern.Idx, void) = .{},
    /// Dispatch callable vars whose target remains polymorphic in this
    /// summary: literal conversions and method dispatches alike.
    dispatch_requirements: std.AutoHashMapUnmanaged(Var, void) = .{},
    /// Lambdas this demand references as values, each with its own stored
    /// summary. They join the demand when it can invoke a function value it
    /// does not name (`invokes`).
    fn_values: std.AutoHashMapUnmanaged(CIR.Expr.Idx, void) = .{},
    /// Whether this demand calls a function value it does not name: a call
    /// of a computed value, of a value-holding definition, or of an imported
    /// function that can itself do so.
    invokes: bool = false,

    fn deinit(self: *DemandSummary, allocator: std.mem.Allocator) void {
        self.deps.deinit(allocator);
        self.deps_from.deinit(allocator);
        self.called_patterns.deinit(allocator);
        self.dispatch_requirements.deinit(allocator);
        self.fn_values.deinit(allocator);
    }

    fn addDep(self: *DemandSummary, allocator: std.mem.Allocator, def_idx: CIR.Def.Idx) std.mem.Allocator.Error!bool {
        const gop = try self.deps.getOrPut(allocator, def_idx);
        if (gop.found_existing) return false;
        gop.value_ptr.* = {};
        return true;
    }

    fn addCalledPattern(self: *DemandSummary, allocator: std.mem.Allocator, pattern_idx: CIR.Pattern.Idx) std.mem.Allocator.Error!bool {
        const gop = try self.called_patterns.getOrPut(allocator, pattern_idx);
        if (gop.found_existing) return false;
        gop.value_ptr.* = {};
        return true;
    }

    fn addDispatchRequirement(self: *DemandSummary, allocator: std.mem.Allocator, fn_var: Var) std.mem.Allocator.Error!bool {
        const gop = try self.dispatch_requirements.getOrPut(allocator, fn_var);
        if (gop.found_existing) return false;
        gop.value_ptr.* = {};
        return true;
    }

    fn addFnValue(self: *DemandSummary, allocator: std.mem.Allocator, lambda_idx: CIR.Expr.Idx) std.mem.Allocator.Error!bool {
        const gop = try self.fn_values.getOrPut(allocator, lambda_idx);
        return !gop.found_existing;
    }

    fn mergeFrom(self: *DemandSummary, allocator: std.mem.Allocator, other: *const DemandSummary) std.mem.Allocator.Error!bool {
        var changed = false;

        var dep_iter = other.deps.keyIterator();
        while (dep_iter.next()) |def_idx| {
            if (try self.addDep(allocator, def_idx.*)) changed = true;
        }

        var from_iter = other.deps_from.keyIterator();
        while (from_iter.next()) |lambda_idx| {
            const gop = try self.deps_from.getOrPut(allocator, lambda_idx.*);
            if (!gop.found_existing) changed = true;
        }

        var called_iter = other.called_patterns.keyIterator();
        while (called_iter.next()) |pattern_idx| {
            if (try self.addCalledPattern(allocator, pattern_idx.*)) changed = true;
        }

        var requirement_iter = other.dispatch_requirements.keyIterator();
        while (requirement_iter.next()) |fn_var| {
            if (try self.addDispatchRequirement(allocator, fn_var.*)) changed = true;
        }

        var value_iter = other.fn_values.keyIterator();
        while (value_iter.next()) |lambda_idx| {
            if (try self.addFnValue(allocator, lambda_idx.*)) changed = true;
        }

        if (other.invokes and !self.invokes) {
            self.invokes = true;
            changed = true;
        }

        return changed;
    }
};

const LocalCallables = collections.DenseMap(CIR.Pattern.Idx, CIR.Expr.Idx);

/// The local definitions a resolved dispatch's targets and their derived
/// dispatches name, and whether some foreign target among them can invoke a
/// function value it does not name.
const DispatchClosure = struct {
    locals: []const CIR.Def.Idx,
    foreign_invokes: bool,
};

/// The selected targets of one dispatch callable root.
const DispatchResolution = struct {
    locals: std.ArrayListUnmanaged(CIR.Def.Idx) = .empty,
    /// Some foreign target can invoke a function value it does not name.
    foreign_invokes: bool = false,
    /// Dispatch roots derived for this one, whose demand is part of it.
    children: std.ArrayListUnmanaged(Var) = .empty,
    /// Whether any edge selected a target for this root.
    resolved: bool = false,

    fn deinit(self: *DispatchResolution, allocator: std.mem.Allocator) void {
        self.locals.deinit(allocator);
        self.children.deinit(allocator);
    }
};

const DemandAnalyzer = struct {
    cir: *const ModuleEnv,
    allocator: std.mem.Allocator,
    summary_defs: []const CIR.Def.Idx,
    graph_def_set: collections.DenseMap(CIR.Def.Idx, void),
    pattern_to_def: collections.DenseMap(CIR.Pattern.Idx, CIR.Def.Idx),
    resolved_dispatch: std.AutoHashMapUnmanaged(Var, DispatchResolution) = .{},
    /// Dispatch roots by the expression that introduced them, for the derived
    /// comparisons and hashes.
    dispatch_by_intro: std.AutoHashMapUnmanaged(CIR.Expr.Idx, std.ArrayListUnmanaged(Var)) = .{},
    /// The callable roots of the derived comparisons and hashes whose nodes
    /// stay dispatches because their components have evidence
    /// (`ModuleEnv.structural_components`).
    derived_comparisons: collections.DenseMap(Var, void),
    /// Present once checking has run: function values then demand their
    /// bodies whenever their holder can invoke them (design.md "Function
    /// Values In Strict Demand"). Before checking, nothing is known of what
    /// imported functions or dispatches invoke, and function values are left
    /// out.
    foreign: ?ForeignCallees = null,
    scheme_use_by_node: collections.DenseMap(CIR.Node.Idx, u32),
    /// The `iter` and `next` dispatch callables of each `for` loop, by node.
    for_loop_dispatch: std.AutoHashMapUnmanaged(u32, [2]Var) = .{},
    summaries: collections.DenseMap(CIR.Expr.Idx, DemandSummary),
    active_lambdas: collections.DenseMap(CIR.Expr.Idx, void),
    /// The lambdas of `summary_defs`, whose summaries `computeSummaries`
    /// computes as jobs of their own.
    summary_lambdas: collections.DenseMap(CIR.Expr.Idx, void),
    /// Inline lambda frames not in use by a walk. Frames are boxed so a
    /// summary being folded into stays in place while the fold starts
    /// further lambda walks; a finished frame's box is reused.
    free_frames: std.ArrayListUnmanaged(*DemandSummary) = .empty,
    /// How many frame boxes exist, in use or free.
    frame_count: usize = 0,
    /// Lambdas used as values whose bodies have been walked. Each is walked
    /// once, by the first walk that meets it; a summary job that walks one
    /// walks it again whenever the job itself runs again.
    walked_value_lambdas: std.AutoHashMapUnmanaged(CIR.Expr.Idx, void) = .{},
    /// The value lambdas each summary job walked.
    value_lambdas_walked_by: std.AutoHashMapUnmanaged(CIR.Expr.Idx, std.ArrayListUnmanaged(CIR.Expr.Idx)) = .{},
    /// The summary lambda whose job is walking, while `computeSummaries`
    /// runs: the reader of every stored summary the walk consults.
    reader: ?CIR.Expr.Idx = null,
    /// For each summary lambda, the jobs whose walks consulted its stored
    /// summary, or found it still being computed. A job runs again whenever
    /// a summary it read grows, which only recursion can cause.
    summary_readers: std.AutoHashMapUnmanaged(CIR.Expr.Idx, std.ArrayListUnmanaged(CIR.Expr.Idx)) = .{},
    summary_read_pairs: std.AutoHashMapUnmanaged(u64, void) = .{},
    /// Each dispatch root's local targets and whether some foreign target can
    /// invoke a function value it does not name, over the root and every
    /// dispatch derived for it, for roots that have derived dispatches.
    dispatch_closures: std.AutoHashMapUnmanaged(Var, DispatchClosure) = .{},
    /// Set when a summary job's walk needs a summary lambda's summary that
    /// is not computed yet: that lambda's job runs first, then the walk
    /// resumes.
    needed_summary: ?CIR.Expr.Idx = null,

    fn init(
        cir: *const ModuleEnv,
        summary_defs: []const CIR.Def.Idx,
        graph_defs: []const CIR.Def.Idx,
        resolved_dispatch_targets: []const ResolvedDispatchTarget,
        foreign: ?ForeignCallees,
        allocator: std.mem.Allocator,
    ) std.mem.Allocator.Error!DemandAnalyzer {
        var analyzer = DemandAnalyzer{
            .cir = cir,
            .allocator = allocator,
            .summary_defs = summary_defs,
            .graph_def_set = .init(allocator),
            .pattern_to_def = .init(allocator),
            .foreign = foreign,
            .derived_comparisons = .init(allocator),
            .scheme_use_by_node = .init(allocator),
            .summaries = .init(allocator),
            .active_lambdas = .init(allocator),
            .summary_lambdas = .init(allocator),
        };
        errdefer analyzer.deinit();

        for (graph_defs) |def_idx| {
            try analyzer.graph_def_set.put(def_idx, {});
        }

        var binders: std.ArrayList(CIR.Pattern.Idx) = .empty;
        defer binders.deinit(allocator);
        var binder_scratch: std.ArrayList(CIR.Pattern.Idx) = .empty;
        defer binder_scratch.deinit(allocator);
        for (summary_defs) |def_idx| {
            try mapDefBinderPatterns(cir, &analyzer.pattern_to_def, def_idx, &binders, &binder_scratch, allocator);
        }

        for (resolved_dispatch_targets) |target| {
            const fn_root = cir.types.resolveVar(target.fn_var).var_;
            const entry = try analyzer.resolved_dispatch.getOrPut(allocator, fn_root);
            if (!entry.found_existing) entry.value_ptr.* = .{};
            const resolution = entry.value_ptr;
            resolution.resolved = true;
            switch (target.target) {
                .local => |target_def| for (resolution.locals.items) |existing| {
                    if (existing == target_def) break;
                } else {
                    try resolution.locals.append(allocator, target_def);
                },
                .foreign => |foreign_target| resolution.foreign_invokes = resolution.foreign_invokes or foreign_target.invokes,
            }
            if (target.parent_fn_var.get()) |parent| {
                const parent_root = cir.types.resolveVar(parent).var_;
                if (parent_root != fn_root) {
                    const parent_entry = try analyzer.resolved_dispatch.getOrPut(allocator, parent_root);
                    if (!parent_entry.found_existing) parent_entry.value_ptr.* = .{};
                    for (parent_entry.value_ptr.children.items) |existing| {
                        if (existing == fn_root) break;
                    } else {
                        try parent_entry.value_ptr.children.append(allocator, fn_root);
                    }
                }
            }
            if (target.intro_expr.get()) |intro| {
                const intro_entry = try analyzer.dispatch_by_intro.getOrPut(allocator, intro);
                if (!intro_entry.found_existing) intro_entry.value_ptr.* = .empty;
                for (intro_entry.value_ptr.items) |existing| {
                    if (existing == fn_root) break;
                } else {
                    try intro_entry.value_ptr.append(allocator, fn_root);
                }
            }
        }

        for (cir.structural_components.items()) |component| {
            try analyzer.derived_comparisons.put(cir.types.resolveVar(@fromBackingInt(@intCast(component.parent_fn_var))).var_, {});
        }

        for (cir.scheme_uses.items(), 0..) |record, record_index| {
            switch (@as(ModuleEnv.SchemeUseRecord.Slot, @fromBackingInt(@intCast(record.slot_kind)))) {
                .value_use, .shared_value_use => {
                    const entry = try analyzer.scheme_use_by_node.getOrPut(@fromBackingInt(@intCast(record.node_idx)));
                    if (!entry.found_existing) entry.value_ptr.* = @intCast(record_index);
                },
                .nested_function_use, .dispatch_target, .recursive_dispatch_target, .recursive_reference, .where_method_use, .platform_requirement => {},
            }
        }

        for (cir.for_loop_dispatch_plans.items()) |plan| {
            try analyzer.for_loop_dispatch.put(allocator, plan.node_idx, .{
                @fromBackingInt(@intCast(plan.iter_fn_var)),
                @fromBackingInt(@intCast(plan.next_fn_var)),
            });
        }

        return analyzer;
    }

    fn deinit(self: *DemandAnalyzer) void {
        self.for_loop_dispatch.deinit(self.allocator);
        var summary_iter = self.summaries.valueIterator();
        while (summary_iter.next()) |summary| {
            summary.deinit(self.allocator);
        }
        self.summaries.deinit();
        self.pattern_to_def.deinit();
        self.graph_def_set.deinit();
        var resolved_iter = self.resolved_dispatch.valueIterator();
        while (resolved_iter.next()) |resolution| resolution.deinit(self.allocator);
        self.derived_comparisons.deinit();
        self.resolved_dispatch.deinit(self.allocator);
        var intro_iter = self.dispatch_by_intro.valueIterator();
        while (intro_iter.next()) |roots| roots.deinit(self.allocator);
        self.dispatch_by_intro.deinit(self.allocator);
        self.scheme_use_by_node.deinit();
        self.active_lambdas.deinit();
        self.summary_lambdas.deinit();
        self.walked_value_lambdas.deinit(self.allocator);
        var walked_by_iter = self.value_lambdas_walked_by.valueIterator();
        while (walked_by_iter.next()) |walked| walked.deinit(self.allocator);
        self.value_lambdas_walked_by.deinit(self.allocator);
        var readers_iter = self.summary_readers.valueIterator();
        while (readers_iter.next()) |readers| readers.deinit(self.allocator);
        self.summary_readers.deinit(self.allocator);
        self.summary_read_pairs.deinit(self.allocator);
        var closure_iter = self.dispatch_closures.valueIterator();
        while (closure_iter.next()) |closure| self.allocator.free(closure.locals);
        self.dispatch_closures.deinit(self.allocator);
        for (self.free_frames.items) |frame| self.allocator.destroy(frame);
        self.free_frames.deinit(self.allocator);
    }

    fn takeFrame(self: *DemandAnalyzer) std.mem.Allocator.Error!*DemandSummary {
        const frame = self.free_frames.pop() orelse frame: {
            // Reserve the slot the frame returns to, so giving it back cannot fail.
            try self.free_frames.ensureTotalCapacity(self.allocator, self.frame_count + 1);
            const fresh = try self.allocator.create(DemandSummary);
            self.frame_count += 1;
            break :frame fresh;
        };
        frame.* = .{};
        return frame;
    }

    /// Release a frame's summary and keep its box for the next frame.
    fn releaseFrame(self: *DemandAnalyzer, frame: *DemandSummary) void {
        frame.deinit(self.allocator);
        self.free_frames.appendAssumeCapacity(frame);
    }

    /// The summary of one lambda being computed: its argument patterns and
    /// then its body walk with the lambda marked active, exactly as an
    /// inline execution frame would.
    const SummaryJob = struct {
        lambda: CIR.Expr.Idx,
        computed: DemandSummary = .{},
        local_callables: LocalCallables,
        walk: Walk,
        /// Argument patterns walked so far; one more once the body walk has
        /// started.
        next_part: usize = 0,

        fn deinit(job: *SummaryJob, analyzer: *DemandAnalyzer) void {
            job.walk.deinit(analyzer);
            job.local_callables.deinit();
            job.computed.deinit(analyzer.allocator);
        }
    };

    /// Summaries grow monotonically to their least fixpoint. A walk that
    /// needs a summary lambda's summary before it exists suspends while that
    /// lambda's own job runs, so callee summaries are computed before their
    /// callers fold them rather than being re-walked inline by every caller.
    /// Each summary lambda's job runs once, and again only when a summary its
    /// walk read has grown since, which only recursion can cause.
    fn computeSummaries(self: *DemandAnalyzer) std.mem.Allocator.Error!void {
        for (self.summary_defs) |def_idx| {
            const lambda_idx = self.lambdaFromDef(def_idx) orelse continue;
            if (self.cir.store.exprKind(lambda_idx) == .e_lambda) try self.summary_lambdas.put(lambda_idx, {});
        }
        defer self.summary_lambdas.clearRetainingCapacity();
        defer self.reader = null;

        // The lambdas whose jobs have yet to run, or must run again.
        var stale = std.AutoHashMapUnmanaged(CIR.Expr.Idx, void).empty;
        defer stale.deinit(self.allocator);
        var queue = std.ArrayList(CIR.Expr.Idx).empty;
        defer queue.deinit(self.allocator);
        for (self.summary_defs) |def_idx| {
            const lambda_idx = self.lambdaFromDef(def_idx) orelse continue;
            if ((try stale.getOrPut(self.allocator, lambda_idx)).found_existing) continue;
            try queue.append(self.allocator, lambda_idx);
        }

        var jobs = std.ArrayList(SummaryJob).empty;
        defer {
            for (jobs.items) |*job| {
                _ = self.active_lambdas.remove(job.lambda);
                job.deinit(self);
            }
            jobs.deinit(self.allocator);
        }
        var next: usize = 0;
        while (next < queue.items.len) : (next += 1) {
            const lambda_idx = queue.items[next];
            if (!stale.remove(lambda_idx)) continue;
            if (self.cir.store.exprKind(lambda_idx) != .e_lambda) {
                const nothing = DemandSummary{};
                if (try self.mergeSummary(lambda_idx, &nothing)) try self.markReadersStale(lambda_idx, &stale, &queue);
                continue;
            }
            try self.startSummaryJob(&jobs, lambda_idx, &stale);
            while (jobs.items.len != 0) {
                const job = &jobs.items[jobs.items.len - 1];
                if (job.walk.work.items.len != 0) {
                    self.reader = job.lambda;
                    try self.drainWalk(&job.walk, &job.computed, &job.local_callables);
                    if (self.needed_summary) |needed| {
                        self.needed_summary = null;
                        try self.startSummaryJob(&jobs, needed, &stale);
                    }
                    continue;
                }
                const args = self.cir.store.slicePatterns(self.cir.store.exprView(job.lambda).e_lambda.get(.args));
                if (job.next_part <= args.len) {
                    // Each argument pattern and the body is a walk of its own.
                    job.walk.deinit(self);
                    job.walk = .init(self.allocator);
                    if (job.next_part < args.len) {
                        try job.walk.push(self.allocator, .{ .visit_pattern = args[job.next_part] });
                    } else {
                        try job.walk.push(self.allocator, .{ .visit = self.cir.store.exprView(job.lambda).e_lambda.get(.body) });
                    }
                    job.next_part += 1;
                    continue;
                }
                var finished = jobs.pop().?;
                defer finished.deinit(self);
                _ = self.active_lambdas.remove(finished.lambda);
                if (try self.mergeSummary(finished.lambda, &finished.computed)) try self.markReadersStale(finished.lambda, &stale, &queue);
            }
        }
    }

    fn startSummaryJob(
        self: *DemandAnalyzer,
        jobs: *std.ArrayList(SummaryJob),
        lambda_idx: CIR.Expr.Idx,
        stale: *std.AutoHashMapUnmanaged(CIR.Expr.Idx, void),
    ) std.mem.Allocator.Error!void {
        _ = stale.remove(lambda_idx);
        // The job walks the value lambdas it walked before again.
        if (self.value_lambdas_walked_by.getPtr(lambda_idx)) |walked| {
            for (walked.items) |value_lambda| _ = self.walked_value_lambdas.remove(value_lambda);
            walked.clearRetainingCapacity();
        }
        try jobs.ensureUnusedCapacity(self.allocator, 1);
        try self.active_lambdas.put(lambda_idx, {});
        jobs.appendAssumeCapacity(.{
            .lambda = lambda_idx,
            .local_callables = .init(self.allocator),
            .walk = .init(self.allocator),
        });
    }

    /// Record that the running summary job consulted `lambda_idx`'s stored
    /// summary, or found it still being computed.
    fn noteSummaryRead(self: *DemandAnalyzer, lambda_idx: CIR.Expr.Idx) std.mem.Allocator.Error!void {
        const reader = self.reader orelse return;
        const pair = (@as(u64, @backingInt(lambda_idx)) << 32) | @backingInt(reader);
        if ((try self.summary_read_pairs.getOrPut(self.allocator, pair)).found_existing) return;
        const readers = try self.summary_readers.getOrPut(self.allocator, lambda_idx);
        if (!readers.found_existing) readers.value_ptr.* = .empty;
        try readers.value_ptr.append(self.allocator, reader);
    }

    /// `lambda_idx`'s stored summary grew: every job that read it runs again.
    fn markReadersStale(
        self: *DemandAnalyzer,
        lambda_idx: CIR.Expr.Idx,
        stale: *std.AutoHashMapUnmanaged(CIR.Expr.Idx, void),
        queue: *std.ArrayList(CIR.Expr.Idx),
    ) std.mem.Allocator.Error!void {
        const readers = self.summary_readers.get(lambda_idx) orelse return;
        for (readers.items) |reader| {
            if ((try stale.getOrPut(self.allocator, reader)).found_existing) continue;
            try queue.append(self.allocator, reader);
        }
    }

    /// Merge a computed summary into the lambda's stored summary; true when
    /// the stored summary grew or was created.
    fn mergeSummary(self: *DemandAnalyzer, lambda_idx: CIR.Expr.Idx, computed: *const DemandSummary) std.mem.Allocator.Error!bool {
        const gop = try self.summaries.getOrPut(lambda_idx);
        if (!gop.found_existing) {
            gop.value_ptr.* = .{};
        }
        return try gop.value_ptr.mergeFrom(self.allocator, computed);
    }

    fn collectDefDependencies(self: *DemandAnalyzer, def_idx: CIR.Def.Idx, out: *DemandSummary) std.mem.Allocator.Error!void {
        var local_callables = LocalCallables.init(self.allocator);
        defer local_callables.deinit();

        const def = self.cir.store.getDef(def_idx);
        try self.walkDemand(def.expr, out, &local_callables);
        try self.walkPatternDemand(def.pattern, out, &local_callables);
    }

    /// Every graph dep a def's demand reaches: its own, and each summarized
    /// lambda's reached through `deps_from`, visiting each lambda once. Once
    /// checking has run, the function values the demand reaches join it too
    /// when it can invoke a function value it does not name. A call through
    /// a binder that no call site's argument resolved is such an invocation.
    fn expandDeps(self: *DemandAnalyzer, demand: *DemandSummary) std.mem.Allocator.Error!void {
        var expansion = Expansion.init(self.allocator);
        defer expansion.deinit(self.allocator);
        try self.startExpansion(demand, &expansion);
        try self.drainExpansion(demand, &expansion, null);
    }

    /// The lambdas one demand's expansion has visited and has yet to visit.
    /// Kept across calls, it lets function values that join the demand
    /// later be expanded without revisiting what was already expanded.
    const Expansion = struct {
        visited: collections.DenseMap(CIR.Expr.Idx, void),
        pending: std.ArrayList(CIR.Expr.Idx) = .empty,

        fn init(allocator: std.mem.Allocator) Expansion {
            return .{ .visited = .init(allocator) };
        }

        fn deinit(expansion: *Expansion, allocator: std.mem.Allocator) void {
            expansion.visited.deinit();
            expansion.pending.deinit(allocator);
        }
    };

    /// Queue a demand's own roots: the lambdas it reaches through
    /// `deps_from`, and the function values it holds when it invokes.
    fn startExpansion(self: *DemandAnalyzer, demand: *DemandSummary, expansion: *Expansion) std.mem.Allocator.Error!void {
        var roots = demand.deps_from.keyIterator();
        while (roots.next()) |lambda_idx| try expansion.pending.append(self.allocator, lambda_idx.*);
        if (self.foreign != null and demand.called_patterns.count() != 0) demand.invokes = true;
        if (demand.invokes) try self.queueFnValues(demand, expansion);
    }

    /// Expand every queued lambda into `demand`, queueing each function
    /// value that joins it while it invokes. `new_deps`, when given, records
    /// each graph dep newly added.
    fn drainExpansion(
        self: *DemandAnalyzer,
        demand: *DemandSummary,
        expansion: *Expansion,
        new_deps: ?*std.ArrayList(CIR.Def.Idx),
    ) std.mem.Allocator.Error!void {
        while (expansion.pending.pop()) |lambda_idx| {
            if ((try expansion.visited.getOrPut(lambda_idx)).found_existing) continue;
            const summary = self.summaries.getPtr(lambda_idx) orelse continue;
            var deps = summary.deps.keyIterator();
            while (deps.next()) |def_idx| {
                if (!try demand.addDep(self.allocator, def_idx.*)) continue;
                if (new_deps) |added| try added.append(self.allocator, def_idx.*);
            }
            var callees = summary.deps_from.keyIterator();
            while (callees.next()) |callee| try expansion.pending.append(self.allocator, callee.*);
            if (self.foreign == null) continue;
            var values = summary.fn_values.keyIterator();
            while (values.next()) |value| {
                if (!try demand.addFnValue(self.allocator, value.*)) continue;
                if (demand.invokes) try expansion.pending.append(self.allocator, value.*);
            }
            if (summary.invokes and !demand.invokes) {
                demand.invokes = true;
                try self.queueFnValues(demand, expansion);
            }
        }
    }

    /// Queue every function value `demand` holds that `expansion` has not
    /// visited.
    fn queueFnValues(self: *DemandAnalyzer, demand: *const DemandSummary, expansion: *Expansion) std.mem.Allocator.Error!void {
        var values = demand.fn_values.keyIterator();
        while (values.next()) |value| {
            if (expansion.visited.contains(value.*)) continue;
            try expansion.pending.append(self.allocator, value.*);
        }
    }

    fn addGraphDep(self: *DemandAnalyzer, out: *DemandSummary, def_idx: CIR.Def.Idx) std.mem.Allocator.Error!void {
        if (self.graph_def_set.contains(def_idx)) {
            _ = try out.addDep(self.allocator, def_idx);
        }
    }

    /// Resolve the lambda a def or expression evaluates to, following local
    /// callable bindings and def-to-def alias chains (`f = g`) iteratively.
    /// A cyclic alias chain (`a = b` / `b = a`) terminates as "no lambda".
    fn lambdaFromDef(self: *const DemandAnalyzer, def_idx: CIR.Def.Idx) ?CIR.Expr.Idx {
        const def = self.cir.store.getDef(def_idx);
        return self.lambdaFromExprWithLocals(def.expr, null);
    }

    fn lambdaFromExprWithLocals(
        self: *const DemandAnalyzer,
        expr_idx: CIR.Expr.Idx,
        local_callables: ?*const LocalCallables,
    ) ?CIR.Expr.Idx {
        var current = expr_idx;
        // A def-alias chain is at most one hop per distinct def; anything
        // longer than the number of defs is a cycle.
        var hops_remaining: usize = self.summary_defs.len + 1;
        while (hops_remaining > 0) : (hops_remaining -= 1) {
            const expr = self.cir.store.getExpr(current);
            const tag = std.meta.activeTag(expr);
            if (tag == .e_lambda) return current;
            if (tag == .e_closure) return expr.e_closure.lambda_idx;
            if (tag != .e_lookup_local) return null;

            const lookup = expr.e_lookup_local;
            if (local_callables) |locals| {
                if (locals.get(lookup.pattern_idx)) |lambda_idx| return lambda_idx;
            }
            const def_idx = self.pattern_to_def.get(lookup.pattern_idx) orelse return null;
            current = self.cir.store.getDef(def_idx).expr;
        }
        return null;
    }

    /// Record a lambda used as a value. Once checking has run, its body's
    /// demand is summarized under its own identity, so whatever holds the
    /// value reaches it when that holder can invoke it.
    fn noteFnValue(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        lambda_idx: CIR.Expr.Idx,
    ) std.mem.Allocator.Error!void {
        if (self.foreign == null) return;
        _ = try current.addFnValue(self.allocator, lambda_idx);
        // Definitions' lambdas are summarized as jobs of their own.
        if (self.summary_lambdas.contains(lambda_idx) or self.active_lambdas.contains(lambda_idx)) return;
        const expr = self.cir.store.exprAs(lambda_idx, .e_lambda) orelse return;
        if ((try self.walked_value_lambdas.getOrPut(self.allocator, lambda_idx)).found_existing) return;
        if (self.reader) |reader| {
            const walked = try self.value_lambdas_walked_by.getOrPut(self.allocator, reader);
            if (!walked.found_existing) walked.value_ptr.* = .empty;
            try walked.value_ptr.append(self.allocator, lambda_idx);
        }
        try self.active_lambdas.put(lambda_idx, {});
        try walk.frames.ensureUnusedCapacity(self.allocator, 1);
        walk.frames.appendAssumeCapacity(try self.takeFrame());
        try walk.push(self.allocator, .{ .finish_value_lambda = lambda_idx });
        try walk.push(self.allocator, .{ .visit = expr.body });
        try self.pushPatternSpanReversed(walk, expr.args);
    }

    /// The local definition an associated lookup checking resolved names,
    /// when it names one of this module's own.
    fn associatedLocalDef(self: *const DemandAnalyzer, resolved: anytype) ?CIR.Def.Idx {
        if (self.cir.self_module_identity.get() != resolved.module_identity) return null;
        return resolved.target_def_idx;
    }

    /// A statically selected method is called like the function it names.
    fn applyMethodBinding(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        def_idx: CIR.Def.Idx,
    ) std.mem.Allocator.Error!void {
        const lambda_idx = self.lambdaFromDef(def_idx) orelse return;
        const no_source_args = CIR.Expr.Span{ .span = base.DataSpan.empty() };
        try self.beginApplyLambdaSummary(walk, current, lambda_idx, no_source_args, null, null);
    }

    /// A `for` loop dispatches its iteration methods on every pass.
    fn applyForLoopDispatch(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        node_idx: CIR.Node.Idx,
    ) std.mem.Allocator.Error!void {
        const fn_vars = self.for_loop_dispatch.get(@backingInt(node_idx)) orelse return;
        for (fn_vars) |fn_var| try self.applyDispatchRequirement(walk, current, fn_var, null);
    }

    /// A call whose target this module's demand cannot name invokes some
    /// function value; checking alone knows which imported functions do.
    fn noteInvocation(self: *const DemandAnalyzer, current: *DemandSummary) void {
        if (self.foreign != null) current.invokes = true;
    }

    fn noteForeignCall(self: *const DemandAnalyzer, current: *DemandSummary, callee: ForeignCallee) std.mem.Allocator.Error!void {
        const foreign = self.foreign orelse return;
        if (try foreign.invokes(foreign.context, callee)) current.invokes = true;
    }

    /// The summary lambdas whose call can invoke a function value it does not
    /// name: every lambda whose own summary invokes, and every lambda whose
    /// summarized calls reach one. Computed once over the summarized call
    /// graph, so a call chain is walked once rather than once per definition
    /// on it. Before checking, nothing is known of what is invoked.
    fn invokingLambdas(self: *DemandAnalyzer) std.mem.Allocator.Error!std.AutoHashMapUnmanaged(CIR.Expr.Idx, void) {
        var invoking = std.AutoHashMapUnmanaged(CIR.Expr.Idx, void).empty;
        errdefer invoking.deinit(self.allocator);
        if (self.foreign == null) return invoking;

        var callers = std.AutoHashMapUnmanaged(CIR.Expr.Idx, std.ArrayListUnmanaged(CIR.Expr.Idx)).empty;
        defer {
            var lists = callers.valueIterator();
            while (lists.next()) |list| list.deinit(self.allocator);
            callers.deinit(self.allocator);
        }
        var pending = std.ArrayList(CIR.Expr.Idx).empty;
        defer pending.deinit(self.allocator);
        var summaries = self.summaries.iterator();
        while (summaries.next()) |entry| {
            const lambda_idx = entry.key_ptr.*;
            if (entry.value_ptr.invokes) {
                try invoking.put(self.allocator, lambda_idx, {});
                try pending.append(self.allocator, lambda_idx);
            }
            var callees = entry.value_ptr.deps_from.keyIterator();
            while (callees.next()) |callee| {
                const gop = try callers.getOrPut(self.allocator, callee.*);
                if (!gop.found_existing) gop.value_ptr.* = .empty;
                try gop.value_ptr.append(self.allocator, lambda_idx);
            }
        }
        while (pending.pop()) |lambda_idx| {
            const lambda_callers = callers.get(lambda_idx) orelse continue;
            for (lambda_callers.items) |caller| {
                const gop = try invoking.getOrPut(self.allocator, caller);
                if (gop.found_existing) continue;
                try pending.append(self.allocator, caller);
            }
        }
        return invoking;
    }

    /// Whether calling `def_idx` can invoke a function value it does not
    /// name: a definition holding a value invokes whatever it holds, and a
    /// function does when its body calls a parameter or its summarized calls
    /// reach an invoking summary (`invoking`, from `invokingLambdas`).
    fn defInvokes(self: *const DemandAnalyzer, def_idx: CIR.Def.Idx, invoking: *const std.AutoHashMapUnmanaged(CIR.Expr.Idx, void)) bool {
        const lambda_idx = self.lambdaFromDef(def_idx) orelse return true;
        const summary = self.summaries.getPtrConst(lambda_idx) orelse return false;
        // A called parameter invokes whatever the caller passes.
        if (summary.called_patterns.count() != 0) return true;
        return invoking.contains(lambda_idx);
    }

    fn rememberLocalCallable(
        self: *DemandAnalyzer,
        pattern_idx: CIR.Pattern.Idx,
        expr_idx: CIR.Expr.Idx,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        if (self.lambdaFromExprWithLocals(expr_idx, local_callables)) |lambda_idx| {
            try local_callables.put(pattern_idx, lambda_idx);
        }
    }

    /// One unit of work for the demand walk. The walk is an explicit worklist
    /// plus a stack of lambda-execution frames (zero-recursion policy): every
    /// item executes against the innermost open frame's summary, or the
    /// walk's root output when no frame is open.
    const WalkItem = union(enum) {
        /// Pre-order construction visit of one expression node.
        visit: CIR.Expr.Idx,
        /// Pre-order execution visit of one pattern node.
        visit_pattern: CIR.Pattern.Idx,
        /// Process one block statement; statements are pushed in reverse so
        /// they execute in source order (local callables register in order).
        visit_stmt: CIR.Statement.Idx,
        /// Register a local binding as callable AFTER its RHS subtree has
        /// been walked, matching the recursive walk's ordering (a binding is
        /// never callable inside its own RHS walk).
        remember_local: struct { pattern: CIR.Pattern.Idx, expr: CIR.Expr.Idx },
        /// Resolve a call's target after its operands were visited: apply
        /// the called lambda's demand summary, or record an unresolved
        /// called pattern.
        apply_call_target: struct { func: CIR.Expr.Idx, args: CIR.Expr.Span },
        /// Apply the summary of the value a call passes for a parameter the
        /// callee calls. The call's operands were already visited.
        apply_called_value: CIR.Expr.Idx,
        /// Apply one selected dispatch target's demand summary to the frame
        /// whose dispatch selected it. A target whose summary job has not run
        /// suspends the walk until it has, like a direct call's target.
        apply_dispatch_target: CIR.Expr.Idx,
        /// Close an inline lambda-execution frame: fold its computed summary
        /// into the parent (graph deps directly; called patterns matched
        /// against the call's arguments) and deactivate the lambda.
        finish_lambda: struct { lambda: CIR.Expr.Idx, args: CIR.Expr.Span, demand_node: ?CIR.Node.Idx },
        /// Close the frame of a lambda walked because it is used as a value:
        /// its summary is stored as its own rather than folded into the
        /// enclosing demand, which reaches it through `fn_values`.
        finish_value_lambda: CIR.Expr.Idx,
    };

    const Walk = struct {
        work: std.ArrayList(WalkItem) = .empty,
        /// Summaries of the lambdas whose bodies are being walked inline,
        /// in boxes from `DemandAnalyzer.takeFrame`.
        frames: std.ArrayList(*DemandSummary) = .empty,
        /// Dedups omitted-default expression pushes per walk, mirroring
        /// `collectNameReferences`'s `scratch_seen_defaults` (see its doc
        /// comment): a default expression is shared across construction
        /// sites, and a chain of defaults that each construct omitting more
        /// defaults would otherwise re-walk with product growth. Demand
        /// contributions are set-based and frames fold into their parents,
        /// so one visit per walk reaches the walk's output.
        seen_defaults: collections.DenseMap(CIR.Expr.Idx, void),

        fn init(allocator: std.mem.Allocator) Walk {
            return .{ .seen_defaults = .init(allocator) };
        }

        fn deinit(walk: *Walk, analyzer: *DemandAnalyzer) void {
            walk.seen_defaults.deinit();
            walk.work.deinit(analyzer.allocator);
            for (walk.frames.items) |frame| analyzer.releaseFrame(frame);
            walk.frames.deinit(analyzer.allocator);
        }

        fn push(walk: *Walk, allocator: std.mem.Allocator, item: WalkItem) std.mem.Allocator.Error!void {
            try walk.work.append(allocator, item);
        }
    };

    /// Run the demand walk from `root_expr`, accumulating into `out`.
    fn walkDemand(
        self: *DemandAnalyzer,
        root_expr: CIR.Expr.Idx,
        out: *DemandSummary,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        var walk = Walk.init(self.allocator);
        defer walk.deinit(self);
        try walk.push(self.allocator, .{ .visit = root_expr });

        try self.drainWalk(&walk, out, local_callables);
    }

    fn drainWalk(
        self: *DemandAnalyzer,
        walk: *Walk,
        out: *DemandSummary,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        while (self.needed_summary == null) {
            const item = walk.work.pop() orelse return;
            const current: *DemandSummary = if (walk.frames.items.len > 0)
                walk.frames.items[walk.frames.items.len - 1]
            else
                out;
            switch (item) {
                .visit => |expr_idx| try self.visitExpr(walk, current, expr_idx, local_callables),
                .visit_pattern => |pattern_idx| try self.visitPattern(walk, current, pattern_idx),
                .visit_stmt => |stmt_idx| try self.visitStmt(walk, current, stmt_idx),
                .remember_local => |bind| try self.rememberLocalCallable(bind.pattern, bind.expr, local_callables),
                .apply_call_target => |call| try self.applyCallTarget(walk, current, call.func, call.args, local_callables),
                .apply_called_value => |expr_idx| try self.applyCalledValue(walk, current, expr_idx, local_callables),
                .apply_dispatch_target => |lambda_idx| try self.applyDispatchTarget(walk, current, lambda_idx, item),
                .finish_lambda => |fin| {
                    const computed = walk.frames.pop().?;
                    defer self.releaseFrame(computed);
                    _ = self.active_lambdas.remove(fin.lambda);
                    const parent: *DemandSummary = if (walk.frames.items.len > 0)
                        walk.frames.items[walk.frames.items.len - 1]
                    else
                        out;
                    try self.foldLambdaSummary(walk, parent, computed, fin.lambda, fin.args, fin.demand_node);
                },
                .finish_value_lambda => |lambda_idx| {
                    const computed = walk.frames.pop().?;
                    defer self.releaseFrame(computed);
                    _ = self.active_lambdas.remove(lambda_idx);
                    _ = try self.mergeSummary(lambda_idx, computed);
                },
            }
        }
    }

    /// Run the demand walk from `root_pattern`, accumulating into `out`.
    fn walkPatternDemand(
        self: *DemandAnalyzer,
        root_pattern: CIR.Pattern.Idx,
        out: *DemandSummary,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        var walk = Walk.init(self.allocator);
        defer walk.deinit(self);
        try walk.push(self.allocator, .{ .visit_pattern = root_pattern });

        try self.drainWalk(&walk, out, local_callables);
    }

    /// Apply a called lambda's demand summary at a call site. A cached
    /// summary folds immediately; an uncached lambda's body is walked inline
    /// in its own frame (guarded by `active_lambdas` against recursion), and
    /// folded when the frame closes.
    fn beginApplyLambdaSummary(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        lambda_idx: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
        demand_node: ?CIR.Node.Idx,
        retry: ?WalkItem,
    ) std.mem.Allocator.Error!void {
        if (self.summaries.getPtr(lambda_idx)) |summary| {
            try self.noteSummaryRead(lambda_idx);
            try self.foldLambdaSummary(walk, current, summary, lambda_idx, call_args, demand_node);
            return;
        }
        if (retry) |item| {
            if (self.summary_lambdas.contains(lambda_idx) and !self.active_lambdas.contains(lambda_idx)) {
                // Compute the lambda's own summary first, then apply it.
                try walk.push(self.allocator, item);
                self.needed_summary = lambda_idx;
                return;
            }
        }
        try self.noteRecursiveSummaryRead(lambda_idx);
        try self.beginLambdaWalk(walk, lambda_idx, call_args, demand_node);
    }

    /// A summary lambda being computed contributes nothing to a recursive call
    /// of it yet; the walk that made the call reads it again once it grows.
    fn noteRecursiveSummaryRead(self: *DemandAnalyzer, lambda_idx: CIR.Expr.Idx) std.mem.Allocator.Error!void {
        if (self.summary_lambdas.contains(lambda_idx) and self.active_lambdas.contains(lambda_idx)) {
            try self.noteSummaryRead(lambda_idx);
        }
    }

    /// Walk an uncached lambda's body inline in its own frame, guarded by
    /// `active_lambdas` against recursion; the frame folds when it closes.
    fn beginLambdaWalk(
        self: *DemandAnalyzer,
        walk: *Walk,
        lambda_idx: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
        demand_node: ?CIR.Node.Idx,
    ) std.mem.Allocator.Error!void {
        if (self.active_lambdas.contains(lambda_idx)) return;
        const expr = self.cir.store.exprAs(lambda_idx, .e_lambda) orelse return;

        try self.active_lambdas.put(lambda_idx, {});
        try walk.frames.ensureUnusedCapacity(self.allocator, 1);
        walk.frames.appendAssumeCapacity(try self.takeFrame());
        // The finish item pops first-in-last-out: argument patterns and the
        // body run inside the frame, then the frame folds into its parent.
        try walk.push(self.allocator, .{ .finish_lambda = .{ .lambda = lambda_idx, .args = call_args, .demand_node = demand_node } });
        try walk.push(self.allocator, .{ .visit = expr.body });
        try self.pushPatternSpanReversed(walk, expr.args);
    }

    /// Fold one lambda's demand summary into `into` for a call with
    /// `call_args`: graph deps transfer directly; called patterns flow through
    /// the matching argument; and polymorphic dispatch requirements translate
    /// through the exact scheme-use pairs recorded at `demand_node`. A
    /// requirement with resolved targets queues each target method's own
    /// summary application on the walk.
    fn foldLambdaSummary(
        self: *DemandAnalyzer,
        walk: *Walk,
        into: *DemandSummary,
        summary: *const DemandSummary,
        lambda_idx: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
        demand_node: ?CIR.Node.Idx,
    ) std.mem.Allocator.Error!void {
        try self.foldSummaryEdges(walk, into, summary, lambda_idx, call_args);
        var requirements = summary.dispatch_requirements.keyIterator();
        while (requirements.next()) |requirement| {
            try self.applyDispatchRequirement(walk, into, requirement.*, demand_node);
        }
    }

    /// The graph deps and called patterns of a folded summary.
    fn foldSummaryEdges(
        self: *DemandAnalyzer,
        walk: *Walk,
        into: *DemandSummary,
        summary: *const DemandSummary,
        lambda_idx: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
    ) std.mem.Allocator.Error!void {
        if (self.summaries.getPtr(lambda_idx) == summary) {
            try into.deps_from.put(self.allocator, lambda_idx, {});
        } else {
            // An inline frame's demand has no stored summary to reach later.
            var dep_iter = summary.deps.keyIterator();
            while (dep_iter.next()) |def_idx| try self.addGraphDep(into, def_idx.*);
            var from_iter = summary.deps_from.keyIterator();
            while (from_iter.next()) |callee| try into.deps_from.put(self.allocator, callee.*, {});
        }

        var called_iter = summary.called_patterns.keyIterator();
        while (called_iter.next()) |pattern_idx| {
            if (self.callArgForPattern(lambda_idx, call_args, pattern_idx.*)) |arg_expr| {
                // The call visited its arguments before applying its target.
                try walk.push(self.allocator, .{ .apply_called_value = arg_expr });
            } else {
                _ = try into.addCalledPattern(self.allocator, pattern_idx.*);
            }
        }
    }

    fn applyCallTarget(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        call_func: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        const expr = self.cir.store.getExpr(call_func);
        const tag = std.meta.activeTag(expr);
        if (tag == .e_lambda) {
            try self.beginApplyLambdaSummary(walk, current, call_func, call_args, ModuleEnv.nodeIdxFrom(call_func), .{ .apply_call_target = .{ .func = call_func, .args = call_args } });
        } else if (tag == .e_closure) {
            try self.beginApplyLambdaSummary(walk, current, expr.e_closure.lambda_idx, call_args, ModuleEnv.nodeIdxFrom(call_func), .{ .apply_call_target = .{ .func = call_func, .args = call_args } });
        } else if (tag == .e_lookup_local) {
            const lookup = expr.e_lookup_local;
            if (local_callables.get(lookup.pattern_idx)) |lambda_idx| {
                try self.beginApplyLambdaSummary(walk, current, lambda_idx, call_args, ModuleEnv.nodeIdxFrom(call_func), .{ .apply_call_target = .{ .func = call_func, .args = call_args } });
                return;
            }
            if (self.pattern_to_def.get(lookup.pattern_idx)) |def_idx| {
                if (self.lambdaFromDef(def_idx)) |lambda_idx| {
                    try self.beginApplyLambdaSummary(walk, current, lambda_idx, call_args, ModuleEnv.nodeIdxFrom(call_func), .{ .apply_call_target = .{ .func = call_func, .args = call_args } });
                } else {
                    // A definition holding a function value computed some
                    // other way: whatever it holds is invoked.
                    self.noteInvocation(current);
                }
                return;
            }
            _ = try current.addCalledPattern(self.allocator, lookup.pattern_idx);
        } else if (tag == .e_lookup_associated_resolved) {
            if (self.associatedLocalDef(expr.e_lookup_associated_resolved)) |def_idx| {
                if (self.lambdaFromDef(def_idx)) |lambda_idx| {
                    try self.beginApplyLambdaSummary(walk, current, lambda_idx, call_args, ModuleEnv.nodeIdxFrom(call_func), .{ .apply_call_target = .{ .func = call_func, .args = call_args } });
                } else {
                    self.noteInvocation(current);
                }
                return;
            }
            try self.noteForeignCall(current, .{ .associated = expr.e_lookup_associated_resolved });
        } else if (tag == .e_lookup_external) {
            try self.noteForeignCall(current, .{ .external = expr.e_lookup_external });
        } else if (tag == .e_hosted_lambda or tag == .e_runtime_error or tag == .e_crash) {
            // A hosted procedure never runs at compile time, and a checked
            // error or crash calls nothing.
        } else {
            self.noteInvocation(current);
        }
    }

    fn applyCalledValue(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        expr_idx: CIR.Expr.Idx,
        local_callables: *LocalCallables,
    ) std.mem.Allocator.Error!void {
        const empty_args = CIR.Expr.Span{ .span = base.DataSpan.empty() };
        const expr = self.cir.store.getExpr(expr_idx);
        const tag = std.meta.activeTag(expr);
        if (tag == .e_lambda) {
            try self.beginApplyLambdaSummary(walk, current, expr_idx, empty_args, ModuleEnv.nodeIdxFrom(expr_idx), .{ .apply_called_value = expr_idx });
        } else if (tag == .e_closure) {
            try self.beginApplyLambdaSummary(walk, current, expr.e_closure.lambda_idx, empty_args, ModuleEnv.nodeIdxFrom(expr_idx), .{ .apply_called_value = expr_idx });
        } else if (tag == .e_lookup_local) {
            const lookup = expr.e_lookup_local;
            if (local_callables.get(lookup.pattern_idx)) |lambda_idx| {
                try self.beginApplyLambdaSummary(walk, current, lambda_idx, empty_args, ModuleEnv.nodeIdxFrom(expr_idx), .{ .apply_called_value = expr_idx });
                return;
            }
            if (self.pattern_to_def.get(lookup.pattern_idx)) |def_idx| {
                if (self.lambdaFromDef(def_idx)) |lambda_idx| {
                    try self.beginApplyLambdaSummary(walk, current, lambda_idx, empty_args, ModuleEnv.nodeIdxFrom(expr_idx), .{ .apply_called_value = expr_idx });
                } else {
                    self.noteInvocation(current);
                }
                return;
            }
            _ = try current.addCalledPattern(self.allocator, lookup.pattern_idx);
        } else if (tag == .e_lookup_associated_resolved) {
            if (self.associatedLocalDef(expr.e_lookup_associated_resolved)) |def_idx| {
                if (self.lambdaFromDef(def_idx)) |lambda_idx| {
                    try self.beginApplyLambdaSummary(walk, current, lambda_idx, empty_args, ModuleEnv.nodeIdxFrom(expr_idx), .{ .apply_called_value = expr_idx });
                } else {
                    self.noteInvocation(current);
                }
            }
        } else if (tag == .e_lookup_external or tag == .e_hosted_lambda) {
            // Imports are acyclic: another module's function cannot demand
            // this module's values.
        } else {
            self.noteInvocation(current);
        }
    }

    /// Push every child of a span in reverse, so pops visit in source order.
    fn pushExprSpanReversed(self: *DemandAnalyzer, walk: *Walk, span: CIR.Expr.Span) std.mem.Allocator.Error!void {
        const exprs = self.cir.store.sliceExpr(span);
        var i = exprs.len;
        while (i > 0) {
            i -= 1;
            try walk.push(self.allocator, .{ .visit = exprs[i] });
        }
    }

    fn visitStmt(self: *DemandAnalyzer, walk: *Walk, current: *DemandSummary, stmt_idx: CIR.Statement.Idx) std.mem.Allocator.Error!void {
        switch (self.cir.store.statementKind(stmt_idx)) {
            .s_decl => {
                const decl = self.cir.store.statementView(stmt_idx).s_decl.decode();
                // Register the callable only after its RHS subtree walked.
                try walk.push(self.allocator, .{ .remember_local = .{ .pattern = decl.pattern, .expr = decl.expr } });
                try walk.push(self.allocator, .{ .visit_pattern = decl.pattern });
                try walk.push(self.allocator, .{ .visit = decl.expr });
            },
            .s_var => {
                const var_stmt = self.cir.store.statementView(stmt_idx).s_var.decode();
                try walk.push(self.allocator, .{ .remember_local = .{ .pattern = var_stmt.pattern_idx, .expr = var_stmt.expr } });
                try walk.push(self.allocator, .{ .visit_pattern = var_stmt.pattern_idx });
                try walk.push(self.allocator, .{ .visit = var_stmt.expr });
            },
            .s_var_uninitialized => {},
            .s_reassign => {
                const reassign = self.cir.store.statementView(stmt_idx).s_reassign.decode();
                try walk.push(self.allocator, .{ .visit_pattern = reassign.pattern_idx });
                try walk.push(self.allocator, .{ .visit = reassign.expr });
            },
            .s_dbg => try walk.push(self.allocator, .{ .visit = self.cir.store.statementView(stmt_idx).s_dbg.get(.expr) }),
            .s_expr => try walk.push(self.allocator, .{ .visit = self.cir.store.statementView(stmt_idx).s_expr.get(.expr) }),
            .s_expect => try walk.push(self.allocator, .{ .visit = self.cir.store.statementView(stmt_idx).s_expect.get(.body) }),
            .s_for => {
                const for_stmt = self.cir.store.statementView(stmt_idx).s_for.decode();
                try self.applyForLoopDispatch(walk, current, ModuleEnv.nodeIdxFrom(stmt_idx));
                try walk.push(self.allocator, .{ .visit = for_stmt.body });
                try walk.push(self.allocator, .{ .visit_pattern = for_stmt.patt });
                try walk.push(self.allocator, .{ .visit = for_stmt.expr });
            },
            inline .s_while, .s_infinite_loop, .s_breakable_loop => |kind| {
                const while_stmt = @field(self.cir.store.statementView(stmt_idx), @tagName(kind)).decode();
                try walk.push(self.allocator, .{ .visit = while_stmt.body });
                try walk.push(self.allocator, .{ .visit = while_stmt.cond });
            },
            .s_return => try walk.push(self.allocator, .{ .visit = self.cir.store.statementView(stmt_idx).s_return.get(.expr) }),
            .s_runtime_error => try self.pushExprSpanReversed(walk, self.cir.store.statementView(stmt_idx).s_runtime_error.get(.evaluated)),
            .s_import, .s_alias_decl, .s_nominal_decl, .s_where_alias_decl, .s_type_anno, .s_type_var_alias, .s_crash, .s_break => {},
        }
    }

    fn visitExpr(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        expr_idx: CIR.Expr.Idx,
        local_callables: *const LocalCallables,
    ) std.mem.Allocator.Error!void {
        try self.visitLiteralNode(walk, current, ModuleEnv.nodeIdxFrom(expr_idx));

        switch (self.cir.store.exprKind(expr_idx)) {
            .e_lookup_local => {
                const lookup = self.cir.store.exprView(expr_idx).e_lookup_local.decode();
                if (local_callables.get(lookup.pattern_idx)) |lambda_idx| {
                    try self.noteFnValue(walk, current, lambda_idx);
                } else if (self.pattern_to_def.get(lookup.pattern_idx)) |def_idx| {
                    try self.addGraphDep(current, def_idx);
                    if (self.lambdaFromDef(def_idx)) |lambda_idx| try self.noteFnValue(walk, current, lambda_idx);
                }
            },
            .e_lookup_associated_resolved => {
                const resolved = self.cir.store.exprView(expr_idx).e_lookup_associated_resolved.decode();
                if (self.associatedLocalDef(resolved)) |def_idx| {
                    try self.addGraphDep(current, def_idx);
                    if (self.lambdaFromDef(def_idx)) |lambda_idx| try self.noteFnValue(walk, current, lambda_idx);
                }
            },
            .e_call => {
                const call = self.cir.store.exprView(expr_idx).e_call.decode();
                // Operands first, then the target's summary applies—
                // pushed in reverse so pops run func, args, apply.
                try walk.push(self.allocator, .{ .apply_call_target = .{ .func = call.func, .args = call.args } });
                try self.pushExprSpanReversed(walk, call.args);
                try walk.push(self.allocator, .{ .visit = call.func });
            },
            .e_lambda => try self.noteFnValue(walk, current, expr_idx),
            .e_closure => {
                const closure = self.cir.store.exprView(expr_idx).e_closure.decode();
                for (self.cir.store.sliceCaptures(closure.captures)) |capture_idx| {
                    const capture = self.cir.store.getCapture(capture_idx);
                    if (self.pattern_to_def.get(capture.pattern_idx)) |def_idx| {
                        try self.addGraphDep(current, def_idx);
                    }
                }
                try self.noteFnValue(walk, current, closure.lambda_idx);
            },
            .e_if => {
                const if_expr = self.cir.store.exprView(expr_idx).e_if.decode();
                const branches = self.cir.store.sliceIfBranches(if_expr.branches);
                var i = branches.len;
                while (i > 0) {
                    i -= 1;
                    const branch = self.cir.store.getIfBranch(branches[i]);
                    try walk.push(self.allocator, .{ .visit = branch.cond });
                    try walk.push(self.allocator, .{ .visit = branch.body });
                }
                try walk.push(self.allocator, .{ .visit = if_expr.final_else });
            },
            .e_match => {
                const match_expr = self.cir.store.exprView(expr_idx).e_match.decode();
                try walk.push(self.allocator, .{ .visit = match_expr.cond });
                const branches = self.cir.store.sliceMatchBranches(match_expr.branches);
                var i = branches.len;
                while (i > 0) {
                    i -= 1;
                    const branch = self.cir.store.getMatchBranch(branches[i]);
                    try walk.push(self.allocator, .{ .visit = branch.value });
                    if (branch.guard) |guard_idx| {
                        try walk.push(self.allocator, .{ .visit = guard_idx });
                    }
                    const branch_patterns = self.cir.store.sliceMatchBranchPatterns(branch.patterns);
                    var pattern_i = branch_patterns.len;
                    while (pattern_i > 0) {
                        pattern_i -= 1;
                        const branch_pattern = self.cir.store.getMatchBranchPattern(branch_patterns[pattern_i]);
                        try walk.push(self.allocator, .{ .visit_pattern = branch_pattern.pattern });
                    }
                }
            },
            .e_list => try self.pushExprSpanReversed(walk, self.cir.store.exprView(expr_idx).e_list.get(.elems)),
            .e_record => {
                const record = self.cir.store.exprView(expr_idx).e_record.decode();
                const fields = self.cir.store.sliceRecordFields(record.fields);
                var i = fields.len;
                while (i > 0) {
                    i -= 1;
                    const field = self.cir.store.getRecordField(fields[i]);
                    try walk.push(self.allocator, .{ .visit = field.value });
                }
                if (record.ext) |ext_idx| try walk.push(self.allocator, .{ .visit = ext_idx });
            },
            .e_field_access => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_field_access.get(.receiver) }),
            .e_method_call => {
                const call = self.cir.store.exprView(expr_idx).e_method_call.decode();
                try self.pushExprSpanReversed(walk, call.args);
                try walk.push(self.allocator, .{ .visit = call.receiver });
            },
            .e_dispatch_call => {
                const call = self.cir.store.exprView(expr_idx).e_dispatch_call.decode();
                try self.applyExprDispatch(walk, current, expr_idx, call.constraint_fn_var);
                try self.pushExprSpanReversed(walk, call.args);
                try walk.push(self.allocator, .{ .visit = call.receiver });
            },
            .e_interpolation => {
                const interpolation = self.cir.store.exprView(expr_idx).e_interpolation.decode();
                if (interpolation.constraint_fn_var) |fn_var| try self.applyDispatchRequirement(walk, current, fn_var, null);
                if (interpolation.assembler_fn_var) |fn_var| try self.applyDispatchRequirement(walk, current, fn_var, null);
                try walk.push(self.allocator, .{ .visit = interpolation.first });
                try self.pushExprSpanReversed(walk, interpolation.parts);
            },
            .e_structural_eq => {
                const eq = self.cir.store.exprView(expr_idx).e_structural_eq.decode();
                try self.applyIntroducedDispatches(walk, current, expr_idx);
                try walk.push(self.allocator, .{ .visit = eq.lhs });
                try walk.push(self.allocator, .{ .visit = eq.rhs });
            },
            .e_structural_hash => {
                const h = self.cir.store.exprView(expr_idx).e_structural_hash.decode();
                try self.applyIntroducedDispatches(walk, current, expr_idx);
                try walk.push(self.allocator, .{ .visit = h.value });
                try walk.push(self.allocator, .{ .visit = h.hasher });
            },
            .e_method_eq => {
                const eq = self.cir.store.exprView(expr_idx).e_method_eq.decode();
                try self.applyExprDispatch(walk, current, expr_idx, eq.constraint_fn_var);
                try walk.push(self.allocator, .{ .visit = eq.lhs });
                try walk.push(self.allocator, .{ .visit = eq.rhs });
            },
            .e_type_method_call => {
                const call = self.cir.store.exprView(expr_idx).e_type_method_call.decode();
                // Method bindings are final once checking has run.
                if (self.foreign != null) {
                    if (self.cir.lookupMethodBindingForOwnerConst(call.type_dispatch_stmt, call.method_name)) |binding| {
                        try self.applyMethodBinding(walk, current, binding.def_idx);
                    }
                }
                try self.pushExprSpanReversed(walk, call.args);
            },
            .e_type_dispatch_call => {
                const call = self.cir.store.exprView(expr_idx).e_type_dispatch_call.decode();
                try self.applyExprDispatch(walk, current, expr_idx, call.constraint_fn_var);
                try self.pushExprSpanReversed(walk, call.args);
            },
            .e_tuple_access => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_tuple_access.get(.tuple) }),
            .e_tuple => try self.pushExprSpanReversed(walk, self.cir.store.exprView(expr_idx).e_tuple.get(.elems)),
            .e_binop => {
                const binop = self.cir.store.exprView(expr_idx).e_binop.decode();
                try walk.push(self.allocator, .{ .visit = binop.lhs });
                try walk.push(self.allocator, .{ .visit = binop.rhs });
            },
            .e_unary_minus => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_unary_minus.get(.expr) }),
            .e_block => {
                const block = self.cir.store.exprView(expr_idx).e_block.decode();
                try walk.push(self.allocator, .{ .visit = block.final_expr });
                const stmts = self.cir.store.sliceStatements(block.stmts);
                var i = stmts.len;
                while (i > 0) {
                    i -= 1;
                    try walk.push(self.allocator, .{ .visit_stmt = stmts[i] });
                }
            },
            .e_tag => try self.pushExprSpanReversed(walk, self.cir.store.exprView(expr_idx).e_tag.get(.args)),
            .e_nominal => {
                const nominal = self.cir.store.exprView(expr_idx).e_nominal.decode();
                // A local construction that omits declared defaulted fields
                // materializes those defaults here, so the omitted defaults'
                // expressions contribute this walk's demands: explicit
                // omission edges, mirroring DefaultCycles' cycle graph via
                // the shared enumeration (design.md "Defaulted Fields").
                // DefaultCycles runs before any demand graph is built and
                // drops every name-resolvable cyclic default, so the
                // omission relation walked here is acyclic and the walk
                // terminates; `walk.seen_defaults` dedups the pushes so
                // shared defaults don't re-walk with product growth.
                var omissions = default_omissions.omittedDefaults(self.cir, nominal.nominal_type_decl, nominal.backing_expr);
                while (omissions.next()) |omitted| {
                    const entry = try walk.seen_defaults.getOrPut(omitted.default_expr);
                    if (entry.found_existing) continue;
                    try walk.push(self.allocator, .{ .visit = omitted.default_expr });
                }
                try walk.push(self.allocator, .{ .visit = nominal.backing_expr });
            },
            .e_run_low_level => try self.pushExprSpanReversed(walk, self.cir.store.exprView(expr_idx).e_run_low_level.get(.args)),
            // A foreign construction's omitted defaults live in the foreign
            // module and are that module's own compile-time roots; only the
            // supplied values contribute local demands.
            .e_nominal_external => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_nominal_external.get(.backing_expr) }),
            .e_deferred_import_ref => {
                const deferred = self.cir.store.exprView(expr_idx).e_deferred_import_ref.decode();
                if (deferred.backing) |backing| try walk.push(self.allocator, .{ .visit = backing.expr });
            },
            .e_dbg => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_dbg.get(.expr) }),
            .e_expect_err => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_expect_err.get(.expr) }),
            .e_expect => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_expect.get(.body) }),
            .e_return => try walk.push(self.allocator, .{ .visit = self.cir.store.exprView(expr_idx).e_return.get(.expr) }),
            .e_break => {},
            .e_for => {
                const for_expr = self.cir.store.exprView(expr_idx).e_for.decode();
                try self.applyForLoopDispatch(walk, current, ModuleEnv.nodeIdxFrom(expr_idx));
                try walk.push(self.allocator, .{ .visit = for_expr.body });
                try walk.push(self.allocator, .{ .visit_pattern = for_expr.patt });
                try walk.push(self.allocator, .{ .visit = for_expr.expr });
            },
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str,
            .e_str_segment,
            .e_bytes_literal,
            .e_empty_list,
            .e_empty_record,
            .e_zero_argument_tag,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_hosted_lambda,
            .e_lookup_external,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_required,
            .e_crash,
            => {},
            .e_runtime_error => try self.pushExprSpanReversed(walk, self.cir.store.exprView(expr_idx).e_runtime_error.get(.evaluated)),
        }
    }

    fn pushPatternSpanReversed(self: *DemandAnalyzer, walk: *Walk, span: CIR.Pattern.Span) std.mem.Allocator.Error!void {
        const patterns = self.cir.store.slicePatterns(span);
        var i = patterns.len;
        while (i > 0) {
            i -= 1;
            try walk.push(self.allocator, .{ .visit_pattern = patterns[i] });
        }
    }

    fn visitPattern(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        pattern_idx: CIR.Pattern.Idx,
    ) std.mem.Allocator.Error!void {
        try self.visitLiteralNode(walk, current, ModuleEnv.nodeIdxFrom(pattern_idx));

        switch (self.cir.store.patternKind(pattern_idx)) {
            .as => try walk.push(self.allocator, .{ .visit_pattern = self.cir.store.patternView(pattern_idx).as.get(.pattern) }),
            .applied_tag => try self.pushPatternSpanReversed(walk, self.cir.store.patternView(pattern_idx).applied_tag.get(.args)),
            .nominal => try walk.push(self.allocator, .{ .visit_pattern = self.cir.store.patternView(pattern_idx).nominal.get(.backing_pattern) }),
            .nominal_external => try walk.push(self.allocator, .{ .visit_pattern = self.cir.store.patternView(pattern_idx).nominal_external.get(.backing_pattern) }),
            .deferred_import_ref => try walk.push(self.allocator, .{ .visit_pattern = self.cir.store.patternView(pattern_idx).deferred_import_ref.get(.backing_pattern) }),
            .record_destructure => {
                const record = self.cir.store.patternView(pattern_idx).record_destructure.decode();
                const destructs = self.cir.store.sliceRecordDestructs(record.destructs);
                var i = destructs.len;
                while (i > 0) {
                    i -= 1;
                    const destruct = self.cir.store.getRecordDestruct(destructs[i]);
                    try walk.push(self.allocator, .{ .visit_pattern = destruct.kind.toPatternIdx() });
                }
            },
            .list => {
                const list = self.cir.store.patternView(pattern_idx).list.decode();
                if (list.rest_info) |rest| {
                    if (rest.pattern) |rest_pattern| {
                        try walk.push(self.allocator, .{ .visit_pattern = rest_pattern });
                    }
                }
                try self.pushPatternSpanReversed(walk, list.patterns);
            },
            .tuple => try self.pushPatternSpanReversed(walk, self.cir.store.patternView(pattern_idx).tuple.get(.patterns)),
            .str_interpolation => {
                const str = self.cir.store.patternView(pattern_idx).str_interpolation.decode();
                for (0..str.steps.span.len) |offset| {
                    const step = self.cir.store.getStrPatternStep(str.steps, @intCast(offset));
                    if (step.capture) |capture| {
                        try walk.push(self.allocator, .{ .visit_pattern = capture });
                    }
                }
            },
            .assign,
            .var_assign,
            .num_literal,
            .num_from_numeral_literal,
            .small_dec_literal,
            .dec_literal,
            .frac_f32_literal,
            .frac_f64_literal,
            .str_literal,
            .underscore,
            .runtime_error,
            => {},
        }
    }

    fn visitLiteralNode(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        node_idx: CIR.Node.Idx,
    ) std.mem.Allocator.Error!void {
        const plan = self.cir.store.literalDispatchPlanForNode(node_idx) orelse return;
        switch (plan.dispatchResolution()) {
            .custom_dispatch, .specialization_dispatch => {},
            .unresolved, .builtin_direct, .checked_error => return,
        }
        try self.applyDispatchRequirement(walk, current, plan.fnVar().?, null);
    }

    fn applyDispatchRequirement(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        source_fn_var: Var,
        demand_node: ?CIR.Node.Idx,
    ) std.mem.Allocator.Error!void {
        switch (try self.dispatchRequirementTarget(source_fn_var, demand_node)) {
            .targets => |closure| {
                if (closure.foreign_invokes) current.invokes = true;
                for (closure.locals) |target_def| {
                    const lambda_idx = self.lambdaFromDef(target_def) orelse continue;
                    try walk.push(self.allocator, .{ .apply_dispatch_target = lambda_idx });
                }
            },
            .requirement => |fn_var| _ = try current.addDispatchRequirement(self.allocator, fn_var),
        }
    }

    /// Apply one selected target method's summary to `current`. A selected
    /// method's parameters are not resolved against the dispatch's operands:
    /// a called parameter stays an unresolved call, which invokes whatever it
    /// is given. `retry` is this item itself, so a summary lambda whose
    /// summary is not computed yet gets its own job first rather than being
    /// walked inline by every dispatch that selects it.
    fn applyDispatchTarget(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        lambda_idx: CIR.Expr.Idx,
        retry: WalkItem,
    ) std.mem.Allocator.Error!void {
        const no_source_args = CIR.Expr.Span{ .span = base.DataSpan.empty() };
        try self.beginApplyLambdaSummary(walk, current, lambda_idx, no_source_args, null, retry);
    }

    /// Apply the dispatch an expression makes. A derived comparison or hash
    /// evaluates its components' dispatches.
    fn applyExprDispatch(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        expr_idx: CIR.Expr.Idx,
        fn_var: Var,
    ) std.mem.Allocator.Error!void {
        try self.applyDispatchRequirement(walk, current, fn_var, null);
        if (self.derived_comparisons.count() == 0) return;
        if (!self.derived_comparisons.contains(self.cir.types.resolveVar(fn_var).var_)) return;
        try self.applyIntroducedDispatches(walk, current, expr_idx);
    }

    /// Apply every dispatch derived for a derived comparison or hash, which
    /// selects no method of its own: its components are found through the
    /// expression they serve.
    fn applyIntroducedDispatches(
        self: *DemandAnalyzer,
        walk: *Walk,
        current: *DemandSummary,
        expr_idx: CIR.Expr.Idx,
    ) std.mem.Allocator.Error!void {
        const roots = self.dispatch_by_intro.get(expr_idx) orelse return;
        for (roots.items) |root| try self.applyDispatchRequirement(walk, current, root, null);
    }

    const DispatchTarget = union(enum) {
        /// The requirement resolved to these targets.
        targets: DispatchClosure,
        /// The dispatch's callable var, still polymorphic here.
        requirement: Var,
    };

    /// Resolve one dispatch requirement at `demand_node` into the local
    /// definitions its selected targets and their derived dispatches name.
    fn dispatchRequirementTarget(
        self: *DemandAnalyzer,
        source_fn_var: Var,
        demand_node: ?CIR.Node.Idx,
    ) std.mem.Allocator.Error!DispatchTarget {
        const fn_var = if (demand_node) |node|
            self.translateDispatchRequirement(source_fn_var, node)
        else
            source_fn_var;
        const fn_root = self.cir.types.resolveVar(fn_var).var_;
        const root_resolution = self.resolved_dispatch.getPtr(fn_root) orelse return .{ .requirement = fn_var };
        if (!root_resolution.resolved) return .{ .requirement = fn_var };
        if (root_resolution.children.items.len == 0) {
            return .{ .targets = .{ .locals = root_resolution.locals.items, .foreign_invokes = root_resolution.foreign_invokes } };
        }
        if (self.dispatch_closures.get(fn_root)) |closure| return .{ .targets = closure };

        var locals = std.ArrayListUnmanaged(CIR.Def.Idx).empty;
        errdefer locals.deinit(self.allocator);
        var foreign_invokes = false;
        var pending = std.ArrayListUnmanaged(Var).empty;
        defer pending.deinit(self.allocator);
        var seen = std.AutoHashMapUnmanaged(Var, void).empty;
        defer seen.deinit(self.allocator);
        try pending.append(self.allocator, fn_root);
        while (pending.pop()) |root| {
            if ((try seen.getOrPut(self.allocator, root)).found_existing) continue;
            const resolution = self.resolved_dispatch.get(root) orelse continue;
            if (resolution.foreign_invokes) foreign_invokes = true;
            for (resolution.locals.items) |target_def| {
                for (locals.items) |existing| {
                    if (existing == target_def) break;
                } else {
                    try locals.append(self.allocator, target_def);
                }
            }
            try pending.appendSlice(self.allocator, resolution.children.items);
        }
        const closure = DispatchClosure{ .locals = try locals.toOwnedSlice(self.allocator), .foreign_invokes = foreign_invokes };
        errdefer self.allocator.free(closure.locals);
        try self.dispatch_closures.put(self.allocator, fn_root, closure);
        return .{ .targets = closure };
    }

    fn translateDispatchRequirement(
        self: *const DemandAnalyzer,
        fn_var: Var,
        demand_node: CIR.Node.Idx,
    ) Var {
        const record_index = self.scheme_use_by_node.get(demand_node) orelse return fn_var;
        const record = self.cir.scheme_uses.items()[record_index];
        const pairs = self.cir.scheme_use_pairs.items()[record.pairs_start .. record.pairs_start + record.pairs_len];
        const old_root = self.cir.types.resolveVar(fn_var).var_;
        for (pairs) |pair| {
            if (self.cir.types.resolveVar(@fromBackingInt(@intCast(pair.old_var))).var_ == old_root) {
                return @fromBackingInt(@intCast(pair.fresh_var));
            }
        }
        return fn_var;
    }

    fn callArgForPattern(
        self: *DemandAnalyzer,
        lambda_idx: CIR.Expr.Idx,
        call_args: CIR.Expr.Span,
        pattern_idx: CIR.Pattern.Idx,
    ) ?CIR.Expr.Idx {
        const lambda_expr = self.cir.store.exprAs(lambda_idx, .e_lambda) orelse return null;

        const args = self.cir.store.slicePatterns(lambda_expr.args);
        const call_arg_exprs = self.cir.store.sliceExpr(call_args);
        const arg_count = @min(args.len, call_arg_exprs.len);
        for (args[0..arg_count], call_arg_exprs[0..arg_count]) |arg_pattern, arg_expr| {
            if (self.patternBinds(arg_pattern, pattern_idx)) return arg_expr;
        }
        return null;
    }

    fn patternBinds(self: *DemandAnalyzer, root: CIR.Pattern.Idx, needle: CIR.Pattern.Idx) bool {
        if (root == needle) return true;

        var stack_allocator_state_buffer: [2048]u8 align(@alignOf(usize)) = undefined;
        var stack_allocator_state = std.heap.BufferFirstAllocator.init(&stack_allocator_state_buffer, self.allocator);
        const stack_allocator = stack_allocator_state.allocator();
        var pending: std.ArrayList(CIR.Pattern.Idx) = .empty;
        defer pending.deinit(stack_allocator);

        pending.append(stack_allocator, root) catch return false;
        while (pending.pop()) |current| {
            if (current == needle) return true;
            appendChildPatterns(self.cir, current, &pending, stack_allocator) catch return false;
        }

        return false;
    }
};

/// Append the patterns nested directly inside `pattern_idx`.
fn appendChildPatterns(
    cir: *const ModuleEnv,
    pattern_idx: CIR.Pattern.Idx,
    out: *std.ArrayList(CIR.Pattern.Idx),
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    switch (cir.store.patternKind(pattern_idx)) {
        .as => try out.append(allocator, cir.store.patternView(pattern_idx).as.get(.pattern)),
        .applied_tag => {
            const tag = cir.store.patternView(pattern_idx).applied_tag.decode();
            for (cir.store.slicePatterns(tag.args)) |arg| {
                try out.append(allocator, arg);
            }
        },
        inline .nominal, .nominal_external, .deferred_import_ref => |kind| try out.append(allocator, @field(cir.store.patternView(pattern_idx), @tagName(kind)).get(.backing_pattern)),
        .record_destructure => {
            const record = cir.store.patternView(pattern_idx).record_destructure.decode();
            for (cir.store.sliceRecordDestructs(record.destructs)) |destruct_idx| {
                const destruct = cir.store.getRecordDestruct(destruct_idx);
                try out.append(allocator, destruct.kind.toPatternIdx());
            }
        },
        .list => {
            const list = cir.store.patternView(pattern_idx).list.decode();
            for (cir.store.slicePatterns(list.patterns)) |item| {
                try out.append(allocator, item);
            }
            if (list.rest_info) |rest| {
                if (rest.pattern) |rest_pattern| {
                    try out.append(allocator, rest_pattern);
                }
            }
        },
        .tuple => {
            const tuple = cir.store.patternView(pattern_idx).tuple.decode();
            for (cir.store.slicePatterns(tuple.patterns)) |item| {
                try out.append(allocator, item);
            }
        },
        .str_interpolation => {
            const str = cir.store.patternView(pattern_idx).str_interpolation.decode();
            for (0..str.steps.span.len) |offset| {
                const step = cir.store.getStrPatternStep(str.steps, @intCast(offset));
                if (step.capture) |capture| {
                    try out.append(allocator, capture);
                }
            }
        },
        .assign,
        .var_assign,
        .num_literal,
        .num_from_numeral_literal,
        .small_dec_literal,
        .dec_literal,
        .frac_f32_literal,
        .frac_f64_literal,
        .str_literal,
        .underscore,
        .runtime_error,
        => {},
    }
}

/// Append every binder pattern (`assign` or `as`) inside `root`, `root`
/// itself included, in a deterministic order.
///
/// The walk is an explicit worklist (zero-recursion policy).
pub fn appendPatternBinders(
    cir: *const ModuleEnv,
    root: CIR.Pattern.Idx,
    out: *std.ArrayList(CIR.Pattern.Idx),
    scratch: *std.ArrayList(CIR.Pattern.Idx),
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    scratch.clearRetainingCapacity();
    try scratch.append(allocator, root);
    while (scratch.pop()) |pattern_idx| {
        if (patternBindsName(cir.store.getPattern(pattern_idx))) {
            try out.append(allocator, pattern_idx);
        }
        try appendChildPatterns(cir, pattern_idx, scratch, allocator);
    }
}

/// Whether a pattern node itself binds a name (nested binders aside).
fn patternBindsName(pattern: CIR.Pattern) bool {
    return switch (pattern) {
        .assign, .var_assign, .as => true,
        .applied_tag,
        .nominal,
        .nominal_external,
        .deferred_import_ref,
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
        => false,
    };
}

/// Map every name a def's pattern binds to that def. A def whose pattern
/// destructures its right-hand side binds several names, and a reference to
/// any of them is a reference to the def that computes the whole value, so
/// each one must resolve to the def for the name-reference graph to see the
/// dependency (and any cycle) it creates.
fn mapDefBinderPatterns(
    cir: *const ModuleEnv,
    pattern_to_def: *collections.DenseMap(CIR.Pattern.Idx, CIR.Def.Idx),
    def_idx: CIR.Def.Idx,
    binders: *std.ArrayList(CIR.Pattern.Idx),
    scratch: *std.ArrayList(CIR.Pattern.Idx),
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    binders.clearRetainingCapacity();
    try appendPatternBinders(cir, cir.store.getDef(def_idx).pattern, binders, scratch, allocator);
    for (binders.items) |binder| {
        try pattern_to_def.put(binder, def_idx);
    }
}

/// Build the strict-demand graph among one binding group's definitions
/// before the group is checked. Every demand edge is a name reference, so a
/// strict value cycle lies within one binding group; `reachable_defs` are the
/// group's definitions and every definition they reference, directly or not,
/// whose bodies decide what the group's calls demand. Nothing is known yet of
/// dispatch targets or of what imported functions invoke, so dispatches are
/// leaves and function values are left out; the cycles found are those that
/// need neither (`buildCheckedDependencyGraph` finds the rest).
pub fn buildUncheckedGroupDependencyGraph(
    cir: *const ModuleEnv,
    reachable_defs: []const CIR.Def.Idx,
    group_defs: []const CIR.Def.Idx,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!DependencyGraph {
    var graph = try DependencyGraph.init(allocator, group_defs);
    errdefer graph.deinit();

    var analyzer = try DemandAnalyzer.init(cir, reachable_defs, group_defs, &.{}, null, allocator);
    defer analyzer.deinit();

    try analyzer.computeSummaries();
    analyzer.walked_value_lambdas.clearRetainingCapacity();

    for (group_defs) |def_idx| {
        var deps = DemandSummary{};
        defer deps.deinit(allocator);

        try analyzer.collectDefDependencies(def_idx, &deps);
        try analyzer.expandDeps(&deps);

        var dep_iter = deps.deps.keyIterator();
        while (dep_iter.next()) |dep_def_idx| {
            try graph.addEdge(def_idx, dep_def_idx.*);
        }
    }

    try graph.finish();
    return graph;
}

/// A value definition whose demand can invoke a function value it does not
/// name, with the expansion of its demand kept to continue.
const Invoker = struct {
    index: u32,
    expansion: DemandAnalyzer.Expansion,
};

/// `read_by` for a definition no invoker has read yet.
const no_reader = std.math.maxInt(u32);

/// Build the strict-demand graph after checking. This is the same demand
/// analysis `buildUncheckedGroupDependencyGraph` runs, over every definition
/// and with checker-produced inputs: the selected
/// dispatch targets, and what imported functions can invoke. With them,
/// function values demand their bodies wherever their holder can invoke a
/// function value it does not name (design.md "Function Values In Strict
/// Demand"), and a value that reads another value holds every function value
/// the read one holds.
pub fn buildCheckedDependencyGraph(
    cir: *const ModuleEnv,
    all_defs: CIR.Def.Span,
    resolved_dispatch_targets: []const ResolvedDispatchTarget,
    foreign: ForeignCallees,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!CheckedDemand {
    const defs_slice = cir.store.sliceDefs(all_defs);
    var graph = try DependencyGraph.init(allocator, defs_slice);
    errdefer graph.deinit();
    var invoking_defs = std.ArrayList(CIR.Def.Idx).empty;
    errdefer invoking_defs.deinit(allocator);

    var analyzer = try DemandAnalyzer.init(cir, defs_slice, defs_slice, resolved_dispatch_targets, foreign, allocator);
    defer analyzer.deinit();

    try analyzer.computeSummaries();
    analyzer.walked_value_lambdas.clearRetainingCapacity();

    const demands = try allocator.alloc(DemandSummary, defs_slice.len);
    for (demands) |*demand| demand.* = .{};
    defer {
        for (demands) |*demand| demand.deinit(allocator);
        allocator.free(demands);
    }
    var position = std.AutoHashMapUnmanaged(CIR.Def.Idx, u32).empty;
    defer position.deinit(allocator);
    try position.ensureTotalCapacity(allocator, @intCast(defs_slice.len));
    for (defs_slice, 0..) |def_idx, index| position.putAssumeCapacity(def_idx, @intCast(index));
    const is_value = try allocator.alloc(bool, defs_slice.len);
    defer allocator.free(is_value);
    var invokers = std.ArrayList(Invoker).empty;
    defer {
        for (invokers.items) |*invoker| invoker.expansion.deinit(allocator);
        invokers.deinit(allocator);
    }
    for (defs_slice, demands, is_value, 0..) |def_idx, *demand, *value, index| {
        try analyzer.collectDefDependencies(def_idx, demand);
        value.* = analyzer.lambdaFromDef(def_idx) == null;
        var expansion = DemandAnalyzer.Expansion.init(allocator);
        var kept = false;
        defer if (!kept) expansion.deinit(allocator);
        try analyzer.startExpansion(demand, &expansion);
        try analyzer.drainExpansion(demand, &expansion, null);
        if (value.* and demand.invokes) {
            try invokers.append(allocator, .{ .index = @intCast(index), .expansion = expansion });
            kept = true;
        }
    }

    // A value read by another value hands it every function value it holds,
    // and a value that can invoke a function value it does not name reaches
    // the bodies of all it holds. Only those bodies' demands become edges,
    // so only a value that invokes gathers what it holds: everything held by
    // the values it reads, directly or through other values, and by the
    // bodies it then reaches.
    const read_by = try allocator.alloc(u32, defs_slice.len);
    defer allocator.free(read_by);
    @memset(read_by, no_reader);
    var pending_reads = std.ArrayList(u32).empty;
    defer pending_reads.deinit(allocator);
    var new_deps = std.ArrayList(CIR.Def.Idx).empty;
    defer new_deps.deinit(allocator);
    for (invokers.items) |*invoker| {
        const demand = &demands[invoker.index];
        read_by[invoker.index] = invoker.index;
        var dep_iter = demand.deps.keyIterator();
        while (dep_iter.next()) |dep| try pending_reads.append(allocator, position.get(dep.*).?);
        while (pending_reads.items.len != 0) {
            while (pending_reads.pop()) |read| {
                if (!is_value[read] or read_by[read] == invoker.index) continue;
                read_by[read] = invoker.index;
                var values = demands[read].fn_values.keyIterator();
                while (values.next()) |fn_value| {
                    if (try demand.addFnValue(allocator, fn_value.*)) try invoker.expansion.pending.append(allocator, fn_value.*);
                }
                var read_deps = demands[read].deps.keyIterator();
                while (read_deps.next()) |dep| try pending_reads.append(allocator, position.get(dep.*).?);
            }
            new_deps.clearRetainingCapacity();
            try analyzer.drainExpansion(demand, &invoker.expansion, &new_deps);
            for (new_deps.items) |dep| try pending_reads.append(allocator, position.get(dep).?);
        }
    }

    var invoking = try analyzer.invokingLambdas();
    defer invoking.deinit(allocator);
    for (defs_slice, demands) |def_idx, *demand| {
        var dep_iter = demand.deps.keyIterator();
        while (dep_iter.next()) |dep_def_idx| {
            try graph.addEdge(def_idx, dep_def_idx.*);
        }
        if (analyzer.defInvokes(def_idx, &invoking)) try invoking_defs.append(allocator, def_idx);
    }
    std.mem.sort(CIR.Def.Idx, invoking_defs.items, {}, struct {
        fn lessThan(_: void, a: CIR.Def.Idx, b: CIR.Def.Idx) bool {
            return @backingInt(a) < @backingInt(b);
        }
    }.lessThan);

    try graph.finish();
    return .{ .graph = graph, .invoking_defs = invoking_defs };
}

/// Tarjan's algorithm for finding strongly connected components
pub fn computeSCCs(
    graph: *const DependencyGraph,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!EvaluationOrder {
    var state = TarjanState.init(allocator);
    defer state.deinit();

    // Run DFS from each unvisited node
    for (graph.nodes) |node| {
        if (!state.visited.contains(node)) {
            try state.strongConnect(graph, node);
        }
    }

    // Note: state.sccs is already in topological order (dependencies before dependents)
    // because Tarjan's algorithm adds SCCs in post-order of DFS traversal.
    // When we follow edges from A to B (A depends on B), B finishes first,
    // so B's SCC is added before A's SCC.

    const sccs = try state.sccs.toOwnedSlice(allocator);
    errdefer {
        for (sccs) |scc| allocator.free(scc.defs);
        allocator.free(sccs);
    }

    return EvaluationOrder{
        .sccs = sccs,
        .allocator = allocator,
    };
}

/// The checker's resolution of associated values named through local type
/// declarations, for `collectNameReferences`.
pub const AssociatedLocalTargets = struct {
    context: *anyopaque,
    /// The def the lookup names among those the caller orders, or null when
    /// it names anything else or nothing.
    def: *const fn (
        context: *anyopaque,
        lookup: @FieldType(CIR.Expr, "e_lookup_associated_local"),
    ) std.mem.Allocator.Error!?CIR.Def.Idx,
};

/// Which name references of an expression `collectNameReferences` collects.
const NameReferenceScope = enum {
    /// Every reference in the expression's tree.
    all,
    /// Those outside every lambda body, which evaluating the expression reads
    /// whether or not anything calls a function it builds.
    outside_lambdas,
};

/// Collect every def of `pattern_to_def` referenced anywhere in `root_expr`'s
/// expression tree—including nested blocks and, for `.all`, lambda
/// bodies—into `out` (deduplicated).
///
/// This is the *name-reference* relation used to order type checking, not the
/// demand relation used to order compile-time constant evaluation: a reference
/// under an uncalled lambda still creates an edge here, because checking the
/// def's body needs the referenced def's type regardless of whether evaluation
/// would ever demand its value.
///
/// Type-qualified method calls (`U.method(..)`) resolve their owner statement
/// during canonicalization, so their target defs are statically known and
/// contribute edges too. Value-receiver dispatch (`u.method()`) is inherently
/// type-directed and contributes no edge; the checker discovers those
/// dependencies during inference and resolves them at group boundaries.
///
/// A local nominal construction that omits declared defaulted fields also
/// walks those defaults' expressions (the checker materializes the default at
/// the construction site, so checking this def needs the default's referenced
/// defs checked first). `scratch_seen_defaults` dedups those pushes per call:
/// unlike the tree structure, a default expression is shared across
/// construction sites—and because this walk enters lambda bodies, an
/// un-deduped push could revisit a construction of the same declaration
/// through a lambda-valued default (a shape DefaultCycles deliberately keeps:
/// materializing it only creates the closure).
///
/// An associated value named through a local type declaration
/// (`Alias.method`) names a def only once the declaration's transparent
/// aliases are resolved. The checker owns that resolution and supplies it as
/// `associated_targets`, so the reference contributes the same edge naming
/// the def directly would.
///
/// The walk is an explicit worklist (zero-recursion policy).
pub fn collectNameReferences(
    cir: *const ModuleEnv,
    pattern_to_def: *const collections.DenseMap(CIR.Pattern.Idx, CIR.Def.Idx),
    associated_targets: AssociatedLocalTargets,
    root_expr: CIR.Expr.Idx,
    scope: NameReferenceScope,
    out: *collections.DenseMap(CIR.Def.Idx, void),
    scratch_stack: *std.ArrayList(CIR.Expr.Idx),
    scratch_seen_defaults: *collections.DenseMap(CIR.Expr.Idx, void),
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    scratch_stack.clearRetainingCapacity();
    scratch_seen_defaults.clearRetainingCapacity();
    try scratch_stack.append(allocator, root_expr);

    while (scratch_stack.pop()) |expr_idx| {
        // A literal-only subtree names no definition
        // (`NodeStore.exprIsLiteralOnly`).
        if (cir.store.exprIsLiteralOnly(expr_idx)) continue;
        switch (cir.store.exprKind(expr_idx)) {
            .e_lookup_local => {
                const lookup = cir.store.exprView(expr_idx).e_lookup_local.decode();
                if (pattern_to_def.get(lookup.pattern_idx)) |def_idx| {
                    try out.put(def_idx, {});
                }
            },
            .e_type_method_call => {
                const call = cir.store.exprView(expr_idx).e_type_method_call.decode();
                if (cir.lookupMethodBindingForOwnerConst(call.type_dispatch_stmt, call.method_name)) |binding| {
                    try out.put(binding.def_idx, {});
                }
                for (cir.store.sliceExpr(call.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_type_dispatch_call => {
                const call = cir.store.exprView(expr_idx).e_type_dispatch_call.decode();
                switch (call.owner) {
                    .statement => |stmt| if (cir.lookupMethodBindingForOwnerConst(stmt, call.method_name)) |binding| {
                        try out.put(binding.def_idx, {});
                    },
                    .dispatcher => {},
                }
                for (cir.store.sliceExpr(call.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_lambda => switch (scope) {
                .all => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_lambda.get(.body)),
                .outside_lambdas => {},
            },
            // A captured binder is one the closure's body names.
            .e_closure => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_closure.get(.lambda_idx)),
            .e_call => {
                const call = cir.store.exprView(expr_idx).e_call.decode();
                try scratch_stack.append(allocator, call.func);
                for (cir.store.sliceExpr(call.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_if => {
                const if_expr = cir.store.exprView(expr_idx).e_if.decode();
                try scratch_stack.append(allocator, if_expr.final_else);
                for (cir.store.sliceIfBranches(if_expr.branches)) |branch_idx| {
                    const branch = cir.store.getIfBranch(branch_idx);
                    try scratch_stack.append(allocator, branch.cond);
                    try scratch_stack.append(allocator, branch.body);
                }
            },
            .e_match => {
                const match_expr = cir.store.exprView(expr_idx).e_match.decode();
                try scratch_stack.append(allocator, match_expr.cond);
                for (cir.store.sliceMatchBranches(match_expr.branches)) |branch_idx| {
                    const branch = cir.store.getMatchBranch(branch_idx);
                    if (branch.guard) |guard_idx| try scratch_stack.append(allocator, guard_idx);
                    try scratch_stack.append(allocator, branch.value);
                }
            },
            .e_list => {
                const list = cir.store.exprView(expr_idx).e_list.decode();
                for (cir.store.sliceExpr(list.elems)) |elem| try scratch_stack.append(allocator, elem);
            },
            .e_record => {
                const record = cir.store.exprView(expr_idx).e_record.decode();
                if (record.ext) |ext_idx| try scratch_stack.append(allocator, ext_idx);
                for (cir.store.sliceRecordFields(record.fields)) |field_idx| {
                    const field = cir.store.getRecordField(field_idx);
                    try scratch_stack.append(allocator, field.value);
                }
            },
            .e_field_access => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_field_access.get(.receiver)),
            inline .e_method_call, .e_dispatch_call => |kind| {
                const call = @field(cir.store.exprView(expr_idx), @tagName(kind)).decode();
                try scratch_stack.append(allocator, call.receiver);
                for (cir.store.sliceExpr(call.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_interpolation => {
                const interpolation = cir.store.exprView(expr_idx).e_interpolation.decode();
                try scratch_stack.append(allocator, interpolation.first);
                for (cir.store.sliceExpr(interpolation.parts)) |part| try scratch_stack.append(allocator, part);
            },
            .e_structural_eq => {
                const eq = cir.store.exprView(expr_idx).e_structural_eq.decode();
                try scratch_stack.append(allocator, eq.lhs);
                try scratch_stack.append(allocator, eq.rhs);
            },
            .e_structural_hash => {
                const h = cir.store.exprView(expr_idx).e_structural_hash.decode();
                try scratch_stack.append(allocator, h.hasher);
                try scratch_stack.append(allocator, h.value);
            },
            .e_method_eq => {
                const eq = cir.store.exprView(expr_idx).e_method_eq.decode();
                try scratch_stack.append(allocator, eq.lhs);
                try scratch_stack.append(allocator, eq.rhs);
            },
            .e_tuple_access => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_tuple_access.get(.tuple)),
            .e_tuple => {
                const tuple = cir.store.exprView(expr_idx).e_tuple.decode();
                for (cir.store.sliceExpr(tuple.elems)) |elem| try scratch_stack.append(allocator, elem);
            },
            .e_binop => {
                const binop = cir.store.exprView(expr_idx).e_binop.decode();
                try scratch_stack.append(allocator, binop.lhs);
                try scratch_stack.append(allocator, binop.rhs);
            },
            .e_unary_minus => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_unary_minus.get(.expr)),
            .e_block => {
                const block = cir.store.exprView(expr_idx).e_block.decode();
                for (cir.store.sliceStatements(block.stmts)) |stmt_idx| {
                    switch (cir.store.statementKind(stmt_idx)) {
                        .s_decl => try scratch_stack.append(allocator, cir.store.statementView(stmt_idx).s_decl.get(.expr)),
                        .s_var => try scratch_stack.append(allocator, cir.store.statementView(stmt_idx).s_var.get(.expr)),
                        .s_var_uninitialized => {},
                        inline .s_reassign, .s_dbg, .s_expr => |kind| try scratch_stack.append(allocator, @field(cir.store.statementView(stmt_idx), @tagName(kind)).get(.expr)),
                        .s_expect => try scratch_stack.append(allocator, cir.store.statementView(stmt_idx).s_expect.get(.body)),
                        .s_for => {
                            const for_stmt = cir.store.statementView(stmt_idx).s_for.decode();
                            try scratch_stack.append(allocator, for_stmt.expr);
                            try scratch_stack.append(allocator, for_stmt.body);
                        },
                        .s_while => {
                            const while_stmt = cir.store.statementView(stmt_idx).s_while.decode();
                            try scratch_stack.append(allocator, while_stmt.cond);
                            try scratch_stack.append(allocator, while_stmt.body);
                        },
                        .s_infinite_loop => {
                            const loop_stmt = cir.store.statementView(stmt_idx).s_infinite_loop.decode();
                            try scratch_stack.append(allocator, loop_stmt.cond);
                            try scratch_stack.append(allocator, loop_stmt.body);
                        },
                        .s_breakable_loop => {
                            const loop_stmt = cir.store.statementView(stmt_idx).s_breakable_loop.decode();
                            try scratch_stack.append(allocator, loop_stmt.cond);
                            try scratch_stack.append(allocator, loop_stmt.body);
                        },
                        .s_return => try scratch_stack.append(allocator, cir.store.statementView(stmt_idx).s_return.get(.expr)),
                        .s_runtime_error => try scratch_stack.appendSlice(allocator, cir.store.sliceExpr(cir.store.statementView(stmt_idx).s_runtime_error.get(.evaluated))),
                        .s_import, .s_alias_decl, .s_nominal_decl, .s_where_alias_decl, .s_type_anno, .s_type_var_alias, .s_crash, .s_break => {},
                    }
                }
                try scratch_stack.append(allocator, block.final_expr);
            },
            .e_tag => {
                const tag = cir.store.exprView(expr_idx).e_tag.decode();
                for (cir.store.sliceExpr(tag.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_nominal => {
                const nominal = cir.store.exprView(expr_idx).e_nominal.decode();
                // Omitted defaulted fields materialize at this construction,
                // so their expressions' references are this def's references
                // (shared enumeration with DefaultCycles; see the doc
                // comment for why the pushes dedup).
                var omissions = default_omissions.omittedDefaults(cir, nominal.nominal_type_decl, nominal.backing_expr);
                while (omissions.next()) |omitted| {
                    const entry = try scratch_seen_defaults.getOrPut(omitted.default_expr);
                    if (entry.found_existing) continue;
                    try scratch_stack.append(allocator, omitted.default_expr);
                }
                try scratch_stack.append(allocator, nominal.backing_expr);
            },
            // Foreign defaults are the foreign module's concern; only the
            // supplied values contribute local references.
            .e_nominal_external => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_nominal_external.get(.backing_expr)),
            .e_deferred_import_ref => {
                const deferred = cir.store.exprView(expr_idx).e_deferred_import_ref.decode();
                if (deferred.backing) |backing| try scratch_stack.append(allocator, backing.expr);
            },
            .e_run_low_level => {
                const run_ll = cir.store.exprView(expr_idx).e_run_low_level.decode();
                for (cir.store.sliceExpr(run_ll.args)) |arg| try scratch_stack.append(allocator, arg);
            },
            .e_dbg => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_dbg.get(.expr)),
            .e_expect_err => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_expect_err.get(.expr)),
            .e_expect => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_expect.get(.body)),
            // NOTE: `ret.lambda` is a back-reference to the enclosing lambda,
            // not a child; walking it would loop.
            .e_return => try scratch_stack.append(allocator, cir.store.exprView(expr_idx).e_return.get(.expr)),
            .e_for => {
                const for_expr = cir.store.exprView(expr_idx).e_for.decode();
                try scratch_stack.append(allocator, for_expr.expr);
                try scratch_stack.append(allocator, for_expr.body);
            },
            .e_break,
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str,
            .e_str_segment,
            .e_bytes_literal,
            .e_empty_list,
            .e_empty_record,
            .e_zero_argument_tag,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_hosted_lambda,
            // An imported type's associated value is another module's def.
            .e_lookup_external,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_crash,
            => {},
            .e_lookup_associated_local => {
                const lookup = cir.store.exprView(expr_idx).e_lookup_associated_local.decode();
                if (try associated_targets.def(associated_targets.context, lookup)) |def_idx| {
                    try out.put(def_idx, {});
                }
            },
            .e_runtime_error => try scratch_stack.appendSlice(allocator, cir.store.sliceExpr(cir.store.exprView(expr_idx).e_runtime_error.get(.evaluated))),
        }
    }
}

/// One statement a body-local type declaration's associated block adds to the
/// block declaring the type: the binding of an associated value, or an
/// `expect`, which nothing names.
pub const LocalAssociatedStatement = struct {
    expr: CIR.Expr.Idx,
    def: ?CIR.Def.Idx,
    /// The statement binds a function, which may be recursive.
    is_function: bool,
};

/// The order of a body-local type's associated statements, and the value
/// definitions among them that depend on each other.
pub const LocalAssociatedOrder = struct {
    /// Positions of the given statements, in the order to check and evaluate
    /// them.
    positions: []u32,
    /// The value definitions' dependencies on each other, when following
    /// references came back to a statement still being ordered.
    value_cycles: ?EvaluationOrder,

    pub fn deinit(self: *LocalAssociatedOrder, allocator: std.mem.Allocator) void {
        allocator.free(self.positions);
        if (self.value_cycles) |*cycles| cycles.deinit();
    }
};

/// Order a body-local type's associated statements so that each follows the
/// associated values it names. The associated values of a type may name each
/// other whatever order they are written in, and a block evaluates its
/// statements in sequence. Functions, and names for them or for bindings
/// outside the given statements, evaluate nothing and come first: any other
/// statement may dispatch to one as a method without naming it. Otherwise
/// statements keep their source order except that a value another one names
/// moves ahead of it. A declaration with no implementation has no value, so
/// naming one orders nothing.
///
/// Functions may name each other in a cycle, and then keep their source
/// order. A value may not: it cannot be built before a value it is built from,
/// even when only a function it holds reads that value. A value that only its
/// own functions read is no cycle here: checking rejects that reference where
/// it resolves it (design.md "Recursive Definitions").
pub fn orderLocalAssociatedStatements(
    cir: *const ModuleEnv,
    statements: []const LocalAssociatedStatement,
    associated_targets: AssociatedLocalTargets,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!LocalAssociatedOrder {
    const count: u32 = @intCast(statements.len);
    var pattern_to_def = collections.DenseMap(CIR.Pattern.Idx, CIR.Def.Idx).init(allocator);
    defer pattern_to_def.deinit();
    var position_of = collections.DenseMap(CIR.Def.Idx, u32).init(allocator);
    defer position_of.deinit();
    for (statements, 0..) |statement, position| {
        const def_idx = statement.def orelse continue;
        // Every associated value binds one name.
        try pattern_to_def.put(cir.store.getDef(def_idx).pattern, def_idx);
        try position_of.put(def_idx, @intCast(position));
    }

    var refs = collections.DenseMap(CIR.Def.Idx, void).init(allocator);
    defer refs.deinit();
    var scratch_stack: std.ArrayList(CIR.Expr.Idx) = .empty;
    defer scratch_stack.deinit(allocator);
    var scratch_seen_defaults = collections.DenseMap(CIR.Expr.Idx, void).init(allocator);
    defer scratch_seen_defaults.deinit();

    // The statements each one names, in source order:
    // `named[named_starts[i]..named_starts[i + 1]]`.
    const named_starts = try allocator.alloc(u32, count + 1);
    defer allocator.free(named_starts);
    var named: std.ArrayList(u32) = .empty;
    defer named.deinit(allocator);
    for (statements, 0..) |statement, position| {
        named_starts[position] = @intCast(named.items.len);
        refs.clearRetainingCapacity();
        try collectNameReferences(cir, &pattern_to_def, associated_targets, statement.expr, .all, &refs, &scratch_stack, &scratch_seen_defaults, allocator);
        var ref_iter = refs.keyIterator();
        while (ref_iter.next()) |def_idx| {
            // A reference can name a def of another type.
            const named_position = position_of.get(def_idx.*) orelse continue;
            // A declaration with no implementation has no value to wait for.
            const named_kind = cir.store.exprKind(statements[named_position].expr);
            if (named_kind == .e_anno_only or named_kind == .e_derived_method) continue;
            try named.append(allocator, named_position);
        }
        std.mem.sort(u32, named.items[named_starts[position]..], {}, std.sort.asc(u32));
    }
    named_starts[count] = @intCast(named.items.len);

    const evaluates_nothing = try allocator.alloc(bool, count);
    defer allocator.free(evaluates_nothing);
    try markFunctionBindings(cir, statements, named_starts, named.items, evaluates_nothing, allocator);

    // Emit each statement after the ones it names, depth first.
    var positions = try std.ArrayList(u32).initCapacity(allocator, count);
    errdefer positions.deinit(allocator);
    const Progress = enum { unvisited, open, emitted };
    const progress = try allocator.alloc(Progress, count);
    defer allocator.free(progress);
    @memset(progress, .unvisited);
    const Frame = struct { position: u32, next: u32 };
    var frames: std.ArrayList(Frame) = .empty;
    defer frames.deinit(allocator);
    var cyclic = false;
    for ([_]bool{ true, false }) |functions| for (0..count) |root| {
        if (evaluates_nothing[root] != functions or progress[root] != .unvisited) continue;
        progress[root] = .open;
        try frames.append(allocator, .{ .position = @intCast(root), .next = named_starts[root] });
        while (frames.items.len > 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.next == named_starts[frame.position + 1]) {
                progress[frame.position] = .emitted;
                positions.appendAssumeCapacity(frame.position);
                _ = frames.pop();
                continue;
            }
            const next = named.items[frame.next];
            frame.next += 1;
            switch (progress[next]) {
                // A method that names a value is rejected, and evaluates
                // nothing that could need it first.
                .unvisited => if (!functions or evaluates_nothing[next]) {
                    progress[next] = .open;
                    try frames.append(allocator, .{ .position = next, .next = named_starts[next] });
                },
                .open => cyclic = true,
                .emitted => {},
            }
        }
    };

    var value_cycles: ?EvaluationOrder = null;
    if (cyclic) {
        var values: std.ArrayList(CIR.Def.Idx) = .empty;
        defer values.deinit(allocator);
        for (statements) |statement| {
            const def_idx = statement.def orelse continue;
            if (!statement.is_function) try values.append(allocator, def_idx);
        }
        var graph = try DependencyGraph.init(allocator, values.items);
        defer graph.deinit();
        for (values.items) |def_idx| {
            const position = position_of.get(def_idx).?;
            for (named.items[named_starts[position]..named_starts[position + 1]]) |named_position| {
                const other = statements[named_position];
                if (other.is_function) continue;
                if (named_position == position) {
                    refs.clearRetainingCapacity();
                    try collectNameReferences(cir, &pattern_to_def, associated_targets, other.expr, .outside_lambdas, &refs, &scratch_stack, &scratch_seen_defaults, allocator);
                    if (!refs.contains(def_idx)) continue;
                }
                try graph.addEdge(def_idx, other.def.?);
            }
        }
        try graph.finish();
        value_cycles = try computeSCCs(&graph, allocator);
    }
    errdefer if (value_cycles) |*cycles| cycles.deinit();

    return .{ .positions = try positions.toOwnedSlice(allocator), .value_cycles = value_cycles };
}

/// Set `marks[i]` when statement `i` binds a function or is a chain of names
/// that leads to one of the given functions or out of the given statements.
fn markFunctionBindings(
    cir: *const ModuleEnv,
    statements: []const LocalAssociatedStatement,
    named_starts: []const u32,
    named: []const u32,
    marks: []bool,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!void {
    const State = enum { unknown, on_chain, decided };
    const states = try allocator.alloc(State, statements.len);
    defer allocator.free(states);
    @memset(states, .unknown);
    var chain: std.ArrayList(u32) = .empty;
    defer chain.deinit(allocator);
    for (0..statements.len) |start| {
        chain.clearRetainingCapacity();
        var position: u32 = @intCast(start);
        const mark = while (true) {
            switch (states[position]) {
                .decided => break marks[position],
                // The names lead only to each other.
                .on_chain => break false,
                .unknown => {},
            }
            states[position] = .on_chain;
            try chain.append(allocator, position);
            if (statements[position].is_function) break true;
            if (!isNameExpr(cir, statements[position].expr)) break false;
            const targets = named[named_starts[position]..named_starts[position + 1]];
            if (targets.len == 0) break true;
            position = targets[0];
        };
        for (chain.items) |on_chain| {
            states[on_chain] = .decided;
            marks[on_chain] = mark;
        }
    }
}

/// Whether `expr` is only the name of another binding.
fn isNameExpr(cir: *const ModuleEnv, expr: CIR.Expr.Idx) bool {
    return switch (cir.store.exprKind(expr)) {
        .e_lookup_local, .e_lookup_external, .e_lookup_associated_local, .e_lookup_associated, .e_lookup_associated_resolved, .e_lookup_required => true,
        .e_num,
        .e_frac_f32,
        .e_frac_f64,
        .e_dec,
        .e_dec_small,
        .e_num_from_numeral,
        .e_typed_int,
        .e_typed_frac,
        .e_typed_num_from_numeral,
        .e_str_segment,
        .e_str,
        .e_bytes_literal,
        .e_deferred_import_ref,
        .e_list,
        .e_empty_list,
        .e_tuple,
        .e_match,
        .e_if,
        .e_call,
        .e_record,
        .e_empty_record,
        .e_block,
        .e_tag,
        .e_nominal,
        .e_nominal_external,
        .e_zero_argument_tag,
        .e_closure,
        .e_lambda,
        .e_binop,
        .e_unary_minus,
        .e_field_access,
        .e_method_call,
        .e_dispatch_call,
        .e_interpolation,
        .e_structural_eq,
        .e_structural_hash,
        .e_method_eq,
        .e_type_method_call,
        .e_type_dispatch_call,
        .e_tuple_access,
        .e_runtime_error,
        .e_crash,
        .e_dbg,
        .e_expect_err,
        .e_expect,
        .e_ellipsis,
        .e_anno_only,
        .e_derived_method,
        .e_return,
        .e_break,
        .e_for,
        .e_hosted_lambda,
        .e_run_low_level,
        => false,
    };
}

/// Compute the order in which type checking processes top-level defs: the SCC
/// condensation of the name-reference graph, in deterministic topological
/// order.
///
/// Determinism rule: among groups whose dependencies are all emitted, the
/// group whose first member appears earliest in source order goes next;
/// members within a group are in source order. This keeps diagnostic order as
/// close to source order as the dependency relation allows.
///
/// The result is a transient checking artifact: Check consumes it for the
/// duration of one module's checking and frees it; it is never part of the
/// checked module (see design.md, "Checked module boundaries").
pub fn computeCheckOrder(
    cir: *const ModuleEnv,
    all_defs: CIR.Def.Span,
    associated_targets: AssociatedLocalTargets,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!CheckOrder {
    const defs_slice = cir.store.sliceDefs(all_defs);

    var pattern_to_def = collections.DenseMap(CIR.Pattern.Idx, CIR.Def.Idx).init(allocator);
    defer pattern_to_def.deinit();
    // Source position of each def, for the deterministic tie-break.
    var def_position = collections.DenseMap(CIR.Def.Idx, u32).init(allocator);
    defer def_position.deinit();
    var binders: std.ArrayList(CIR.Pattern.Idx) = .empty;
    defer binders.deinit(allocator);
    var binder_scratch: std.ArrayList(CIR.Pattern.Idx) = .empty;
    defer binder_scratch.deinit(allocator);
    for (defs_slice, 0..) |def_idx, position| {
        try mapDefBinderPatterns(cir, &pattern_to_def, def_idx, &binders, &binder_scratch, allocator);
        try def_position.put(def_idx, @intCast(position));
    }

    var graph = try DependencyGraph.init(allocator, defs_slice);
    defer graph.deinit();

    // The check order depends on the set of references only: groups are
    // emitted by source position and their dependency lists are sorted.
    var refs = collections.DenseMap(CIR.Def.Idx, void).init(allocator);
    defer refs.deinit();
    var scratch_stack: std.ArrayList(CIR.Expr.Idx) = .empty;
    defer scratch_stack.deinit(allocator);
    var scratch_seen_defaults = collections.DenseMap(CIR.Expr.Idx, void).init(allocator);
    defer scratch_seen_defaults.deinit();

    for (defs_slice) |def_idx| {
        refs.clearRetainingCapacity();
        const def = cir.store.getDef(def_idx);
        try collectNameReferences(cir, &pattern_to_def, associated_targets, def.expr, .all, &refs, &scratch_stack, &scratch_seen_defaults, allocator);
        var ref_iter = refs.keyIterator();
        while (ref_iter.next()) |ref_def_idx| {
            try graph.addEdge(def_idx, ref_def_idx.*);
        }
    }
    try graph.finish();

    var tarjan_order = try computeSCCs(&graph, allocator);
    defer tarjan_order.deinit();

    // Sort members within each group by source position.
    const MemberSort = struct {
        fn lessThan(ctx: *const collections.DenseMap(CIR.Def.Idx, u32), a: CIR.Def.Idx, b: CIR.Def.Idx) bool {
            return ctx.get(a).? < ctx.get(b).?;
        }
    };
    for (tarjan_order.sccs) |scc| {
        std.mem.sort(CIR.Def.Idx, scc.defs, &def_position, MemberSort.lessThan);
    }

    // Deterministic topological order over the condensation: Kahn's algorithm,
    // always emitting the ready group with the earliest first member.
    const group_count = tarjan_order.sccs.len;
    var def_to_group = collections.DenseMap(CIR.Def.Idx, u32).init(allocator);
    defer def_to_group.deinit();
    for (tarjan_order.sccs, 0..) |scc, group_index| {
        for (scc.defs) |def_idx| {
            try def_to_group.put(def_idx, @intCast(group_index));
        }
    }

    // Cross-group edges (predecessor group, successor group) in discovery order.
    const GroupEdge = struct { from: u32, to: u32 };
    var group_edges: std.ArrayList(GroupEdge) = .empty;
    defer group_edges.deinit(allocator);
    const indegree = try allocator.alloc(u32, group_count);
    defer allocator.free(indegree);
    @memset(indegree, 0);

    // Dedup cross-group edges so indegrees count each predecessor group once.
    var seen_edges: std.AutoHashMapUnmanaged(u64, void) = .{};
    defer seen_edges.deinit(allocator);
    for (tarjan_order.sccs, 0..) |scc, group_index| {
        for (scc.defs) |def_idx| {
            for (graph.getDependencies(def_idx)) |dep_def_idx| {
                const dep_group = def_to_group.get(dep_def_idx).?;
                if (dep_group == group_index) continue;
                // Group depends on dep_group: dep_group must be emitted first.
                const edge_key = (@as(u64, dep_group) << 32) | @as(u64, @intCast(group_index));
                const gop = try seen_edges.getOrPut(allocator, edge_key);
                if (gop.found_existing) continue;
                try group_edges.append(allocator, .{ .from = dep_group, .to = @intCast(group_index) });
                indegree[group_index] += 1;
            }
        }
    }

    // Each group's successors, in discovery order:
    // `successors[successor_starts[g]..successor_starts[g + 1]]`.
    const successor_starts = try allocator.alloc(u32, group_count + 1);
    defer allocator.free(successor_starts);
    const successors = try allocator.alloc(u32, group_edges.items.len);
    defer allocator.free(successors);
    if (std.math.cast(u32, group_edges.items.len) == null) return error.OutOfMemory;
    @memset(successor_starts, 0);
    for (group_edges.items) |edge| successor_starts[edge.from + 1] += 1;
    for (1..successor_starts.len) |group| successor_starts[group] += successor_starts[group - 1];
    for (group_edges.items) |edge| {
        successors[successor_starts[edge.from]] = edge.to;
        successor_starts[edge.from] += 1;
    }
    // Each start advanced to the next group's; shift them back.
    var start_group = group_count;
    while (start_group > 0) : (start_group -= 1) successor_starts[start_group] = successor_starts[start_group - 1];
    successor_starts[0] = 0;

    // Priority = source position of the group's first (earliest) member.
    const group_priority = try allocator.alloc(u32, group_count);
    defer allocator.free(group_priority);
    for (tarjan_order.sccs, 0..) |scc, group_index| {
        group_priority[group_index] = def_position.get(scc.defs[0]).?;
    }
    const ReadyContext = struct {
        priorities: []const u32,
        fn compare(ctx: @This(), a: u32, b: u32) std.math.Order {
            return std.math.order(ctx.priorities[a], ctx.priorities[b]);
        }
    };
    var ready = std.PriorityQueue(u32, ReadyContext, ReadyContext.compare).initContext(.{ .priorities = group_priority });
    defer ready.deinit(allocator);
    for (0..group_count) |group_index| {
        if (indegree[group_index] == 0) try ready.push(allocator, @intCast(group_index));
    }

    var ordered_sccs: std.ArrayList(SCC) = .empty;
    errdefer {
        for (ordered_sccs.items) |scc| allocator.free(scc.defs);
        ordered_sccs.deinit(allocator);
    }
    try ordered_sccs.ensureTotalCapacityPrecise(allocator, group_count);

    // Each Tarjan group's position in the emitted order.
    const emitted_index = try allocator.alloc(u32, group_count);
    defer allocator.free(emitted_index);

    while (ready.pop()) |group_index| {
        const scc = tarjan_order.sccs[group_index];
        emitted_index[group_index] = @intCast(ordered_sccs.items.len);
        ordered_sccs.appendAssumeCapacity(.{
            .defs = try allocator.dupe(CIR.Def.Idx, scc.defs),
            .is_recursive = scc.is_recursive,
        });
        for (successors[successor_starts[group_index]..successor_starts[group_index + 1]]) |successor| {
            indegree[successor] -= 1;
            if (indegree[successor] == 0) try ready.push(allocator, successor);
        }
    }
    // Tarjan produced an acyclic condensation, so Kahn must emit every group.
    std.debug.assert(ordered_sccs.items.len == group_count);

    // Each emitted group's direct dependencies, flattened. A successor edge
    // `dep -> dependent` lists `dep` among `dependent`'s dependencies.
    const group_dependency_starts = try allocator.alloc(u32, group_count + 1);
    errdefer allocator.free(group_dependency_starts);
    @memset(group_dependency_starts, 0);
    for (successors) |dependent| {
        group_dependency_starts[emitted_index[dependent] + 1] += 1;
    }
    for (1..group_count + 1) |i| {
        group_dependency_starts[i] += group_dependency_starts[i - 1];
    }
    const group_dependencies = try allocator.alloc(u32, group_dependency_starts[group_count]);
    errdefer allocator.free(group_dependencies);
    const fill = try allocator.dupe(u32, group_dependency_starts[0..group_count]);
    defer allocator.free(fill);
    for (0..group_count) |dependency| {
        for (successors[successor_starts[dependency]..successor_starts[dependency + 1]]) |dependent| {
            const dependent_index = emitted_index[dependent];
            group_dependencies[fill[dependent_index]] = emitted_index[dependency];
            fill[dependent_index] += 1;
        }
    }
    for (0..group_count) |group_index| {
        const deps = group_dependencies[group_dependency_starts[group_index]..group_dependency_starts[group_index + 1]];
        std.mem.sort(u32, deps, {}, std.sort.asc(u32));
    }

    const sccs = try ordered_sccs.toOwnedSlice(allocator);
    errdefer {
        for (sccs) |scc| allocator.free(scc.defs);
        allocator.free(sccs);
    }

    return CheckOrder{
        .sccs = sccs,
        .group_dependency_starts = group_dependency_starts,
        .group_dependencies = group_dependencies,
        .allocator = allocator,
    };
}

const TarjanState = struct {
    /// Current DFS index
    index: u32,

    /// Map from node to its DFS index
    indices: collections.DenseMap(CIR.Def.Idx, u32),

    /// Map from node to its lowlink value
    lowlinks: collections.DenseMap(CIR.Def.Idx, u32),

    /// Set of visited nodes
    visited: collections.DenseMap(CIR.Def.Idx, void),

    /// Stack for Tarjan's algorithm
    stack: std.ArrayList(CIR.Def.Idx),

    /// Set of nodes currently on stack
    on_stack: collections.DenseMap(CIR.Def.Idx, void),

    /// Resulting SCCs (in reverse topological order during construction)
    sccs: std.ArrayList(SCC),

    allocator: std.mem.Allocator,

    fn init(allocator: std.mem.Allocator) TarjanState {
        return .{
            .index = 0,
            .indices = .init(allocator),
            .lowlinks = .init(allocator),
            .visited = .init(allocator),
            .stack = .empty,
            .on_stack = .init(allocator),
            .sccs = .empty,
            .allocator = allocator,
        };
    }

    fn deinit(self: *TarjanState) void {
        self.indices.deinit();
        self.lowlinks.deinit();
        self.visited.deinit();
        self.stack.deinit(self.allocator);
        self.on_stack.deinit();
        // Note: sccs ownership transferred to EvaluationOrder, don't free here
        self.sccs.deinit(self.allocator);
    }

    fn beginNode(self: *TarjanState, v: CIR.Def.Idx) std.mem.Allocator.Error!void {
        try self.indices.put(v, self.index);
        try self.lowlinks.put(v, self.index);
        try self.visited.put(v, {});
        self.index += 1;

        try self.stack.append(self.allocator, v);
        try self.on_stack.put(v, {});
    }

    fn finishNode(
        self: *TarjanState,
        graph: *const DependencyGraph,
        v: CIR.Def.Idx,
    ) std.mem.Allocator.Error!void {
        const v_lowlink = self.lowlinks.get(v).?;
        const v_index = self.indices.get(v).?;
        if (v_lowlink != v_index) return;

        var scc_defs: std.ArrayList(CIR.Def.Idx) = .empty;

        while (true) {
            const w = self.stack.pop() orelse unreachable; // Stack should not be empty
            std.debug.assert(self.on_stack.remove(w));
            try scc_defs.append(self.allocator, w);

            if (@backingInt(w) == @backingInt(v)) break;
        }

        // Check if this SCC is recursive
        const is_recursive = scc_defs.items.len > 1 or blk: {
            // Check for self-loop
            if (scc_defs.items.len == 1) {
                const node = scc_defs.items[0];
                const deps = graph.getDependencies(node);
                for (deps) |dep| {
                    if (@backingInt(dep) == @backingInt(node)) break :blk true;
                }
            }
            break :blk false;
        };

        try self.sccs.append(self.allocator, .{
            .defs = try scc_defs.toOwnedSlice(self.allocator),
            .is_recursive = is_recursive,
        });
    }

    fn strongConnect(
        self: *TarjanState,
        graph: *const DependencyGraph,
        v: CIR.Def.Idx,
    ) std.mem.Allocator.Error!void {
        const DfsFrame = struct {
            node: CIR.Def.Idx,
            next_dependency: usize,
        };

        var stack_allocator_state_buffer: [4096]u8 align(@alignOf(usize)) = undefined;
        var stack_allocator_state = std.heap.BufferFirstAllocator.init(&stack_allocator_state_buffer, self.allocator);
        const stack_allocator = stack_allocator_state.allocator();
        var dfs_stack: std.ArrayList(DfsFrame) = .empty;
        defer dfs_stack.deinit(stack_allocator);

        try self.beginNode(v);
        try dfs_stack.append(stack_allocator, .{
            .node = v,
            .next_dependency = 0,
        });

        while (dfs_stack.items.len > 0) {
            const top = &dfs_stack.items[dfs_stack.items.len - 1];
            const dependencies = graph.getDependencies(top.node);

            if (top.next_dependency < dependencies.len) {
                const w = dependencies[top.next_dependency];
                top.next_dependency += 1;

                if (!self.visited.contains(w)) {
                    try self.beginNode(w);
                    try dfs_stack.append(stack_allocator, .{
                        .node = w,
                        .next_dependency = 0,
                    });
                } else if (self.on_stack.contains(w)) {
                    const v_lowlink = self.lowlinks.get(top.node).?;
                    const w_index = self.indices.get(w).?;
                    try self.lowlinks.put(top.node, @min(v_lowlink, w_index));
                }
                continue;
            }

            const finished = top.node;
            try self.finishNode(graph, finished);
            _ = dfs_stack.pop() orelse unreachable; // the loop condition guarantees `top` is still on the stack

            if (dfs_stack.items.len > 0) {
                const parent = dfs_stack.items[dfs_stack.items.len - 1].node;
                const parent_lowlink = self.lowlinks.get(parent).?;
                const finished_lowlink = self.lowlinks.get(finished).?;
                try self.lowlinks.put(parent, @min(parent_lowlink, finished_lowlink));
            }
        }
    }
};

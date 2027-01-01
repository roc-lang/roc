//! Experimental termination policy over checked modules, before any user code
//! runs. Check the same facts on cache hits and misses; policy reports are not
//! part of the ordinary checked artifact.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const reporting = @import("reporting");
const coordinator = @import("coordinator.zig");
const loop_bound = @import("loop_bound.zig");
const CIR = can.CIR;
const Dispatch = check.StaticDispatchRegistry;
const Allocator = std.mem.Allocator;
const Module = coordinator.ModuleState;
const Artifact = check.CheckedArtifact.CheckedModuleArtifact;
const Groups = collections.CsrGroups(u32);

/// Body containment edges and references share one graph. A cycle through a
/// reference is forbidden even inside a closure. For types only cycles that
/// cross an argument are forbidden, so ordinary recursive data is fine.
const Graph = struct {
    arena: Allocator,
    offset: u32,
    module: *Module,
    artifact: *const Artifact,
    program: *Program,
    pending: std.ArrayList(Task) = .empty,
    seen: std.AutoHashMapUnmanaged(Task, void) = .empty,

    fn reference(self: *Graph, site: u32, target: u32) Allocator.Error!void {
        try self.edge(site, self.offset + target, site, .recursion);
    }

    fn edge(self: *Graph, from: u32, to: u32, site: u32, problem: Problem) Allocator.Error!void {
        try self.program.edges.add(self.program.arena, self.offset + from, to);
        try self.program.cycles.append(self.program.arena, .{
            .from = self.offset + from,
            .to = to,
            .site = .{ .module = self.module, .node = site },
            .problem = problem,
        });
    }

    fn importedReference(self: *Graph, site: u32, module: *Module, target: u32) Allocator.Error!void {
        try self.program.edges.add(self.program.arena, self.offset + site, self.program.offsets.get(module).? + target);
    }

    fn checkBodies(self: *Graph, index: *const check.BodyAnalyses.ModuleIndex) Allocator.Error!void {
        const env = self.artifact.moduleEnvConst();
        // Inspection calls overrides even through generic code, without
        // an ordinary dispatch site. Node zero is reserved by the store;
        // use it to represent the shared implicit call to inspection.
        for (0..self.artifact.method_registry.entries.items().len) |i| {
            const override = self.artifact.method_registry.inspectOverrideAt(@intCast(i)) orelse continue;
            const body = @backingInt(methodBody(self.artifact, override.target));
            try self.program.edges.add(self.program.arena, 0, self.offset + body);
            try self.program.cycles.append(self.program.arena, .{ .from = 0, .to = self.offset + body, .site = .{ .module = self.module, .node = body }, .problem = .inspection });
        }
        var loop_analysis: ?loop_bound.Analysis = null;
        for (index.unit_nodes) |raw| {
            if (index.parentOf(raw)) |parent| try self.program.edges.add(self.program.arena, self.offset + parent, self.offset + raw);
            if (index.nodeKind(raw) == .expr) switch (env.store.exprKind(@fromBackingInt(raw))) {
                .e_dbg, .e_expect => try self.program.edges.add(self.program.arena, self.offset + raw, 0),
                else => {},
            };
            if (index.nodeKind(raw) == .statement) switch (env.store.statementKind(@fromBackingInt(raw))) {
                .s_while, .s_infinite_loop, .s_breakable_loop => {
                    if (loop_analysis == null) loop_analysis = try loop_bound.Analysis.init(self.arena, self.artifact, self.program.loop_ops);
                    const problem: Problem = switch (try loop_analysis.?.verify(@fromBackingInt(raw))) {
                        .bounded => continue,
                        .unguarded => .loop,
                        .fuel_write => .fuel_write,
                        .fuel_progress => .fuel_progress,
                        .list_write => .list_write,
                        .list_progress => .list_progress,
                        .int_write => .int_write,
                        .int_progress => .int_progress,
                    };
                    try self.program.report(self.module, raw, problem);
                },
                .s_dbg, .s_expect => try self.program.edges.add(self.program.arena, self.offset + raw, 0),
                else => {},
            };
        }
        for (env.record_omitted_defaults.items()) |omission| {
            if (omission.origin_module == env.selfModuleIdentity()) {
                try self.reference(@backingInt(omission.expr), omission.default_expr_node);
            } else if (self.program.modules.get(env.moduleIdentityHash(omission.origin_module).*)) |owner| {
                try self.importedReference(@backingInt(omission.expr), owner, omission.default_expr_node);
            }
        }
        var refs = self.artifact.resolved_value_refs.iterator();
        while (refs.next()) |use| {
            const raw = @backingInt(use.expr);
            if (use.recursive_reference) try self.program.report(self.module, raw, .recursion);
            switch (use.ref) {
                .imported_proc => |proc| {
                    const imported = proc.binding.imported;
                    if (imported.artifact.eql(self.program.builtin)) {
                        try self.checkBuiltin(raw, imported.def);
                    } else {
                        const owner = self.program.by_key.get(imported.artifact.bytes).?;
                        try self.importedReference(raw, owner, @backingInt(owner.moduleEnv().?.store.getDef(imported.def).expr));
                    }
                },
                .imported_const => |use_template| {
                    const ref = use_template.const_ref;
                    if (ref.artifact.eql(self.program.builtin)) continue;
                    const owner = self.program.by_key.get(ref.artifact.bytes).?;
                    const value = owner.checkedArtifact().?.top_level_values.lookupByPattern(ref.owner.top_level_binding.pattern).?;
                    try self.importedReference(raw, owner, @backingInt(owner.moduleEnv().?.store.getDef(value.def).expr));
                },
                .local_proc => |proc| try self.reference(raw, @backingInt(proc.expr)),
                else => {},
            }
            if (env.store.exprKind(use.expr) == .e_lookup_local) {
                const pattern = env.store.exprView(use.expr).e_lookup_local.get(.pattern_idx);
                if (self.artifact.top_level_values.lookupByPattern(pattern)) |value| try self.reference(raw, @backingInt(env.store.getDef(value.def).expr));
            }
        }

        const plans = &self.artifact.static_dispatch_plans;
        // A parser can itself be a stored value. Inspect the generated
        // contracts, not just dispatch plans for explicit calls of it.
        for (plans.generated_codec_derivations.items()) |codec| {
            if (codec.kind != .parser) continue;
            for (codec.callsSlice(plans)) |call| {
                if (call.resolution != .callable) continue;
                const name = self.artifact.canonical_names.methodNameText(call.method);
                if (!std.mem.eql(u8, name, "parse_list_start") and !std.mem.eql(u8, name, "parse_dict_start") and !std.mem.eql(u8, name, "parse_record_start")) continue;
                const target = plans.evidenceNode(call.resolution.callable).target;
                const key = methodOwner(target) orelse continue;
                if (key.eql(self.program.builtin)) continue;
                const owner = self.program.by_key.get(key.bytes).?;
                const body = methodBody(owner.checkedArtifact().?, target);
                try self.program.report(owner, @backingInt(body), .parser);
            }
        }
        // A method selected at an instantiation site is just as much a
        // dependency as a named call. This covers, for example, a method
        // passing its receiver to a generic helper that calls it back.
        for (plans.plans.items()) |plan| {
            try self.resolution(plan.resolution);
            if (plan.generated_codec_derivation.get()) |id| try self.pending.append(self.arena, .{ .codec = id });
            try self.drain(plan.node);
        }
        for (plans.iterator_for_by_node.items()) |entry| {
            const plan = plans.iterator_for_plans.items()[entry.val];
            try self.resolution(plan.iter.resolution);
            try self.resolution(plan.next.resolution);
            try self.drain(entry.key);
        }
        for (plans.site_evidence.items()) |site| {
            try self.evidence(plans.evidence_refs.items()[site.start..][0..site.len]);
            try self.drain(site.key);
        }
    }

    const Task = union(enum) { method: Dispatch.EvidenceNodeId, codec: Dispatch.GeneratedCodecDerivationId, contracts: u32 };

    fn resolution(self: *Graph, result: Dispatch.CheckedCallResolution) Allocator.Error!void {
        switch (result) {
            .direct_closed, .direct_parametric => |call| try self.pending.append(self.arena, .{ .method = call.evidence }),
            .direct_pending => unreachable, // Publication resolves every pending plan.
            .evidence_dependent, .structural, .checked_error, .@"unreachable" => {},
        }
    }

    fn evidence(self: *Graph, refs: []const Dispatch.CheckedEvidence) Allocator.Error!void {
        for (refs) |ref| {
            switch (ref.resolution) {
                .direct => |id| try self.pending.append(self.arena, .{ .method = id }),
                .structural => |s| if (s.generated_codec_derivation) |id| try self.pending.append(self.arena, .{ .codec = id }),
                .constraint, .from_scheme, .from_callable, .checked_error, .unreachable_value => {},
            }
            const span = ref.callable_contracts;
            for (span.start..span.start + span.len) |i| try self.pending.append(self.arena, .{ .contracts = @intCast(i) });
        }
    }

    fn drain(self: *Graph, site: u32) Allocator.Error!void {
        const plans = &self.artifact.static_dispatch_plans;
        self.seen.clearRetainingCapacity();
        while (self.pending.pop()) |task| {
            if ((try self.seen.getOrPut(self.arena, task)).found_existing) continue;
            switch (task) {
                .contracts => |i| try self.evidence(plans.evidence_refs.items()[i..][0..1]),
                .method => |id| {
                    const node = plans.evidenceNode(id);
                    const target = node.target;
                    if (methodOwner(target)) |key| {
                        if (key.eql(self.program.builtin)) {
                            try self.checkBuiltin(site, target.def_idx);
                        } else if (key.eql(self.artifact.key.digest())) {
                            try self.reference(site, @backingInt(methodBody(self.artifact, target)));
                        } else {
                            const owner = self.program.by_key.get(key.bytes).?;
                            try self.importedReference(site, owner, @backingInt(methodBody(owner.checkedArtifact().?, target)));
                        }
                    }
                    if (node.generated_codec_derivation.get()) |derivation| try self.pending.append(self.arena, .{ .codec = derivation });
                    switch (node.nested) {
                        .resolved => try self.evidence(plans.nestedEvidence(node)),
                        .through_alias => try self.evidence(plans.aliasScopeEvidence(node)),
                        .recursive => try self.program.report(self.module, site, .recursion),
                        .from_callable => {},
                    }
                },
                .codec => |id| {
                    const codec = plans.generated_codec_derivations.items()[@backingInt(id)];
                    for (codec.callsSlice(plans)) |call| switch (call.resolution) {
                        .callable => |method| try self.pending.append(self.arena, .{ .method = method }),
                        .structural => |nested| try self.pending.append(self.arena, .{ .codec = nested }),
                        .pending => unreachable, // Publication links generated calls.
                        .checked_error, .forwarded => {},
                    };
                },
            }
        }
    }

    fn checkBuiltin(self: *Graph, site: u32, def: CIR.Def.Idx) Allocator.Error!void {
        if (def == self.program.inspect) try self.program.edges.add(self.program.arena, self.offset + site, 0);
        for (self.program.blocked) |entry| {
            if (entry.def == def) return self.program.report(self.module, site, entry.problem);
        }
    }

    fn methodOwner(target: Dispatch.MethodTarget) ?check.CheckedArtifact.ModuleId {
        return if (target.alias) |alias| alias.module else switch (target.kind) {
            .procedure => |proc| proc.proc.artifact,
            .local_proc => |proc| proc.module,
            .callable_binding => |binding| binding.module,
            .structural => null,
        };
    }

    fn methodBody(artifact: *const Artifact, target: Dispatch.MethodTarget) CIR.Expr.Idx {
        // An alias's definition belongs to the module declaring the alias,
        // not necessarily to the module implementing its procedure.
        if (target.alias) |alias| {
            if (alias.binding == .local) return alias.binding.local.lookup;
        } else switch (target.kind) {
            .local_proc => |proc| return proc.expr,
            .procedure => |proc| {
                const key = artifact.canonical_names.procBase(proc.proc.proc_base);
                if (key.kind == .promoted_local) return @fromBackingInt(key.ordinal);
            },
            .callable_binding => {},
            .structural => unreachable, // Structural methods have no source module.
        }
        return artifact.moduleEnvConst().store.getDef(target.def_idx).expr;
    }
};

const Problem = enum {
    loop,
    fuel_write,
    fuel_progress,
    list_write,
    list_progress,
    int_write,
    int_progress,
    recursion,
    inspection,
    negative_type,
    iter,
    stream,
    cycle,
    parser,

    fn message(self: Problem) []const u8 {
        return switch (self) {
            .loop => "This while loop has no guaranteed bound. Use a finite for loop, guard it with !$fuel.is_empty() and decrease the fuel on every iteration, or append to the same list variable on every iteration.",
            .fuel_write => "This loop may replenish its fuel. Leave the guard unchanged and update the same variable using Fuel.decrement, Fuel.consume or Fuel.consume_at_least_one.",
            .fuel_progress => "Every path back to the while condition must decrease the fuel. Use Fuel.decrement or Fuel.consume_at_least_one. Fuel.consume alone can spend zero.",
            .list_write => "This loop grows a list but may also set it to something else. Every update of the list must append to its current value using List.append or List.append_nonempty_range_within.",
            .list_progress => "Every path back to the while condition must grow the list. Use List.append or List.append_nonempty_range_within. List.append_range_within alone can append nothing.",
            .int_write => "This loop counts with an integer variable but may also set it to something else. Every update of the variable must add to its current value, or every update must subtract from it, using + or - so that going past the largest or smallest value crashes.",
            .int_progress => "Every path back to the while condition must move the counter. Add or subtract a literal greater than zero using + or -. An amount that could be zero is not enough.",
            .recursion => "This reference can lead back to its own definition. Try a fold or a bounded iteration instead.",
            .inspection => "Inspection can call this to_inspect method again. Return a string without invoking inspection.",
            .negative_type => "This recursive type occurs inside a function argument. That lets a function receive itself through a value of this type.",
            .iter => "Iter.custom can produce an infinite iterator. Use Iter.bounded with a maximum number of steps instead.",
            .stream => "Stream.custom can produce an infinite stream. Use Stream.bounded with a maximum number of steps instead.",
            .cycle => "List.cycle repeats a nonempty list forever. Use a finite range or Iter.bounded instead.",
            .parser => "A custom format can keep a generated parser running without consuming input. Use a builtin format instead.",
        };
    }
};

const Source = struct {
    module: *Module,
    node: u32,
};

const Program = struct {
    arena: Allocator,
    gpa: Allocator,
    builtin: check.CheckedArtifact.ModuleId,
    loop_ops: loop_bound.Operations,
    inspect: CIR.Def.Idx,
    blocked: [3]struct { def: CIR.Def.Idx, problem: Problem },
    modules: std.AutoHashMapUnmanaged(base.ModuleIdentity.Hash, *Module) = .empty,
    by_key: std.AutoHashMapUnmanaged([32]u8, *Module) = .empty,
    offsets: std.AutoHashMapUnmanaged(*Module, u32) = .empty,
    edges: Groups.Builder = .init(0),
    cycles: std.ArrayList(struct { from: u32, to: u32, site: Source, problem: Problem }) = .empty,
    negative_params: std.AutoHashMapUnmanaged(Source, void) = .empty,
    reported: std.AutoHashMapUnmanaged(Source, void) = .empty,

    fn reportCycles(self: *Program) Allocator.Error!void {
        if (self.cycles.items.len == 0) return;
        const forward = try self.edges.build(self.arena);
        const reverse = try Groups.transpose(self.arena, forward.starts, forward.items);
        const components = try collections.scc.compute(self.arena, forward.starts, forward.items, reverse.starts, reverse.items);
        for (self.cycles.items) |edge| {
            if (components.component_of[edge.from] == components.component_of[edge.to])
                try self.report(edge.site.module, edge.site.node, edge.problem);
        }
    }

    fn report(self: *Program, module: *Module, node: u32, problem: Problem) Allocator.Error!void {
        if ((try self.reported.getOrPut(self.arena, .{ .module = module, .node = node })).found_existing) return;
        const env = module.moduleEnv().?;
        const region = env.store.getRegionAt(@fromBackingInt(@intCast(node)));
        var diagnostic = try reporting.Report.init(self.gpa, "Termination Not Guaranteed", problem.message(), .fatal, .source);
        errdefer diagnostic.deinit();
        try diagnostic.document.addSourceRegion(
            env.calcRegionInfo(region),
            .error_highlight,
            try diagnostic.addOwnedString(module.path),
            env.getSourceAll(),
            env.getLineStartsAll(),
        );
        try diagnostic.document.addLineBreak();
        try diagnostic.document.addReflowingText("This is an error because you enabled ");
        try diagnostic.document.addInlineCode("--experimental-terminator");
        try diagnostic.document.addReflowingText(".");
        try module.reports.append(self.gpa, diagnostic);
    }
};

fn builtinDef(env: *const can.ModuleEnv, owner: CIR.Statement.Idx, name: []const u8) CIR.Def.Idx {
    const ident = env.getIdentStoreConst().findByString(name).?;
    return env.lookupMethodBindingForOwnerConst(owner, ident).?.def_idx;
}

fn intDefs(env: *const can.ModuleEnv, indices: anytype, name: []const u8) [loop_bound.Operations.int_count]CIR.Def.Idx {
    return .{
        builtinDef(env, indices.u8_type, name),   builtinDef(env, indices.i8_type, name),
        builtinDef(env, indices.u16_type, name),  builtinDef(env, indices.i16_type, name),
        builtinDef(env, indices.u32_type, name),  builtinDef(env, indices.i32_type, name),
        builtinDef(env, indices.u64_type, name),  builtinDef(env, indices.i64_type, name),
        builtinDef(env, indices.u128_type, name), builtinDef(env, indices.i128_type, name),
    };
}

/// Returns true if the compilation must stop before compile-time evaluation.
pub fn checkProgram(coord: *coordinator.Coordinator) Allocator.Error!bool {
    var scratch = std.heap.ArenaAllocator.init(coord.gpa);
    defer scratch.deinit();
    const arena = scratch.allocator();
    const builtins = coord.builtin_modules;
    const env = builtins.builtin_module.env;
    const indices = builtins.builtin_indices;
    var program: Program = .{
        .arena = arena,
        .gpa = coord.gpa,
        .builtin = builtins.checked_artifact.key.digest(),
        .loop_ops = .{
            .builtin = builtins.checked_artifact.key.digest(),
            .not = builtinDef(env, indices.bool_type, "not"),
            .is_empty = builtinDef(env, indices.fuel_type, "is_empty"),
            .decrement = builtinDef(env, indices.fuel_type, "decrement"),
            .consume = builtinDef(env, indices.fuel_type, "consume"),
            .consume_at_least_one = builtinDef(env, indices.fuel_type, "consume_at_least_one"),
            .append = builtinDef(env, indices.list_type, "append"),
            .append_range_within = builtinDef(env, indices.list_type, "append_range_within"),
            .append_nonempty_range_within = builtinDef(env, indices.list_type, "append_nonempty_range_within"),
            .plus = intDefs(env, indices, "plus"),
            .minus = intDefs(env, indices, "minus"),
            .plus_wrap = intDefs(env, indices, "plus_wrap"),
            .minus_wrap = intDefs(env, indices, "minus_wrap"),
            .is_eq = intDefs(env, indices, "is_eq"),
            .bool_is_eq = builtinDef(env, indices.bool_type, "is_eq"),
        },
        .inspect = builtinDef(env, indices.str_type, "inspect"),
        .blocked = .{
            .{ .def = builtinDef(env, indices.iter_type, "custom"), .problem = .iter },
            .{ .def = builtinDef(env, indices.stream_type, "custom"), .problem = .stream },
            .{ .def = builtinDef(env, indices.list_type, "cycle"), .problem = .cycle },
        },
    };
    var modules: std.ArrayList(*Module) = .empty;
    var packages = coord.packages.iterator();
    while (packages.next()) |entry| {
        for (entry.value_ptr.*.modules.items) |*module| {
            const artifact = module.checkedArtifact() orelse continue;
            try modules.append(arena, module);
            try program.offsets.put(arena, module, @intCast(program.edges.key_count));
            program.edges.key_count += artifact.moduleEnvConst().store.nodes.len();
            if (program.edges.key_count > std.math.maxInt(u32)) return error.OutOfMemory;
            try program.by_key.put(arena, artifact.key.bytes, module);
            try program.modules.put(arena, artifact.moduleEnvConst().contentIdentityHash().?.*, module);
        }
    }

    // A parameter used as an argument by another wrapper is itself unsafe
    // under recursion. Propagate through aliases and mutually recursive
    // wrappers until no new parameter is marked.
    var work: std.ArrayList(TypeWork) = .empty;
    while (true) {
        const before = program.negative_params.count();
        for (modules.items) |module| try walkTypes(&program, module, &work, null);
        if (program.negative_params.count() == before) break;
    }
    for (modules.items) |module| {
        var local = std.heap.ArenaAllocator.init(coord.gpa);
        defer local.deinit();
        const artifact = module.checkedArtifact().?;
        const index = try artifact.body_analyses.?.demandIndex();
        var graph = Graph{
            .arena = local.allocator(),
            .offset = program.offsets.get(module).?,
            .module = module,
            .artifact = artifact,
            .program = &program,
        };
        try walkTypes(&program, module, &work, &graph);
        try graph.checkBodies(index);
    }
    try program.reportCycles();
    return program.reported.count() != 0;
}

const TypeWork = struct {
    anno: CIR.TypeAnno.Idx,
    in_argument: bool,
};

fn declaration(program: *Program, module: *Module, ref: CIR.TypeAnno.LocalOrExternal) ?Source {
    const env = module.moduleEnv().?;
    const identity, const node = switch (ref) {
        .local => |local| return .{ .module = module, .node = @backingInt(local.decl_idx) },
        .external => |external| .{ env.importIdentity(external.module_idx) orelse return null, external.target_node_idx },
        .external_identity => |external| .{ external.module_identity, external.target_node_idx },
        .builtin, .pending => return null,
    };
    const owner = program.modules.get(env.moduleIdentityHash(identity).*) orelse return null;
    return .{ .module = owner, .node = node };
}

fn walkTypes(program: *Program, module: *Module, work: *std.ArrayList(TypeWork), graph: ?*Graph) Allocator.Error!void {
    const store = &module.moduleEnv().?.store;
    const arena = program.arena;
    for (store.nodes.field(.tag), 0..) |tag, raw| {
        if (tag != .statement_nominal_decl and tag != .statement_alias_decl) continue;
        const stmt: CIR.Statement.Idx = @fromBackingInt(@intCast(raw));
        const body = switch (store.getStatement(stmt)) {
            inline .s_nominal_decl, .s_alias_decl => |decl| decl.anno,
            else => unreachable, // Only type declarations enter this walk.
        };
        if (body == .placeholder) continue;
        try work.append(arena, .{ .anno = body, .in_argument = false });
        while (work.pop()) |item| {
            const negative = item.in_argument;
            switch (store.getTypeAnno(item.anno)) {
                .@"fn" => |func| {
                    for (store.sliceTypeAnnos(func.args)) |arg| try work.append(arena, .{ .anno = arg, .in_argument = true });
                    try work.append(arena, .{ .anno = func.ret, .in_argument = negative });
                },
                inline .lookup, .apply => |use, kind| {
                    const target = declaration(program, module, use.base);
                    if (target) |to| {
                        if (graph) |g| if (to.module == module) {
                            if (negative) {
                                try g.edge(@intCast(raw), g.offset + to.node, @backingInt(item.anno), .negative_type);
                            } else {
                                try program.edges.add(arena, g.offset + @as(u32, @intCast(raw)), g.offset + to.node);
                            }
                        };
                    }
                    if (kind == .apply) {
                        const formals: []const CIR.TypeAnno.Idx = if (target) |to| args: {
                            const owner = &to.module.moduleEnv().?.store;
                            const header = switch (owner.getStatement(@fromBackingInt(to.node))) {
                                inline .s_nominal_decl, .s_alias_decl => |decl| decl.header,
                                else => break :args &.{},
                            };
                            break :args owner.sliceTypeAnnos(owner.getTypeHeader(header).args);
                        } else &.{};
                        for (store.sliceTypeAnnos(use.args), 0..) |arg, i| {
                            const unsafe_param = i < formals.len and program.negative_params.contains(.{ .module = target.?.module, .node = @backingInt(formals[i]) });
                            try work.append(arena, .{ .anno = arg, .in_argument = negative or unsafe_param });
                        }
                    }
                },
                .rigid_var_lookup => |v| if (negative) try program.negative_params.put(arena, .{ .module = module, .node = @backingInt(v.ref) }, {}),
                .rigid_var => if (negative) try program.negative_params.put(arena, .{ .module = module, .node = @backingInt(item.anno) }, {}),
                .record => |r| {
                    for (store.sliceAnnoRecordFields(r.fields)) |field| try work.append(arena, .{ .anno = store.getAnnoRecordField(field).ty, .in_argument = negative });
                    if (r.ext) |ext| try work.append(arena, .{ .anno = ext, .in_argument = negative });
                },
                .tag_union => |u| {
                    for (store.sliceTypeAnnos(u.tags)) |child| try work.append(arena, .{ .anno = child, .in_argument = negative });
                    if (u.ext) |ext| try work.append(arena, .{ .anno = ext, .in_argument = negative });
                },
                .tag => |t| for (store.sliceTypeAnnos(t.args)) |child| try work.append(arena, .{ .anno = child, .in_argument = negative }),
                .tuple => |t| for (store.sliceTypeAnnos(t.elems)) |child| try work.append(arena, .{ .anno = child, .in_argument = negative }),
                .parens => |p| try work.append(arena, .{ .anno = p.anno, .in_argument = negative }),
                .underscore, .malformed => {},
            }
        }
    }
}

//! End-of-module default-cycle pass (design.md "Defaulted Fields").
//!
//! A `??` default is materialized at every construction site that omits its
//! field, so a default whose own materialization reaches itself again has no
//! value to start from. Post the nominal-only restriction, both edge kinds of
//! that dependency are name-resolvable at canonicalization:
//!
//! - REFERENCE edges: the default (or a def it transitively references)
//!   mentions a same-module top-level def, whose body is walked in turn.
//! - OMISSION edges: a LOCAL nominal construction (`Cfg.{ ... }`) omits a
//!   declared defaulted field, so materializing the surrounding expression
//!   materializes that field's default. A construction written through a
//!   local alias (`C.{ ... }` with `C : Cfg`) is the same construction when
//!   the alias's annotation is a reference canonicalization resolved to a
//!   local type declaration, followed through any chain of such aliases to
//!   the nominal declaration: every hop is a name canonicalization already
//!   resolved, so the edge is name-resolvable.
//!
//! Value references only point down the import DAG, so a path that returns
//! to its origin default can never leave the declaring module: this pass is
//! module-local without losing any name-resolvable cycle. An alias never
//! changes which pass owns a construction: a construction through an alias
//! is handled exactly as the same construction written through the name of
//! the type the alias stands for, whichever module declares that type. A
//! construction of another module's nominal type, written through its name
//! or through an alias of it, contributes no edge here, because that type's
//! defaults live in a module that cannot reference this one; its omitted
//! defaults are filled in by checking. Edges that only exist after type
//! checking—method/dispatch call targets, and a construction through an
//! alias that reaches its nominal type through a type argument (`C :
//! Same(Cfg)` with `Same(a) : a`), which names its type only once the
//! argument is substituted—terminate here by principle and are the checker's
//! residue (`defaultMaterializationIsRecursive` in
//! src/check/Check.zig). A plain call through a function PARAMETER needs no
//! edge of its own: the function value reached the parameter as an argument
//! of some walked call, where the conservative argument rule (below) already
//! walked it as invoked.
//!
//! Detection is one Tarjan SCC run over a graph whose nodes are the module's
//! defaults and top-level defs. Each cyclic SCC containing at least one
//! default is reported ONCE, on its first default in source order (per-origin
//! walks would report a mutual cycle once per participant), and EVERY default
//! in the SCC is dropped—each is unmaterializable—so check and lowering
//! never see a cyclic default. The walk is conservative by reachability: an
//! omission edge on a dead branch still counts, exactly like the checker's
//! aggregate walk before it. The one deliberate exception is function
//! VALUES: materializing a default that is (or references) a lambda only
//! creates the closure—the body is not evaluated—so a lambda reached as a
//! value does not walk its body (its captures still do), while an
//! expression in direct callee position of a walked call is INVOKED: a
//! callee lambda/closure's body walks, and a callee that is a
//! name-resolvable reference walks the named def's body with lambda bodies
//! included (calling through a def reference evaluates that body at
//! materialization), invoked-ness following reference chains. Invoked-ness
//! also flows through the RESULT positions of function-producing forms (an
//! invoked block's final expression, an invoked if's branch bodies and
//! final else, an invoked match's branch values), and every ARGUMENT of a
//! walked call is conservatively invoked (the callee may invoke a
//! function-typed argument during materialization; a function argument the
//! callee never calls still walks as invoked—conservative by reachability,
//! the same stance as dead branches). The same def referenced as a value
//! keeps the value rule. These are the same rules the checker's residue
//! walk applies (`invoked_work` in src/check/Check.zig); only their
//! name-resolvable half lives here.
//!
//! Because one def can legitimately be referenced BOTH ways—as a value in
//! one default and invoked in another—each def gets TWO graph nodes, a
//! value-flavored one and an invoked-flavored one. Merging the flavors
//! into one node would union their edges, so a def invoked anywhere would
//! leak its body edges into every value reference (false cycles), while
//! value-only edges would miss invoked cycles. With distinct nodes, an
//! edge always encodes exactly "materializing/evaluating the source (in
//! its flavor) materializes/evaluates the target (in its flavor)", so a
//! graph cycle exists iff materialization evaluation can recur. The
//! invoked flavor's edge set is a strict superset of the value flavor's
//! (an invoked expression also materializes as a value first).

const std = @import("std");
const base = @import("base");

const CIR = @import("CIR.zig");
const ModuleEnv = @import("ModuleEnv.zig");
const default_omissions = @import("default_omissions.zig");
const Diagnostic = CIR.Diagnostic;

const Expr = CIR.Expr;
const Allocator = std.mem.Allocator;

/// One declared default: where it lives (for dropping and reporting) and its
/// expression (the walk root).
const DefaultInfo = struct {
    decl_stmt: CIR.Statement.Idx,
    field_idx: CIR.TypeAnno.RecordField.Idx,
    field_name: base.Ident.Idx,
    default_expr: Expr.Idx,
};

/// Run the pass: build the default/def dependency graph, find cyclic SCCs
/// containing a default, report each once, and drop every participating
/// default (the field degrades to plain required, the established recovery).
pub fn checkDefaultCycles(env: *ModuleEnv, gpa: Allocator) Allocator.Error!void {
    var pass = Pass{
        .env = env,
        .gpa = gpa,
    };
    defer pass.deinit();

    try pass.collectDefaults();
    if (pass.defaults.items.len == 0) return;
    try pass.collectDefs();
    try pass.buildEdges();
    try pass.findAndReportCycles();
}

const Pass = struct {
    env: *ModuleEnv,
    gpa: Allocator,

    defaults: std.ArrayListUnmanaged(DefaultInfo) = .empty,
    /// Defaulted-field anno node -> graph node id of that default. Keyed by
    /// the field's anno node so the shared omission enumeration
    /// (`default_omissions.zig`) maps directly to graph nodes.
    default_node_by_field: std.AutoHashMapUnmanaged(CIR.TypeAnno.RecordField.Idx, u32) = .{},
    /// Top-level binder pattern -> graph node id of the def's VALUE-flavored
    /// node; the def's INVOKED-flavored node is that id + def count (see
    /// `invokedNode`).
    pattern_to_node: std.AutoHashMapUnmanaged(CIR.Pattern.Idx, u32) = .{},
    /// Per-def walk roots, indexed by value node id - defaults.len (the
    /// invoked node id - defaults.len - def count indexes the same slot).
    def_exprs: std.ArrayListUnmanaged(Expr.Idx) = .empty,
    /// CSR adjacency: edges of node i are edges[edge_starts[i]..edge_starts[i+1]].
    edges: std.ArrayListUnmanaged(u32) = .empty,
    edge_starts: std.ArrayListUnmanaged(u32) = .empty,
    /// Expression worklist for one node's walk (value positions).
    walk: std.ArrayListUnmanaged(Expr.Idx) = .empty,
    /// Expression worklist for one node's walk (invoked positions: a call's
    /// direct callee and whatever a reference chain from one names).
    invoked_walk: std.ArrayListUnmanaged(Expr.Idx) = .empty,
    /// Dedup of edge targets within one node's walk (also guards re-walking).
    seen_targets: std.AutoHashMapUnmanaged(u32, void) = .{},
    /// Dedup of visited expressions within one node's walk.
    seen_exprs: std.AutoHashMapUnmanaged(Expr.Idx, void) = .{},
    /// Dedup of invoked-position expressions within one node's walk.
    seen_invoked: std.AutoHashMapUnmanaged(Expr.Idx, void) = .{},

    fn deinit(self: *Pass) void {
        self.defaults.deinit(self.gpa);
        self.default_node_by_field.deinit(self.gpa);
        self.pattern_to_node.deinit(self.gpa);
        self.def_exprs.deinit(self.gpa);
        self.edges.deinit(self.gpa);
        self.edge_starts.deinit(self.gpa);
        self.walk.deinit(self.gpa);
        self.invoked_walk.deinit(self.gpa);
        self.seen_targets.deinit(self.gpa);
        self.seen_exprs.deinit(self.gpa);
        self.seen_invoked.deinit(self.gpa);
    }

    /// Defaults, then every def's value-flavored node, then every def's
    /// invoked-flavored node.
    fn nodeCount(self: *const Pass) u32 {
        return @intCast(self.defaults.items.len + 2 * self.def_exprs.items.len);
    }

    /// The invoked-flavored node of the def whose value-flavored node is
    /// `value_node`.
    fn invokedNode(self: *const Pass, value_node: u32) u32 {
        return value_node + @as(u32, @intCast(self.def_exprs.items.len));
    }

    /// Every defaulted field of every nominal declaration's backing record
    /// (resolved via `default_omissions.backingRecordFields`, which handles
    /// parenthesized backings—`Foo := ({ ... })`). `forward_type_decls`
    /// re-lists forward-prepared statements also present in `type_decls`;
    /// `default_node_by_field` keys by the field's anno node, so a duplicate
    /// listing is skipped rather than double-registered.
    fn collectDefaults(self: *Pass) Allocator.Error!void {
        const spans = [_]CIR.Statement.Span{ self.env.type_decls, self.env.forward_type_decls };
        for (spans) |span| {
            for (self.env.store.sliceStatements(span)) |stmt_idx| {
                const declared = default_omissions.backingRecordFields(self.env, stmt_idx) orelse continue;
                for (self.env.store.sliceAnnoRecordFields(declared)) |field_idx| {
                    const field = self.env.store.getAnnoRecordField(field_idx);
                    const default_expr = field.default_value orelse continue;
                    const entry = try self.default_node_by_field.getOrPut(self.gpa, field_idx);
                    if (entry.found_existing) continue;
                    entry.value_ptr.* = @intCast(self.defaults.items.len);
                    try self.defaults.append(self.gpa, .{
                        .decl_stmt = stmt_idx,
                        .field_idx = field_idx,
                        .field_name = field.name,
                        .default_expr = default_expr,
                    });
                }
            }
        }
    }

    /// Top-level defs become graph nodes after the defaults; a lookup of a
    /// def's binder pattern is a reference edge to that def's body.
    fn collectDefs(self: *Pass) Allocator.Error!void {
        const default_count: u32 = @intCast(self.defaults.items.len);
        for (self.env.store.sliceDefs(self.env.all_defs)) |def_idx| {
            const def = self.env.store.getDef(def_idx);
            const node_id: u32 = default_count + @as(u32, @intCast(self.def_exprs.items.len));
            try self.def_exprs.append(self.gpa, def.expr);
            try self.pattern_to_node.put(self.gpa, def.pattern, node_id);
        }
    }

    fn buildEdges(self: *Pass) Allocator.Error!void {
        const count = self.nodeCount();
        const default_count = self.defaults.items.len;
        const def_count = self.def_exprs.items.len;
        try self.edge_starts.ensureTotalCapacity(self.gpa, count + 1);
        var node: u32 = 0;
        while (node < count) : (node += 1) {
            self.edge_starts.appendAssumeCapacity(@intCast(self.edges.items.len));
            if (node < default_count) {
                // A default materializes as a value.
                try self.walkNode(self.defaults.items[node].default_expr, .value);
            } else if (node < default_count + def_count) {
                // Value flavor: the def referenced as a value.
                try self.walkNode(self.def_exprs.items[node - default_count], .value);
            } else {
                // Invoked flavor: the def called through a reference. Built
                // eagerly for every def—which invoked nodes are actually
                // targeted is only known once every walk has run, and an
                // untargeted invoked node has no incoming edge, so it can
                // never pull a default into a cycle.
                try self.walkNode(self.def_exprs.items[node - default_count - def_count], .invoked);
            }
        }
        self.edge_starts.appendAssumeCapacity(@intCast(self.edges.items.len));
    }

    fn addEdge(self: *Pass, target: u32) Allocator.Error!void {
        const entry = try self.seen_targets.getOrPut(self.gpa, target);
        if (entry.found_existing) return;
        try self.edges.append(self.gpa, target);
    }

    const RootFlavor = enum { value, invoked };

    /// Structurally walk one node's expression, recording reference and
    /// omission edges. Explicit worklists (zero-recursion policy); every
    /// expression form descends into all child expressions—edges that need
    /// type information (dispatch, parameter calls, foreign lookups,
    /// foreign constructions) terminate here by principle.
    ///
    /// Two worklists mirror the checker's residue walk (`invoked_work` in
    /// src/check/Check.zig): `walk` carries value positions, `invoked_walk`
    /// carries invoked positions (a call's direct callee, every argument of
    /// a walked call—the conservative argument rule, see
    /// `appendSpanInvoked`—and whatever a name-resolvable reference chain
    /// from one names). An invoked expression also walks as a value—
    /// invoked-ness only ADDS the function-body edge (lambda/closure), the
    /// invoked-flavored reference edge (same-module reference), or the
    /// result-position propagation of a function-producing form (block
    /// final expression, if/match branch results). Any other invoked form
    /// (a call result, a parameter, a field access) is not name-resolvable
    /// to a function body; those edges are the checker's residue by
    /// principle.
    fn walkNode(self: *Pass, root: Expr.Idx, root_flavor: RootFlavor) Allocator.Error!void {
        self.seen_targets.clearRetainingCapacity();
        self.seen_exprs.clearRetainingCapacity();
        self.seen_invoked.clearRetainingCapacity();
        self.walk.clearRetainingCapacity();
        self.invoked_walk.clearRetainingCapacity();
        switch (root_flavor) {
            .value => try self.walk.append(self.gpa, root),
            .invoked => try self.invoked_walk.append(self.gpa, root),
        }
        while (true) {
            while (self.invoked_walk.pop()) |invoked_idx| {
                const seen_inv = try self.seen_invoked.getOrPut(self.gpa, invoked_idx);
                if (seen_inv.found_existing) continue;
                // Every invoked expression also materializes as a value
                // (captures, operands, value reference edges).
                try self.walk.append(self.gpa, invoked_idx);
                switch (self.env.store.exprKind(invoked_idx)) {
                    // An invoked lambda/closure's body IS evaluated at
                    // materialization, so it walks (a closure's captures
                    // walk via the value `.e_closure` arm below).
                    .e_lambda => try self.walk.append(self.gpa, self.env.store.exprView(invoked_idx).e_lambda.get(.body)),
                    .e_closure => {
                        const closure = self.env.store.exprView(invoked_idx).e_closure.decode();
                        // `lambda_idx` always names an `e_lambda` (see
                        // CIR.Expr.Closure).
                        const lambda = self.env.store.exprAs(closure.lambda_idx, .e_lambda);
                        try self.walk.append(self.gpa, lambda.?.body);
                    },
                    // A name-resolvable invoked reference: calling through
                    // the reference evaluates the named def's body, so the
                    // edge targets the def's INVOKED-flavored node (which
                    // propagates invoked-ness through further chains).
                    .e_lookup_local => {
                        const lookup = self.env.store.exprView(invoked_idx).e_lookup_local.decode();
                        if (self.pattern_to_node.get(lookup.pattern_idx)) |node| {
                            try self.addEdge(self.invokedNode(node));
                        }
                    },
                    // An invoked expression that PRODUCES a function
                    // propagates invoked-ness into its RESULT positions:
                    // calling the produced function evaluates whichever
                    // final/branch expression built it. Statements,
                    // conditions, scrutinees, and guards are not result
                    // positions; they walk as values via the value re-push
                    // above.
                    .e_block => try self.invoked_walk.append(self.gpa, self.env.store.exprView(invoked_idx).e_block.get(.final_expr)),
                    .e_if => {
                        const if_expr = self.env.store.exprView(invoked_idx).e_if.decode();
                        for (self.env.store.sliceIfBranches(if_expr.branches)) |branch_idx| {
                            const branch = self.env.store.getIfBranch(branch_idx);
                            try self.invoked_walk.append(self.gpa, branch.body);
                        }
                        try self.invoked_walk.append(self.gpa, if_expr.final_else);
                    },
                    .e_match => {
                        const match_expr = self.env.store.exprView(invoked_idx).e_match.decode();
                        for (self.env.store.sliceMatchBranches(match_expr.branches)) |branch_idx| {
                            const branch = self.env.store.getMatchBranch(branch_idx);
                            try self.invoked_walk.append(self.gpa, branch.value);
                        }
                    },
                    // Every other invoked form is not name-resolvable to a
                    // function body (a call result, a field access, a
                    // non-local lookup, a literal): invoked-ness adds no
                    // edge, and the drain's value re-push above covers the
                    // ordinary walk. Listed exhaustively so a new expression
                    // form forces an invoked-semantics decision here.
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
                    .e_lookup_external,
                    .e_lookup_associated_local,
                    .e_lookup_associated,
                    .e_lookup_associated_resolved,
                    .e_lookup_required,
                    .e_list,
                    .e_empty_list,
                    .e_tuple,
                    .e_call,
                    .e_record,
                    .e_empty_record,
                    .e_tag,
                    .e_nominal,
                    .e_nominal_external,
                    .e_deferred_import_ref,
                    .e_zero_argument_tag,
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
                    .e_continue,
                    .e_for,
                    .e_hosted_lambda,
                    .e_run_low_level,
                    => {},
                }
            }
            const expr_idx = self.walk.pop() orelse break;
            const seen = try self.seen_exprs.getOrPut(self.gpa, expr_idx);
            if (seen.found_existing) continue;
            switch (self.env.store.exprKind(expr_idx)) {
                .e_lookup_local => {
                    const lookup = self.env.store.exprView(expr_idx).e_lookup_local.decode();
                    if (self.pattern_to_node.get(lookup.pattern_idx)) |node| {
                        try self.addEdge(node);
                    }
                },
                .e_nominal => {
                    const nominal = self.env.store.exprView(expr_idx).e_nominal.decode();
                    try self.appendOmissionEdges(nominal.nominal_type_decl, nominal.backing_expr);
                    try self.walk.append(self.gpa, nominal.backing_expr);
                },
                .e_nominal_external => {
                    const nominal = self.env.store.exprView(expr_idx).e_nominal_external.decode();
                    // A foreign construction's omitted defaults are not
                    // visible at canonicalization; the checker's residue
                    // walk owns that edge. The supplied values still walk.
                    try self.walk.append(self.gpa, nominal.backing_expr);
                },
                .e_deferred_import_ref => {
                    const deferred = self.env.store.exprView(expr_idx).e_deferred_import_ref.decode();
                    // The construction's type is still deferred, so its
                    // omitted defaults belong to the checker's residue walk
                    // exactly as for a resolved foreign construction. The
                    // supplied values still walk.
                    if (deferred.backing) |backing| try self.walk.append(self.gpa, backing.expr);
                },
                // A closure reached as a VALUE materializes only its
                // captured values—creating the function value does not run
                // its body; the body runs on a later application. A closure
                // handed to a call (callee or argument) walks as invoked
                // instead; one merely referenced as a value keeps its body
                // unwalked. Captures ARE evaluated at materialization, so
                // their reference edges stay.
                .e_closure => {
                    const closure = self.env.store.exprView(expr_idx).e_closure.decode();
                    for (self.env.store.sliceCaptures(closure.captures)) |capture_idx| {
                        const capture = self.env.store.getCapture(capture_idx);
                        if (self.pattern_to_node.get(capture.pattern_idx)) |node| {
                            try self.addEdge(node);
                        }
                    }
                },
                // A lambda reached as a VALUE only creates the function
                // value; its body is not evaluated at materialization, so
                // the body is not walked. A lambda handed to a call—as its
                // callee or as an argument—walks as invoked via `.e_call`
                // below.
                .e_lambda => {},
                .e_call => {
                    const call = self.env.store.exprView(expr_idx).e_call.decode();
                    // The DIRECT callee is INVOKED by this call: the
                    // invoked drain above walks a lambda/closure callee's
                    // body and follows a name-resolvable callee reference
                    // into the named def's invoked-flavored node. Every
                    // ARGUMENT is conservatively INVOKED too (see
                    // `appendSpanInvoked`).
                    try self.invoked_walk.append(self.gpa, call.func);
                    try self.appendSpanInvoked(call.args);
                },
                .e_if => {
                    const if_expr = self.env.store.exprView(expr_idx).e_if.decode();
                    for (self.env.store.sliceIfBranches(if_expr.branches)) |branch_idx| {
                        const branch = self.env.store.getIfBranch(branch_idx);
                        try self.walk.append(self.gpa, branch.cond);
                        try self.walk.append(self.gpa, branch.body);
                    }
                    try self.walk.append(self.gpa, if_expr.final_else);
                },
                .e_match => {
                    const match_expr = self.env.store.exprView(expr_idx).e_match.decode();
                    try self.walk.append(self.gpa, match_expr.cond);
                    for (self.env.store.sliceMatchBranches(match_expr.branches)) |branch_idx| {
                        const branch = self.env.store.getMatchBranch(branch_idx);
                        try self.walk.append(self.gpa, branch.value);
                        if (branch.guard) |guard_idx| try self.walk.append(self.gpa, guard_idx);
                    }
                },
                .e_list => try self.appendSpan(self.env.store.exprView(expr_idx).e_list.get(.elems)),
                .e_tuple => try self.appendSpan(self.env.store.exprView(expr_idx).e_tuple.get(.elems)),
                .e_record => {
                    const record = self.env.store.exprView(expr_idx).e_record.decode();
                    for (self.env.store.sliceRecordFields(record.fields)) |field_idx| {
                        const field = self.env.store.getRecordField(field_idx);
                        try self.walk.append(self.gpa, field.value);
                    }
                    if (record.ext) |ext_idx| try self.walk.append(self.gpa, ext_idx);
                },
                .e_field_access => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_field_access.get(.receiver)),
                .e_tuple_access => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_tuple_access.get(.tuple)),
                // Dispatch-form calls: the TARGET is the checker's residue
                // (resolution needs solved types), but the argument rule is
                // uniform across every call form—each argument walks as
                // invoked. Receivers are operands, not arguments.
                inline .e_method_call, .e_dispatch_call => |kind| {
                    const call = @field(self.env.store.exprView(expr_idx), @tagName(kind)).decode();
                    try self.walk.append(self.gpa, call.receiver);
                    try self.appendSpanInvoked(call.args);
                },
                .e_type_method_call => try self.appendSpanInvoked(self.env.store.exprView(expr_idx).e_type_method_call.get(.args)),
                .e_type_dispatch_call => try self.appendSpanInvoked(self.env.store.exprView(expr_idx).e_type_dispatch_call.get(.args)),
                .e_interpolation => {
                    const interpolation = self.env.store.exprView(expr_idx).e_interpolation.decode();
                    try self.walk.append(self.gpa, interpolation.first);
                    try self.appendSpan(interpolation.parts);
                },
                .e_structural_eq => {
                    const eq = self.env.store.exprView(expr_idx).e_structural_eq.decode();
                    try self.walk.append(self.gpa, eq.lhs);
                    try self.walk.append(self.gpa, eq.rhs);
                },
                .e_structural_hash => {
                    const h = self.env.store.exprView(expr_idx).e_structural_hash.decode();
                    try self.walk.append(self.gpa, h.value);
                    try self.walk.append(self.gpa, h.hasher);
                },
                inline .e_method_eq, .e_binop => |kind| {
                    const eq = @field(self.env.store.exprView(expr_idx), @tagName(kind)).decode();
                    try self.walk.append(self.gpa, eq.lhs);
                    try self.walk.append(self.gpa, eq.rhs);
                },
                .e_unary_minus => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_unary_minus.get(.expr)),
                .e_block => {
                    const block = self.env.store.exprView(expr_idx).e_block.decode();
                    for (self.env.store.sliceStatements(block.stmts)) |stmt_idx| {
                        try self.appendStmtExprs(stmt_idx);
                    }
                    try self.walk.append(self.gpa, block.final_expr);
                },
                .e_tag => try self.appendSpan(self.env.store.exprView(expr_idx).e_tag.get(.args)),
                .e_str => try self.appendSpan(self.env.store.exprView(expr_idx).e_str.get(.span)),
                .e_run_low_level => try self.appendSpan(self.env.store.exprView(expr_idx).e_run_low_level.get(.args)),
                .e_dbg => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_dbg.get(.expr)),
                .e_expect_err => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_expect_err.get(.expr)),
                .e_expect => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_expect.get(.body)),
                .e_return => try self.walk.append(self.gpa, self.env.store.exprView(expr_idx).e_return.get(.expr)),
                .e_for => {
                    const for_expr = self.env.store.exprView(expr_idx).e_for.decode();
                    try self.walk.append(self.gpa, for_expr.expr);
                    try self.walk.append(self.gpa, for_expr.body);
                },
                // Associated-value lookups terminate here by principle:
                // resolving `Type.item` to its target def requires following
                // transparent aliases through the TYPE store (see
                // `resolveAssociatedLookup` in src/check/Check.zig), which
                // only exists after type checking. Checking replaces these
                // with `e_lookup_associated_resolved`, and the checker's
                // residue walk owns associated-value-mediated cycles: it
                // follows the resolved form's same-module target def in both
                // its value walk and its invoked drain
                // (`defaultMaterializationIsRecursive` in
                // src/check/Check.zig, the `.e_lookup_associated_resolved`
                // arms). `e_lookup_associated_resolved` never exists at
                // canonicalization time, so it carries no arm here.
                .e_lookup_associated_local,
                .e_lookup_associated,
                .e_lookup_associated_resolved,
                .e_break,
                .e_continue,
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
                .e_bytes_literal,
                .e_empty_list,
                .e_empty_record,
                .e_zero_argument_tag,
                .e_ellipsis,
                .e_anno_only,
                .e_derived_method,
                .e_hosted_lambda,
                .e_lookup_external,
                .e_lookup_required,
                .e_crash,
                => {},
                .e_runtime_error => try self.appendSpan(self.env.store.exprView(expr_idx).e_runtime_error.get(.evaluated)),
            }
        }
    }

    fn appendSpan(self: *Pass, span: Expr.Span) Allocator.Error!void {
        for (self.env.store.sliceExpr(span)) |child| {
            try self.walk.append(self.gpa, child);
        }
    }

    /// The CONSERVATIVE ARGUMENT RULE: every argument of a walked call is
    /// treated as invoked, because the callee may invoke a function-typed
    /// argument during materialization. Invoked-ness only ADDS function-body
    /// edges, so a non-function argument is unaffected (the invoked drain
    /// re-pushes it to the value walk), and a function argument the callee
    /// never actually calls still walks as invoked—a deliberate false
    /// positive, conservative by reachability, the same stance as omissions
    /// on dead branches. Arguments route ONLY through the invoked worklist;
    /// the drain's value re-push covers their value walk.
    fn appendSpanInvoked(self: *Pass, span: Expr.Span) Allocator.Error!void {
        for (self.env.store.sliceExpr(span)) |child| {
            try self.invoked_walk.append(self.gpa, child);
        }
    }

    fn appendStmtExprs(self: *Pass, stmt_idx: CIR.Statement.Idx) Allocator.Error!void {
        switch (self.env.store.statementKind(stmt_idx)) {
            inline .s_decl, .s_var, .s_reassign, .s_dbg, .s_expr => |kind| try self.walk.append(self.gpa, @field(self.env.store.statementView(stmt_idx), @tagName(kind)).get(.expr)),
            .s_expect => try self.walk.append(self.gpa, self.env.store.statementView(stmt_idx).s_expect.get(.body)),
            .s_for => {
                const for_stmt = self.env.store.statementView(stmt_idx).s_for.decode();
                try self.walk.append(self.gpa, for_stmt.expr);
                try self.walk.append(self.gpa, for_stmt.body);
            },
            .s_while => {
                const while_stmt = self.env.store.statementView(stmt_idx).s_while.decode();
                try self.walk.append(self.gpa, while_stmt.cond);
                try self.walk.append(self.gpa, while_stmt.body);
            },
            .s_infinite_loop => try self.walk.append(self.gpa, self.env.store.statementView(stmt_idx).s_infinite_loop.get(.body)),
            .s_breakable_loop => try self.walk.append(self.gpa, self.env.store.statementView(stmt_idx).s_breakable_loop.get(.body)),
            .s_return => try self.walk.append(self.gpa, self.env.store.statementView(stmt_idx).s_return.get(.expr)),
            .s_var_uninitialized,
            .s_import,
            .s_alias_decl,
            .s_nominal_decl,
            .s_where_alias_decl,
            .s_type_anno,
            .s_type_var_alias,
            .s_crash,
            .s_runtime_error,
            .s_break,
            .s_continue,
            => {},
        }
    }

    /// A local nominal construction over a record literal: every declared
    /// defaulted field the literal does not mention is an omission edge to
    /// that field's default. The enumeration (update/unset/backing-shape
    /// rules included) is shared with `DependencyGraph.zig` via
    /// `default_omissions.zig`, so the cycle graph and the demand graph
    /// agree on what "omitted" means. A construction written through a local
    /// alias that names a local nominal declaration omits that declaration's
    /// defaults.
    fn appendOmissionEdges(self: *Pass, decl_stmt: CIR.Statement.Idx, backing_expr: Expr.Idx) Allocator.Error!void {
        var omissions = default_omissions.omittedDefaultsThroughLocalAliases(self.env, decl_stmt, backing_expr);
        while (omissions.next()) |omitted| {
            // `collectDefaults` registered the defaults of `type_decls` and
            // `forward_type_decls`; a construction naming a declaration
            // outside those spans has no graph node (exactly the statements
            // the old per-decl map skipped).
            const default_node = self.default_node_by_field.get(omitted.field_idx) orelse continue;
            try self.addEdge(default_node);
        }
    }

    /// Iterative Tarjan SCC over the finished graph. Each cyclic SCC (size
    /// > 1, or a single node with a self-edge) containing at least one
    /// default reports once—on the SCC's first default in source order—and
    /// drops every default in the SCC.
    fn findAndReportCycles(self: *Pass) Allocator.Error!void {
        const count = self.nodeCount();
        // Visit indices are issued from one, so zero marks an unvisited node.
        const unvisited: u32 = 0;

        var state = TarjanState{
            .index_of = try self.gpa.alloc(u32, count),
            .lowlink_of = try self.gpa.alloc(u32, count),
            .on_stack = try self.gpa.alloc(bool, count),
        };
        defer state.deinit(self.gpa);
        @memset(state.index_of, unvisited);
        @memset(state.on_stack, false);

        var start: u32 = 0;
        while (start < count) : (start += 1) {
            if (state.index_of[start] != unvisited) continue;
            try state.frames.append(self.gpa, .{ .node = start, .edge_cursor = self.edge_starts.items[start] });
            while (state.frames.items.len > 0) {
                const frame = &state.frames.items[state.frames.items.len - 1];
                const node = frame.node;
                if (state.index_of[node] == unvisited) {
                    state.index_of[node] = state.next_index;
                    state.lowlink_of[node] = state.next_index;
                    state.next_index += 1;
                    try state.stack.append(self.gpa, node);
                    state.on_stack[node] = true;
                }
                if (frame.edge_cursor < self.edge_starts.items[node + 1]) {
                    const target = self.edges.items[frame.edge_cursor];
                    frame.edge_cursor += 1;
                    if (state.index_of[target] == unvisited) {
                        try state.frames.append(self.gpa, .{ .node = target, .edge_cursor = self.edge_starts.items[target] });
                    } else if (state.on_stack[target]) {
                        state.lowlink_of[node] = @min(state.lowlink_of[node], state.index_of[target]);
                    }
                    continue;
                }
                // Node finished: pop the frame, fold the lowlink into the
                // parent, and emit an SCC when this node is its root.
                _ = state.frames.pop();
                if (state.frames.items.len > 0) {
                    const parent = state.frames.items[state.frames.items.len - 1].node;
                    state.lowlink_of[parent] = @min(state.lowlink_of[parent], state.lowlink_of[node]);
                }
                if (state.lowlink_of[node] != state.index_of[node]) continue;
                const scc_start = std.mem.findScalarLast(u32, state.stack.items, node) orelse unreachable; // a visited node stays on `stack` until its SCC root pops it, and `node` is that root
                const scc = state.stack.items[scc_start..];
                const cyclic = scc.len > 1 or self.hasSelfEdge(node);
                if (cyclic) try self.reportScc(scc);
                for (scc) |member| state.on_stack[member] = false;
                state.stack.shrinkRetainingCapacity(scc_start);
            }
        }
    }

    fn hasSelfEdge(self: *const Pass, node: u32) bool {
        const start = self.edge_starts.items[node];
        const end = self.edge_starts.items[node + 1];
        return std.mem.findScalar(u32, self.edges.items[start..end], node) != null;
    }

    /// Report a cyclic SCC once and drop every default in it. The report
    /// names the SCC's first default in source order (defaults were
    /// collected in declaration order, so the smallest node id is it).
    fn reportScc(self: *Pass, scc: []const u32) Allocator.Error!void {
        var representative: ?u32 = null;
        for (scc) |member| {
            if (member >= self.defaults.items.len) continue;
            if (representative == null or member < representative.?) representative = member;
        }
        const rep = representative orelse return; // def-only cycle: recursion, not our concern
        const rep_info = self.defaults.items[rep];
        try self.env.pushDiagnostic(Diagnostic{ .record_default_reference_cycle = .{
            .field_name = rep_info.field_name,
            .region = self.env.store.getExprRegion(rep_info.default_expr),
        } });
        for (scc) |member| {
            if (member >= self.defaults.items.len) continue;
            self.env.store.dropAnnoRecordFieldDefault(self.defaults.items[member].field_idx);
        }
    }

    const TarjanState = struct {
        index_of: []u32,
        lowlink_of: []u32,
        on_stack: []bool,
        next_index: u32 = 1,
        stack: std.ArrayListUnmanaged(u32) = .empty,
        frames: std.ArrayListUnmanaged(Frame) = .empty,

        const Frame = struct { node: u32, edge_cursor: u32 };

        fn deinit(state: *TarjanState, gpa: Allocator) void {
            gpa.free(state.index_of);
            gpa.free(state.lowlink_of);
            gpa.free(state.on_stack);
            state.stack.deinit(gpa);
            state.frames.deinit(gpa);
        }
    };
};

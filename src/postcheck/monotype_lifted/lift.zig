//! Closure lifting over Monotype IR.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");

const Common = @import("../common.zig");
const Mono = @import("../monotype/ast.zig");
const MonoType = @import("../monotype/type.zig");
const Ast = @import("ast.zig");
const body_copy = @import("body_copy.zig");
const sequenced = @import("sequenced.zig");
const checked = @import("check").CheckedModule;
const BinderId = @import("check").CheckedBodies.BinderId;

const Allocator = std.mem.Allocator;
const GuardedList = collections.GuardedList;

/// Lift nested Monotype functions into explicit function bodies.
pub fn run(
    allocator: Allocator,
    mono: Mono.Program,
) Common.LowerError!Ast.Program {
    var owned = mono;
    errdefer owned.deinit();

    // Finish fallible preparation before taking any source tables. These
    // cleanup scopes end at the infallible handoff to the output program.
    var program = transfer: {
        var expr_inline_scopes = std.ArrayList(Ast.InlineScopeId).empty;
        errdefer expr_inline_scopes.deinit(allocator);
        try expr_inline_scopes.appendNTimes(allocator, Ast.InlineScopeId.none, owned.exprs.len());
        var stmt_inline_scopes = std.ArrayList(Ast.InlineScopeId).empty;
        errdefer stmt_inline_scopes.deinit(allocator);
        try stmt_inline_scopes.appendNTimes(allocator, Ast.InlineScopeId.none, owned.stmts.len());

        var name_store = owned.names;
        owned.names = @import("check").CheckedNames.NameStore.init(allocator);
        var types = owned.types;
        owned.types = @import("../monotype/type.zig").Store.init(allocator);
        var const_fn_evidence = owned.const_fn_evidence.takeArrayList();
        var const_fn_evidence_targets = owned.const_fn_evidence_targets.takeArrayList();
        var const_fn_evidence_structurals = owned.const_fn_evidence_structurals.takeArrayList();
        var const_fn_evidence_frames = owned.const_fn_evidence_frames.takeArrayList();
        var exprs = owned.exprs.takeArrayList();
        var pats = owned.pats.takeArrayList();
        var stmts = owned.stmts.takeArrayList();
        var locals = owned.locals.takeArrayList();
        var expr_ids = owned.expr_ids.takeArrayList();
        var pat_ids = owned.pat_ids.takeArrayList();
        var typed_locals = owned.typed_locals.takeArrayList();
        var stmt_ids = owned.stmt_ids.takeArrayList();
        var field_exprs = owned.field_exprs.takeArrayList();
        var field_access_segments = owned.field_access_segments.takeArrayList();
        var fn_def_captures = owned.fn_def_captures.takeArrayList();
        var capture_operands = owned.capture_operands.takeArrayList();
        var record_destructs = owned.record_destructs.takeArrayList();
        var str_pattern_steps = owned.str_pattern_steps.takeArrayList();
        var branches = owned.branches.takeArrayList();
        var if_branches = owned.if_branches.takeArrayList();
        var string_literals = owned.string_literals.takeArrayList();
        var proc_debug_names = owned.proc_debug_names;
        owned.proc_debug_names = Mono.ProcDebugNameMap.init(allocator);
        var runtime_schema_requests = owned.runtime_schema_requests.takeArrayList();
        var comptime_sites = owned.comptime_sites.takeArrayList();
        var source_files = owned.source_files.takeArrayList();
        var expr_locs = owned.expr_locs.takeArrayList();
        var expr_regions = owned.expr_regions.takeArrayList();
        var stmt_locs = owned.stmt_locs.takeArrayList();
        var stmt_regions = owned.stmt_regions.takeArrayList();
        var inline_scopes = std.ArrayList(Ast.InlineScope).empty;
        var local_names = owned.local_names.takeArrayList();
        var static_data_values = owned.static_data_values.takeArrayList();

        var output = Ast.Program.init(
            allocator,
            name_store,
            types,
            const_fn_evidence,
            const_fn_evidence_targets,
            const_fn_evidence_structurals,
            const_fn_evidence_frames,
            exprs,
            pats,
            stmts,
            locals,
            expr_ids,
            pat_ids,
            typed_locals,
            stmt_ids,
            field_exprs,
            field_access_segments,
            fn_def_captures,
            capture_operands,
            record_destructs,
            str_pattern_steps,
            branches,
            if_branches,
            string_literals,
            proc_debug_names,
            source_files,
            expr_locs,
            expr_regions,
            stmt_locs,
            stmt_regions,
            inline_scopes,
            expr_inline_scopes,
            stmt_inline_scopes,
            local_names,
            static_data_values,
            comptime_sites,
            owned.next_symbol,
        );
        output.comptime_value_roots = Ast.ProgramList(Common.ComptimeValueRoot, "comptime_value_roots").fromArrayList(owned.comptime_value_roots.takeArrayList());
        output.lowering_modules = Ast.ProgramList(checked.ModuleId, "lowering_modules").fromArrayList(owned.lowering_modules.takeArrayList());
        output.signature_var_steps = Ast.ProgramList(Mono.SignatureVarStep, "signature_var_steps").fromArrayList(owned.signature_var_steps.takeArrayList());
        output.platform_requirement_filling = owned.platform_requirement_filling;
        output.local_name_table = owned.local_name_table;
        owned.local_name_table = .{};
        output.row_join_edges = owned.row_join_edges;
        owned.row_join_edges = .empty;
        name_store = undefined;
        types = undefined;
        const_fn_evidence = undefined;
        const_fn_evidence_targets = undefined;
        const_fn_evidence_structurals = undefined;
        const_fn_evidence_frames = undefined;
        exprs = undefined;
        pats = undefined;
        stmts = undefined;
        locals = undefined;
        expr_ids = undefined;
        pat_ids = undefined;
        typed_locals = undefined;
        stmt_ids = undefined;
        field_exprs = undefined;
        field_access_segments = undefined;
        fn_def_captures = undefined;
        capture_operands = undefined;
        record_destructs = undefined;
        str_pattern_steps = undefined;
        branches = undefined;
        if_branches = undefined;
        string_literals = undefined;
        proc_debug_names = undefined;
        source_files = undefined;
        expr_locs = undefined;
        expr_regions = undefined;
        stmt_locs = undefined;
        stmt_regions = undefined;
        inline_scopes = undefined;
        expr_inline_scopes = undefined;
        stmt_inline_scopes = undefined;
        local_names = undefined;
        static_data_values = undefined;
        comptime_sites = undefined;
        output.runtime_schema_requests = Ast.ProgramList(Ast.RuntimeSchemaRequest, "runtime_schema_requests").fromArrayList(runtime_schema_requests);
        runtime_schema_requests = undefined;
        break :transfer output;
    };
    errdefer program.deinit();
    program.retains_declared_captures = owned.retains_declared_captures;

    const source_view = movedMonoView(&owned, &program);
    if (@import("builtin").mode == .debug) try assertMonotypeSharingInvariant(allocator, &program, source_view.defs);
    var lifter = try Lifter.init(allocator, source_view, &program);
    defer lifter.deinit();

    try lifter.lowerDefsAndRoots();
    program.next_symbol = lifter.symbols.next;
    try lifter.copySharedExprs();

    try sequenced.verify(&program);
    verifyCaptureInvariants(&program);

    owned.deinit();
    return program;
}

/// Debug builds check the Monotype sharing invariant where lifting consumes
/// Monotype: no expression with children is reachable twice from the
/// definitions' bodies, within one body or across bodies. A leaf (a local
/// read, a literal) may be shared, since lowering it again costs nothing.
fn assertMonotypeSharingInvariant(allocator: Allocator, program: *const Ast.Program, defs: []const Mono.Def) Allocator.Error!void {
    const expr_seen = try allocator.alloc(bool, program.exprs.len());
    defer allocator.free(expr_seen);
    @memset(expr_seen, false);
    const stmt_seen = try allocator.alloc(bool, program.stmts.len());
    defer allocator.free(stmt_seen);
    @memset(stmt_seen, false);
    var stack: std.ArrayList(Ast.ExprChild) = .empty;
    defer stack.deinit(allocator);
    var children: std.ArrayList(Ast.ExprChild) = .empty;
    defer children.deinit(allocator);
    for (defs) |def| {
        const body = switch (def.body) {
            .roc => |body| body,
            .hosted => continue,
        };
        try stack.append(allocator, .{ .expr = @fromBackingInt(@backingInt(body)) });
        while (stack.pop()) |item| {
            children.clearRetainingCapacity();
            switch (item) {
                .expr => |id| {
                    try Ast.appendChildren(allocator, program, id, &children);
                    if (expr_seen[@backingInt(id)]) {
                        if (children.items.len != 0) {
                            Common.invariantFmt("Monotype expression {d} ({s}) is reachable from two positions", .{
                                @backingInt(id),
                                @tagName(program.getExpr(id).data),
                            });
                        }
                        continue;
                    }
                    expr_seen[@backingInt(id)] = true;
                },
                .stmt => |id| {
                    if (stmt_seen[@backingInt(id)]) {
                        Common.invariantFmt("Monotype statement {d} is reachable from two positions", .{@backingInt(id)});
                    }
                    stmt_seen[@backingInt(id)] = true;
                    try Ast.appendStmtChildren(allocator, program, id, &children);
                },
            }
            try stack.appendSlice(allocator, children.items);
        }
    }
}

/// Build the read-only Monotype input view after side arrays have been moved
/// into the lifted output program. The source still owns definitions, roots,
/// and specialization metadata until `run` finishes.
fn movedMonoView(source: *const Mono.Program, moved: *const Ast.Program) Mono.ProgramView {
    const source_view = source.view();
    const moved_view = moved.view();
    return .{
        .names = &moved.names,
        .types = moved.types.view(),
        .specs = source_view.specs,
        .fns = source_view.fns,
        .const_fn_evidence = moved_view.const_fn_evidence,
        .const_fn_evidence_targets = moved_view.const_fn_evidence_targets,
        .const_fn_evidence_structurals = moved_view.const_fn_evidence_structurals,
        .const_fn_evidence_frames = moved_view.const_fn_evidence_frames,
        .defs = source_view.defs,
        .nested_defs = source_view.nested_defs,
        .exprs = moved_view.exprs,
        .pats = moved_view.pats,
        .stmts = moved_view.stmts,
        .locals = moved_view.locals,
        .expr_ids = moved_view.expr_ids,
        .pat_ids = moved_view.pat_ids,
        .typed_locals = moved_view.typed_locals,
        .stmt_ids = moved_view.stmt_ids,
        .field_exprs = moved_view.field_exprs,
        .field_access_segments = moved_view.field_access_segments,
        .fn_def_captures = moved_view.fn_def_captures,
        .capture_operands = moved_view.capture_operands,
        .record_destructs = moved_view.record_destructs,
        .str_pattern_steps = moved_view.str_pattern_steps,
        .branches = moved_view.branches,
        .if_branches = moved_view.if_branches,
        .string_literals = moved_view.string_literals,
        .proc_debug_names = &moved.proc_debug_names,
        .roots = source_view.roots,
        .literal_roots = source_view.literal_roots,
        .layout_requests = source_view.layout_requests,
        .comptime_value_reads = source_view.comptime_value_reads,
        .runtime_schema_requests = moved_view.runtime_schema_requests,
        .static_data_values = moved_view.static_data_values,
        .comptime_value_roots = moved_view.comptime_value_roots,
        .comptime_sites = moved_view.comptime_sites,
        .lowering_modules = moved_view.lowering_modules,
        .source_files = moved_view.source_files,
        .expr_locs = moved_view.expr_locs,
        .expr_regions = moved_view.expr_regions,
        .stmt_locs = moved_view.stmt_locs,
        .stmt_regions = moved_view.stmt_regions,
        .local_names = moved_view.local_names,
        .local_name_table = moved_view.local_name_table,
        .next_symbol = source.next_symbol,
    };
}

/// Recompute the capture span of every lifted function that takes part in
/// capturing from the current function bodies, then rebase each function
/// reference's and direct call's capture operand span to the recomputed capture
/// slot order. Transformations that clone or rewrite lifted bodies must call
/// this after they finish mutating the program, because substitutions can drop
/// the reads that made a function capture. Slots and operand spans that already
/// hold the recomputed captures stay as they are and add no rows.
///
/// Only a function that declares captures or supplies them to another function
/// (`takesPartInCapturing`) is walked. A rewrite never makes a body read a free
/// local its function does not declare, so any other function captures nothing
/// and its references need no operands. A program with
/// `retains_declared_captures` keeps every capture a function already declares
/// in addition to those its body reads. Replaced bodies remain in the
/// append-only expression store but are not part of the executable program and
/// therefore need no capture operands.
pub fn recomputeCaptures(allocator: Allocator, program: *Ast.Program) Allocator.Error!void {
    var fns: std.ArrayList(Ast.FnId) = .empty;
    defer fns.deinit(allocator);
    for (0..program.fnCount()) |index| {
        if (takesPartInCapturing(program.getFnAt(index))) {
            try fns.append(allocator, @fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        }
    }
    if (fns.items.len != 0) try recomputeCapturesOf(allocator, program, fns.items);
    try verifyRecomputedCaptures(allocator, program);
}

/// Solve the captures of `fns` from their bodies, and give each its slots and
/// each of its references its operands.
fn recomputeCapturesOf(allocator: Allocator, program: *Ast.Program, fns: []const Ast.FnId) Allocator.Error!void {
    var graph = try CaptureDependencyGraph.init(allocator, program, null);
    defer graph.deinit();
    for (fns) |fn_id| try graph.addPostLiftFn(fn_id);
    try graph.solve();
    try graph.finalizePostLiftOperands();
    for (fns) |fn_id| {
        const captures = graph.states[@backingInt(fn_id)].captures.items;
        if (slotsEqual(program.typedLocalSpan(program.getFn(fn_id).captures), captures)) continue;
        program.setFnCaptures(fn_id, try program.addTypedLocalSpan(captures));
    }
}

fn slotsEqual(slots: anytype, captures: []const Ast.TypedLocal) bool {
    if (slots.len != captures.len) return false;
    for (captures, 0..) |capture, index| {
        const slot = GuardedList.at(slots, index);
        if (slot.local != capture.local or slot.ty != capture.ty) return false;
    }
    return true;
}

/// Whether a function declares captures or supplies them to another function.
/// Nothing else can hold a capture slot or a capture operand.
fn takesPartInCapturing(fn_: Ast.Fn) bool {
    return fn_.captures.len != 0 or fn_.shapes.supplies_captures;
}

/// Debug-only: solve the captures of every function in the program and check
/// that each function's capture slots are exactly its solved set and that each
/// active reference's operands match its target's slots, so a function
/// `recomputeCaptures` left out is proven to capture nothing.
fn verifyRecomputedCaptures(allocator: Allocator, program: *Ast.Program) Allocator.Error!void {
    if (@import("builtin").mode != .debug) return;
    var graph = try CaptureDependencyGraph.init(allocator, program, null);
    defer graph.deinit();
    for (0..program.fnCount()) |index| {
        try graph.addPostLiftFn(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
    }
    try graph.solve();
    for (graph.states, 0..) |state, index| {
        const slots = program.typedLocalSpan(program.getFnAt(index).captures);
        if (slots.len != state.captures.items.len) {
            Common.invariantFmt("lifted function {d} has {d} capture slots but captures {d} locals", .{ index, slots.len, state.captures.items.len });
        }
        for (state.captures.items, 0..) |capture, slot| {
            if (GuardedList.at(slots, slot).local != capture.local) {
                Common.invariantFmt("lifted function {d} capture slot {d} is not the local its body captures", .{ index, slot });
            }
        }
    }
    verifyActiveCaptureInvariants(program, &graph);
}

/// Verify the capture representation that is reachable from current function
/// bodies. Post-lift transforms use append-only stores, so expressions from
/// replaced bodies can retain capture operands for the old function shapes;
/// they are deliberately absent from the active capture graph and cannot reach
/// downstream compilation.
fn verifyActiveCaptureInvariants(program: *const Ast.Program, graph: *const CaptureDependencyGraph) void {
    if (@import("builtin").mode != .debug) return;
    const violation = checkActiveCaptureInvariants(program, graph) catch |err| switch (err) {
        error.OutOfMemory => Common.invariant("verifyActiveCaptureInvariants: out of memory during structural check"),
    };
    if (violation) |message| base.invariant("postcheck invariant violated: {s}", .{message});
}

/// Debug-only structural check that a freshly lifted program's entire capture
/// backing store is internally consistent. Post-lift transforms use append-only
/// stores and can leave replaced expressions behind; `recomputeCaptures` checks
/// the active capture graph instead. Both checks fail at the mutation boundary
/// instead of surfacing as a confusing crash five stages later. Compiled out
/// entirely in release builds—release cost is zero.
///
/// It checks, per function and per `fn_ref`/`call_proc` site:
///   - every capture slot's local carries a CaptureId, and the slot's type
///     agrees with that local's type;
///   - a function's capture slots are sorted by CaptureId with no duplicates;
///   - every binder-derived CaptureId names its local's live checked binder;
///   - an operand span carries exactly the target function's capture slots'
///     CaptureId sequence (same ids, same sorted order), and each operand's
///     value type equals its slot's type.
pub fn verifyCaptureInvariants(program: *const Ast.Program) void {
    if (@import("builtin").mode != .debug) return;
    const violation = checkCaptureInvariants(program) catch |err| switch (err) {
        error.OutOfMemory => Common.invariant("verifyCaptureInvariants: out of memory during structural check"),
    };
    if (violation) |message| base.invariant("postcheck invariant violated: {s}", .{message});
}

/// The check itself, factored out of the panicking wrapper so it can be unit
/// tested: returns the first violated invariant's message, or null if the
/// program's capture representation is consistent.
pub fn checkCaptureInvariants(program: *const Ast.Program) Allocator.Error!?[]const u8 {
    for (program.fnsView()) |fn_| {
        if (checkCaptureSlotSpan(program, program.typedLocalSpan(fn_.captures))) |message| return message;
    }

    for (program.exprsView()) |expr| {
        if (expr.data == .fn_ref) {
            const fn_ref = expr.data.fn_ref;
            if (try checkOperandSpan(program, fn_ref.fn_id, fn_ref.captures)) |message| return message;
        } else if (expr.data == .call_proc) {
            const call = expr.data.call_proc;
            switch (call.callee) {
                .lifted => |fn_id| if (try checkOperandSpan(program, fn_id, call.captures)) |message| return message,
                .func => {},
            }
        }
    }
    return null;
}

fn checkActiveCaptureInvariants(program: *const Ast.Program, graph: *const CaptureDependencyGraph) Allocator.Error!?[]const u8 {
    for (program.fnsView()) |fn_| {
        if (checkCaptureSlotSpan(program, program.typedLocalSpan(fn_.captures))) |message| return message;
    }

    for (graph.edges.items) |edge| {
        if (!edge.active) continue;
        switch (edge.site) {
            .pre_lift => return "post-lift capture graph contained an active pre-lift edge",
            .fn_ref => |expr_id| {
                const data = program.getExpr(expr_id).data;
                if (data != .fn_ref) return "active capture graph function-reference site changed expression kind";
                const fn_ref = data.fn_ref;
                if (fn_ref.fn_id != edge.target) return "active capture graph function-reference target changed";
                if (try checkOperandSpan(program, edge.target, fn_ref.captures)) |message| return message;
            },
            .call_proc => |expr_id| {
                const data = program.getExpr(expr_id).data;
                if (data != .call_proc) return "active capture graph direct-call site changed expression kind";
                const call = data.call_proc;
                const target = switch (call.callee) {
                    .lifted => |fn_id| fn_id,
                    .func => return "active capture graph direct-call target changed kind",
                };
                if (target != edge.target) return "active capture graph direct-call target changed";
                if (try checkOperandSpan(program, edge.target, call.captures)) |message| return message;
            },
        }
    }
    return null;
}

fn checkCaptureSlotSpan(program: *const Ast.Program, slots: anytype) ?[]const u8 {
    var previous: ?checked.CaptureId = null;
    for (0..slots.len) |index| {
        const slot = GuardedList.at(slots, index);
        const local = program.getLocal(slot.local);
        const id = local.identity.captureId() orelse return "capture slot local had no CaptureId";
        if (slot.ty != local.ty) return "capture slot type disagreed with its local type";
        if (id.isCanonical()) {
            const binder = local.identity.binder() orelse return "binder-derived capture slot had no checked binder";
            if (id != checked.CaptureId.fromBinder(binder)) return "binder-derived CaptureId did not match its binder";
        }
        if (previous) |prev| {
            if (@backingInt(prev) > @backingInt(id)) return "capture slots not sorted by CaptureId";
            if (@backingInt(prev) == @backingInt(id)) return "duplicate CaptureId in a capture set";
        }
        previous = id;
    }
    return null;
}

fn checkOperandSpan(program: *const Ast.Program, fn_id: Ast.FnId, operand_span: Ast.Span(Ast.CaptureOperand)) Allocator.Error!?[]const u8 {
    const slots = program.typedLocalSpan(program.getFn(fn_id).captures);
    const operands = program.captureOperandSpan(operand_span);
    if (slots.len != operands.len) return "operand count differed from target capture slot count";
    for (0..slots.len) |index| {
        const slot = GuardedList.at(slots, index);
        const operand = GuardedList.at(operands, index);
        if (operand.id != slotCaptureId(program, slot)) return "operand CaptureId did not match its slot";
        // Types are compared structurally: monomorphization/specialization may
        // give the operand value and its slot distinct interned TypeIds for the
        // same type.
        const value_ty = program.getExpr(operand.value).ty;
        if (!try program.types.typeEql(&program.names, value_ty, slot.ty))
            return "operand value type differed from its capture slot type";
    }
    return null;
}

/// A lifted function id or none, at the width of one id; zero is none.
const MaybeFnId = collections.OptionalId(Ast.FnId);

/// Each definition's lifted function, written for every definition as soon
/// as the table is made.
const DefMap = collections.WriteFirstSlice(Ast.FnId);
const NestedDefMap = collections.WriteFirstSlice(Ast.FnId);
/// Each Monotype function's lifted function, absent until registered. Read
/// before written, so it starts cleared to absent (zero).
const FnMap = []MaybeFnId;

const MonoFnBody = struct {
    args: Mono.Span(Mono.TypedLocal),
    body: Mono.FnBody,
};

const Lifter = struct {
    allocator: Allocator,
    source: Mono.ProgramView,
    output: *Ast.Program,
    expr_done: std.DynamicBitSetUnmanaged,
    stmt_done: std.DynamicBitSetUnmanaged,
    def_map: DefMap,
    nested_def_map: NestedDefMap,
    fn_map: FnMap,
    fn_bodies: std.ArrayList(?MonoFnBody),
    nested_fn_ids: collections.DenseMap(Ast.FnId, void),
    initialized_fns: collections.DenseMap(Ast.FnId, void),
    /// Each place the rewrite reached an expression that an earlier holder
    /// already names. That holder takes a copy of its own of the expression
    /// once lifting has finished (`copySharedExprs`).
    shared_exprs: std.ArrayList(SharedExpr),
    symbols: Common.SymbolGen,
    /// Solved capture set per lifted function, indexed by `Ast.FnId`. Computed
    /// as a least fixed point over the function-reference graph before any body
    /// is rewritten, so it never depends on lifting order or rewrite-collapsed
    /// nodes. Every later stage reads this rather than re-deriving captures by
    /// walking (possibly already-rewritten) bodies.
    fn_captures: []const []const Ast.TypedLocal,
    /// The one buffer every `fn_captures` row lies in.
    fn_capture_rows: []const Ast.TypedLocal,

    fn init(allocator: Allocator, source: Mono.ProgramView, output: *Ast.Program) Allocator.Error!Lifter {
        var expr_done = try std.DynamicBitSetUnmanaged.initEmpty(allocator, output.exprCount());
        errdefer expr_done.deinit(allocator);

        var stmt_done = try std.DynamicBitSetUnmanaged.initEmpty(allocator, output.stmtCount());
        errdefer stmt_done.deinit(allocator);

        return .{
            .allocator = allocator,
            .source = source,
            .output = output,
            .expr_done = expr_done,
            .stmt_done = stmt_done,
            .def_map = .empty,
            .nested_def_map = .empty,
            .fn_map = &.{},
            .fn_bodies = .empty,
            .nested_fn_ids = collections.DenseMap(Ast.FnId, void).init(allocator),
            .initialized_fns = collections.DenseMap(Ast.FnId, void).init(allocator),
            .shared_exprs = .empty,
            .symbols = .{ .next = source.next_symbol },
            .fn_captures = &.{},
            .fn_capture_rows = &.{},
        };
    }

    fn deinit(self: *Lifter) void {
        self.allocator.free(self.fn_capture_rows);
        self.allocator.free(self.fn_captures);
        self.shared_exprs.deinit(self.allocator);
        self.initialized_fns.deinit();
        self.nested_fn_ids.deinit();
        self.fn_bodies.deinit(self.allocator);
        if (self.fn_map.len > 0) self.allocator.free(self.fn_map);
        self.nested_def_map.deinit(self.allocator);
        self.def_map.deinit(self.allocator);
        self.stmt_done.deinit(self.allocator);
        self.expr_done.deinit(self.allocator);
    }

    fn lowerDefsAndRoots(self: *Lifter) Allocator.Error!void {
        self.fn_map = try self.allocator.alloc(MaybeFnId, self.source.fns.len);
        @memset(self.fn_map, .none);

        self.def_map = try DefMap.init(self.allocator, self.source.defs.len);

        for (self.source.defs, 0..) |def, index| {
            const fn_id = try self.output.reserveFnSlot();
            try self.fn_bodies.append(self.allocator, .{ .args = def.args, .body = def.body });
            self.def_map.set(index, fn_id);
            if (def.fn_id.get()) |source_fn_id| self.registerFn(source_fn_id, fn_id);
        }

        self.nested_def_map = try NestedDefMap.init(self.allocator, self.source.nested_defs.len);
        for (self.source.nested_defs, 0..) |def, index| {
            const fn_id = try self.output.reserveFnSlot();
            try self.fn_bodies.append(self.allocator, .{ .args = def.args, .body = .{ .roc = def.body } });
            self.nested_def_map.set(index, fn_id);
            try self.nested_fn_ids.put(fn_id, {});
            self.registerFn(def.fn_id, fn_id);
        }

        try self.computeCaptureFixpoint();

        for (self.source.defs, 0..) |def, index| {
            try self.lowerTopLevelDef(self.def_map.get(index), def);
        }

        for (self.source.nested_defs, 0..) |def, index| {
            try self.lowerNestedDef(self.nested_def_map.get(index), def);
        }

        for (0..self.output.fnCount()) |index| {
            const fn_id: Ast.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            if (self.initialized_fns.contains(fn_id)) continue;
            Common.invariant("Monotype Lifted function was reserved but not initialized");
        }

        try self.completeFunctionReferenceCaptures();

        for (self.source.roots) |root| {
            const raw = @backingInt(root.def);
            if (raw >= self.def_map.len()) Common.invariant("Monotype root references a missing definition");
            const fn_id = self.def_map.get(raw);
            try self.output.addRoot(.{
                .fn_id = fn_id,
                .request = root.request,
                .owner = root.owner,
            });
        }

        // Literal roots keep their positions, which are their ids.
        for (self.source.literal_roots) |root| {
            const raw = @backingInt(root.def);
            if (raw >= self.def_map.len()) Common.invariant("Monotype literal root references a missing definition");
            const fn_id = self.def_map.get(raw);
            try self.output.addLiteralRoot(.{
                .fn_id = fn_id,
                .module = root.module,
                .site = root.site,
            });
        }

        for (self.source.layout_requests) |request| {
            const fn_id = if (request.def.get()) |def| blk: {
                const raw = @backingInt(def);
                if (raw >= self.def_map.len()) Common.invariant("Monotype static data layout request references a missing definition");
                break :blk self.def_map.get(raw);
            } else null;
            try self.output.addLayoutRequest(.{
                .checked_type = request.checked_type,
                .ty = request.ty,
                .fn_id = fn_id,
                .const_locator = request.const_locator,
            });
        }

        // Lifting moves bodies between functions but reads no new evaluated
        // root, so Monotype's record of that demand carries unchanged.
        for (self.source.comptime_value_reads) |root| {
            try self.output.addComptimeValueRead(root);
        }
    }

    fn completeFunctionReferenceCaptures(self: *Lifter) Allocator.Error!void {
        try finalizeProgramFunctionReferenceCaptures(self.output, self.fn_captures);
    }

    fn lowerTopLevelDef(self: *Lifter, fn_id: Ast.FnId, def: Mono.Def) Allocator.Error!void {
        if (self.fn_captures[@backingInt(fn_id)].len != 0) {
            Common.invariant("top-level Monotype definition has free locals after checked closure collection");
        }

        var shapes: Ast.FnShapes = .{};
        const body: Ast.FnBody = switch (def.body) {
            .roc => |body| blk: {
                const outer_shapes = self.output.beginFnShapes(fn_id);
                try self.rewriteExpr(fn_id, body);
                shapes = self.output.finishFnShapes(outer_shapes);
                break :blk .{ .roc = body };
            },
            .hosted => |vars| .{ .hosted = vars },
        };
        var source = if (def.fn_id.get()) |source_fn_id| self.source.fnSource(source_fn_id) else null;
        if (source) |*template| template.frozen_fn = def.fn_id;
        self.output.setFn(fn_id, .{
            .symbol = def.symbol,
            .args = def.args,
            .captures = .empty(),
            .body = body,
            .ret = def.ret,
            .shapes = shapes,
        });
        self.output.setFnIdentity(fn_id, .{ .source = source, .root_identity = def.root_identity, .decl_loc = def.decl_loc });
        try self.initialized_fns.put(fn_id, {});
    }

    fn lowerNestedDef(self: *Lifter, fn_id: Ast.FnId, def: Mono.NestedDef) Allocator.Error!void {
        const outer_shapes = self.output.beginFnShapes(fn_id);
        try self.rewriteExpr(fn_id, def.body);
        const shapes = self.output.finishFnShapes(outer_shapes);
        const capture_span = try self.output.addTypedLocalSpan(self.fn_captures[@backingInt(fn_id)]);
        var source = self.source.fnSource(def.fn_id);
        source.frozen_fn = .some(def.fn_id);
        self.output.setFn(fn_id, .{
            .symbol = def.symbol,
            .args = def.args,
            .captures = capture_span,
            .body = .{ .roc = def.body },
            .ret = def.ret,
            .shapes = shapes,
        });
        self.output.setFnIdentity(fn_id, .{ .source = source, .decl_loc = def.decl_loc });
        try self.initialized_fns.put(fn_id, {});
    }

    /// The rewrite keeps its own work stack, so expression nesting and
    /// statement sequences never become native call depth. Children are
    /// pushed in reverse so they are rewritten in source order; each
    /// expression's completion is pushed before the children it follows.
    const RewriteWork = union(enum) {
        expr: struct { id: Mono.ExprId, holder: Holder },
        /// A statement of a list `holder` holds.
        stmt: struct { id: Mono.StmtId, holder: Mono.ExprId },
        finish_fn_def: Mono.ExprId,
        finish_call_proc: Mono.ExprId,
        /// A call of a function definition written as its callee.
        finish_fn_def_call: Mono.ExprId,
        finish_lambda: LambdaFinish,
    };

    /// An inline lambda's lifted function, completed once its body has been
    /// rewritten inside the function's own shape scope.
    const LambdaFinish = struct {
        fn_id: Ast.FnId,
        ty: @import("../monotype/type.zig").TypeId,
        lambda: Mono.LambdaExpr,
        /// The lambda expression's location, where its function is defined.
        decl_loc: base.SourceLoc,
        outer_shapes: Ast.Program.FnShapesScope,
        /// Owned: the lambda's solved capture slots.
        captures: []const Ast.TypedLocal,
    };

    /// What names an expression the rewrite reaches.
    const Holder = union(enum) {
        /// The function whose body the expression is.
        body: Ast.FnId,
        /// The expression it stands directly inside, or whose statement
        /// list holds the statement it is the value of.
        expr: Mono.ExprId,
    };

    /// An expression with expressions inside it that `holder` names after an
    /// earlier holder does, reached while rewriting `owner`'s body.
    const SharedExpr = struct {
        holder: Holder,
        expr: Mono.ExprId,
        owner: Ast.FnId,

        fn holderOrder(shared: SharedExpr) u64 {
            return switch (shared.holder) {
                .body => |fn_id| @backingInt(fn_id),
                .expr => |expr| (@as(u64, 1) << 32) | @backingInt(expr),
            };
        }

        fn lessThan(_: void, lhs: SharedExpr, rhs: SharedExpr) bool {
            return lhs.holderOrder() < rhs.holderOrder();
        }
    };

    /// The rewrite reached `expr` a second time, through `holder`: Monotype
    /// names one restored constant from every place that reads it.
    fn noteSharedExpr(self: *Lifter, holder: Holder, expr: Mono.ExprId) Allocator.Error!void {
        if (self.output.getExpr(expr).data.isLeaf()) return;
        try self.shared_exprs.append(self.allocator, .{
            .holder = holder,
            .expr = expr,
            .owner = self.output.shapes_owner orelse Common.invariant("a lifted expression was rewritten outside any function body"),
        });
    }

    /// Give every holder after an expression's first a copy of its own of
    /// that expression, so each expression with expressions inside it has
    /// exactly one parent (design.md "Operand Sequencing"). The first holder
    /// keeps the original, and nothing else in any body is copied.
    fn copySharedExprs(self: *Lifter) Allocator.Error!void {
        const shared = self.shared_exprs.items;
        if (shared.len == 0) return;
        const output = self.output;
        std.mem.sort(SharedExpr, shared, {}, SharedExpr.lessThan);
        var inside: std.ArrayList(Ast.ExprId) = .empty;
        defer inside.deinit(self.allocator);
        var start: usize = 0;
        while (start < shared.len) {
            const first = shared[start];
            var end = start + 1;
            while (end < shared.len and shared[end].holderOrder() == first.holderOrder()) end += 1;
            defer start = end;

            // The copies' shapes are their holder's function's.
            const outer_shapes = output.beginFnShapes(first.owner);
            switch (first.holder) {
                .body => |fn_id| {
                    var function = output.getFn(fn_id);
                    function.body = .{ .roc = try body_copy.copy(output, first.expr) };
                    output.setFn(fn_id, function);
                },
                .expr => |holder| {
                    inside.clearRetainingCapacity();
                    for (shared[start..end]) |entry| try inside.append(self.allocator, entry.expr);
                    try body_copy.copyInside(output, holder, inside.items);
                },
            }
            const shapes = output.finishFnShapes(outer_shapes);
            var function = output.getFn(first.owner);
            function.shapes = function.shapes.merged(shapes);
            output.setFn(first.owner, function);
        }
    }

    fn rewriteExpr(self: *Lifter, fn_id: Ast.FnId, root: Mono.ExprId) Allocator.Error!void {
        var work: std.ArrayList(RewriteWork) = .empty;
        defer {
            for (work.items) |item| switch (item) {
                .finish_lambda => |finish| self.allocator.free(finish.captures),
                .expr, .stmt, .finish_fn_def, .finish_call_proc, .finish_fn_def_call => {},
            };
            work.deinit(self.allocator);
        }
        try work.append(self.allocator, .{ .expr = .{ .id = root, .holder = .{ .body = fn_id } } });
        while (work.pop()) |item| switch (item) {
            .expr => |expr| try self.pushRewriteExprWork(&work, expr.id, expr.holder),
            .stmt => |stmt| try self.pushRewriteStmtWork(&work, stmt.id, stmt.holder),
            .finish_fn_def => |expr_id| {
                const fn_def = self.output.getExpr(expr_id).data.fn_def;
                const lifted = self.liftedFn(fn_def.fn_id);
                const captures = try self.fnRefCaptureExprSpanForFnDef(lifted, fn_def.captures, expr_id);
                try self.output.setExprData(expr_id, .{ .fn_ref = .{
                    .fn_id = lifted,
                    .captures = captures,
                } });
            },
            .finish_call_proc => |expr_id| try self.finishRewrittenProcCall(expr_id),
            .finish_fn_def_call => |expr_id| try self.finishFnDefCall(expr_id),
            .finish_lambda => |finish| {
                defer self.allocator.free(finish.captures);
                try self.finishLiftedLambda(finish);
            },
        };
    }

    fn pushRewriteStmtWork(self: *Lifter, work: *std.ArrayList(RewriteWork), stmt_id: Mono.StmtId, holder: Mono.ExprId) Allocator.Error!void {
        const stmt = self.output.getStmt(stmt_id);
        const value: ?Mono.ExprId = switch (stmt) {
            .let_ => |let_| let_.value,
            .expr, .expect, .dbg => |expr| expr,
            .return_ => |ret| ret.value,
            .uninitialized, .crash, .checked_error => null,
        };
        const index = @backingInt(stmt_id);
        if (self.stmt_done.isSet(index)) {
            // Another list holds this statement too, and so its value.
            if (value) |expr| try self.noteSharedExpr(.{ .expr = holder }, expr);
            return;
        }
        self.stmt_done.set(index);

        self.output.noteStmtShapes(stmt);
        if (value) |expr| try work.append(self.allocator, .{ .expr = .{ .id = expr, .holder = .{ .expr = holder } } });
    }

    fn pushRewriteExprWork(self: *Lifter, work: *std.ArrayList(RewriteWork), expr_id: Mono.ExprId, holder: Holder) Allocator.Error!void {
        const index = @backingInt(expr_id);
        if (self.expr_done.isSet(index)) {
            try self.noteSharedExpr(holder, expr_id);
            return;
        }
        self.expr_done.set(index);

        const output = self.output;
        const expr = output.getExpr(expr_id);
        output.noteExprShapes(expr);
        // Children are appended in source order, then reversed onto the stack.
        const children_start = work.items.len;
        defer std.mem.reverse(RewriteWork, work.items[children_start..]);
        const Children = struct {
            list: *std.ArrayList(RewriteWork),
            allocator: Allocator,
            program: *const Ast.Program,
            holder: Mono.ExprId,

            fn add(children: @This(), item: RewriteWork) Allocator.Error!void {
                try children.list.append(children.allocator, item);
            }

            fn child(children: @This(), child_expr: Mono.ExprId) Allocator.Error!void {
                try children.add(.{ .expr = .{ .id = child_expr, .holder = .{ .expr = children.holder } } });
            }

            fn span(children: @This(), items: Ast.Span(Ast.ExprId)) Allocator.Error!void {
                const values = children.program.exprSpan(items);
                for (0..values.len) |value_index| try children.child(GuardedList.at(values, value_index));
            }

            fn fields(children: @This(), items: Ast.Span(Ast.FieldExpr)) Allocator.Error!void {
                const values = children.program.fieldExprSpan(items);
                for (0..values.len) |value_index| try children.child(GuardedList.at(values, value_index).value);
            }

            fn stmts(children: @This(), items: Ast.Span(Ast.StmtId)) Allocator.Error!void {
                const values = children.program.stmtSpan(items);
                for (0..values.len) |value_index| try children.add(.{ .stmt = .{ .id = GuardedList.at(values, value_index), .holder = children.holder } });
            }
        };
        const children = Children{ .list = work, .allocator = self.allocator, .program = output, .holder = expr_id };
        switch (expr.data) {
            .@"unreachable",
            .local,
            .unit,
            .int_lit,
            .frac_f32_lit,
            .frac_f64_lit,
            .dec_lit,
            .str_lit,
            .bytes_lit,
            .uninitialized,
            .uninitialized_payload,
            .crash,
            .checked_error,
            .comptime_exhaustiveness_failed,
            => {},
            .fn_ref => |fn_ref| {
                const operands = output.captureOperandSpan(fn_ref.captures);
                for (0..operands.len) |operand_index| try children.child(GuardedList.at(operands, operand_index).value);
            },
            .list,
            .tuple,
            => |items| try children.span(items),
            .record => |fields| try children.fields(fields),
            .record_update => |update| {
                try children.child(update.base);
                try children.fields(update.fields);
            },
            .tag => |tag| try children.span(tag.payloads),
            .static_data_candidate => |candidate| if (candidate.value.subexpression()) |sub| try children.child(sub),
            .comptime_value => |candidate| try children.child(candidate.initializer),
            .typed_boundary => |boundary| try children.child(boundary.value),
            .row_widen => |widen| try children.child(widen.value),
            .nominal,
            .dbg,
            .expect,
            => |child| try children.child(child),
            .return_ => |ret| try children.child(ret.value),
            .expect_err => |expect_err| try children.child(expect_err.msg),
            .literal_rejected => |rejected| try children.child(rejected.msg),
            .let_ => |let_| {
                try children.child(let_.value);
                try children.child(let_.rest);
            },
            .lambda => |lambda| if (try self.beginLiftedLambda(expr_id, expr.ty, lambda)) |finish| {
                // The body is the lifted function's, not this expression's.
                try children.add(.{ .expr = .{ .id = lambda.body, .holder = .{ .body = finish.fn_id } } });
                children.add(.{ .finish_lambda = finish }) catch |err| {
                    self.allocator.free(finish.captures);
                    return err;
                };
            },
            .def_ref => |def_id| {
                const raw = @backingInt(def_id);
                if (raw >= self.def_map.len()) Common.invariant("Monotype definition reference was outside the definition table");
                const fn_id = self.def_map.get(raw);
                const captures = try self.captureExprSpanForFn(fn_id, expr_id);
                try output.setExprData(expr_id, .{ .fn_ref = .{
                    .fn_id = fn_id,
                    .captures = captures,
                } });
            },
            .fn_def => |fn_def| {
                const captures = output.fnDefCaptureSpan(fn_def.captures);
                for (0..captures.len) |capture_index| try children.child(GuardedList.at(captures, capture_index).value);
                try children.add(.{ .finish_fn_def = expr_id });
            },
            .call_value => |call| {
                // A call whose function is defined where it is called calls
                // that function directly, as a call through a name bound to
                // it does. The definition's capture values are evaluated
                // first, as they would be to build the function value.
                const callee = output.getExpr(call.callee).data;
                if (callee == .fn_def) {
                    const captures = output.fnDefCaptureSpan(callee.fn_def.captures);
                    for (0..captures.len) |capture_index| try children.child(GuardedList.at(captures, capture_index).value);
                    try children.span(call.args);
                    try children.add(.{ .finish_fn_def_call = expr_id });
                    return;
                }
                try children.child(call.callee);
                try children.span(call.args);
            },
            .call_proc => |call| {
                try children.span(call.args);
                const operands = output.captureOperandSpan(call.captures);
                for (0..operands.len) |operand_index| try children.child(GuardedList.at(operands, operand_index).value);
                try children.add(.{ .finish_call_proc = expr_id });
            },
            .low_level => |call| try children.span(call.args),
            .field_access => |field| try children.child(field.receiver),
            .tuple_access => |access| try children.child(access.tuple),
            .structural_eq => |eq| {
                try children.child(eq.lhs);
                try children.child(eq.rhs);
            },
            .structural_hash => |h| {
                try children.child(h.value);
                try children.child(h.hasher);
            },
            .match_ => |match| {
                try children.child(match.scrutinee);
                const branches = output.branchSpan(match.branches);
                for (0..branches.len) |branch_index| {
                    const branch = GuardedList.at(branches, branch_index);
                    try children.stmts(branch.bindings);
                    if (branch.guard.get()) |guard| try children.child(guard);
                    try children.child(branch.body);
                }
            },
            .if_ => |if_| {
                const branches = output.ifBranchSpan(if_.branches);
                for (0..branches.len) |branch_index| {
                    const branch = GuardedList.at(branches, branch_index);
                    try children.child(branch.cond);
                    try children.child(branch.body);
                }
                try children.child(if_.final_else);
            },
            .if_initialized_payload => |payload_switch| {
                // `payload` reads an enclosing binding (see
                // `Mono.InitializedPayloadSwitch`); it is neither rewritten
                // nor bound here.
                try children.child(payload_switch.cond);
                try children.child(payload_switch.initialized);
                try children.child(payload_switch.uninitialized);
            },
            .try_sequence => |sequence| {
                try children.child(sequence.try_expr);
                try children.child(sequence.ok_body);
            },
            .try_record_sequence => |sequence| {
                try children.child(sequence.try_expr);
                try children.child(sequence.ok_body);
            },
            .block => |block| {
                try children.stmts(block.statements);
                try children.child(block.final_expr);
            },
            .loop_ => |loop| {
                try children.span(loop.initial_values);
                try children.child(loop.body);
            },
            .break_ => |maybe| if (maybe) |value| try children.child(value),
            .continue_ => |continue_| try children.span(continue_.values),
            .join_point => |join_point| {
                try children.child(join_point.body);
                try children.child(join_point.remainder);
            },
            .jump => |jump| {
                try children.span(jump.loop_values);
                try children.span(jump.args);
            },
        }
    }

    fn finishFnDefCall(self: *Lifter, expr_id: Mono.ExprId) Allocator.Error!void {
        const call = self.output.getExpr(expr_id).data.call_value;
        const fn_def = self.output.getExpr(call.callee).data.fn_def;
        const lifted = self.liftedFn(fn_def.fn_id);
        try self.output.setExprData(expr_id, .{ .call_proc = .{
            .callee = .{ .lifted = lifted },
            .args = call.args,
            .captures = try self.fnRefCaptureExprSpanForFnDef(lifted, fn_def.captures, expr_id),
        } });
    }

    fn finishRewrittenProcCall(self: *Lifter, expr_id: Mono.ExprId) Allocator.Error!void {
        const call = self.output.getExpr(expr_id).data.call_proc;
        const RewrittenProcCall = struct {
            callee: Mono.ProcCallee,
            captures: Ast.Span(Ast.CaptureOperand),
        };
        const rewritten: RewrittenProcCall = switch (call.callee) {
            .func => |slot| switch (slot) {
                .local => |mono_fn_id| blk: {
                    const fn_id = self.liftedFn(mono_fn_id);
                    break :blk .{
                        .callee = .{ .lifted = fn_id },
                        .captures = if (call.captures.len == 0)
                            try self.captureExprSpanForFn(fn_id, expr_id)
                        else
                            call.captures,
                    };
                },
            },
            .lifted => |fn_id| .{
                .callee = .{ .lifted = fn_id },
                .captures = if (call.captures.len == 0)
                    try self.captureExprSpanForFn(fn_id, expr_id)
                else
                    call.captures,
            },
        };
        try self.output.setExprData(expr_id, .{ .call_proc = .{
            .callee = rewritten.callee,
            .args = call.args,
            .captures = rewritten.captures,
            .is_cold = call.is_cold,
            .demand_shaped = call.demand_shaped,
        } });
    }

    /// Lift an inline lambda up to rewriting its body. Returns the
    /// completion to run once the body is rewritten, or null when the lambda
    /// was already lifted and its reference is complete.
    fn beginLiftedLambda(self: *Lifter, expr_id: Mono.ExprId, ty: @import("../monotype/type.zig").TypeId, lambda: Mono.LambdaExpr) Allocator.Error!?LambdaFinish {
        const fn_id = try self.reserveFn(lambda.fn_id);
        if (self.nested_fn_ids.contains(fn_id) or self.initialized_fns.contains(fn_id)) {
            const captures = try self.captureExprSpanForFn(fn_id, expr_id);
            try self.output.setExprData(expr_id, .{ .fn_ref = .{
                .fn_id = fn_id,
                .captures = captures,
            } });
            return null;
        }

        try self.setFnBody(fn_id, .{ .args = lambda.args, .body = .{ .roc = lambda.body } });

        // Inline lambdas are never the target of a direct/devirtualized call
        // (those resolve to defs or nested defs), so they need no fixpoint
        // entry: their captures are computed here, reading the already-solved
        // capture sets of any defs they reference and descending inline into
        // their own nested lambdas.
        var captures = CaptureSet.init(self);
        defer captures.deinit();
        var bound = BoundSet.init(self.allocator);
        defer bound.deinit();
        try bindTypedLocals(self.output, &bound, self.output.typedLocalSpan(lambda.args));
        try captures.collectExpr(lambda.body, &bound);
        if (self.output.retains_declared_captures) {
            const stored = self.output.typedLocalSpan(lambda.stored_captures);
            for (0..stored.len) |index| try captures.addIfFree(GuardedList.at(stored, index).local, &bound);
        }
        sortCaptureSlots(self.output, captures.items.items);

        const capture_exprs = try self.captureOperandSpanForSlots(captures.items.items, &.{}, expr_id);
        try self.output.setExprData(expr_id, .{ .fn_ref = .{
            .fn_id = fn_id,
            .captures = capture_exprs,
        } });

        const owned_captures = try self.allocator.dupe(Ast.TypedLocal, captures.items.items);
        return .{
            .fn_id = fn_id,
            .ty = ty,
            .lambda = lambda,
            .decl_loc = self.output.exprLoc(expr_id),
            .outer_shapes = self.output.beginFnShapes(fn_id),
            .captures = owned_captures,
        };
    }

    fn finishLiftedLambda(self: *Lifter, finish: LambdaFinish) Allocator.Error!void {
        const fn_id = finish.fn_id;
        const lambda = finish.lambda;
        const shapes = self.output.finishFnShapes(finish.outer_shapes);
        const capture_span = try self.output.addTypedLocalSpan(finish.captures);
        var source = self.source.fnSource(lambda.fn_id);
        source.frozen_fn = .some(lambda.fn_id);
        self.output.setFn(fn_id, .{
            .symbol = self.symbols.fresh(),
            .args = lambda.args,
            .captures = capture_span,
            .body = .{ .roc = lambda.body },
            .ret = functionRet(&self.output.types, finish.ty),
            .shapes = shapes,
        });
        self.output.setFnIdentity(fn_id, .{ .source = source, .decl_loc = finish.decl_loc });
        try self.initialized_fns.put(fn_id, {});
    }

    fn reserveFn(self: *Lifter, mono_fn_id: Mono.FnId) Allocator.Error!Ast.FnId {
        const raw = @backingInt(mono_fn_id);
        if (raw >= self.fn_map.len) Common.invariant("Monotype lambda referenced a missing function specialization");
        if (self.fn_map[raw].get()) |existing| return existing;

        const fn_id = try self.output.reserveFnSlot();
        try self.fn_bodies.append(self.allocator, null);
        self.fn_map[raw] = .of(fn_id);
        return fn_id;
    }

    fn setFnBody(self: *Lifter, fn_id: Ast.FnId, body: MonoFnBody) Allocator.Error!void {
        const raw = @backingInt(fn_id);
        if (raw >= self.fn_bodies.items.len) Common.invariant("lifted function body id was outside body table");
        self.fn_bodies.items[raw] = body;
    }

    /// Solve every function's capture set as a fixed point over the
    /// function-reference graph. Each function body and conditional capture
    /// operand expression is summarized once; a worklist then propagates only
    /// newly discovered captures through affected reference edges.
    fn computeCaptureFixpoint(self: *Lifter) Allocator.Error!void {
        // `count` covers top-level defs and nested defs only; inline lambdas are
        // reserved later, during `rewriteExpr`. Sizing here is what
        // keeps inline lambdas out of the graph, which is sound because they are
        // never direct-call targets. Their captures are computed when lifting
        // reaches the lambda, from the already-solved def/nested-def states.
        var graph = try CaptureDependencyGraph.init(self.allocator, self.output, self);
        defer graph.deinit();
        try graph.buildPreLift(self.fn_bodies.items);
        try graph.solve();

        const count = self.output.fnCount();
        var total: usize = 0;
        for (graph.states[0..count]) |state| total += state.captures.items.len;
        const rows = try self.allocator.alloc(Ast.TypedLocal, total);
        errdefer self.allocator.free(rows);
        const table = try self.allocator.alloc([]const Ast.TypedLocal, count);
        var start: usize = 0;
        for (graph.states[0..count], table) |state, *captures| {
            const end = start + state.captures.items.len;
            @memcpy(rows[start..end], state.captures.items);
            captures.* = rows[start..end];
            start = end;
        }
        self.fn_capture_rows = rows;
        self.fn_captures = table;
    }

    fn registerFn(self: *Lifter, mono_fn_id: Mono.FnId, fn_id: Ast.FnId) void {
        const raw = @backingInt(mono_fn_id);
        if (raw >= self.fn_map.len) Common.invariant("Monotype definition referenced a missing function specialization");
        if (self.fn_map[raw].get()) |existing| {
            if (existing != fn_id) Common.invariant("Monotype function specialization was assigned two lifted function ids");
            return;
        }
        self.fn_map[raw] = .of(fn_id);
    }

    fn liftedFn(self: *Lifter, mono_fn_id: Mono.FnId) Ast.FnId {
        const raw = @backingInt(mono_fn_id);
        if (raw >= self.fn_map.len) Common.invariant("Monotype expression referenced a missing function specialization");
        return self.fn_map[raw].get() orelse
            Common.invariant("Monotype expression referenced a function specialization before lifting registered it");
    }

    fn captureExprSpanForFn(self: *Lifter, fn_id: Ast.FnId, call_expr: Mono.ExprId) Allocator.Error!Ast.Span(Ast.CaptureOperand) {
        return try self.captureOperandSpanForSlots(self.fn_captures[@backingInt(fn_id)], &.{}, call_expr);
    }

    /// Build the keyed capture operand span for a function reference. `slots`
    /// are the target function's canonically-sorted capture slots; the result
    /// is one operand per slot, in the same sorted order, so the join is an
    /// exact keyed walk. An operand's value comes from a matching explicit
    /// pre-lift capture operand (`explicit`, keyed by CaptureId) when present,
    /// otherwise an implicit read of the slot's local in the reference context.
    fn captureOperandSpanForSlots(
        self: *Lifter,
        slots: []const Ast.TypedLocal,
        explicit: anytype,
        call_expr: Mono.ExprId,
    ) Allocator.Error!Ast.Span(Ast.CaptureOperand) {
        if (slots.len == 0) return .empty();

        const saved_loc = self.output.current_loc;
        defer self.output.current_loc = saved_loc;
        const saved_region = self.output.current_region;
        defer self.output.current_region = saved_region;
        const call_loc = self.output.exprLoc(call_expr);
        if (call_loc.hasLocation()) self.output.current_loc = call_loc;
        const call_region = self.output.exprRegion(call_expr);
        if (!call_region.isEmpty()) self.output.current_region = call_region;

        const operands = try self.allocator.alloc(Ast.CaptureOperand, slots.len);
        defer self.allocator.free(operands);
        for (0..slots.len) |index| {
            const slot = GuardedList.at(slots, index);
            const slot_local = self.output.getLocal(slot.local);
            const id = slot_local.identity.checkedCaptureId() orelse slotCaptureId(self.output, slot);
            const value = explicitCaptureValueForSlot(self.output, explicit, slot) orelse
                try self.output.addExpr(.{ .ty = slot.ty, .data = .{ .local = slot.local } });
            operands[index] = .{ .id = id, .value = value };
        }
        return try self.output.addCaptureOperandSpan(operands);
    }

    fn fnRefCaptureExprSpanForFnDef(
        self: *Lifter,
        fn_id: Ast.FnId,
        explicit_span: Ast.Span(Ast.FnDefCapture),
        call_expr: Mono.ExprId,
    ) Allocator.Error!Ast.Span(Ast.CaptureOperand) {
        const explicit = self.output.fnDefCaptureSpan(explicit_span);
        return try self.captureOperandSpanForSlots(self.fn_captures[@backingInt(fn_id)], explicit, call_expr);
    }
};

/// Find the lift-boundary operand explicitly keyed to capture `slot`.
///
/// Source-authored/check-generated operand keys are provisional and join to the
/// slot's checked identity. Lift-generated keys already name the lifted slot
/// and join directly to its runtime identity. The key's namespace makes this
/// distinction explicit; the operand value remains opaque.
fn operandValueForSlot(program: *const Ast.Program, existing: anytype, slot: Ast.TypedLocal) ?Ast.ExprId {
    const slot_local = program.getLocal(slot.local);
    const lifted_id = slotCaptureId(program, slot);
    var value: ?Ast.ExprId = null;
    for (0..existing.len) |index| {
        const operand = GuardedList.at(existing, index);
        const matches = if (operand.id.isLiftGenerated())
            operand.id == lifted_id
        else if (slot_local.identity.checkedCaptureId()) |checked_id|
            operand.id == checked_id
        else
            operand.id == lifted_id;
        if (matches) {
            if (value != null) Common.invariant("capture operands declared one key more than once");
            value = operand.value;
        }
    }
    return value;
}

/// Recompute a function reference / direct call's keyed capture operand span so it
/// matches `slots` (the target's canonically-sorted capture slots) exactly, in
/// the same order. Each operand's value is preserved from the node's existing
/// operands (keyed by CaptureId) when present—this keeps explicit non-local
/// values supplied at checked closure creation and const-fn restore—otherwise
/// it is an implicit read of the slot's local at the reference site.
fn rebuildCaptureOperandSpan(
    program: *Ast.Program,
    existing_span: Ast.Span(Ast.CaptureOperand),
    slots: anytype,
    call_expr: Ast.ExprId,
    bound: *const BoundSet,
) Allocator.Error!Ast.Span(Ast.CaptureOperand) {
    if (slots.len == 0) return .empty();

    const existing = program.captureOperandSpan(existing_span);

    const saved_loc = program.current_loc;
    defer program.current_loc = saved_loc;
    const saved_region = program.current_region;
    defer program.current_region = saved_region;
    const call_loc = program.exprLoc(call_expr);
    if (call_loc.hasLocation()) program.current_loc = call_loc;
    const call_region = program.exprRegion(call_expr);
    if (!call_region.isEmpty()) program.current_region = call_region;

    const operands = try program.allocator.alloc(Ast.CaptureOperand, slots.len);
    defer program.allocator.free(operands);
    for (0..slots.len) |index| {
        const slot = GuardedList.at(slots, index);
        const id = slotCaptureId(program, slot);
        const existing_value = operandValueForSlot(program, existing, slot);
        const value = if (existing_value) |candidate| blk: {
            const data = program.getExpr(candidate).data;
            if (data != .local) break :blk candidate;
            const candidate_local = data.local;
            const active = (try bound.bindingFor(program, candidate_local)) orelse break :blk candidate;
            if (active == candidate_local) break :blk candidate;
            break :blk try program.addExpr(.{ .ty = slot.ty, .data = .{ .local = active } });
        } else blk: {
            const active = (try bound.bindingFor(program, slot.local)) orelse slot.local;
            break :blk try program.addExpr(.{ .ty = slot.ty, .data = .{ .local = active } });
        };
        operands[index] = .{ .id = id, .value = value };
    }
    return try program.addCaptureOperandSpan(operands);
}

/// Recompute every function reference / direct call's capture operand span to
/// match the recomputed capture slots in `fn_captures`. Used after a Lifted-IR
/// mutation (spec_constr, inlining) reshapes capture sets.
fn finalizeProgramFunctionReferenceCaptures(
    program: *Ast.Program,
    fn_captures: []const []const Ast.TypedLocal,
) Allocator.Error!void {
    var walker = CaptureSet.initForProgram(program.allocator, program, fn_captures);
    defer walker.deinit();
    walker.finalize_operands = true;
    var bound = BoundSet.init(program.allocator);
    defer bound.deinit();

    for (0..program.fnCount()) |raw| {
        walker.clear();
        bound.clear();
        const fn_: Ast.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(raw))));
        var body = program.getFn(fn_);
        try bindTypedLocals(program, &bound, program.typedLocalSpan(body.args));
        switch (body.body) {
            .roc => |expr| {
                // Filling in operands is what makes a reference supply them.
                const outer_shapes = program.beginFnShapes(fn_);
                try walker.collectExpr(expr, &bound);
                body.shapes = program.finishFnShapes(outer_shapes).merged(body.shapes);
                program.setFn(fn_, body);
            },
            .hosted => {},
        }
    }
}

/// The CaptureId of a capture slot. Every capture slot's
/// local carries a CaptureId (assigned at creation for binder-backed and
/// compile-time locals, in `addIfFree` for lift-synthesized locals).
fn slotCaptureId(program: *const Ast.Program, slot: Ast.TypedLocal) checked.CaptureId {
    return program.getLocal(slot.local).identity.captureId() orelse
        Common.invariant("lifted capture slot local had no CaptureId");
}

fn captureSlotLessThan(program: *const Ast.Program, lhs: Ast.TypedLocal, rhs: Ast.TypedLocal) bool {
    return @backingInt(slotCaptureId(program, lhs)) < @backingInt(slotCaptureId(program, rhs));
}

/// Sort a capture set into ascending CaptureId order so operand↔slot joins are
/// an exact keyed walk and slot order is never load-bearing. Also asserts (in
/// debug) that no CaptureId appears twice.
fn sortCaptureSlots(program: *const Ast.Program, items: []Ast.TypedLocal) void {
    std.sort.pdq(Ast.TypedLocal, items, program, captureSlotLessThan);
    if (@import("builtin").mode == .debug) {
        var index: usize = 1;
        while (index < items.len) : (index += 1) {
            if (slotCaptureId(program, items[index - 1]) == slotCaptureId(program, items[index])) {
                Common.invariant("lifted capture set contained two slots with the same CaptureId");
            }
        }
    }
}

/// Find the operand value supplied for `slot` among explicit pre-lift capture
/// operands. Both sides use the lift boundary's single provisional-key rule.
fn explicitCaptureValueForSlot(program: *const Ast.Program, explicit: anytype, slot: Ast.TypedLocal) ?Ast.ExprId {
    return operandValueForSlot(program, explicit, slot);
}

/// Whether an explicit pre-lift capture operand supplies the target slot.
fn explicitProvidesCaptureSlot(program: *const Ast.Program, explicit: anytype, slot: Ast.TypedLocal) bool {
    return explicitCaptureValueForSlot(program, explicit, slot) != null;
}

const BoundBinder = struct {
    local: Mono.LocalId,
    previous: ?u32,
};

const BoundSet = struct {
    locals: collections.DenseMap(Mono.LocalId, void),
    binder_heads: collections.DenseMap(BinderId, u32),
    binder_entries: std.ArrayList(BoundBinder),

    fn init(allocator: Allocator) BoundSet {
        return .{
            .locals = collections.DenseMap(Mono.LocalId, void).init(allocator),
            .binder_heads = collections.DenseMap(BinderId, u32).init(allocator),
            .binder_entries = .empty,
        };
    }

    fn deinit(self: *BoundSet) void {
        self.binder_entries.deinit(self.locals.allocator);
        self.binder_heads.deinit();
        self.locals.deinit();
    }

    fn contains(self: *const BoundSet, input: *const Ast.Program, local: Mono.LocalId) Allocator.Error!bool {
        return (try self.bindingFor(input, local)) != null;
    }

    fn binderIdentity(input: *const Ast.Program, local: Mono.LocalId) ?BinderId {
        return input.getLocal(local).identity.binder();
    }

    fn bindingFor(self: *const BoundSet, input: *const Ast.Program, local: Mono.LocalId) Allocator.Error!?Mono.LocalId {
        if (self.locals.contains(local)) return local;
        const identity = binderIdentity(input, local) orelse return null;
        const wanted_ty = input.getLocal(local).ty;
        var maybe_entry = self.binder_heads.get(identity);
        while (maybe_entry) |entry_index| {
            const entry = self.binder_entries.items[entry_index];
            const candidate_ty = input.getLocal(entry.local).ty;
            if (try input.types.typeEql(&input.names, wanted_ty, candidate_ty)) return entry.local;
            maybe_entry = entry.previous;
        }
        return null;
    }

    fn put(self: *BoundSet, input: *const Ast.Program, local: Mono.LocalId) Allocator.Error!void {
        try self.locals.put(local, {});
        if (binderIdentity(input, local)) |identity| {
            const entry: u32 = @intCast(self.binder_entries.items.len);
            try self.binder_entries.append(self.locals.allocator, .{
                .local = local,
                .previous = self.binder_heads.get(identity),
            });
            try self.binder_heads.put(identity, entry);
        }
    }

    fn remove(self: *BoundSet, input: *const Ast.Program, local: Mono.LocalId) void {
        _ = self.locals.remove(local);
        if (binderIdentity(input, local)) |identity| {
            const entry_index = self.binder_heads.get(identity) orelse
                Common.invariant("capture collection removed an unbound checked binder");
            const entry = self.binder_entries.items[entry_index];
            if (entry.local != local) {
                Common.invariant("capture collection removed a shadowed checked binder out of order");
            }
            if (entry.previous) |previous| {
                self.binder_heads.put(identity, previous) catch |err| switch (err) {
                    error.OutOfMemory => Common.invariant("restoring a bound checked binder cannot allocate"),
                };
            } else {
                _ = self.binder_heads.remove(identity);
            }
        }
    }

    /// Reset for reuse across fixpoint solves without freeing capacity.
    fn clear(self: *BoundSet) void {
        self.locals.clearRetainingCapacity();
        self.binder_heads.clearRetainingCapacity();
        self.binder_entries.clearRetainingCapacity();
    }
};

const CaptureSet = struct {
    allocator: Allocator,
    lifter: ?*Lifter,
    program: *Ast.Program,
    fn_captures: []const []const Ast.TypedLocal,
    items: std.ArrayList(Ast.TypedLocal),
    seen: collections.DenseMap(Mono.LocalId, void),
    finalize_operands: bool,

    fn init(lifter: *Lifter) CaptureSet {
        return .{
            .allocator = lifter.allocator,
            .lifter = lifter,
            .program = lifter.output,
            .fn_captures = lifter.fn_captures,
            .items = .empty,
            .seen = collections.DenseMap(Mono.LocalId, void).init(lifter.allocator),
            .finalize_operands = false,
        };
    }

    fn initForProgram(
        allocator: Allocator,
        program: *Ast.Program,
        fn_captures: []const []const Ast.TypedLocal,
    ) CaptureSet {
        return .{
            .allocator = allocator,
            .lifter = null,
            .program = program,
            .fn_captures = fn_captures,
            .items = .empty,
            .seen = collections.DenseMap(Mono.LocalId, void).init(allocator),
            .finalize_operands = false,
        };
    }

    fn deinit(self: *CaptureSet) void {
        self.seen.deinit();
        self.items.deinit(self.allocator);
    }

    /// Reset for reuse across fixpoint solves without freeing capacity.
    fn clear(self: *CaptureSet) void {
        self.items.clearRetainingCapacity();
        self.seen.clearRetainingCapacity();
    }

    fn addIfFree(self: *CaptureSet, local: Mono.LocalId, bound: *const BoundSet) Allocator.Error!void {
        if (try bound.contains(self.program, local) or self.seen.contains(local)) return;
        try self.seen.put(local, {});
        // Every capture slot needs a stable CaptureId. Binder-backed and
        // compile-time-synthesized locals already carry one; a local that is
        // free here without one is lift-synthesized (e.g. a spec_constr temp),
        // so mint a generated identity that travels with the local.
        _ = self.program.ensureLiftCaptureId(local);
        const local_data = self.program.getLocal(local);
        try self.items.append(self.allocator, .{
            .local = local,
            .ty = local_data.ty,
        });
    }

    fn collectExpr(self: *CaptureSet, expr_id: Mono.ExprId, bound: *BoundSet) Allocator.Error!void {
        try CaptureWalk(Visitor).run(self.allocator, self.program, .{ .set = self, .bound = bound }, expr_id, {});
    }

    /// `CaptureWalk` actions that collect free locals into the set, reading
    /// referenced functions' solved capture sets, and optionally write each
    /// reference's operand span anew once its operand values are collected.
    const Visitor = struct {
        set: *CaptureSet,
        bound: *BoundSet,

        const Context = void;
        const Walk = CaptureWalk(Visitor);

        const Work = union(enum) {
            /// Assemble a function reference's capture operands once its
            /// operand values are collected.
            finalize_fn_ref: Mono.ExprId,
            /// Assemble a direct call's capture operands once its arguments
            /// and capture values are collected.
            finalize_call_proc: Mono.ExprId,
        };

        fn bindLocal(self: Visitor, local: Mono.LocalId) Allocator.Error!void {
            try self.bound.put(self.set.program, local);
        }

        fn removeLocal(self: Visitor, local: Mono.LocalId) void {
            self.bound.remove(self.set.program, local);
        }

        fn useLocal(self: Visitor, local: Mono.LocalId, _: void) Allocator.Error!void {
            try self.set.addIfFree(local, self.bound);
        }

        fn defRef(_: Visitor) void {}

        fn lambda(_: Visitor) void {}

        fn fnRef(self: Visitor, walk: *Walk, expr_id: Mono.ExprId, fn_ref: Mono.LiftedFunctionValue, _: void) Allocator.Error!void {
            const operands = self.set.program.captureOperandSpan(fn_ref.captures);
            for (0..operands.len) |index| try walk.child(GuardedList.at(operands, index).value, {});
            if (self.set.finalize_operands) try walk.pushVisitor(.{ .finalize_fn_ref = expr_id });
        }

        fn fnDef(self: Visitor, walk: *Walk, _: Mono.ExprId, fn_def: Mono.MonotypeFunctionValue, _: void) Allocator.Error!void {
            const lifter = self.set.lifter orelse Common.invariant("post-lift capture recomputation saw a pre-lift function definition");
            const explicit = self.set.program.fnDefCaptureSpan(fn_def.captures);
            if (explicit.len == 0) {
                try self.set.collectFnCaptures(lifter.liftedFn(fn_def.fn_id), self.bound);
            } else {
                try self.set.collectFnCapturesExceptExplicit(lifter.liftedFn(fn_def.fn_id), explicit, self.bound);
                for (0..explicit.len) |index| try walk.child(GuardedList.at(explicit, index).value, {});
            }
        }

        fn callProc(self: Visitor, walk: *Walk, expr_id: Mono.ExprId, call: Mono.CallProc, _: void) Allocator.Error!void {
            switch (call.callee) {
                .func => |slot| switch (slot) {
                    .local => |mono_fn_id| {
                        const lifter = self.set.lifter orelse Common.invariant("post-lift capture recomputation saw a pre-lift function call");
                        try self.set.collectFnCaptures(lifter.liftedFn(mono_fn_id), self.bound);
                    },
                },
                .lifted => |fn_id| try self.set.collectFnCaptures(fn_id, self.bound),
            }
            const captures = self.set.program.captureOperandSpan(call.captures);
            for (0..captures.len) |index| try walk.child(GuardedList.at(captures, index).value, {});
            if (self.set.finalize_operands) try walk.pushVisitor(.{ .finalize_call_proc = expr_id });
        }

        fn runWork(self: Visitor, _: *Walk, item: Work) Allocator.Error!void {
            switch (item) {
                .finalize_fn_ref => |ref_expr| try self.set.finalizeFnRef(ref_expr, self.bound),
                .finalize_call_proc => |call_expr| try self.set.finalizeCallProc(call_expr, self.bound),
            }
        }
    };

    fn finalizeFnRef(self: *CaptureSet, expr_id: Mono.ExprId, bound: *BoundSet) Allocator.Error!void {
        const fn_ref = self.program.getExpr(expr_id).data.fn_ref;
        const fn_index = @backingInt(fn_ref.fn_id);
        // Inline lambdas are reserved while lifting expressions, after the
        // initial def/nested-def fixed-point table was sized. Their function
        // records already contain the exact capture span computed when
        // its lambda lifts; later recompute passes size the table to include
        // every function.
        const captures = if (fn_index < self.fn_captures.len)
            try rebuildCaptureOperandSpan(
                self.program,
                fn_ref.captures,
                self.fn_captures[fn_index],
                expr_id,
                bound,
            )
        else
            try rebuildCaptureOperandSpan(
                self.program,
                fn_ref.captures,
                self.program.typedLocalSpan(self.program.getFn(fn_ref.fn_id).captures),
                expr_id,
                bound,
            );
        try self.program.setExprData(expr_id, .{ .fn_ref = .{
            .fn_id = fn_ref.fn_id,
            .captures = captures,
        } });
    }

    fn finalizeCallProc(self: *CaptureSet, expr_id: Mono.ExprId, bound: *BoundSet) Allocator.Error!void {
        const call = self.program.getExpr(expr_id).data.call_proc;
        const fn_id = switch (call.callee) {
            .lifted => |fn_id| fn_id,
            // Imported direct calls retain their imported function slot
            // through lifting and have no local capture set.
            .func => return,
        };
        const fn_index = @backingInt(fn_id);
        if (fn_index >= self.fn_captures.len) Common.invariant("direct call target missing recomputed captures");
        const finalized = try rebuildCaptureOperandSpan(
            self.program,
            call.captures,
            self.fn_captures[fn_index],
            expr_id,
            bound,
        );
        try self.program.setExprData(expr_id, .{ .call_proc = .{
            .callee = call.callee,
            .args = call.args,
            .captures = finalized,
            .is_cold = call.is_cold,
            .demand_shaped = call.demand_shaped,
        } });
    }

    /// Contribute a referenced function's solved captures to the current set,
    /// filtered by the locals bound at the reference site. Reads the solved
    /// set rather than re-walking the callee's body, so it is correct even
    /// after the callee's body has been rewritten and never under-approximates
    /// recursive references. During the fixpoint the read set is the previous
    /// round's value, which is exactly what makes recursion converge.
    fn collectFnCaptures(self: *CaptureSet, fn_id: Ast.FnId, caller_bound: *BoundSet) Allocator.Error!void {
        const raw = @backingInt(fn_id);
        // Only defs and nested defs are reachable here (direct and
        // devirtualized calls and `fn_def` references never target an inline
        // lambda), and every one has a fixpoint entry. An out-of-range id
        // means an earlier stage produced a call target the fixpoint never saw.
        if (raw >= self.fn_captures.len) Common.invariant("capture collection referenced a function without a solved capture set");
        for (self.fn_captures[raw]) |capture| {
            try self.addIfFree(capture.local, caller_bound);
        }
    }

    fn collectFnCapturesExceptExplicit(
        self: *CaptureSet,
        fn_id: Ast.FnId,
        explicit: anytype,
        caller_bound: *BoundSet,
    ) Allocator.Error!void {
        const raw = @backingInt(fn_id);
        if (raw >= self.fn_captures.len) Common.invariant("capture collection referenced a function without a solved capture set");
        for (self.fn_captures[raw]) |capture| {
            if (explicitProvidesCaptureSlot(self.program, explicit, capture)) continue;
            try self.addIfFree(capture.local, caller_bound);
        }
    }
};

fn bindTypedLocals(input: *const Ast.Program, bound: *BoundSet, locals: anytype) Allocator.Error!void {
    for (0..locals.len) |index| {
        const local = GuardedList.at(locals, index);
        try bound.put(input, local.local);
    }
}

/// The one lexically scoped free-variable walk over a lifted function body.
/// Every capture derivation runs it: the capture dependency graph (for both
/// the initial lift and the post-lift re-solve) and the Lifter's
/// inline-lambda capture collection and reference operand fill-in. Binding
/// structure, traversal order, and which locals are free-variable occurrences
/// live here once; a derivation supplies only its actions through `Visitor`:
///
///   - `Context`: data threaded to each visited expression (the capture graph
///     node that owns it, or `void`);
///   - `Work`: the visitor's own work items, run by `runWork`;
///   - `bindLocal`/`removeLocal`: lexical binding maintenance, always paired
///     and removed in reverse binding order;
///   - `useLocal`: a free-variable occurrence of a local;
///   - `defRef`, `lambda`, `fnRef`, `fnDef`, `callProc`: function reference
///     sites. `lambda` runs before the walk binds the lambda's arguments and
///     descends into its body; `callProc` runs after the call's arguments are
///     scheduled.
///
/// The walk keeps its own work stack, so expression nesting and statement
/// sequences never become native call depth. Children are pushed in reverse
/// so they are visited in source order; scope ends and visitor completions
/// are pushed before the children they follow.
fn CaptureWalk(comptime Visitor: type) type {
    return struct {
        const Walk = @This();
        const Context = Visitor.Context;

        const Work = union(enum) {
            expr: struct { expr: Ast.ExprId, ctx: Context },
            stmt: struct { stmt: Ast.StmtId, ctx: Context },
            /// Bind a pattern's locals into the innermost lexical scope.
            bind_pat: Ast.PatId,
            bind_typed_locals: Ast.Span(Ast.TypedLocal),
            /// Bind one local outside any tracked scope; paired with `remove_local`.
            bind_local: Ast.LocalId,
            remove_local: Ast.LocalId,
            begin_scope,
            /// Remove the innermost scope's locals, in reverse binding order.
            end_scope,
            use_local: struct { local: Ast.LocalId, ctx: Context },
            visitor: Visitor.Work,
        };

        allocator: Allocator,
        program: *Ast.Program,
        visitor: Visitor,
        work: std.ArrayList(Work),
        scopes: std.ArrayList(std.ArrayList(Ast.LocalId)),

        fn run(allocator: Allocator, program: *Ast.Program, visitor: Visitor, expr_id: Ast.ExprId, ctx: Context) Allocator.Error!void {
            var walk: Walk = .{
                .allocator = allocator,
                .program = program,
                .visitor = visitor,
                .work = .empty,
                .scopes = .empty,
            };
            defer {
                for (walk.scopes.items) |*scope| scope.deinit(allocator);
                walk.scopes.deinit(allocator);
                walk.work.deinit(allocator);
            }
            try walk.push(.{ .expr = .{ .expr = expr_id, .ctx = ctx } });
            while (walk.work.pop()) |item| switch (item) {
                .expr => |visit| try walk.pushExprWork(visit.expr, visit.ctx),
                .stmt => |visit| try walk.pushStmtWork(visit.stmt, visit.ctx),
                .bind_pat => |pat| try Ast.forEachBoundLocal(allocator, program, pat, ScopeBinder{ .walk = &walk }),
                .bind_typed_locals => |locals_span| {
                    const locals = program.typedLocalSpan(locals_span);
                    for (0..locals.len) |index| try walk.bindScoped(GuardedList.at(locals, index).local);
                },
                .bind_local => |local| try walk.visitor.bindLocal(local),
                .remove_local => |local| walk.visitor.removeLocal(local),
                .begin_scope => try walk.scopes.append(allocator, .empty),
                .end_scope => {
                    var scope = walk.scopes.pop().?;
                    defer scope.deinit(allocator);
                    var index = scope.items.len;
                    while (index > 0) {
                        index -= 1;
                        walk.visitor.removeLocal(scope.items[index]);
                    }
                },
                .use_local => |use| try walk.visitor.useLocal(use.local, use.ctx),
                .visitor => |visitor_work| try walk.visitor.runWork(&walk, visitor_work),
            };
        }

        /// Records each bound local into the innermost lexical scope.
        const ScopeBinder = struct {
            walk: *Walk,

            pub fn bindLocal(self: ScopeBinder, local: Ast.LocalId) Allocator.Error!void {
                try self.walk.bindScoped(local);
            }
        };

        fn bindScoped(walk: *Walk, local: Ast.LocalId) Allocator.Error!void {
            try walk.visitor.bindLocal(local);
            try walk.scopes.items[walk.scopes.items.len - 1].append(walk.allocator, local);
        }

        /// Push one work item onto the stack. Items pushed while an expression
        /// schedules its children are reversed with those children; items
        /// pushed by `Visitor.runWork` run in last-in, first-out order.
        fn push(walk: *Walk, item: Work) Allocator.Error!void {
            try walk.work.append(walk.allocator, item);
        }

        fn pushVisitor(walk: *Walk, item: Visitor.Work) Allocator.Error!void {
            try walk.push(.{ .visitor = item });
        }

        fn child(walk: *Walk, expr_id: Ast.ExprId, ctx: Context) Allocator.Error!void {
            try walk.push(.{ .expr = .{ .expr = expr_id, .ctx = ctx } });
        }

        fn span(walk: *Walk, items: Ast.Span(Ast.ExprId), ctx: Context) Allocator.Error!void {
            const values = walk.program.exprSpan(items);
            for (0..values.len) |index| try walk.child(GuardedList.at(values, index), ctx);
        }

        fn pushStmtWork(walk: *Walk, stmt_id: Ast.StmtId, ctx: Context) Allocator.Error!void {
            switch (walk.program.getStmt(stmt_id)) {
                .uninitialized => |pat| try walk.push(.{ .bind_pat = pat }),
                .let_ => |let_| {
                    if (let_.recursive) {
                        try walk.child(let_.value, ctx);
                        try walk.push(.{ .bind_pat = let_.pat });
                    } else {
                        try walk.push(.{ .bind_pat = let_.pat });
                        try walk.child(let_.value, ctx);
                    }
                },
                .expr,
                .expect,
                .dbg,
                => |expr| try walk.child(expr, ctx),
                .return_ => |ret| try walk.child(ret.value, ctx),
                .crash, .checked_error => {},
            }
        }

        fn pushExprWork(walk: *Walk, expr_id: Ast.ExprId, ctx: Context) Allocator.Error!void {
            const input = walk.program;
            const expr = input.getExpr(expr_id);
            // Children are appended in source order, then reversed onto the stack.
            const children_start = walk.work.items.len;
            defer std.mem.reverse(Work, walk.work.items[children_start..]);
            switch (expr.data) {
                .local => |local| try walk.visitor.useLocal(local, ctx),
                .unit,
                .@"unreachable",
                .int_lit,
                .frac_f32_lit,
                .frac_f64_lit,
                .dec_lit,
                .str_lit,
                .bytes_lit,
                .uninitialized,
                .uninitialized_payload,
                .crash,
                .checked_error,
                .comptime_exhaustiveness_failed,
                => {},
                .def_ref => walk.visitor.defRef(),
                .fn_ref => |fn_ref| try walk.visitor.fnRef(walk, expr_id, fn_ref, ctx),
                .fn_def => |fn_def| try walk.visitor.fnDef(walk, expr_id, fn_def, ctx),
                .list,
                .tuple,
                => |items| try walk.span(items, ctx),
                .record => |fields| {
                    const field_exprs = input.fieldExprSpan(fields);
                    for (0..field_exprs.len) |index| try walk.child(GuardedList.at(field_exprs, index).value, ctx);
                },
                .record_update => |update| {
                    try walk.child(update.base, ctx);
                    const field_exprs = input.fieldExprSpan(update.fields);
                    for (0..field_exprs.len) |index| try walk.child(GuardedList.at(field_exprs, index).value, ctx);
                },
                .tag => |tag| try walk.span(tag.payloads, ctx),
                .static_data_candidate => |candidate| if (candidate.value.subexpression()) |sub| try walk.child(sub, ctx),
                .comptime_value => |candidate| try walk.child(candidate.initializer, ctx),
                .typed_boundary => |boundary| try walk.child(boundary.value, ctx),
                .row_widen => |widen| try walk.child(widen.value, ctx),
                .nominal,
                .dbg,
                .expect,
                => |inner| try walk.child(inner, ctx),
                .return_ => |ret| try walk.child(ret.value, ctx),
                .expect_err => |expect_err| try walk.child(expect_err.msg, ctx),
                .literal_rejected => |rejected| try walk.child(rejected.msg, ctx),
                .let_ => |let_| {
                    try walk.child(let_.value, ctx);
                    try walk.push(.begin_scope);
                    try walk.push(.{ .bind_pat = let_.bind });
                    try walk.child(let_.rest, ctx);
                    try walk.push(.end_scope);
                },
                .lambda => |lambda| {
                    walk.visitor.lambda();
                    try walk.push(.begin_scope);
                    try walk.push(.{ .bind_typed_locals = lambda.args });
                    try walk.child(lambda.body, ctx);
                    try walk.push(.end_scope);
                },
                .call_value => |call| {
                    try walk.child(call.callee, ctx);
                    try walk.span(call.args, ctx);
                },
                .call_proc => |call| {
                    try walk.span(call.args, ctx);
                    try walk.visitor.callProc(walk, expr_id, call, ctx);
                },
                .low_level => |call| try walk.span(call.args, ctx),
                .field_access => |field| try walk.child(field.receiver, ctx),
                .tuple_access => |access| try walk.child(access.tuple, ctx),
                .structural_eq => |eq| {
                    try walk.child(eq.lhs, ctx);
                    try walk.child(eq.rhs, ctx);
                },
                .structural_hash => |hash| {
                    try walk.child(hash.value, ctx);
                    try walk.child(hash.hasher, ctx);
                },
                .match_ => |match| {
                    try walk.child(match.scrutinee, ctx);
                    const branches = input.branchSpan(match.branches);
                    for (0..branches.len) |index| {
                        const branch = GuardedList.at(branches, index);
                        try walk.push(.begin_scope);
                        try walk.push(.{ .bind_pat = branch.pat });
                        const bindings = input.stmtSpan(branch.bindings);
                        for (0..bindings.len) |binding_index| {
                            try walk.push(.{ .stmt = .{ .stmt = GuardedList.at(bindings, binding_index), .ctx = ctx } });
                        }
                        if (branch.guard.get()) |guard| try walk.child(guard, ctx);
                        try walk.child(branch.body, ctx);
                        try walk.push(.end_scope);
                    }
                },
                .if_ => |if_| {
                    const branches = input.ifBranchSpan(if_.branches);
                    for (0..branches.len) |index| {
                        const branch = GuardedList.at(branches, index);
                        try walk.child(branch.cond, ctx);
                        try walk.child(branch.body, ctx);
                    }
                    try walk.child(if_.final_else, ctx);
                },
                .if_initialized_payload => |payload_switch| {
                    // `payload` reads an enclosing binding (see
                    // `Mono.InitializedPayloadSwitch`), so it is a capture
                    // whenever that binding lies outside the function.
                    try walk.child(payload_switch.cond, ctx);
                    try walk.push(.{ .use_local = .{ .local = payload_switch.payload, .ctx = ctx } });
                    try walk.child(payload_switch.initialized, ctx);
                    try walk.child(payload_switch.uninitialized, ctx);
                },
                .try_sequence => |sequence| {
                    try walk.child(sequence.try_expr, ctx);
                    try walk.push(.{ .bind_local = sequence.ok_local });
                    try walk.child(sequence.ok_body, ctx);
                    try walk.push(.{ .remove_local = sequence.ok_local });
                },
                .try_record_sequence => |sequence| {
                    try walk.child(sequence.try_expr, ctx);
                    try walk.push(.{ .bind_local = sequence.value_local });
                    try walk.push(.{ .bind_local = sequence.rest_local });
                    try walk.child(sequence.ok_body, ctx);
                    try walk.push(.{ .remove_local = sequence.rest_local });
                    try walk.push(.{ .remove_local = sequence.value_local });
                },
                .block => |block| {
                    try walk.push(.begin_scope);
                    const statements = input.stmtSpan(block.statements);
                    for (0..statements.len) |index| {
                        try walk.push(.{ .stmt = .{ .stmt = GuardedList.at(statements, index), .ctx = ctx } });
                    }
                    try walk.child(block.final_expr, ctx);
                    try walk.push(.end_scope);
                },
                .loop_ => |loop| {
                    try walk.span(loop.initial_values, ctx);
                    try walk.push(.begin_scope);
                    try walk.push(.{ .bind_typed_locals = loop.params });
                    try walk.child(loop.body, ctx);
                    try walk.push(.end_scope);
                },
                .break_ => |maybe| if (maybe) |value| try walk.child(value, ctx),
                .continue_ => |continue_| try walk.span(continue_.values, ctx),
                .join_point => |join_point| {
                    const retained = input.typedLocalSpan(join_point.retained);
                    for (0..retained.len) |index| try walk.visitor.useLocal(GuardedList.at(retained, index).local, ctx);
                    try walk.push(.begin_scope);
                    try walk.push(.{ .bind_typed_locals = join_point.params });
                    try walk.child(join_point.body, ctx);
                    try walk.push(.end_scope);
                    try walk.child(join_point.remainder, ctx);
                },
                .jump => |jump| {
                    try walk.span(jump.loop_values, ctx);
                    try walk.span(jump.args, ctx);
                },
            }
        }
    };
}

const CaptureNodeId = enum(u32) { _ };
const CaptureEdgeId = enum(u32) { _ };
const CaptureScopeId = enum(u32) { _ };

const CaptureGraphNode = struct {
    owner: Ast.FnId,
    direct: std.ArrayList(Ast.TypedLocal) = .empty,
    edges: std.ArrayList(CaptureEdgeId) = .empty,
    active: bool = false,
};

const CaptureSupply = struct {
    id: checked.CaptureId,
    value: Ast.ExprId,
    node: CaptureNodeId,
};

const CaptureEdgeSite = union(enum) {
    pre_lift,
    fn_ref: Ast.ExprId,
    call_proc: Ast.ExprId,
};

const CaptureGraphEdge = struct {
    owner: Ast.FnId,
    target: Ast.FnId,
    scope: ?CaptureScopeId,
    site: CaptureEdgeSite,
    supplies: std.ArrayList(CaptureSupply) = .empty,
    active: bool = false,
};

const CaptureScopeEntry = struct {
    parent: ?CaptureScopeId,
    local: Ast.LocalId,
};

const CaptureFnState = struct {
    captures: std.ArrayList(Ast.TypedLocal) = .empty,
    by_id: collections.DenseMap(checked.CaptureId, Ast.TypedLocal),
    reverse_edges: std.ArrayList(CaptureEdgeId) = .empty,

    fn init(allocator: Allocator) CaptureFnState {
        return .{ .by_id = collections.DenseMap(checked.CaptureId, Ast.TypedLocal).init(allocator) };
    }
};

const CaptureUpdate = struct {
    function: Ast.FnId,
    capture: Ast.TypedLocal,
};

/// Exact free-variable dataflow for lifted functions.
///
/// A root node represents the unconditionally evaluated part of one function
/// body. Each explicit capture operand is represented by a dormant child node:
/// it becomes active only if the target function actually has the CaptureId
/// that operand supplies. Active call/reference edges subscribe to their
/// target's capture set. A newly discovered capture therefore visits only the
/// affected edges, and each operand-expression node is activated at most once.
const CaptureDependencyGraph = struct {
    backing_allocator: Allocator,
    arena: *base.SingleThreadArena,
    allocator: Allocator,
    program: *Ast.Program,
    lifter: ?*Lifter,
    states: []CaptureFnState,
    nodes: std.ArrayList(CaptureGraphNode),
    edges: std.ArrayList(CaptureGraphEdge),
    scopes: std.ArrayList(CaptureScopeEntry),
    roots: std.ArrayList(CaptureNodeId),
    pending_nodes: std.ArrayList(CaptureNodeId),
    updates: std.ArrayList(CaptureUpdate),
    next_node: usize,
    next_update: usize,

    fn init(allocator: Allocator, program: *Ast.Program, lifter: ?*Lifter) Allocator.Error!CaptureDependencyGraph {
        const arena = try allocator.create(base.SingleThreadArena);
        errdefer allocator.destroy(arena);
        arena.* = base.SingleThreadArena.init(allocator);
        errdefer arena.deinit();
        const scratch = arena.allocator();
        const states = try scratch.alloc(CaptureFnState, program.fnCount());
        for (states) |*state| state.* = CaptureFnState.init(scratch);
        return .{
            .backing_allocator = allocator,
            .arena = arena,
            .allocator = scratch,
            .program = program,
            .lifter = lifter,
            .states = states,
            .nodes = .empty,
            .edges = .empty,
            .scopes = .empty,
            .roots = .empty,
            .pending_nodes = .empty,
            .updates = .empty,
            .next_node = 0,
            .next_update = 0,
        };
    }

    fn deinit(self: *CaptureDependencyGraph) void {
        self.arena.deinit();
        self.backing_allocator.destroy(self.arena);
    }

    fn addNode(self: *CaptureDependencyGraph, owner: Ast.FnId) Allocator.Error!CaptureNodeId {
        const id: CaptureNodeId = @fromBackingInt(@intCast(@as(u32, @intCast(self.nodes.items.len))));
        try self.nodes.append(self.allocator, .{ .owner = owner });
        return id;
    }

    fn addScopeEntry(self: *CaptureDependencyGraph, parent: ?CaptureScopeId, local: Ast.LocalId) Allocator.Error!CaptureScopeId {
        const id: CaptureScopeId = @fromBackingInt(@intCast(@as(u32, @intCast(self.scopes.items.len))));
        try self.scopes.append(self.allocator, .{ .parent = parent, .local = local });
        return id;
    }

    fn scopeBindingFor(self: *const CaptureDependencyGraph, scope: ?CaptureScopeId, local: Ast.LocalId) Allocator.Error!?Ast.LocalId {
        const local_data = self.program.getLocal(local);
        const binder = local_data.identity.binder();
        var current = scope;
        while (current) |id| {
            const entry = self.scopes.items[@backingInt(id)];
            if (entry.local == local) return entry.local;
            if (binder) |identity| {
                const candidate = self.program.getLocal(entry.local);
                if (candidate.identity.binder() == identity and
                    try self.program.types.typeEql(&self.program.names, local_data.ty, candidate.ty))
                {
                    return entry.local;
                }
            }
            current = entry.parent;
        }
        return null;
    }

    fn buildPreLift(self: *CaptureDependencyGraph, bodies: []const ?MonoFnBody) Allocator.Error!void {
        if (self.lifter == null) Common.invariant("pre-lift capture graph had no lifter");
        if (bodies.len != self.states.len) Common.invariant("pre-lift capture body count differed from reserved function count");
        var builder = CaptureGraphBuilder.init(self);
        defer builder.deinit();
        for (bodies, 0..) |maybe_body, raw| {
            const body = maybe_body orelse continue;
            const fn_id: Ast.FnId = @fromBackingInt(@intCast(@as(u32, @intCast(raw))));
            const root = try self.addNode(fn_id);
            try self.roots.append(self.allocator, root);
            builder.reset();
            try builder.bindTypedLocals(self.program.typedLocalSpan(body.args));
            switch (body.body) {
                .roc => |expr| try builder.collectExpr(expr, root),
                .hosted => {},
            }
        }
    }

    /// Add one lifted function's body to the graph.
    fn addPostLiftFn(self: *CaptureDependencyGraph, fn_id: Ast.FnId) Allocator.Error!void {
        if (self.lifter != null) Common.invariant("post-lift capture graph unexpectedly had a lifter");
        var builder = CaptureGraphBuilder.init(self);
        defer builder.deinit();
        const fn_ = self.program.getFn(fn_id);
        const root = try self.addNode(fn_id);
        try self.roots.append(self.allocator, root);
        try builder.bindTypedLocals(self.program.typedLocalSpan(fn_.args));
        if (self.program.retains_declared_captures) {
            const declared = self.program.typedLocalSpan(fn_.captures);
            for (0..declared.len) |index| try builder.addDirect(root, GuardedList.at(declared, index).local);
        }
        switch (fn_.body) {
            .roc => |expr| try builder.collectExpr(expr, root),
            .hosted => {},
        }
    }

    fn queueNode(self: *CaptureDependencyGraph, node_id: CaptureNodeId) Allocator.Error!void {
        const node = &self.nodes.items[@backingInt(node_id)];
        if (node.active) return;
        node.active = true;
        try self.pending_nodes.append(self.allocator, node_id);
    }

    fn addCaptureUpdate(self: *CaptureDependencyGraph, fn_id: Ast.FnId, capture: Ast.TypedLocal) Allocator.Error!void {
        const local_data = self.program.getLocal(capture.local);
        if (capture.ty != local_data.ty) Common.invariant("capture graph entry type differed from its local type");
        const id = self.program.ensureLiftCaptureId(capture.local);
        const state = &self.states[@backingInt(fn_id)];
        const result = try state.by_id.getOrPut(id);
        if (result.found_existing) {
            if (result.value_ptr.local != capture.local or result.value_ptr.ty != capture.ty) {
                Common.invariant("capture graph found two locals for one CaptureId in a function");
            }
            return;
        }
        result.value_ptr.* = capture;
        try state.captures.append(self.allocator, capture);
        try self.updates.append(self.allocator, .{ .function = fn_id, .capture = capture });
    }

    fn processNode(self: *CaptureDependencyGraph, node_id: CaptureNodeId) Allocator.Error!void {
        const node_index = @backingInt(node_id);
        const owner = self.nodes.items[node_index].owner;
        var direct_index: usize = 0;
        while (direct_index < self.nodes.items[node_index].direct.items.len) : (direct_index += 1) {
            try self.addCaptureUpdate(owner, self.nodes.items[node_index].direct.items[direct_index]);
        }
        var edge_index: usize = 0;
        while (edge_index < self.nodes.items[node_index].edges.items.len) : (edge_index += 1) {
            try self.activateEdge(self.nodes.items[node_index].edges.items[edge_index]);
        }
    }

    fn activateEdge(self: *CaptureDependencyGraph, edge_id: CaptureEdgeId) Allocator.Error!void {
        const edge_index = @backingInt(edge_id);
        if (self.edges.items[edge_index].active) return;
        self.edges.items[edge_index].active = true;
        const target = self.edges.items[edge_index].target;
        const state = &self.states[@backingInt(target)];
        try state.reverse_edges.append(self.allocator, edge_id);
        var capture_index: usize = 0;
        while (capture_index < state.captures.items.len) : (capture_index += 1) {
            try self.applyCaptureToEdge(edge_id, state.captures.items[capture_index]);
        }
    }

    fn supplyLessThan(_: void, lhs: CaptureSupply, rhs: CaptureSupply) bool {
        return @backingInt(lhs.id) < @backingInt(rhs.id);
    }

    fn findSupply(supplies: []const CaptureSupply, id: checked.CaptureId) ?CaptureSupply {
        var low: usize = 0;
        var high: usize = supplies.len;
        const wanted = @backingInt(id);
        while (low < high) {
            const mid = low + (high - low) / 2;
            const found = @backingInt(supplies[mid].id);
            if (found < wanted) {
                low = mid + 1;
            } else if (found > wanted) {
                high = mid;
            } else {
                return supplies[mid];
            }
        }
        return null;
    }

    fn edgeSupply(self: *const CaptureDependencyGraph, edge_id: CaptureEdgeId, capture: Ast.TypedLocal) ?CaptureSupply {
        const edge = self.edges.items[@backingInt(edge_id)];
        const local = self.program.getLocal(capture.local);
        const id = if (self.lifter != null)
            local.identity.checkedCaptureId() orelse slotCaptureId(self.program, capture)
        else
            slotCaptureId(self.program, capture);
        return findSupply(edge.supplies.items, id);
    }

    fn applyCaptureToEdge(self: *CaptureDependencyGraph, edge_id: CaptureEdgeId, capture: Ast.TypedLocal) Allocator.Error!void {
        if (self.edgeSupply(edge_id, capture)) |supply| {
            try self.queueNode(supply.node);
            return;
        }
        const edge = self.edges.items[@backingInt(edge_id)];
        if (try self.scopeBindingFor(edge.scope, capture.local) == null) {
            try self.addCaptureUpdate(edge.owner, capture);
        }
    }

    fn processUpdate(self: *CaptureDependencyGraph, update: CaptureUpdate) Allocator.Error!void {
        const state = &self.states[@backingInt(update.function)];
        var index: usize = 0;
        while (index < state.reverse_edges.items.len) : (index += 1) {
            try self.applyCaptureToEdge(state.reverse_edges.items[index], update.capture);
        }
    }

    fn solve(self: *CaptureDependencyGraph) Allocator.Error!void {
        for (self.roots.items) |root| try self.queueNode(root);
        while (self.next_node < self.pending_nodes.items.len or self.next_update < self.updates.items.len) {
            if (self.next_node < self.pending_nodes.items.len) {
                const node = self.pending_nodes.items[self.next_node];
                self.next_node += 1;
                try self.processNode(node);
            } else {
                const update = self.updates.items[self.next_update];
                self.next_update += 1;
                try self.processUpdate(update);
            }
        }
        for (self.states) |*state| sortCaptureSlots(self.program, state.captures.items);
    }

    fn resolvedOperandValue(self: *CaptureDependencyGraph, edge_id: CaptureEdgeId, slot: Ast.TypedLocal) Allocator.Error!Ast.ExprId {
        const edge = self.edges.items[@backingInt(edge_id)];
        if (self.edgeSupply(edge_id, slot)) |supply| {
            const data = self.program.getExpr(supply.value).data;
            if (data != .local) return supply.value;
            const candidate_local = data.local;
            const active = (try self.scopeBindingFor(edge.scope, candidate_local)) orelse return supply.value;
            if (active == candidate_local) return supply.value;
            return try self.program.addExpr(.{ .ty = slot.ty, .data = .{ .local = active } });
        }
        const active = (try self.scopeBindingFor(edge.scope, slot.local)) orelse slot.local;
        return try self.program.addExpr(.{ .ty = slot.ty, .data = .{ .local = active } });
    }

    /// The operands that supply the target's solved slots, or null when
    /// `current`, the site's operands, already are exactly those.
    fn finalizedSpan(
        self: *CaptureDependencyGraph,
        edge_id: CaptureEdgeId,
        call_expr: Ast.ExprId,
        current: Ast.Span(Ast.CaptureOperand),
    ) Allocator.Error!?Ast.Span(Ast.CaptureOperand) {
        const edge = self.edges.items[@backingInt(edge_id)];
        const slots = self.states[@backingInt(edge.target)].captures.items;
        if (slots.len == 0) return if (current.len == 0) null else .empty();

        const saved_loc = self.program.current_loc;
        defer self.program.current_loc = saved_loc;
        const saved_region = self.program.current_region;
        defer self.program.current_region = saved_region;
        const call_loc = self.program.exprLoc(call_expr);
        if (call_loc.hasLocation()) self.program.current_loc = call_loc;
        const call_region = self.program.exprRegion(call_expr);
        if (!call_region.isEmpty()) self.program.current_region = call_region;

        const operands = try self.allocator.alloc(Ast.CaptureOperand, slots.len);
        defer self.allocator.free(operands);
        for (slots, 0..) |slot, index| {
            operands[index] = .{
                .id = slotCaptureId(self.program, slot),
                .value = try self.resolvedOperandValue(edge_id, slot),
            };
        }
        const existing = self.program.captureOperandSpan(current);
        const unchanged = existing.len == operands.len and for (operands, 0..) |operand, index| {
            const held = GuardedList.at(existing, index);
            if (held.id != operand.id or held.value != operand.value) break false;
        } else true;
        if (unchanged) return null;
        return try self.program.addCaptureOperandSpan(operands);
    }

    fn finalizePostLiftOperands(self: *CaptureDependencyGraph) Allocator.Error!void {
        for (self.edges.items, 0..) |edge, raw| {
            const edge_id: CaptureEdgeId = @fromBackingInt(@intCast(@as(u32, @intCast(raw))));
            switch (edge.site) {
                .pre_lift => {},
                .fn_ref => |expr_id| {
                    const data = self.program.getExpr(expr_id).data;
                    if (data != .fn_ref) Common.invariant("capture graph function-reference site changed expression kind");
                    const fn_ref = data.fn_ref;
                    if (fn_ref.fn_id != edge.target) Common.invariant("capture graph function-reference target changed");
                    const captures = try self.finalizedSpan(edge_id, expr_id, fn_ref.captures) orelse continue;
                    try self.program.setExprData(expr_id, .{ .fn_ref = .{
                        .fn_id = fn_ref.fn_id,
                        .captures = captures,
                    } });
                },
                .call_proc => |expr_id| {
                    const data = self.program.getExpr(expr_id).data;
                    if (data != .call_proc) Common.invariant("capture graph direct-call site changed expression kind");
                    const call = data.call_proc;
                    const target = switch (call.callee) {
                        .lifted => |fn_id| fn_id,
                        .func => Common.invariant("capture graph direct-call site changed target kind"),
                    };
                    if (target != edge.target) Common.invariant("capture graph direct-call target changed");
                    const captures = try self.finalizedSpan(edge_id, expr_id, call.captures) orelse continue;
                    try self.program.setExprData(expr_id, .{ .call_proc = .{
                        .callee = call.callee,
                        .args = call.args,
                        .captures = captures,
                        .is_cold = call.is_cold,
                        .demand_shaped = call.demand_shaped,
                    } });
                },
            }
        }
    }
};

const CaptureGraphBuilder = struct {
    graph: *CaptureDependencyGraph,
    bound: BoundSet,
    current_scope: ?CaptureScopeId,

    fn init(graph: *CaptureDependencyGraph) CaptureGraphBuilder {
        return .{
            .graph = graph,
            .bound = BoundSet.init(graph.allocator),
            .current_scope = null,
        };
    }

    fn deinit(self: *CaptureGraphBuilder) void {
        self.bound.deinit();
    }

    fn reset(self: *CaptureGraphBuilder) void {
        self.bound.clear();
        self.current_scope = null;
    }

    fn bindLocal(self: *CaptureGraphBuilder, local: Ast.LocalId) Allocator.Error!void {
        try self.bound.put(self.graph.program, local);
        self.current_scope = try self.graph.addScopeEntry(self.current_scope, local);
    }

    fn removeLocal(self: *CaptureGraphBuilder, local: Ast.LocalId) void {
        const scope_id = self.current_scope orelse Common.invariant("capture graph scope stack underflow");
        const entry = self.graph.scopes.items[@backingInt(scope_id)];
        if (entry.local != local) Common.invariant("capture graph removed a lexical binding out of order");
        self.current_scope = entry.parent;
        self.bound.remove(self.graph.program, local);
    }

    fn bindTypedLocals(self: *CaptureGraphBuilder, locals: anytype) Allocator.Error!void {
        for (0..locals.len) |index| try self.bindLocal(GuardedList.at(locals, index).local);
    }

    fn addDirect(self: *CaptureGraphBuilder, node_id: CaptureNodeId, local: Ast.LocalId) Allocator.Error!void {
        if (try self.bound.contains(self.graph.program, local)) return;
        _ = self.graph.program.ensureLiftCaptureId(local);
        const local_data = self.graph.program.getLocal(local);
        try self.graph.nodes.items[@backingInt(node_id)].direct.append(self.graph.allocator, .{
            .local = local,
            .ty = local_data.ty,
        });
    }

    fn finishEdge(
        self: *CaptureGraphBuilder,
        parent: CaptureNodeId,
        target: Ast.FnId,
        site: CaptureEdgeSite,
        supplies: *std.ArrayList(CaptureSupply),
    ) Allocator.Error!void {
        std.sort.pdq(CaptureSupply, supplies.items, {}, CaptureDependencyGraph.supplyLessThan);
        if (supplies.items.len > 1) {
            for (supplies.items[1..], supplies.items[0 .. supplies.items.len - 1]) |current, previous| {
                if (current.id == previous.id) Common.invariant("capture edge declared one CaptureId more than once");
            }
        }
        const edge_id: CaptureEdgeId = @fromBackingInt(@intCast(@as(u32, @intCast(self.graph.edges.items.len))));
        try self.graph.edges.append(self.graph.allocator, .{
            .owner = self.graph.nodes.items[@backingInt(parent)].owner,
            .target = target,
            .scope = self.current_scope,
            .site = site,
            .supplies = supplies.*,
        });
        supplies.* = .empty;
        try self.graph.nodes.items[@backingInt(parent)].edges.append(self.graph.allocator, edge_id);
    }

    const PendingEdge = struct {
        parent: CaptureNodeId,
        target: Ast.FnId,
        site: CaptureEdgeSite,
        values: union(enum) {
            operands: Ast.Span(Ast.CaptureOperand),
            fn_def: Ast.Span(Ast.FnDefCapture),
        },
        supplies: std.ArrayList(CaptureSupply) = .empty,
    };

    fn collectExpr(self: *CaptureGraphBuilder, expr_id: Ast.ExprId, node: CaptureNodeId) Allocator.Error!void {
        const allocator = self.graph.allocator;
        var edges: std.ArrayList(PendingEdge) = .empty;
        defer {
            for (edges.items) |*edge| edge.supplies.deinit(allocator);
            edges.deinit(allocator);
        }
        try CaptureWalk(Visitor).run(allocator, self.graph.program, .{ .builder = self, .edges = &edges }, expr_id, node);
    }

    /// `CaptureWalk` actions that record each expression's free locals on
    /// its graph node and each function reference as a capture edge whose
    /// operand values are dormant child nodes.
    const Visitor = struct {
        builder: *CaptureGraphBuilder,
        edges: *std.ArrayList(PendingEdge),

        const Context = CaptureNodeId;
        const Walk = CaptureWalk(Visitor);

        const Work = union(enum) {
            /// Start a capture edge: collect each operand into its own child
            /// node, in operand order, then finish the edge.
            begin_edge: PendingEdge,
            /// Create the current edge's operand `index` child node and
            /// collect its value.
            edge_operand: u32,
            supply: CaptureSupply,
            finish_edge,
        };

        fn bindLocal(self: Visitor, local: Ast.LocalId) Allocator.Error!void {
            try self.builder.bindLocal(local);
        }

        fn removeLocal(self: Visitor, local: Ast.LocalId) void {
            self.builder.removeLocal(local);
        }

        fn useLocal(self: Visitor, local: Ast.LocalId, node: CaptureNodeId) Allocator.Error!void {
            try self.builder.addDirect(node, local);
        }

        fn defRef(self: Visitor) void {
            if (self.builder.graph.lifter == null) Common.invariant("post-lift capture graph saw a definition reference");
        }

        fn lambda(self: Visitor) void {
            if (self.builder.graph.lifter == null) Common.invariant("post-lift capture graph saw an inline lambda");
        }

        fn fnRef(self: Visitor, walk: *Walk, expr_id: Ast.ExprId, fn_ref: Mono.LiftedFunctionValue, node: CaptureNodeId) Allocator.Error!void {
            if (self.builder.graph.lifter == null) {
                try walk.pushVisitor(.{ .begin_edge = .{ .parent = node, .target = fn_ref.fn_id, .site = .{ .fn_ref = expr_id }, .values = .{ .operands = fn_ref.captures } } });
            } else {
                // A pre-existing lifted reference already carries its exact
                // capture payload. It is not part of the local Monotype
                // definition graph, so its explicit values contribute
                // directly and its lifted target is not subscribed here.
                const operands = self.builder.graph.program.captureOperandSpan(fn_ref.captures);
                for (0..operands.len) |index| try walk.child(GuardedList.at(operands, index).value, node);
            }
        }

        fn fnDef(self: Visitor, walk: *Walk, _: Ast.ExprId, fn_def: Mono.MonotypeFunctionValue, node: CaptureNodeId) Allocator.Error!void {
            const lifter = self.builder.graph.lifter orelse Common.invariant("post-lift capture graph saw a function definition");
            try walk.pushVisitor(.{ .begin_edge = .{ .parent = node, .target = lifter.liftedFn(fn_def.fn_id), .site = .pre_lift, .values = .{ .fn_def = fn_def.captures } } });
        }

        fn callProc(self: Visitor, walk: *Walk, expr_id: Ast.ExprId, call: Mono.CallProc, node: CaptureNodeId) Allocator.Error!void {
            const lifter = self.builder.graph.lifter;
            const target: Ast.FnId = switch (call.callee) {
                .func => |slot| switch (slot) {
                    .local => |mono_fn_id| (lifter orelse Common.invariant("post-lift capture graph saw a pre-lift direct call")).liftedFn(mono_fn_id),
                },
                .lifted => |fn_id| fn_id,
            };
            try walk.pushVisitor(.{ .begin_edge = .{
                .parent = node,
                .target = target,
                .site = if (lifter == null) .{ .call_proc = expr_id } else .pre_lift,
                .values = .{ .operands = call.captures },
            } });
        }

        fn runWork(self: Visitor, walk: *Walk, item: Work) Allocator.Error!void {
            const graph = self.builder.graph;
            switch (item) {
                .begin_edge => |edge| try self.pushEdgeWork(walk, edge),
                .edge_operand => |index| {
                    const edge = &self.edges.items[self.edges.items.len - 1];
                    const child = try graph.addNode(graph.nodes.items[@backingInt(edge.parent)].owner);
                    const id: checked.CaptureId, const value: Ast.ExprId = switch (edge.values) {
                        .operands => |span| blk: {
                            const operand = GuardedList.at(graph.program.captureOperandSpan(span), index);
                            break :blk .{ operand.id, operand.value };
                        },
                        .fn_def => |span| blk: {
                            const capture = GuardedList.at(graph.program.fnDefCaptureSpan(span), index);
                            break :blk .{ capture.id, capture.value };
                        },
                    };
                    try walk.pushVisitor(.{ .supply = .{ .id = id, .value = value, .node = child } });
                    try walk.child(value, child);
                },
                .supply => |supply| try self.edges.items[self.edges.items.len - 1].supplies.append(graph.allocator, supply),
                .finish_edge => {
                    var edge = self.edges.pop().?;
                    errdefer edge.supplies.deinit(graph.allocator);
                    try self.builder.finishEdge(edge.parent, edge.target, edge.site, &edge.supplies);
                },
            }
        }

        /// Open a capture edge and push its operand collection, in operand
        /// order, followed by the edge's completion.
        fn pushEdgeWork(self: Visitor, walk: *Walk, edge: PendingEdge) Allocator.Error!void {
            const program = self.builder.graph.program;
            const count: u32 = switch (edge.values) {
                .operands => |span| @intCast(program.captureOperandSpan(span).len),
                .fn_def => |span| @intCast(program.fnDefCaptureSpan(span).len),
            };
            try self.edges.append(self.builder.graph.allocator, edge);
            try walk.pushVisitor(.finish_edge);
            var index = count;
            while (index > 0) {
                index -= 1;
                try walk.pushVisitor(.{ .edge_operand = index });
            }
        }
    };
};

fn functionRet(types: *const MonoType.Store, ty: MonoType.TypeId) MonoType.TypeId {
    const content = shapeContent(types, ty);
    if (content != .func) Common.invariant("lifted lambda expression did not have a function type");
    return content.func.ret;
}

fn shapeContent(types: *const MonoType.Store, ty: MonoType.TypeId) MonoType.Content {
    var current = ty;
    while (true) {
        const content = types.get(current);
        if (content == .named) {
            if (content.named.backing.get()) |backing| {
                current = backing.ty;
                continue;
            } else {
                return content;
            }
        }
        return content;
    }
}

fn liftForAllocationTest(allocator: Allocator, source: *const Mono.Program) Allocator.Error!void {
    // cloneFrozen cleans partial clones; run consumes a complete clone on
    // both success and failure, including failures before table transfer.
    const copy = try source.cloneFrozen(allocator);
    var lifted = try run(allocator, copy);
    defer lifted.deinit();
}

test "lift owns transferred tables across every allocation failure" {
    const allocator = std.testing.allocator;
    var source = Mono.Program.init(allocator);
    var source_owned = true;
    defer if (source_owned) source.deinit();
    const ty = try source.types.add(.{ .primitive = .str });
    const literal = try source.addStringView("prefix-value-suffix", 7, 5);
    const initializer = try source.addExpr(.{ .ty = ty, .data = .{ .str_lit = literal } });
    const descriptor: Common.ComptimeValueRoot = .{
        .module = std.mem.zeroes(checked.ModuleId),
        .root = .{ .checked = @fromBackingInt(@intCast(3)) },
        .const_locator = null,
    };
    const root = try source.addComptimeValueRoot(descriptor);
    const value = try source.addExpr(.{ .ty = ty, .data = .{ .comptime_value = .{
        .root = root,
        .initializer = initializer,
    } } });
    const stmt = try source.addStmt(.{ .expr = value });
    const file = try source.addSourceFile(.{ .name = "App.roc", .qualified_name = "app/App.roc", .module_identity = @splat(0) });
    const name = try source.names.internExportName("entry");
    try source.proc_debug_names.put(@fromBackingInt(@intCast(1)), name);
    source.freeze();

    try std.testing.checkAllAllocationFailures(allocator, liftForAllocationTest, .{&source});
    const copy = try source.cloneFrozen(allocator);
    const rows = copy.view().comptime_value_roots.ptr;
    var lifted = try run(allocator, copy);
    defer lifted.deinit();
    source.deinit();
    source_owned = false;

    try std.testing.expectEqual(rows, lifted.view().comptime_value_roots.ptr);
    try std.testing.expectEqualDeep(descriptor, lifted.getComptimeValueRoot(root));
    try std.testing.expectEqual(root, lifted.getExpr(value).data.comptime_value.root);
    try std.testing.expectEqual(value, lifted.getStmt(stmt).expr);
    try std.testing.expectEqualStrings("value", lifted.stringLiteralsView()[@backingInt(literal)].text());
    try std.testing.expectEqualStrings("app/App.roc", lifted.view().source_files[file].qualified_name);
    try std.testing.expectEqual(name, lifted.proc_debug_names.get(@fromBackingInt(@intCast(1))).?);
    try std.testing.expectEqual(name, try lifted.names.internExportName("entry"));
    for (lifted.view().expr_inline_scopes) |scope| try std.testing.expectEqual(Ast.InlineScopeId.none, scope);
    for (lifted.view().stmt_inline_scopes) |scope| try std.testing.expectEqual(Ast.InlineScopeId.none, scope);
}

test "lift transfers compile-time descriptors without changing their domain" {
    const allocator = std.testing.allocator;
    var mono = Mono.Program.init(allocator);
    var mono_owned = true;
    defer if (mono_owned) mono.deinit();
    const ty = try mono.types.add(.zst);
    const initializer = try mono.addExpr(.{ .ty = ty, .data = .unit });
    const descriptor: Common.ComptimeValueRoot = .{
        .module = std.mem.zeroes(checked.ModuleId),
        .root = .{ .checked = @fromBackingInt(@intCast(3)) },
        .const_locator = null,
    };
    const root = try mono.addComptimeValueRoot(descriptor);
    const value = try mono.addExpr(.{ .ty = ty, .data = .{ .comptime_value = .{
        .root = root,
        .initializer = initializer,
    } } });
    const rows = mono.view().comptime_value_roots.ptr;
    mono.freeze();
    mono_owned = false; // run consumes the program on success and failure.
    var lifted = try run(allocator, mono);
    defer lifted.deinit();
    try std.testing.expectEqual(rows, lifted.view().comptime_value_roots.ptr);
    try std.testing.expectEqual(root, lifted.getExpr(value).data.comptime_value.root);
    try std.testing.expectEqualDeep(descriptor, lifted.getComptimeValueRoot(root));
}

fn initCaptureTestProgram(allocator: Allocator) Ast.Program {
    return Ast.Program.init(
        allocator,
        @import("check").CheckedNames.NameStore.init(allocator),
        MonoType.Store.init(allocator),
        .empty, // const_fn_evidence
        .empty, // const_fn_evidence_targets
        .empty, // const_fn_evidence_structurals
        .empty, // const_fn_evidence_frames
        .empty, // exprs
        .empty, // pats
        .empty, // stmts
        .empty, // locals
        .empty, // expr_ids
        .empty, // pat_ids
        .empty, // typed_locals
        .empty, // stmt_ids
        .empty, // field_exprs
        .empty, // field_access_segments
        .empty, // fn_def_captures
        .empty, // capture_operands
        .empty, // record_destructs
        .empty, // str_pattern_steps
        .empty, // branches
        .empty, // if_branches
        .empty, // string_literals
        Ast.ProcDebugNameMap.init(allocator),
        .empty, // source_files
        .empty, // expr_locs
        .empty, // expr_regions
        .empty, // stmt_locs
        .empty, // stmt_regions
        .empty, // inline_scopes
        .empty, // expr_inline_scopes
        .empty, // stmt_inline_scopes
        .empty, // local_names
        .empty, // static_data_values
        .empty, // comptime_sites
        0, // next_symbol
    );
}

test "checkCaptureInvariants accepts a well-formed capture and catches a corrupted operand" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(
        allocator,
        @import("check").CheckedNames.NameStore.init(allocator),
        MonoType.Store.init(allocator),
        .empty, // const_fn_evidence
        .empty, // const_fn_evidence_targets
        .empty, // const_fn_evidence_structurals
        .empty, // const_fn_evidence_frames
        .empty, // exprs
        .empty, // pats
        .empty, // stmts
        .empty, // locals
        .empty, // expr_ids
        .empty, // pat_ids
        .empty, // typed_locals
        .empty, // stmt_ids
        .empty, // field_exprs
        .empty, // field_access_segments
        .empty, // fn_def_captures
        .empty, // capture_operands
        .empty, // record_destructs
        .empty, // str_pattern_steps
        .empty, // branches
        .empty, // if_branches
        .empty, // string_literals
        Ast.ProcDebugNameMap.init(allocator),
        .empty, // source_files
        .empty, // expr_locs
        .empty, // expr_regions
        .empty, // stmt_locs
        .empty, // stmt_regions
        .empty, // inline_scopes
        .empty, // expr_inline_scopes
        .empty, // stmt_inline_scopes
        .empty, // local_names
        .empty, // static_data_values
        .empty, // comptime_sites
        0, // next_symbol
    );
    defer program.deinit();

    // One capturing function: a single binder-backed capture slot, and a
    // function reference that supplies it with a keyed operand.
    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const cap_local = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const cap_span = try program.addTypedLocalSpan(&.{.{ .local = cap_local, .ty = ty }});
    const fn_id = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = Ast.Span(Ast.TypedLocal).empty(),
        .captures = cap_span,
        .body = .{ .hosted = .empty() },
        .ret = ty,
    });
    const value = try program.addExpr(.{ .ty = ty, .data = .{ .local = cap_local } });
    const op_span = try program.addCaptureOperandSpan(&.{.{ .id = checked.CaptureId.fromBinder(binder), .value = value }});
    _ = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = fn_id,
        .captures = op_span,
    } } });

    // A well-formed capture representation reports no violation.
    try std.testing.expectEqual(@as(?[]const u8, null), try checkCaptureInvariants(&program));

    // Intentionally skip capture maintenance: give the operand a CaptureId that
    // no longer matches its slot. The debug pass must catch it deterministically.
    program.setCaptureOperandInSpan(op_span, 0, .{
        .id = checked.CaptureId.fromBinder(@fromBackingInt(@intCast(2))),
        .value = value,
    });
    try std.testing.expectEqualStrings(
        "operand CaptureId did not match its slot",
        (try checkCaptureInvariants(&program)).?,
    );
}

/// Solve every function's captures, for programs whose functions declare no
/// captures and record no shapes.
fn recomputeAllCapturesForTest(allocator: Allocator, program: *Ast.Program) Allocator.Error!void {
    const fns = try allocator.alloc(Ast.FnId, program.fnCount());
    defer allocator.free(fns);
    for (fns, 0..) |*fn_id, index| fn_id.* = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
    try recomputeCapturesOf(allocator, program, fns);
    try verifyRecomputedCaptures(allocator, program);
}

test "capture finalization supplies the caller's active binder local" {
    const allocator = std.testing.allocator;
    var program = Ast.Program.init(
        allocator,
        @import("check").CheckedNames.NameStore.init(allocator),
        MonoType.Store.init(allocator),
        .empty, // const_fn_evidence
        .empty, // const_fn_evidence_targets
        .empty, // const_fn_evidence_structurals
        .empty, // const_fn_evidence_frames
        .empty, // exprs
        .empty, // pats
        .empty, // stmts
        .empty, // locals
        .empty, // expr_ids
        .empty, // pat_ids
        .empty, // typed_locals
        .empty, // stmt_ids
        .empty, // field_exprs
        .empty, // field_access_segments
        .empty, // fn_def_captures
        .empty, // capture_operands
        .empty, // record_destructs
        .empty, // str_pattern_steps
        .empty, // branches
        .empty, // if_branches
        .empty, // string_literals
        Ast.ProcDebugNameMap.init(allocator),
        .empty, // source_files
        .empty, // expr_locs
        .empty, // expr_regions
        .empty, // stmt_locs
        .empty, // stmt_regions
        .empty, // inline_scopes
        .empty, // expr_inline_scopes
        .empty, // stmt_inline_scopes
        .empty, // local_names
        .empty, // static_data_values
        .empty, // comptime_sites
        0, // next_symbol
    );
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const captured_outer = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const active_arg = try program.addLocalWithBinder(@fromBackingInt(@intCast(2)), ty, binder);

    const callee_body = try program.addExpr(.{ .ty = ty, .data = .{ .local = captured_outer } });
    const callee = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = callee_body },
        .ret = ty,
    });

    const call = try program.addExpr(.{ .ty = ty, .data = .{ .call_proc = .{
        .callee = .{ .lifted = callee },
        .args = .empty(),
        .captures = .empty(),
    } } });
    _ = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = try program.addTypedLocalSpan(&.{.{ .local = active_arg, .ty = ty }}),
        .captures = .empty(),
        .body = .{ .roc = call },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    const finalized_data = program.getExpr(call).data;
    if (finalized_data != .call_proc) return error.TestUnexpectedResult;
    const finalized = finalized_data.call_proc;
    const operands = program.captureOperandSpan(finalized.captures);
    try std.testing.expectEqual(@as(usize, 1), operands.len);
    const operand = GuardedList.at(operands, 0);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(binder), operand.id);
    const supplied_data = program.getExpr(operand.value).data;
    if (supplied_data != .local) return error.TestUnexpectedResult;
    const supplied = supplied_data.local;
    try std.testing.expectEqual(active_arg, supplied);
}

test "capture finalization preserves explicitly keyed capture permutation" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const first_binder: BinderId = @fromBackingInt(@intCast(1));
    const second_binder: BinderId = @fromBackingInt(@intCast(2));
    const first_capture = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, first_binder);
    const second_capture = try program.addLocalWithBinder(@fromBackingInt(@intCast(2)), ty, second_binder);
    const first_capture_ref = try program.addExpr(.{ .ty = ty, .data = .{ .local = first_capture } });
    const second_capture_ref = try program.addExpr(.{ .ty = ty, .data = .{ .local = second_capture } });
    const callee_body = try program.addExpr(.{
        .ty = ty,
        .data = .{ .tuple = try program.addExprSpan(&.{ first_capture_ref, second_capture_ref }) },
    });
    const callee = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(3)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = callee_body },
        .ret = ty,
    });

    const first_arg = try program.addLocalWithBinder(@fromBackingInt(@intCast(4)), ty, first_binder);
    const second_arg = try program.addLocalWithBinder(@fromBackingInt(@intCast(5)), ty, second_binder);
    const first_arg_ref = try program.addExpr(.{ .ty = ty, .data = .{ .local = first_arg } });
    const second_arg_ref = try program.addExpr(.{ .ty = ty, .data = .{ .local = second_arg } });
    const operands = try program.addCaptureOperandSpan(&.{
        .{ .id = checked.CaptureId.fromBinder(first_binder), .value = second_arg_ref },
        .{ .id = checked.CaptureId.fromBinder(second_binder), .value = first_arg_ref },
    });
    const reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = callee,
        .captures = operands,
    } } });
    const caller = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(6)),
        .args = try program.addTypedLocalSpan(&.{
            .{ .local = first_arg, .ty = ty },
            .{ .local = second_arg, .ty = ty },
        }),
        .captures = .empty(),
        .body = .{ .roc = reference },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(caller).captures).len);
    const finalized_data = program.getExpr(reference).data;
    if (finalized_data != .fn_ref) return error.TestUnexpectedResult;
    const finalized = program.captureOperandSpan(finalized_data.fn_ref.captures);
    try std.testing.expectEqual(@as(usize, 2), finalized.len);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(first_binder), GuardedList.at(finalized, 0).id);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(second_binder), GuardedList.at(finalized, 1).id);
    try std.testing.expectEqual(second_arg_ref, GuardedList.at(finalized, 0).value);
    try std.testing.expectEqual(first_arg_ref, GuardedList.at(finalized, 1).value);
}

test "pre-lift closure operands name target slots independently of supplied locals" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const first_key = checked.CaptureId.fromBinder(@fromBackingInt(@intCast(1)));
    const second_key = checked.CaptureId.fromBinder(@fromBackingInt(@intCast(2)));
    const first = try program.addLocalWithCaptureIdentity(@fromBackingInt(@intCast(1)), ty, @fromBackingInt(@intCast(1)), program.nextLiftCaptureId(), first_key, .lexical);
    const second = try program.addLocalWithCaptureIdentity(@fromBackingInt(@intCast(2)), ty, @fromBackingInt(@intCast(2)), program.nextLiftCaptureId(), second_key, .lexical);
    const first_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = first } });
    const second_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = second } });
    const supplied = try program.addFnDefCaptureSpan(&.{
        .{ .id = second_key, .value = first_value },
        .{ .id = first_key, .value = second_value },
    });
    const operands = program.fnDefCaptureSpan(supplied);
    try std.testing.expectEqual(second_value, explicitCaptureValueForSlot(&program, operands, .{ .local = first, .ty = ty }).?);
    try std.testing.expectEqual(first_value, explicitCaptureValueForSlot(&program, operands, .{ .local = second, .ty = ty }).?);
}

test "lift boundary normalizes checked capture identity" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const checked_id = checked.CaptureId.fromBinder(binder);
    const rewritten_id = program.nextLiftCaptureId();
    const rewritten_capture = try program.addLocalWithCaptureIdentity(
        @fromBackingInt(@intCast(1)),
        ty,
        binder,
        rewritten_id,
        checked_id,
        .lexical,
    );

    const supplied_value = try program.addExpr(.{ .ty = ty, .data = .unit });
    const supplied_span = try program.addCaptureOperandSpan(&.{.{ .id = checked_id, .value = supplied_value }});
    const reference = try program.addExpr(.{ .ty = ty, .data = .unit });
    const slots = [_]Ast.TypedLocal{.{ .local = rewritten_capture, .ty = ty }};
    var bound = BoundSet.init(allocator);
    defer bound.deinit();
    const finalized = try rebuildCaptureOperandSpan(&program, supplied_span, &slots, reference, &bound);

    const operands = program.captureOperandSpan(finalized);
    try std.testing.expectEqual(@as(usize, 1), operands.len);
    const operand = GuardedList.at(operands, 0);
    try std.testing.expectEqual(rewritten_id, operand.id);
    try std.testing.expectEqual(supplied_value, operand.value);
}

test "lift boundary preserves an already-lifted capture identity" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const checked_id = checked.CaptureId.fromBinder(binder);
    const lifted_id = program.nextLiftCaptureId();
    const capture = try program.addLocalWithCaptureIdentity(
        @fromBackingInt(@intCast(1)),
        ty,
        binder,
        lifted_id,
        checked_id,
        .lexical,
    );

    const supplied_value = try program.addExpr(.{ .ty = ty, .data = .unit });
    const supplied_span = try program.addCaptureOperandSpan(&.{.{ .id = lifted_id, .value = supplied_value }});
    const reference = try program.addExpr(.{ .ty = ty, .data = .unit });
    const slots = [_]Ast.TypedLocal{.{ .local = capture, .ty = ty }};
    var bound = BoundSet.init(allocator);
    defer bound.deinit();
    const finalized = try rebuildCaptureOperandSpan(&program, supplied_span, &slots, reference, &bound);

    const operands = program.captureOperandSpan(finalized);
    try std.testing.expectEqual(@as(usize, 1), operands.len);
    const operand = GuardedList.at(operands, 0);
    try std.testing.expectEqual(lifted_id, operand.id);
    try std.testing.expectEqual(supplied_value, operand.value);
}

test "capture graph does not activate an operand for a removed target slot" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const stale_capture = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const stale_slots = try program.addTypedLocalSpan(&.{.{ .local = stale_capture, .ty = ty }});
    const callee_body = try program.addExpr(.{ .ty = ty, .data = .unit });
    const callee = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = stale_slots,
        .body = .{ .roc = callee_body },
        .ret = ty,
    });

    const supplied_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = stale_capture } });
    const supplied_span = try program.addCaptureOperandSpan(&.{.{
        .id = checked.CaptureId.fromBinder(binder),
        .value = supplied_value,
    }});
    const reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = callee,
        .captures = supplied_span,
    } } });
    const caller = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = reference },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(callee).captures).len);
    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(caller).captures).len);
    const finalized_data = program.getExpr(reference).data;
    if (finalized_data != .fn_ref) return error.TestUnexpectedResult;
    const finalized = finalized_data.fn_ref;
    try std.testing.expectEqual(@as(usize, 0), program.captureOperandSpan(finalized.captures).len);
}

test "a program retaining declared captures keeps a slot its body no longer reads, with its operand" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();
    program.retains_declared_captures = true;

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const declared = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const declared_slots = try program.addTypedLocalSpan(&.{.{ .local = declared, .ty = ty }});
    const callee_body = try program.addExpr(.{ .ty = ty, .data = .unit });
    const callee = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = declared_slots,
        .body = .{ .roc = callee_body },
        .ret = ty,
    });

    const supplied = try program.addLocal(@fromBackingInt(@intCast(2)), ty);
    const caller_args = try program.addTypedLocalSpan(&.{.{ .local = supplied, .ty = ty }});
    const supplied_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = supplied } });
    const supplied_span = try program.addCaptureOperandSpan(&.{.{
        .id = checked.CaptureId.fromBinder(binder),
        .value = supplied_value,
    }});
    const reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = callee,
        .captures = supplied_span,
    } } });
    const caller = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(3)),
        .args = caller_args,
        .captures = .empty(),
        .body = .{ .roc = reference },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    const slots = program.typedLocalSpan(program.getFn(callee).captures);
    try std.testing.expectEqual(@as(usize, 1), slots.len);
    try std.testing.expectEqual(declared, GuardedList.at(slots, 0).local);
    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(caller).captures).len);
    const finalized = program.getExpr(reference).data.fn_ref;
    const operands = program.captureOperandSpan(finalized.captures);
    try std.testing.expectEqual(@as(usize, 1), operands.len);
    try std.testing.expectEqual(supplied_value, GuardedList.at(operands, 0).value);
}

test "capture recomputation excludes replaced bodies from the active invariant" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const stale_capture = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const stale_slots = try program.addTypedLocalSpan(&.{.{ .local = stale_capture, .ty = ty }});
    const callee_body = try program.addExpr(.{ .ty = ty, .data = .unit });
    const callee = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = stale_slots,
        .body = .{ .roc = callee_body },
        .ret = ty,
    });

    const supplied_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = stale_capture } });
    const supplied_span = try program.addCaptureOperandSpan(&.{.{
        .id = checked.CaptureId.fromBinder(binder),
        .value = supplied_value,
    }});
    const replaced_reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = callee,
        .captures = supplied_span,
    } } });

    try recomputeAllCapturesForTest(allocator, &program);

    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(callee).captures).len);
    const stale_data = program.getExpr(replaced_reference).data;
    if (stale_data != .fn_ref) return error.TestUnexpectedResult;
    const stale_reference = stale_data.fn_ref;
    try std.testing.expectEqual(@as(usize, 1), program.captureOperandSpan(stale_reference.captures).len);
    try std.testing.expectEqualStrings(
        "operand count differed from target capture slot count",
        (try checkCaptureInvariants(&program)).?,
    );
}

test "capture recomputation adds no rows for functions whose captures did not change" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const binder: BinderId = @fromBackingInt(@intCast(1));
    const captured = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, binder);
    const captured_slots = try program.addTypedLocalSpan(&.{.{ .local = captured, .ty = ty }});

    const kept = try program.reserveFnSlot();
    const dropped = try program.reserveFnSlot();
    const caller = try program.reserveFnSlot();
    program.setFn(kept, .{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = captured_slots,
        .body = .{ .roc = try program.addExpr(.{ .ty = ty, .data = .{ .local = captured } }) },
        .ret = ty,
    });
    program.setFn(dropped, .{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = .empty(),
        .captures = captured_slots,
        .body = .{ .roc = try program.addExpr(.{ .ty = ty, .data = .unit }) },
        .ret = ty,
    });
    const outer_shapes = program.beginFnShapes(caller);
    var references: [2]Ast.ExprId = undefined;
    for (&references, [_]Ast.FnId{ kept, dropped }) |*reference, target| {
        const value = try program.addExpr(.{ .ty = ty, .data = .{ .local = captured } });
        reference.* = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
            .fn_id = target,
            .captures = try program.addCaptureOperandSpan(&.{.{ .id = checked.CaptureId.fromBinder(binder), .value = value }}),
        } } });
    }
    program.setFn(caller, .{
        .symbol = @fromBackingInt(@intCast(3)),
        .args = captured_slots,
        .captures = .empty(),
        .body = .{ .roc = try program.addExpr(.{ .ty = ty, .data = .{ .tuple = try program.addExprSpan(&references) } }) },
        .ret = ty,
        .shapes = program.finishFnShapes(outer_shapes),
    });

    const exprs = program.exprCount();
    const typed_locals = program.view().typed_locals.len;
    const kept_operands = program.getExpr(references[0]).data.fn_ref.captures;
    try recomputeCaptures(allocator, &program);

    try std.testing.expectEqual(exprs, program.exprCount());
    try std.testing.expectEqual(typed_locals, program.view().typed_locals.len);
    try std.testing.expectEqual(captured_slots, program.getFn(kept).captures);
    try std.testing.expectEqual(kept_operands, program.getExpr(references[0]).data.fn_ref.captures);
    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(dropped).captures).len);
    try std.testing.expectEqual(@as(usize, 0), program.captureOperandSpan(program.getExpr(references[1]).data.fn_ref.captures).len);
}

test "capture graph propagates recursive captures with a worklist" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const captured = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, @fromBackingInt(@intCast(1)));
    const first = try program.reserveFnSlot();
    const second = try program.reserveFnSlot();

    const captured_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = captured } });
    const call_second = try program.addExpr(.{ .ty = ty, .data = .{ .call_proc = .{
        .callee = .{ .lifted = second },
        .args = .empty(),
        .captures = .empty(),
    } } });
    const first_body = try program.addExpr(.{ .ty = ty, .data = .{ .tuple = try program.addExprSpan(&.{ captured_value, call_second }) } });
    const call_first = try program.addExpr(.{ .ty = ty, .data = .{ .call_proc = .{
        .callee = .{ .lifted = first },
        .args = .empty(),
        .captures = .empty(),
    } } });
    program.setFn(first, .{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = first_body },
        .ret = ty,
    });
    program.setFn(second, .{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = call_first },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    try std.testing.expectEqual(@as(usize, 1), program.typedLocalSpan(program.getFn(first).captures).len);
    try std.testing.expectEqual(@as(usize, 1), program.typedLocalSpan(program.getFn(second).captures).len);
    const finalized_first_data = program.getExpr(call_first).data;
    if (finalized_first_data != .call_proc) return error.TestUnexpectedResult;
    const finalized_first = finalized_first_data.call_proc;
    const finalized_second_data = program.getExpr(call_second).data;
    if (finalized_second_data != .call_proc) return error.TestUnexpectedResult;
    const finalized_second = finalized_second_data.call_proc;
    try std.testing.expectEqual(@as(usize, 1), program.captureOperandSpan(finalized_first.captures).len);
    try std.testing.expectEqual(@as(usize, 1), program.captureOperandSpan(finalized_second.captures).len);
}

/// The capture slots of `fn_id`, as `(local, CaptureId)` pairs in slot order.
fn testCaptureSlots(allocator: Allocator, program: *const Ast.Program, fn_id: Ast.FnId) Allocator.Error![]struct { Ast.LocalId, checked.CaptureId } {
    const slots = program.typedLocalSpan(program.getFn(fn_id).captures);
    const out = try allocator.alloc(struct { Ast.LocalId, checked.CaptureId }, slots.len);
    for (0..slots.len) |index| {
        const slot = GuardedList.at(slots, index);
        out[index] = .{ slot.local, slotCaptureId(program, slot) };
    }
    return out;
}

/// Builds `callee` (no args, body reading `first` or `second`) and `caller`
/// (binding neither, holding a reference to `callee`), then solves captures.
/// With `rewrite`, the callee body first reads `first`, captures are solved,
/// and the body is then replaced by one reading `second` and captures are
/// re-solved, as a post-lift rewrite pass does.
fn buildRewrittenCaptureProgram(allocator: Allocator, rewrite: bool) Allocator.Error!struct { Ast.Program, Ast.FnId, Ast.FnId, Ast.ExprId } {
    var program = initCaptureTestProgram(allocator);
    errdefer program.deinit();

    const ty = try program.types.add(.zst);
    const first = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, @fromBackingInt(@intCast(1)));
    const second = try program.addLocalWithBinder(@fromBackingInt(@intCast(2)), ty, @fromBackingInt(@intCast(2)));
    const first_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = first } });
    const second_value = try program.addExpr(.{ .ty = ty, .data = .{ .local = second } });
    const callee_fn: Ast.Fn = .{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = if (rewrite) first_value else second_value },
        .ret = ty,
    };
    const callee = try program.addFn(callee_fn);
    const reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = callee,
        .captures = .empty(),
    } } });
    const caller = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = reference },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);
    if (rewrite) {
        var rewritten = program.getFn(callee);
        rewritten.body = .{ .roc = second_value };
        program.setFn(callee, rewritten);
        try recomputeAllCapturesForTest(allocator, &program);
    }
    return .{ program, callee, caller, reference };
}

test "capture recomputation after a body rewrite matches solving the rewritten program from scratch" {
    const allocator = std.testing.allocator;
    var rewritten, const rewritten_callee, const rewritten_caller, const rewritten_ref = try buildRewrittenCaptureProgram(allocator, true);
    defer rewritten.deinit();
    var fresh, const fresh_callee, const fresh_caller, const fresh_ref = try buildRewrittenCaptureProgram(allocator, false);
    defer fresh.deinit();

    const rewritten_slots = try testCaptureSlots(allocator, &rewritten, rewritten_callee);
    defer allocator.free(rewritten_slots);
    const fresh_slots = try testCaptureSlots(allocator, &fresh, fresh_callee);
    defer allocator.free(fresh_slots);
    try std.testing.expectEqual(@as(usize, 1), fresh_slots.len);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(@fromBackingInt(@intCast(2))), fresh_slots[0][1]);
    try std.testing.expectEqualSlices(struct { Ast.LocalId, checked.CaptureId }, fresh_slots, rewritten_slots);

    const rewritten_caller_slots = try testCaptureSlots(allocator, &rewritten, rewritten_caller);
    defer allocator.free(rewritten_caller_slots);
    const fresh_caller_slots = try testCaptureSlots(allocator, &fresh, fresh_caller);
    defer allocator.free(fresh_caller_slots);
    try std.testing.expectEqualSlices(struct { Ast.LocalId, checked.CaptureId }, fresh_caller_slots, rewritten_caller_slots);

    const rewritten_operands = rewritten.captureOperandSpan(rewritten.getExpr(rewritten_ref).data.fn_ref.captures);
    const fresh_operands = fresh.captureOperandSpan(fresh.getExpr(fresh_ref).data.fn_ref.captures);
    try std.testing.expectEqual(fresh_operands.len, rewritten_operands.len);
    for (0..fresh_operands.len) |index| {
        const fresh_operand = GuardedList.at(fresh_operands, index);
        const rewritten_operand = GuardedList.at(rewritten_operands, index);
        try std.testing.expectEqual(fresh_operand.id, rewritten_operand.id);
        try std.testing.expectEqual(fresh.getExpr(fresh_operand.value).data.local, rewritten.getExpr(rewritten_operand.value).data.local);
    }
    try std.testing.expectEqual(@as(?[]const u8, null), try checkCaptureInvariants(&fresh));
}

test "if_initialized_payload reads its payload as a free local" {
    const allocator = std.testing.allocator;
    var program = initCaptureTestProgram(allocator);
    defer program.deinit();

    const ty = try program.types.add(.zst);
    const payload_binder: BinderId = @fromBackingInt(@intCast(1));
    const payload = try program.addLocalWithBinder(@fromBackingInt(@intCast(1)), ty, payload_binder);
    const cond = try program.addExpr(.{ .ty = ty, .data = .unit });
    const initialized = try program.addExpr(.{ .ty = ty, .data = .unit });
    const uninitialized = try program.addExpr(.{ .ty = ty, .data = .unit });
    const switch_body = try program.addExpr(.{ .ty = ty, .data = .{ .if_initialized_payload = .{
        .cond = cond,
        .payload = payload,
        .initialized = initialized,
        .uninitialized = uninitialized,
    } } });
    // The closure body contains the switch but neither binds nor otherwise
    // reads `payload`; the enclosing function binds it as an argument.
    const closure = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(1)),
        .args = .empty(),
        .captures = .empty(),
        .body = .{ .roc = switch_body },
        .ret = ty,
    });
    const reference = try program.addExpr(.{ .ty = ty, .data = .{ .fn_ref = .{
        .fn_id = closure,
        .captures = .empty(),
    } } });
    const enclosing = try program.addFn(.{
        .symbol = @fromBackingInt(@intCast(2)),
        .args = try program.addTypedLocalSpan(&.{.{ .local = payload, .ty = ty }}),
        .captures = .empty(),
        .body = .{ .roc = reference },
        .ret = ty,
    });

    try recomputeAllCapturesForTest(allocator, &program);

    const closure_slots = try testCaptureSlots(allocator, &program, closure);
    defer allocator.free(closure_slots);
    try std.testing.expectEqual(@as(usize, 1), closure_slots.len);
    try std.testing.expectEqual(payload, closure_slots[0][0]);
    try std.testing.expectEqual(checked.CaptureId.fromBinder(payload_binder), closure_slots[0][1]);
    try std.testing.expectEqual(@as(usize, 0), program.typedLocalSpan(program.getFn(enclosing).captures).len);

    const operands = program.captureOperandSpan(program.getExpr(reference).data.fn_ref.captures);
    try std.testing.expectEqual(@as(usize, 1), operands.len);
    try std.testing.expectEqual(payload, program.getExpr(GuardedList.at(operands, 0).value).data.local);
}

test "monotype lifted lower declarations are referenced" {
    std.testing.refAllDecls(@This());
}

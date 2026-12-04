//! Thin structural observation context for LIR (`LIR.CFStmt`, `LIR.LirProcSpec`,
//! `Program.Result`, and transient pass events).
//!
//! Zero per-variant switches over `CFStmt` (31 variants), `DynOp` (22 variants),
//! `RefOp`, `LiteralValue`, `RcEffect`, or `LirProcSpec`. Only LIR's storage
//! primitives (`StmtRowId(T)`, typed spans, `StrLiteral`, `TailCallLink`) are
//! resolved here; everything else is reflected directly by
//! `base.structural_observe`.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const LIR = @import("LIR.zig");
const LirStore = @import("LirStore.zig");
const Program = @import("program.zig");
const RootMetadata = @import("root_metadata.zig");

const GuardedList = collections.GuardedList;
const observe = base.structural_observe;
const Allocator = std.mem.Allocator;

fn emitGuardedSpan(comptime Elem: type, span: anytype, emitter: anytype) Allocator.Error!void {
    try emitter.out.append(emitter.allocator, '(');
    for (0..span.len) |i| {
        if (i != 0) try emitter.out.append(emitter.allocator, ' ');
        try emitter.emit(Elem, GuardedList.at(span, i));
    }
    try emitter.out.append(emitter.allocator, ')');
}

/// Explicit view of `LIR.TailCallLink`, hiding its `+ 2` sentinel encoding.
pub const TailCallView = union(enum) {
    none,
    last,
    next: LIR.CFStmtId,
};

/// One procedure snapshot: its ID, optional debug name, full `LirProcSpec`,
/// and reachable statements (preserving graph sharing by `CFStmtId`).
pub const ProcSnapshot = struct {
    id: LIR.LirProcSpecId,
    debug_name: ?observe.Str,
    spec: LIR.LirProcSpec,
    stmts: []const StmtEntry,
};

/// One reachable LIR statement paired with its store ID.
pub const StmtEntry = struct {
    id: LIR.CFStmtId,
    stmt: LIR.CFStmt,
};

/// One LIR local paired with its store ID.
pub const LocalEntry = struct {
    id: LIR.LocalId,
    local: LIR.Local,
};

/// Summary of one interned layout entry referenced by LIR locals or statements.
pub const LayoutEntry = struct {
    id: layout_mod.Idx,
    tag: layout_mod.LayoutTag,
    contains_refcounted: bool,
};

/// Complete observation payload for `lir.final` and `lir.checkpoint`.
pub const ProgramSnapshot = struct {
    label: observe.Str,
    procedures: []const ProcSnapshot,
    locals: []const LocalEntry,
    layouts: []const LayoutEntry,
    root_procs: []const LIR.LirProcSpecId,
    exported_procs: []const LIR.LirProcSpecId,
    root_metadata: []const RootMetadata.RootMetadata,
};

/// Transient observation payload for a single procedure-local pass execution.
pub const PassPairEvent = struct {
    pass_name: observe.Str,
    proc_id: LIR.LirProcSpecId,
    debug_name: ?observe.Str,
    args: LIR.LocalSpan,
    ret_layout: layout_mod.Idx,
    before: observe.PreEncoded([]const StmtEntry),
    after: observe.PreEncoded([]const StmtEntry),
    locals: []const LocalEntry,
    layouts: []const LayoutEntry,
};

/// Transient observation payload for one `range_prove` round that applied at least one rewrite.
pub const RangeRoundEvent = struct {
    proc_id: LIR.LirProcSpecId,
    debug_name: ?observe.Str,
    args: LIR.LocalSpan,
    ret_layout: layout_mod.Idx,
    round: u32,
    rewrites: u32,
    before: observe.PreEncoded([]const StmtEntry),
    after: observe.PreEncoded([]const StmtEntry),
    locals: []const LocalEntry,
    layouts: []const LayoutEntry,
};

/// Storage resolver passed to `base.structural_observe.emitFrame`.
/// Resolves ONLY LIR storage indirections—never switches on IR variants.
pub const LirContext = struct {
    store: *const LirStore,

    pub fn MappedType(comptime T: type) ?type {
        if (LirStore.isStmtRowId(T)) return ?T.Row;
        if (T == LIR.LocalSpan) return []const LIR.LocalId;
        if (T == LIR.U32Span) return []const u32;
        if (T == LIR.U64Span) return []const u64;
        if (T == LIR.CFSwitchBranchSpan) return []const LIR.CFSwitchBranch;
        if (T == LIR.StrMatchStepSpan) return []const LIR.StrMatchStep;
        if (T == LIR.StrMatchArmSpan) return []const LIR.StrMatchArm;
        if (T == LIR.JoinPointSpan) return []const LIR.JoinPoint;
        if (T == LIR.BodyChunkSpan) return void;
        if (T == LIR.StrLiteral) return observe.Str;
        if (T == base.StringLiteral.Idx) return observe.Str;
        if (T == LIR.TailCallLink) return TailCallView;
        return null;
    }

    pub fn emitMapped(self: *const LirContext, comptime T: type, value: T, emitter: anytype) Allocator.Error!void {
        if (comptime LirStore.isStmtRowId(T)) {
            const opt: ?T.Row = if (value == .none) null else self.store.stmtRow(value);
            return emitter.emit(?T.Row, opt);
        }
        if (comptime T == LIR.LocalSpan) {
            return emitGuardedSpan(LIR.LocalId, self.store.getLocalSpan(value), emitter);
        }
        if (comptime T == LIR.U32Span) {
            return emitGuardedSpan(u32, self.store.getU32Span(value), emitter);
        }
        if (comptime T == LIR.U64Span) {
            return emitGuardedSpan(u64, self.store.getU64Span(value), emitter);
        }
        if (comptime T == LIR.CFSwitchBranchSpan) {
            return emitGuardedSpan(LIR.CFSwitchBranch, self.store.getCFSwitchBranches(value), emitter);
        }
        if (comptime T == LIR.StrMatchStepSpan) {
            return emitGuardedSpan(LIR.StrMatchStep, self.store.getStrMatchSteps(value), emitter);
        }
        if (comptime T == LIR.StrMatchArmSpan) {
            return emitGuardedSpan(LIR.StrMatchArm, self.store.getStrMatchArms(value), emitter);
        }
        if (comptime T == LIR.JoinPointSpan) {
            return emitGuardedSpan(LIR.JoinPoint, self.store.getJoinPointSpan(value), emitter);
        }
        if (comptime T == LIR.BodyChunkSpan) {
            return emitter.emit(void, {});
        }
        if (comptime T == LIR.StrLiteral) {
            return emitter.emitStr(self.store.getStringLiteral(value));
        }
        if (comptime T == base.StringLiteral.Idx) {
            return emitter.emitStr(self.store.getString(value));
        }
        if (comptime T == LIR.TailCallLink) {
            const view: TailCallView = if (value == .none)
                .none
            else if (value == .last)
                .last
            else
                .{ .next = value.next().? };
            return emitter.emit(TailCallView, view);
        }
        @compileError("LirContext.emitMapped: unhandled type " ++ @typeName(T));
    }
};

/// Collect all statements reachable from `entry` (in deterministic DFS order,
/// preserving shared tails by `CFStmtId`).
pub fn collectReachableStmts(
    allocator: Allocator,
    store: *const LirStore,
    entry: LIR.CFStmtId,
) Allocator.Error![]StmtEntry {
    var visited = try std.DynamicBitSetUnmanaged.initEmpty(allocator, store.cfStmtCount());
    defer visited.deinit(allocator);
    var stack: std.ArrayList(LIR.CFStmtId) = .empty;
    defer stack.deinit(allocator);
    var entries: std.ArrayList(StmtEntry) = .empty;
    errdefer entries.deinit(allocator);

    try stack.append(allocator, entry);
    while (stack.pop()) |id| {
        const idx: usize = @backingInt(id);
        if (visited.isSet(idx)) continue;
        visited.set(idx);
        const stmt = store.getCFStmt(id);
        try entries.append(allocator, .{ .id = id, .stmt = stmt });
        switch (stmt) {
            .init_uninitialized => |s| try stack.append(allocator, s.next),
            .assign_ref => |s| try stack.append(allocator, s.next),
            .assign_literal => |s| try stack.append(allocator, s.next),
            .assign_call => |s| try stack.append(allocator, s.next),
            .assign_call_erased => |s| try stack.append(allocator, s.next),
            .assign_packed_erased_fn => |s| try stack.append(allocator, s.next),
            .assign_low_level => |s| try stack.append(allocator, s.next),
            .assign_list => |s| try stack.append(allocator, s.next),
            .assign_struct => |s| try stack.append(allocator, s.next),
            .assign_tag => |s| try stack.append(allocator, s.next),
            .store_struct => |s| try stack.append(allocator, s.next),
            .store_tag => |s| try stack.append(allocator, s.next),
            .set_local => |s| try stack.append(allocator, s.next),
            .debug => |s| try stack.append(allocator, s.next),
            .expect => |s| try stack.append(allocator, s.next),
            .dyn => |s| try stack.append(allocator, s.next),
            .incref => |s| try stack.append(allocator, s.next),
            .decref => |s| try stack.append(allocator, s.next),
            .decref_if_initialized => |s| try stack.append(allocator, s.next),
            .free => |s| try stack.append(allocator, s.next),
            .switch_stmt => |s| {
                try stack.append(allocator, s.default_branch);
                const branches = store.getCFSwitchBranches(s.branches);
                for (0..branches.len) |bi| try stack.append(allocator, GuardedList.at(branches, bi).body);
            },
            .switch_initialized_payload => |s| {
                try stack.append(allocator, s.uninitialized_branch);
                try stack.append(allocator, s.initialized_branch);
            },
            .str_match => |s| {
                try stack.append(allocator, s.on_miss);
                try stack.append(allocator, s.on_match);
            },
            .str_match_set => |s| {
                try stack.append(allocator, s.on_miss);
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |ai| try stack.append(allocator, GuardedList.at(arms, ai).on_match);
            },
            .join => |s| {
                try stack.append(allocator, s.remainder);
                try stack.append(allocator, s.body);
            },
            .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .jump, .ret, .crash => {},
        }
    }
    return entries.toOwnedSlice(allocator);
}

const OwnedProgramSnapshot = struct {
    allocator: Allocator,
    procs: []ProcSnapshot,
    locals: []LocalEntry,
    layouts: []LayoutEntry,
    snapshot: ProgramSnapshot,

    fn deinit(self: *OwnedProgramSnapshot) void {
        for (self.procs) |p| self.allocator.free(p.stmts);
        self.allocator.free(self.procs);
        self.allocator.free(self.locals);
        self.allocator.free(self.layouts);
    }
};

fn buildProgramSnapshot(
    allocator: Allocator,
    label: []const u8,
    result: *const Program.Result,
) Allocator.Error!OwnedProgramSnapshot {
    const store = &result.store;
    const raw_procs = store.getProcSpecs();
    const procs = try allocator.alloc(ProcSnapshot, raw_procs.len);
    var initialized_procs: usize = 0;
    errdefer {
        for (procs[0..initialized_procs]) |p| allocator.free(p.stmts);
        allocator.free(procs);
    }

    for (raw_procs, 0..) |spec, idx| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(idx)));
        const stmts = if (spec.body.get()) |entry|
            try collectReachableStmts(allocator, store, entry)
        else
            try allocator.alloc(StmtEntry, 0);
        const dbg_name: ?observe.Str = if (store.procDebugName(proc_id)) |name| .{ .bytes = name } else null;
        procs[idx] = .{
            .id = proc_id,
            .debug_name = dbg_name,
            .spec = spec,
            .stmts = stmts,
        };
        initialized_procs = idx + 1;
    }

    const local_count = store.localCount();
    const locals = try allocator.alloc(LocalEntry, local_count);
    errdefer allocator.free(locals);
    for (0..local_count) |idx| {
        const lid: LIR.LocalId = @fromBackingInt(@as(u32, @intCast(idx)));
        locals[idx] = .{ .id = lid, .local = store.getLocal(lid) };
    }

    const layout_count = result.layouts.layoutCount();
    const layouts = try allocator.alloc(LayoutEntry, layout_count);
    errdefer allocator.free(layouts);
    for (0..layout_count) |idx| {
        const lid: layout_mod.Idx = @fromBackingInt(@as(u28, @intCast(idx)));
        const l = result.layouts.getLayout(lid);
        layouts[idx] = .{
            .id = lid,
            .tag = l.tag,
            .contains_refcounted = result.layouts.layoutContainsRefcounted(l),
        };
    }

    return .{
        .allocator = allocator,
        .procs = procs,
        .locals = locals,
        .layouts = layouts,
        .snapshot = .{
            .label = .{ .bytes = label },
            .procedures = procs,
            .locals = locals,
            .layouts = layouts,
            .root_procs = result.root_procs.items,
            .exported_procs = result.exported_procs.items,
            .root_metadata = result.root_metadata.items,
        },
    };
}

/// Emit a complete standalone observation frame for a `Program.Result`.
pub fn emitProgram(
    allocator: Allocator,
    point: []const u8,
    label: []const u8,
    result: *const Program.Result,
    out: *std.ArrayList(u8),
) Allocator.Error!void {
    var owned = try buildProgramSnapshot(allocator, label, result);
    defer owned.deinit();
    const ctx: LirContext = .{ .store = &result.store };
    try observe.emitFrame(allocator, point, &ctx, ProgramSnapshot, owned.snapshot, out);
}

/// Emit a `Program.Result` observation into a deduplicating `Stream`.
pub fn emitProgramToStream(
    stream: *observe.Stream,
    point: []const u8,
    meta: observe.Meta,
    label: []const u8,
    result: *const Program.Result,
) Allocator.Error!void {
    var owned = try buildProgramSnapshot(stream.allocator, label, result);
    defer owned.deinit();
    const ctx: LirContext = .{ .store = &result.store };
    try stream.emitWithMeta(point, meta, &ctx, ProgramSnapshot, owned.snapshot);
}

/// Append a `Program.Result` observation to the `ROC_OBSERVE` file sink if enabled.
pub fn emitProgramToFileSink(
    allocator: Allocator,
    point: []const u8,
    meta: observe.Meta,
    label: []const u8,
    result: *const Program.Result,
) Allocator.Error!void {
    if (!observe.fileSinkEnabledFor(point)) return;
    var owned = try buildProgramSnapshot(allocator, label, result);
    defer owned.deinit();
    const ctx: LirContext = .{ .store = &result.store };
    try observe.emitToFileSink(allocator, point, meta, &ctx, ProgramSnapshot, owned.snapshot);
}

fn collectLocalsAndLayouts(
    allocator: Allocator,
    store: *const LirStore,
    layout_store: *const layout_mod.Store,
) Allocator.Error!struct { locals: []LocalEntry, layouts: []LayoutEntry } {
    const local_count = store.localCount();
    const locals = try allocator.alloc(LocalEntry, local_count);
    errdefer allocator.free(locals);
    for (0..local_count) |idx| {
        const lid: LIR.LocalId = @fromBackingInt(@as(u32, @intCast(idx)));
        locals[idx] = .{ .id = lid, .local = store.getLocal(lid) };
    }

    const layout_count = layout_store.layoutCount();
    const layouts = try allocator.alloc(LayoutEntry, layout_count);
    errdefer allocator.free(layouts);
    for (0..layout_count) |idx| {
        const lid: layout_mod.Idx = @fromBackingInt(@as(u28, @intCast(idx)));
        const l = layout_store.getLayout(lid);
        layouts[idx] = .{
            .id = lid,
            .tag = l.tag,
            .contains_refcounted = layout_store.layoutContainsRefcounted(l),
        };
    }
    return .{ .locals = locals, .layouts = layouts };
}

/// Capture and pre-encode the reachable statements of `entry` before an
/// in-place pass rewrite so mutated out-of-line rows cannot corrupt `before`.
pub fn encodeReachableStmts(
    allocator: Allocator,
    store: *const LirStore,
    entry: LIR.CFStmtId,
    out: *std.ArrayList(u8),
) Allocator.Error!observe.PreEncoded([]const StmtEntry) {
    const stmts = try collectReachableStmts(allocator, store, entry);
    defer allocator.free(stmts);
    const ctx: LirContext = .{ .store = store };
    return observe.preEncode(allocator, &ctx, []const StmtEntry, stmts, out);
}

/// Append a `lir.pass` pre/post procedure rewrite observation to `ROC_OBSERVE` if enabled.
pub fn emitPassPairToFileSink(
    allocator: Allocator,
    meta: observe.Meta,
    pass_name: []const u8,
    proc_id: LIR.LirProcSpecId,
    debug_name: ?[]const u8,
    store: *const LirStore,
    layout_store: *const layout_mod.Store,
    before: observe.PreEncoded([]const StmtEntry),
    after: observe.PreEncoded([]const StmtEntry),
) Allocator.Error!void {
    if (!observe.fileSinkEnabledFor("lir.pass")) return;
    const tables = try collectLocalsAndLayouts(allocator, store, layout_store);
    defer allocator.free(tables.locals);
    defer allocator.free(tables.layouts);

    const spec = store.getProcSpecImmediate(proc_id);
    const dbg_name: ?observe.Str = if (debug_name orelse store.procDebugName(proc_id)) |name| .{ .bytes = name } else null;
    const event: PassPairEvent = .{
        .pass_name = .{ .bytes = pass_name },
        .proc_id = proc_id,
        .debug_name = dbg_name,
        .args = spec.args,
        .ret_layout = spec.ret_layout,
        .before = before,
        .after = after,
        .locals = tables.locals,
        .layouts = tables.layouts,
    };
    const ctx: LirContext = .{ .store = store };
    try observe.emitToFileSink(allocator, "lir.pass", meta, &ctx, PassPairEvent, event);
}

/// Append a `range.round` before/after rewrite observation to `ROC_OBSERVE` if enabled.
pub fn emitRangeRoundToFileSink(
    allocator: Allocator,
    meta: observe.Meta,
    proc_id: LIR.LirProcSpecId,
    round: u32,
    rewrites: u32,
    store: *const LirStore,
    layout_store: *const layout_mod.Store,
    before: observe.PreEncoded([]const StmtEntry),
    after: observe.PreEncoded([]const StmtEntry),
) Allocator.Error!void {
    if (!observe.fileSinkEnabledFor("range.round")) return;
    const tables = try collectLocalsAndLayouts(allocator, store, layout_store);
    defer allocator.free(tables.locals);
    defer allocator.free(tables.layouts);

    const spec = store.getProcSpecImmediate(proc_id);
    const dbg_name: ?observe.Str = if (store.procDebugName(proc_id)) |name| .{ .bytes = name } else null;
    const event: RangeRoundEvent = .{
        .proc_id = proc_id,
        .debug_name = dbg_name,
        .args = spec.args,
        .ret_layout = spec.ret_layout,
        .round = round,
        .rewrites = rewrites,
        .before = before,
        .after = after,
        .locals = tables.locals,
        .layouts = tables.layouts,
    };
    const ctx: LirContext = .{ .store = store };
    try observe.emitToFileSink(allocator, "range.round", meta, &ctx, RangeRoundEvent, event);
}

test "observe.emitProgram reflects real LIR CFStmt, StmtRowId extras, spans, and ProcSpec with zero variant switches" {
    const allocator = std.testing.allocator;
    var prog = try Program.Result.init(allocator, .u64);
    defer prog.deinit();

    const u64_layout = layout_mod.Idx.u64;
    const str_layout = layout_mod.Idx.str;
    const p0 = try prog.store.addLocal(.{ .layout_idx = u64_layout });
    const s_local = try prog.store.addLocal(.{ .layout_idx = str_layout });
    const ret_local = try prog.store.addLocal(.{ .layout_idx = u64_layout });

    const str_lit: LIR.StrLiteral = .{
        .backing = try prog.store.insertString("roc-observe!"),
        .offset = 0,
        .len = "roc-observe!".len,
    };
    const ret_stmt = try prog.store.addCFStmt(.{ .ret = .{ .value = ret_local } }, LIR.StmtOrigin.test_fixture);
    const call_extra = try prog.store.addStmtRow(LIR.CallExtra, .{ .is_cold = true, .frame_call = .ordinary, .drive = .none });
    const call_args = try prog.store.addLocalSpan(&.{ p0, s_local });
    const call_stmt = try prog.store.addCFStmt(.{
        .assign_call = .{
            .target = ret_local,
            .proc = @fromBackingInt(@as(u32, 0)),
            .args = call_args,
            .extra = call_extra,
            .tail_call = LIR.TailCallLink.site(null),
            .next = ret_stmt,
        },
    }, LIR.StmtOrigin.test_fixture);
    const lit_stmt = try prog.store.addCFStmt(.{
        .assign_literal = .{
            .target = s_local,
            .value = .{ .str_literal = str_lit },
            .next = call_stmt,
        },
    }, LIR.StmtOrigin.test_fixture);

    const proc_args = try prog.store.addLocalSpan(&.{p0});
    const proc_id = try prog.store.addProcSpec(.{
        .name = .{ .id = 42 },
        .identity = .{ .bytes = @splat(0xab) },
        .args = proc_args,
        .body = .some(lit_stmt),
        .ret_layout = u64_layout,
        .rc_borrowed_params = 1,
    }, base.SourceLoc.none);
    try prog.root_procs.append(allocator, proc_id);

    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(allocator);
    try emitProgram(allocator, "lir.final", "final", &prog, &out);

    const text = out.items;
    // Schema covers CFStmt, CallExtra, DynOp, RcEffect automatically via reflection.
    try std.testing.expect(std.mem.find(u8, text, "(point \"lir.final\")") != null);
    try std.testing.expect(std.mem.find(u8, text, "CFStmt") != null);
    try std.testing.expect(std.mem.find(u8, text, "CallExtra") != null);
    try std.testing.expect(std.mem.find(u8, text, "DynOp") != null);
    // Out-of-line CallExtra, LocalSpan, StrLiteral, and TailCallLink are resolved inline in data.
    try std.testing.expect(std.mem.find(u8, text, "\"roc-observe!\"") != null);
    try std.testing.expect(std.mem.find(u8, text, "(is_cold true)") != null);
    try std.testing.expect(std.mem.find(u8, text, "(tail_call (last))") != null);
}

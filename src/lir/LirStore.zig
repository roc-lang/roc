//! Flat storage for statement-only, local-centric LIR.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const layout = @import("layout");

const lir_defs = @import("LIR.zig");
const TailCallBuilder = @import("tail_call_builder.zig");
const CheckedArithmetic = @import("checked_arithmetic.zig");

const Allocator = std.mem.Allocator;
pub const GuardedList = collections.GuardedList;

const CFStmt = lir_defs.CFStmt;
const CFStmtId = lir_defs.CFStmtId;
const CFSwitchBranch = lir_defs.CFSwitchBranch;
const CFSwitchBranchSpan = lir_defs.CFSwitchBranchSpan;
const JoinPoint = lir_defs.JoinPoint;
const JoinPointSpan = lir_defs.JoinPointSpan;
const InlineScope = lir_defs.InlineScope;
const InlineScopeId = lir_defs.InlineScopeId;
const OptionalU32 = collections.OptionalU32;
const OriginKind = lir_defs.OriginKind;
const StoredOriginKind = lir_defs.StoredOriginKind;
const StmtOrigin = lir_defs.StmtOrigin;
const LirProcSpec = lir_defs.LirProcSpec;
const LirProcSpecId = lir_defs.LirProcSpecId;
const BodyChunk = lir_defs.BodyChunk;
const Local = lir_defs.Local;
const LocalId = lir_defs.LocalId;
const LocalSpan = lir_defs.LocalSpan;
const StrMatchArm = lir_defs.StrMatchArm;
const StrMatchArmSpan = lir_defs.StrMatchArmSpan;
const StrMatchStep = lir_defs.StrMatchStep;
const StrMatchStepSpan = lir_defs.StrMatchStepSpan;
const Symbol = lir_defs.Symbol;
const U64Span = lir_defs.U64Span;
const U32Span = lir_defs.U32Span;
const ErasedCallArgsPlan = lir_defs.ErasedCallArgsPlan;
const ErasedCallArgsPlanId = lir_defs.ErasedCallArgsPlanId;

const Self = @This();

/// Every out-of-line statement row type (see `LIR.StmtRowId`). Each has its
/// own column in `stmt_rows`, at its position in this list.
pub const stmt_row_types = .{
    lir_defs.LowLevel.RcEffect,
    lir_defs.CallExtra,
    lir_defs.RefExtra,
    lir_defs.LowLevelExtra,
    lir_defs.StrMatchData,
    lir_defs.LiteralExtra,
    lir_defs.JoinExtra,
    lir_defs.I128Literal,
    lir_defs.ErasedCallData,
    lir_defs.PackedErasedFnData,
    lir_defs.DecrefIfInitializedData,
    lir_defs.CrashExtra,
    lir_defs.DynOp,
    lir_defs.ProductShape,
};

/// Number of out-of-line statement row columns.
pub const stmt_row_column_count = stmt_row_types.len;

/// One list per out-of-line statement row type, in `stmt_row_types` order.
pub const StmtRowColumns = blk: {
    var types: [stmt_row_column_count]type = undefined;
    for (stmt_row_types, 0..) |T, index| types[index] = GuardedList.List(T, "LirStore.stmt_rows");
    break :blk @Tuple(&types);
};

/// The column holding rows of type `T`.
pub fn stmtRowColumn(comptime T: type) usize {
    inline for (stmt_row_types, 0..) |Row, index| {
        if (Row == T) return index;
    }
    @compileError("not an out-of-line statement row type: " ++ @typeName(T));
}

/// Whether `T` is a `LIR.StmtRowId`.
pub fn isStmtRowId(comptime T: type) bool {
    if (@typeInfo(T) != .@"enum" or !@hasDecl(T, "Row")) return false;
    return T == lir_defs.StmtRowId(T.Row);
}

/// Whether a value of type `T` can hold an identity that a procedure rewrite
/// prepares for mutation. Rows are immutable and never prepared, so no row
/// may hold one.
fn holdsRewriteIdentity(comptime T: type) bool {
    @setEvalBranchQuota(100_000);
    if (T == CFStmtId or T == lir_defs.TailCallLink or T == CFSwitchBranchSpan or T == StrMatchArmSpan or T == JoinPointSpan) return true;
    if (isStmtRowId(T)) return true;
    return anyFieldType(T, holdsRewriteIdentity);
}

/// Whether some optional payload, struct field, or union field type of `T`
/// satisfies `holds`.
fn anyFieldType(comptime T: type, comptime holds: fn (comptime type) bool) bool {
    if (collections.CompactOptionalPayload(T)) |Payload| return holds(Payload);
    const info = @typeInfo(T);
    if (info == .optional) return holds(info.optional.child);
    const field_types: []const type = if (info == .@"struct")
        info.@"struct".field_types
    else if (info == .@"union")
        info.@"union".field_types
    else
        return false;
    for (field_types) |field_type| {
        if (holds(field_type)) return true;
    }
    return false;
}

comptime {
    @setEvalBranchQuota(100_000);
    for (stmt_row_types) |T| {
        if (holdsRewriteIdentity(T)) @compileError("an out-of-line statement row holds a rewritable identity: " ++ @typeName(T));
    }
}

/// The columns a procedure rewrite can write, each of which a body chunk
/// holds a range of (`LIR.BodyChunk`).
pub const rewrite_columns = .{ "cf_stmts", "cf_switch_branches", "str_match_arms", "join_points" };

/// The number of rows of column `field` across `chunks`.
fn chunkRowCount(chunks: []const BodyChunk, comptime field: []const u8) u32 {
    var count: u32 = 0;
    for (chunks) |chunk| count += @field(chunk, field).len;
    return count;
}

/// The position of row `id` of column `field` among the rows of `chunks`,
/// taken in chunk order, if a chunk holds it. A procedure rewrite keeps its
/// private copy of each column's rows at these positions.
inline fn chunkPosition(chunks: []const BodyChunk, comptime field: []const u8, id: u32) ?u32 {
    var first: u32 = 0;
    for (chunks) |chunk| {
        const range = @field(chunk, field);
        if (range.offsetOf(id)) |offset| return first + offset;
        first += range.len;
    }
    return null;
}

/// `chunkPosition` of the first row of a span of `len` rows. A span is
/// appended in one piece, so the chunk holding its first row holds all of it.
inline fn chunkSpanPosition(chunks: []const BodyChunk, comptime field: []const u8, start: u32, len: u32) ?u32 {
    var first: u32 = 0;
    for (chunks) |chunk| {
        const range = @field(chunk, field);
        if (range.offsetOf(start)) |offset| {
            if (builtin.mode == .debug and len > range.len - offset)
                base.invariant("LirStore invariant violated: a span of {s} crosses the end of a body chunk", .{field});
            return first + offset;
        }
        first += range.len;
    }
    return null;
}

/// Walks the positions of a column's rows in `chunks` in increasing order,
/// naming the store row each one copies.
fn ChunkRows(comptime field: []const u8) type {
    return struct {
        chunks: []const BodyChunk,
        chunk: usize = 0,
        first: u32 = 0,

        /// The store row at `position`, which is at least every position
        /// asked before.
        fn rowAt(self: *@This(), position: u32) u32 {
            while (position - self.first >= @field(self.chunks[self.chunk], field).len) {
                self.first += @field(self.chunks[self.chunk], field).len;
                self.chunk += 1;
            }
            return @field(self.chunks[self.chunk], field).start + (position - self.first);
        }
    };
}

/// Private copies of one column's rows for a procedure rewrite, at their
/// `chunkPosition`s in the chunks' ranges of column `key_field`.
fn RewriteRows(comptime T: type, comptime field: []const u8, comptime key_field: []const u8) type {
    return struct {
        rows: GuardedList.List(T, "LirStore." ++ field) = .empty,
        dirty: std.bit_set.DynamicBitSetUnmanaged = .{},
        materialized: bool = false,

        const Rows = @This();

        fn deinit(self: *Rows, allocator: Allocator) void {
            self.rows.deinit(allocator);
            self.dirty.deinit(allocator);
        }

        /// Rows are copied from the coordinator only when first borrowed
        /// mutably (see `mark`), so a pass that leaves a procedure untouched
        /// never copies its body. Until then a row reads through to the
        /// frozen coordinator.
        fn finish(self: *Rows, allocator: Allocator, chunks: []const BodyChunk) Allocator.Error!void {
            const count = chunkRowCount(chunks, key_field);
            try self.rows.appendNTimes(allocator, undefined, count);
            try self.dirty.resize(allocator, count, false);
        }

        /// Whether this column's rows hold private copies. Spans may overlap
        /// and a read may cover more rows than an earlier write, so the first
        /// mutable borrow copies the whole column: every read of the column
        /// then sees one owner, and a reader tests this before looking up a
        /// row's position.
        fn owned(self: *const Rows) bool {
            return self.materialized;
        }

        /// Materialize the column from the coordinator on its first mutable
        /// borrow, then record the `len` rows at `position` as written.
        fn mark(self: *Rows, chunks: []const BodyChunk, source: *const Self, position: u32, len: u32) void {
            if (!self.materialized) {
                const coordinator_rows = @field(source, field).unsafeRawItemsForView();
                const private = self.rows.unsafeRawItemsMutForStore();
                var at: usize = 0;
                for (chunks) |chunk| {
                    const range = @field(chunk, key_field);
                    @memcpy(private[at..][0..range.len], coordinator_rows[range.start..][0..range.len]);
                    at += range.len;
                }
                self.materialized = true;
            }
            self.dirty.setRangeValue(.{ .start = position, .end = position + len }, true);
        }

        fn commit(self: *const Rows, chunks: []const BodyChunk, destination: *Self, prefix: BodyPrefix, relocation: BodyRelocation) void {
            var rows: ChunkRows(key_field) = .{ .chunks = chunks };
            var dirty = self.dirty.iterator(.{});
            while (dirty.next()) |position| {
                @field(destination, field).getPtrImmediate(rows.rowAt(@intCast(position))).* =
                    relocateBodyValue(T, self.rows.get(position), prefix, relocation);
            }
        }

        fn changed(self: *const Rows, chunks: []const BodyChunk, source: *const Self) bool {
            var rows: ChunkRows(key_field) = .{ .chunks = chunks };
            var dirty = self.dirty.iterator(.{});
            while (dirty.next()) |position| {
                if (!std.meta.eql(self.rows.get(position), @field(source, field).get(rows.rowAt(@intCast(position)))))
                    return true;
            }
            return false;
        }
    };
}

/// Statement provenance columns, parallel to `cf_stmts`. A procedure rewrite
/// keeps their rows for exactly the statements it prepares, at the
/// statements' positions, so replacing a prefix statement records the
/// replacement's stated origin privately and publishes it with the statement
/// on commit.
const origin_columns = .{ "cf_stmt_sources", "cf_stmt_inline_scopes", "cf_stmt_origin_kinds" };

/// Exists only for opt-in procedure rewrites; ordinary lowering shards do not
/// allocate overlays. A rewrite prepares exactly the rows of the procedure's
/// body chunks, so preparing it reads no statement; all copies are sized
/// before infallible mutable borrows.
const ProcRewrite = struct {
    proc_id: LirProcSpecId,
    proc: LirProcSpec,
    /// The procedure's body chunks, copied from the frozen coordinator.
    chunks: []BodyChunk = &.{},
    cf_stmts: RewriteRows(CFStmt, "cf_stmts", "cf_stmts") = .{},
    /// Statement provenance rows, at the statements' positions.
    cf_stmt_sources: RewriteRows(StmtSourceId, "cf_stmt_sources", "cf_stmts") = .{},
    cf_stmt_inline_scopes: RewriteRows(InlineScopeId, "cf_stmt_inline_scopes", "cf_stmts") = .{},
    cf_stmt_origin_kinds: RewriteRows(StoredOriginKind, "cf_stmt_origin_kinds", "cf_stmts") = .{},
    cf_switch_branches: RewriteRows(CFSwitchBranch, "cf_switch_branches", "cf_switch_branches") = .{},
    str_match_arms: RewriteRows(StrMatchArm, "str_match_arms", "str_match_arms") = .{},
    join_points: RewriteRows(JoinPoint, "join_points", "join_points") = .{},

    fn deinit(self: *ProcRewrite, allocator: Allocator) void {
        inline for (rewrite_columns) |field| @field(self, field).deinit(allocator);
        inline for (origin_columns) |field| @field(self, field).deinit(allocator);
        allocator.free(self.chunks);
    }

    /// The position of statement `index` among the prepared statements, if
    /// prepared. Every chunk lies in the frozen coordinator's statements,
    /// whose ids are below `stmt_prefix` (the worker's
    /// `body_prefix.cf_stmts`), so a statement the worker appended is never
    /// prepared.
    inline fn preparedStmt(self: *const ProcRewrite, stmt_prefix: u32, index: u32) ?u32 {
        if (index >= stmt_prefix) return null;
        return chunkPosition(self.chunks, "cf_stmts", index);
    }

    /// The position of the span of `len` rows of `field` at `start`, if
    /// prepared.
    inline fn preparedSpan(self: *const ProcRewrite, comptime field: []const u8, start: u32, len: u32) ?u32 {
        return chunkSpanPosition(self.chunks, field, start, len);
    }
};

/// Checks a procedure's body chunks against what its body reaches: every
/// statement, switch branch, string-match arm, and join point the body and
/// its metadata name, through successors and producer tail-call links, lies
/// in a chunk, and every span lies in one chunk. Debug builds run it each
/// time a procedure rewrite prepares a procedure.
const ChunkCheck = struct {
    store: *const Self,
    proc_id: LirProcSpecId,
    chunks: []const BodyChunk,
    allocator: Allocator,
    seen: collections.DenseMap(CFStmtId, void),
    pending: std.ArrayList(CFStmtId) = .empty,

    fn run(store: *const Self, allocator: Allocator, proc_id: LirProcSpecId, proc: LirProcSpec, chunks: []const BodyChunk) Allocator.Error!void {
        for (chunks) |chunk| {
            inline for (rewrite_columns) |field| {
                const range = @field(chunk, field);
                if (@as(u64, range.start) + range.len > @field(store, field).len())
                    base.invariant("LirStore invariant violated: procedure {d} has a body chunk past the end of {s}", .{ @backingInt(proc_id), field });
            }
        }
        var check: ChunkCheck = .{ .store = store, .proc_id = proc_id, .chunks = chunks, .allocator = allocator, .seen = .init(allocator) };
        defer check.seen.deinit();
        defer check.pending.deinit(allocator);
        try check.visit(LirProcSpec, proc);
        while (check.pending.pop()) |id| try check.visit(CFStmt, store.getCFStmtImmediate(id).*);
    }

    fn visit(self: *ChunkCheck, comptime T: type, value: T) Allocator.Error!void {
        if (T == CFStmtId) {
            const id = @backingInt(value);
            if (chunkPosition(self.chunks, "cf_stmts", id) == null)
                base.invariant("LirStore invariant violated: procedure {d} reaches statement {d} outside its body chunks", .{ @backingInt(self.proc_id), id });
            if (!(try self.seen.getOrPut(value)).found_existing) try self.pending.append(self.allocator, value);
            return;
        }
        if (T == lir_defs.TailCallLink) {
            if (value.isSite()) {
                if (value.next()) |next| try self.visit(CFStmtId, next);
            }
            return;
        }
        inline for (.{
            .{ CFSwitchBranchSpan, "cf_switch_branches", CFSwitchBranch },
            .{ StrMatchArmSpan, "str_match_arms", StrMatchArm },
            .{ JoinPointSpan, "join_points", JoinPoint },
        }) |column| {
            if (T == column[0]) {
                if (value.len == 0) return;
                if (chunkSpanPosition(self.chunks, column[1], value.start, value.len) == null)
                    base.invariant("LirStore invariant violated: procedure {d} reaches a span of {s} at {d} outside its body chunks", .{ @backingInt(self.proc_id), column[1], value.start });
                for (value.start..value.start + value.len) |index| {
                    try self.visit(column[2], @field(self.store, column[1]).get(index));
                }
                return;
            }
        }
        const info = @typeInfo(T);
        if (comptime collections.CompactOptionalPayload(T)) |Payload| {
            if (value.get()) |payload| try self.visit(Payload, payload);
        } else if (comptime std.meta.activeTag(info) == .optional) {
            if (value) |payload| try self.visit(info.optional.child, payload);
        } else if (comptime std.meta.activeTag(info) == .@"struct") {
            inline for (info.@"struct".field_names, info.@"struct".field_types) |field_name, field_type| {
                try self.visit(field_type, @field(value, field_name));
            }
        } else if (comptime std.meta.activeTag(info) == .@"union") {
            const Tag = info.@"union".tag_type orelse return;
            inline for (info.@"union".field_names, info.@"union".field_types) |field_name, field_type| {
                if (std.meta.activeTag(value) == @field(Tag, field_name)) {
                    try self.visit(field_type, @field(value, field_name));
                    return;
                }
            }
            unreachable; // Every valid union tag has a field above.
        }
    }
};

/// The coordinator must remain frozen until every worker in this phase has
/// finished. Only the procedure's body chunks and its metadata are owned.
pub fn cloneForProcRewrite(self: *const Self, allocator: Allocator, proc_id: LirProcSpecId) Allocator.Error!Self {
    std.debug.assert(self.body_coordinator == null);
    var result = try self.cloneForBodyShard(allocator);
    errdefer result.deinit();
    const proc = self.getProcSpec(proc_id);
    const chunks = self.procBodyChunks(proc_id);
    if (builtin.mode == .debug) try ChunkCheck.run(self, allocator, proc_id, proc, chunks);
    // Copied before the rewrite exists, so a failed copy leaves `result`
    // without one.
    const owned_chunks = try allocator.dupe(BodyChunk, chunks);
    result.proc_rewrite = .{
        .proc_id = proc_id,
        .proc = proc,
        .chunks = owned_chunks,
    };
    const rewrite = &result.proc_rewrite.?;
    inline for (rewrite_columns) |field| try @field(rewrite, field).finish(allocator, rewrite.chunks);
    inline for (origin_columns) |field| try @field(rewrite, field).finish(allocator, rewrite.chunks);
    return result;
}

/// The body chunks of the procedure this worker rewrites: the coordinator
/// rows it may write. The coordinator can validate disjoint ownership before
/// publishing a phase.
pub fn procRewriteChunks(self: *const Self) []const BodyChunk {
    return self.proc_rewrite.?.chunks;
}

/// Number of coordinator statements this worker's procedure rewrite
/// prepared.
pub fn procRewriteStatementCount(self: *const Self) u32 {
    return chunkRowCount(self.proc_rewrite.?.chunks, "cf_stmts");
}

/// Call while the phase's coordinator prefix is still frozen. Mutable access
/// alone is not a change: only differing rows, metadata, or appended data count.
pub fn procRewriteChanged(self: *const Self) bool {
    const rewrite = &self.proc_rewrite.?;
    const source = self.body_coordinator.?;
    inline for (rewrite_columns) |field| {
        if (@field(rewrite, field).changed(rewrite.chunks, source)) return true;
    }
    inline for (origin_columns) |field| {
        if (@field(rewrite, field).changed(rewrite.chunks, source)) return true;
    }
    if (!std.meta.eql(rewrite.proc, source.getProcSpec(rewrite.proc_id))) return true;
    inline for (.{
        "cf_stmts",    "cf_switch_branches",    "str_match_steps", "str_match_arms",
        "join_points", "locals",                "local_ids",       "u64s",
        "u32s",        "erased_call_arg_plans", "inline_scopes",   "stmt_sources",
    }) |field| {
        if (@field(self, field).len() != 0) return true;
    }
    inline for (0..stmt_row_column_count) |column| {
        if (self.stmt_rows[column].len() != 0) return true;
    }
    return self.ownStringByteCount() != 0;
}

/// Publish in deterministic procedure order, after all phase tasks complete.
/// Capacity for the procedure's new chunk and appendBodyShard's rows is
/// reserved before mutation; the remaining prefix patches cannot fail.
/// Relocates only phase-generated joins, consistently across suffixes, prefix
/// patches, and procedure metadata; the coordinator supplies the allocator
/// range. The appended suffix becomes the procedure's next body chunk.
pub fn commitProcRewriteWithJoinRelocation(self: *Self, worker: *const Self, relocation: ?JoinPointRelocation) AppendBodyError!void {
    std.debug.assert(worker.body_coordinator == self);
    const rewrite = if (worker.proc_rewrite) |*prepared| prepared else base.invariant("{s}", .{"LirStore invariant violated: expected procedure rewrite shard"});
    const shard = try worker.captureBodyShard(worker.body_prefix);
    try self.body_chunks.ensureUnusedCapacity(self.allocator, rewrite.proc.body_chunks.len + 1);
    const appended = try self.appendBodyShardWithJoinRelocation(shard, null, .empty(), relocation);
    inline for (rewrite_columns) |field|
        @field(rewrite, field).commit(rewrite.chunks, self, worker.body_prefix, appended.relocation);
    inline for (origin_columns) |field|
        @field(rewrite, field).commit(rewrite.chunks, self, worker.body_prefix, appended.relocation);
    const spec = self.getProcSpecPtr(rewrite.proc_id);
    if (builtin.mode == .debug and !std.meta.eql(spec.body_chunks, rewrite.proc.body_chunks))
        base.invariant("{s}", .{"LirStore invariant violated: a procedure rewrite changed its body chunks"});
    spec.* = relocateBodyValue(LirProcSpec, rewrite.proc, worker.body_prefix, appended.relocation);
    spec.shapes = spec.shapes.merged(worker.shapes);
    self.appendBodyChunkAssumeCapacity(spec, appended.chunk);
}

/// Where a body appended directly to a coordinator store starts: the lengths
/// of the columns a body chunk holds a range of (`recordBodyChunk`).
pub const BodyMark = struct {
    cf_stmts: u32,
    cf_switch_branches: u32,
    str_match_arms: u32,
    join_points: u32,
};

/// The mark a producer takes before it appends a body to this coordinator
/// store.
pub fn bodyMark(self: *const Self) BodyMark {
    std.debug.assert(self.body_coordinator == null);
    var mark: BodyMark = undefined;
    inline for (rewrite_columns) |field| @field(mark, field) = @intCast(@field(self, field).len());
    return mark;
}

/// Record every row appended to the rewritable columns since `mark` as the
/// next chunk of `proc`'s body. The producer that took the mark appended
/// exactly those rows, and only for this body.
pub fn recordBodyChunk(self: *Self, proc: LirProcSpecId, mark: BodyMark) Allocator.Error!void {
    var chunk: BodyChunk = .{};
    inline for (rewrite_columns) |field| {
        const start = @field(mark, field);
        @field(chunk, field) = .{ .start = start, .len = @as(u32, @intCast(@field(self, field).len())) - start };
    }
    try self.addBodyChunk(proc, chunk);
}

/// Append `chunk` to `proc`'s body chunks.
pub fn addBodyChunk(self: *Self, proc: LirProcSpecId, chunk: BodyChunk) Allocator.Error!void {
    std.debug.assert(self.body_coordinator == null);
    const spec = self.getProcSpecPtr(proc);
    try self.body_chunks.ensureUnusedCapacity(self.allocator, spec.body_chunks.len + 1);
    self.appendBodyChunkAssumeCapacity(spec, chunk);
}

/// Append `chunk` to the chunks of `spec`, a procedure of this store, with
/// capacity for all of its chunks and one more reserved. A procedure whose
/// chunks end the list grows in place; otherwise its chunks move to the end,
/// and the rows they leave behind are dead until the chunks are released.
fn appendBodyChunkAssumeCapacity(self: *Self, spec: *LirProcSpec, chunk: BodyChunk) void {
    if (chunk.isEmpty()) return;
    const end: u32 = @intCast(self.body_chunks.len());
    const old = spec.body_chunks;
    if (old.len == 0 or old.start + old.len != end) {
        for (old.start..old.start + old.len) |index| self.body_chunks.appendAssumeCapacity(self.body_chunks.get(index));
        spec.body_chunks.start = end;
    }
    self.body_chunks.appendAssumeCapacity(chunk);
    spec.body_chunks.len = old.len + 1;
}

/// The chunks `proc`'s body occupies (`LIR.BodyChunk`), in the order they
/// were appended. A procedure's chunks are recorded from lowering until
/// `releaseBodyChunks`; procedure-local rewrites rely on them.
pub fn procBodyChunks(self: *const Self, proc: LirProcSpecId) []const BodyChunk {
    if (self.body_coordinator) |coordinator| return coordinator.procBodyChunks(proc);
    const span = self.getProcSpecImmediate(proc).body_chunks;
    return self.body_chunks.unsafeRawItemsForView()[span.start..][0..span.len];
}

/// Forget every procedure's body chunks once no procedure-local rewrite will
/// run again. Later stages append and replace rows without recording chunks.
pub fn releaseBodyChunks(self: *Self) void {
    std.debug.assert(self.body_coordinator == null);
    for (self.proc_specs.unsafeRawItemsMutForStore()) |*spec| spec.body_chunks = .empty();
    self.body_chunks.clearAndFree(self.allocator);
}

/// Lengths of the coordinator-owned prefix visible to a body worker.
/// Capturing these lengths before lowering makes the subsequently-added suffix
/// an independently appendable body shard.
pub const BodyPrefix = struct {
    cf_stmts: u32,
    cf_switch_branches: u32,
    str_match_steps: u32,
    str_match_arms: u32,
    join_points: u32,
    locals: u32,
    local_ids: u32,
    u64s: u32,
    u32s: u32,
    erased_call_arg_plans: u32,
    stmt_rows: [stmt_row_column_count]u32,
    inline_scopes: u32,
    stmt_sources: u32,
    string_bytes: u32,
    proc_specs: u32,
    proc_locs: u32,
    proc_debug_names: u32,
    source_file_bytes: u32,
    source_file_ends: u32,
    source_file_qualified_bytes: u32,
    source_file_qualified_ends: u32,
    source_file_identities: u32,
};

/// A body-owned suffix of a private store. The store must outlive this view and
/// must not be mutated between capture and append.
pub const BodyShard = struct {
    store: *const Self,
    prefix: BodyPrefix,
};

/// Explicit phase allocator boundary: identities below it belong to the frozen
/// prefix and must retain their meaning even in newly appended rows.
pub const JoinPointRelocation = struct {
    first_fresh: u32,
    offset: u32,
};

/// Base indices used to translate references from a private shard to the
/// coordinator store.
pub const BodyRelocation = struct {
    cf_stmts: u32,
    cf_switch_branches: u32,
    str_match_steps: u32,
    str_match_arms: u32,
    join_points: u32,
    locals: u32,
    local_ids: u32,
    u64s: u32,
    u32s: u32,
    erased_call_arg_plans: u32,
    stmt_rows: [stmt_row_column_count]u32,
    inline_scopes: u32,
    stmt_sources: u32,
    string_bytes: u32,
    join_point_id_base: u32,
    relocate_join_point_ids: bool,
    join_point_id_first_fresh: u32 = 0,

    pub fn local(self: BodyRelocation, prefix: BodyPrefix, id: LocalId) LocalId {
        return relocateBodyValue(LocalId, id, prefix, self);
    }

    pub fn stmt(self: BodyRelocation, prefix: BodyPrefix, id: CFStmtId) CFStmtId {
        return relocateBodyValue(CFStmtId, id, prefix, self);
    }

    pub fn joinPointSpan(self: BodyRelocation, prefix: BodyPrefix, span: JoinPointSpan) JoinPointSpan {
        return relocateBodyValue(JoinPointSpan, span, prefix, self);
    }

    /// Procedure metadata must use the same identity domain as its body.
    pub fn tailCalls(self: BodyRelocation, prefix: BodyPrefix, sites: lir_defs.TailCalls) lir_defs.TailCalls {
        return relocateBodyValue(lir_defs.TailCalls, sites, prefix, self);
    }
};

/// Coordinator identities assigned while appending one body shard.
pub const AppendedBody = struct {
    relocation: BodyRelocation,
    root: ?CFStmtId,
    frame_locals: LocalSpan,
    /// The rows the shard's suffix now occupies in the columns a body chunk
    /// holds a range of: the chunk the body it holds occupies.
    chunk: BodyChunk,
};

/// Failures while validating or appending a private body suffix.
pub const AppendBodyError = Allocator.Error || error{
    /// A shard attempted to publish coordinator-owned procedure or source-file
    /// metadata.
    UnsupportedShardMetadata,
    InvalidBodyPrefix,
};

fn ownStringEntryCount(self: *const Self) u32 {
    var iterator = self.strings.iterator();
    var count: u32 = 0;
    while (iterator.next() != null) count += 1;
    return count;
}

/// Number of string entries physically owned by this store, excluding a
/// coordinator prefix borrowed by a body worker.
pub fn bodyOwnedStringCount(self: *const Self) u32 {
    return self.ownStringEntryCount();
}

fn ownStringByteCount(self: *const Self) u32 {
    return self.strings.byteCount();
}

fn stringByteCount(self: *const Self) u32 {
    if (self.body_coordinator != null) {
        return self.body_prefix.string_bytes + self.ownStringByteCount();
    }
    return self.ownStringByteCount();
}

fn stringEntryCountFrom(self: *const Self, encoded_start: u32) ?usize {
    if (!self.strings.isEntryBoundary(encoded_start)) return null;
    var count: usize = 0;
    var iterator = self.strings.iterator();
    while (iterator.next()) |entry| {
        if (entry.encoded_start >= encoded_start) count += 1;
    }
    return count;
}

/// Captures the frozen prefix before a worker starts lowering a body.
pub fn captureBodyPrefix(self: *const Self) BodyPrefix {
    if (self.body_coordinator != null) return self.body_prefix;
    return .{
        .cf_stmts = @intCast(self.cf_stmts.len()),
        .cf_switch_branches = @intCast(self.cf_switch_branches.len()),
        .str_match_steps = @intCast(self.str_match_steps.len()),
        .str_match_arms = @intCast(self.str_match_arms.len()),
        .join_points = @intCast(self.join_points.len()),
        .locals = @intCast(self.locals.len()),
        .local_ids = @intCast(self.local_ids.len()),
        .u64s = @intCast(self.u64s.len()),
        .u32s = @intCast(self.u32s.len()),
        .erased_call_arg_plans = @intCast(self.erased_call_arg_plans.len()),
        .stmt_rows = self.stmtRowLengths(),
        .inline_scopes = @intCast(self.inline_scopes.len()),
        .stmt_sources = @intCast(self.stmt_sources.len()),
        .string_bytes = self.stringByteCount(),
        .proc_specs = @intCast(self.proc_specs.len()),
        .proc_locs = @intCast(self.proc_locs.len()),
        .proc_debug_names = @intCast(self.proc_debug_names.len()),
        .source_file_bytes = @intCast(self.source_file_bytes.len()),
        .source_file_ends = @intCast(self.source_file_ends.len()),
        .source_file_qualified_bytes = @intCast(self.source_file_qualified_bytes.len()),
        .source_file_qualified_ends = @intCast(self.source_file_qualified_ends.len()),
        .source_file_identities = @intCast(self.source_file_identities.len()),
    };
}

/// Creates an isolated body worker store which reads its frozen prefix from the
/// coordinator. Worker-owned lists therefore contain only body suffix data.
pub fn cloneForBodyShard(self: *const Self, allocator: Allocator) Allocator.Error!Self {
    var result = Self.init(allocator);
    result.body_coordinator = self;
    result.runtime_contract = self.runtime_contract;
    result.body_prefix = self.captureBodyPrefix();
    result.next_synthetic_symbol = self.next_synthetic_symbol;
    result.body_symbol_base = self.next_synthetic_symbol;
    return result;
}

/// Captures the suffix added since `prefix`.
pub fn captureBodyShard(self: *const Self, prefix: BodyPrefix) AppendBodyError!BodyShard {
    if (self.body_coordinator != null) {
        if (!std.meta.eql(prefix, self.body_prefix)) return error.InvalidBodyPrefix;
        if (self.next_synthetic_symbol != self.body_symbol_base or
            self.proc_specs.len() != 0 or
            self.body_chunks.len() != 0 or
            self.proc_locs.len() != 0 or
            self.proc_debug_names.len() != 0 or
            self.source_file_bytes.len() != 0 or
            self.source_file_ends.len() != 0 or
            self.source_file_qualified_bytes.len() != 0 or
            self.source_file_qualified_ends.len() != 0 or
            self.source_file_identities.len() != 0)
        {
            return error.UnsupportedShardMetadata;
        }
        return .{ .store = self, .prefix = prefix };
    }
    if (prefix.cf_stmts > self.cf_stmts.len() or
        prefix.cf_switch_branches > self.cf_switch_branches.len() or
        prefix.str_match_steps > self.str_match_steps.len() or
        prefix.str_match_arms > self.str_match_arms.len() or
        prefix.join_points > self.join_points.len() or
        prefix.locals > self.locals.len() or
        prefix.local_ids > self.local_ids.len() or
        prefix.u64s > self.u64s.len() or
        prefix.u32s > self.u32s.len() or
        prefix.erased_call_arg_plans > self.erased_call_arg_plans.len() or
        !self.stmtRowPrefixFits(prefix) or
        prefix.inline_scopes > self.inline_scopes.len() or
        prefix.stmt_sources > self.stmt_sources.len() or
        prefix.string_bytes > self.stringByteCount() or
        prefix.proc_specs > self.proc_specs.len() or
        prefix.proc_locs > self.proc_locs.len() or
        prefix.proc_debug_names > self.proc_debug_names.len() or
        prefix.source_file_bytes > self.source_file_bytes.len() or
        prefix.source_file_ends > self.source_file_ends.len() or
        prefix.source_file_qualified_bytes > self.source_file_qualified_bytes.len() or
        prefix.source_file_qualified_ends > self.source_file_qualified_ends.len() or
        prefix.source_file_identities > self.source_file_identities.len())
    {
        return error.InvalidBodyPrefix;
    }
    if (self.body_coordinator == null and !self.strings.isEntryBoundary(prefix.string_bytes)) {
        return error.InvalidBodyPrefix;
    }
    if (prefix.proc_specs != self.proc_specs.len() or
        prefix.proc_locs != self.proc_locs.len() or
        prefix.proc_debug_names != self.proc_debug_names.len() or
        prefix.source_file_bytes != self.source_file_bytes.len() or
        prefix.source_file_ends != self.source_file_ends.len() or
        prefix.source_file_qualified_bytes != self.source_file_qualified_bytes.len() or
        prefix.source_file_qualified_ends != self.source_file_qualified_ends.len() or
        prefix.source_file_identities != self.source_file_identities.len())
    {
        return error.UnsupportedShardMetadata;
    }
    return .{ .store = self, .prefix = prefix };
}

fn movedIndex(value: u32, prefix: u32, destination: u32) u32 {
    return if (value < prefix) value else destination + (value - prefix);
}

fn relocateBodyValue(comptime T: type, value: T, prefix: BodyPrefix, bases: BodyRelocation) T {
    if (comptime isStmtRowId(T)) {
        if (value == .none) return value;
        const column = comptime stmtRowColumn(T.Row);
        return .fromPosition(movedIndex(value.position(), prefix.stmt_rows[column], bases.stmt_rows[column]));
    }
    if (T == lir_defs.TailCallLink) {
        if (!value.isSite()) return value;
        const next = value.next() orelse return value;
        return .site(relocateBodyValue(CFStmtId, next, prefix, bases));
    }
    if (T == StoredLocal) {
        var result = value;
        if (value.dyn_desc.get()) |desc| result.dyn_desc = .some(relocateBodyValue(LocalId, desc, prefix, bases));
        result.product = relocateBodyValue(lir_defs.StmtRowId(lir_defs.ProductShape), value.product, prefix, bases);
        return result;
    }
    if (T == LocalId) return @fromBackingInt(@intCast(movedIndex(@backingInt(value), prefix.locals, bases.locals)));
    if (T == CFStmtId) return @fromBackingInt(@intCast(movedIndex(@backingInt(value), prefix.cf_stmts, bases.cf_stmts)));
    if (T == ErasedCallArgsPlanId) return @fromBackingInt(@intCast(movedIndex(@backingInt(value), prefix.erased_call_arg_plans, bases.erased_call_arg_plans)));
    if (T == base.StringLiteral.Idx) {
        if (value.isNone() or value.isInPrefix(prefix.string_bytes)) return value;
        return @fromBackingInt(bases.string_bytes + (@backingInt(value) - prefix.string_bytes));
    }
    if (T == StmtSourceId) return @fromBackingInt(movedIndex(@backingInt(value), prefix.stmt_sources, bases.stmt_sources));
    if (T == InlineScopeId) {
        if (value == InlineScopeId.none) return value;
        return .fromRow(movedIndex(value.row(), prefix.inline_scopes, bases.inline_scopes));
    }
    if (T == lir_defs.JoinPointId and bases.relocate_join_point_ids) {
        const raw = @backingInt(value);
        return if (raw < bases.join_point_id_first_fresh) value else @fromBackingInt(@intCast(bases.join_point_id_base + raw));
    }
    if (T == InlineScopeId) return value;
    if (T == StoredOriginKind) return relocateBodyValue(OriginKind, value.unpack(), prefix, bases).pack();
    if (T == LocalSpan) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.local_ids, bases.local_ids), .len = value.len };
    if (T == CFSwitchBranchSpan) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.cf_switch_branches, bases.cf_switch_branches), .len = value.len };
    if (T == StrMatchStepSpan) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.str_match_steps, bases.str_match_steps), .len = value.len };
    if (T == StrMatchArmSpan) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.str_match_arms, bases.str_match_arms), .len = value.len };
    if (T == JoinPointSpan) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.join_points, bases.join_points), .len = value.len };
    if (T == U64Span) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.u64s, bases.u64s), .len = value.len };
    if (T == U32Span) return if (value.len == 0) value else .{ .start = movedIndex(value.start, prefix.u32s, bases.u32s), .len = value.len };

    // A compact optional relocates exactly like the `?Payload` it stores.
    if (comptime collections.CompactOptionalPayload(T)) |Payload| {
        return T.of(if (value.get()) |payload| relocateBodyValue(Payload, payload, prefix, bases) else null);
    }
    const type_info = @typeInfo(T);
    if (comptime std.meta.activeTag(type_info) == .optional) {
        if (value) |payload| {
            return relocateBodyValue(type_info.optional.child, payload, prefix, bases);
        }
        return value;
    }
    if (comptime std.meta.activeTag(type_info) == .@"struct") {
        var result = value;
        inline for (type_info.@"struct".field_names, type_info.@"struct".field_types) |field_name, field_type| {
            @field(result, field_name) = relocateBodyValue(field_type, @field(value, field_name), prefix, bases);
        }
        return result;
    }
    if (comptime std.meta.activeTag(type_info) == .@"union") {
        const tag_type = type_info.@"union".tag_type orelse return value;
        const active_tag = std.meta.activeTag(value);
        inline for (type_info.@"union".field_names, type_info.@"union".field_types) |field_name, field_type| {
            if (active_tag == @field(tag_type, field_name)) {
                const payload = @field(value, field_name);
                return @unionInit(T, field_name, relocateBodyValue(field_type, payload, prefix, bases));
            }
        }
        unreachable; // the inline loop covers every union field, so one of them matches the active tag
    }
    return value;
}

/// Deterministically appends one body suffix. All capacity is acquired before
/// any logical mutation, so allocation failure leaves destination lengths and
/// contents unchanged. `join_point_id_base` rebases procedure-local join
/// identities; null preserves identities for callers whose shard already uses
/// the destination domain.
pub fn appendBodyShard(
    self: *Self,
    shard: BodyShard,
    root: ?CFStmtId,
    frame_locals: LocalSpan,
    join_point_id_base: ?u32,
) AppendBodyError!AppendedBody {
    return self.appendBodyShardWithJoinRelocation(shard, root, frame_locals, if (join_point_id_base) |offset| .{
        .first_fresh = 0,
        .offset = offset,
    } else null);
}

/// Append with an explicit generated-identity boundary instead of rebasing all
/// joins. Reservation still completes before any destination contents change.
pub fn appendBodyShardWithJoinRelocation(
    self: *Self,
    shard: BodyShard,
    root: ?CFStmtId,
    frame_locals: LocalSpan,
    relocation: ?JoinPointRelocation,
) AppendBodyError!AppendedBody {
    const reserved = try self.reserveBodyShard(shard, root, frame_locals, relocation);
    self.fillReservedBodyShard(reserved);
    return reserved.appended;
}

/// A body shard whose coordinator identities are assigned and whose rows are
/// reserved but not yet written (`fillReservedBodyShard`).
pub const ReservedBodyShard = struct {
    shard: BodyShard,
    source_prefix: BodyPrefix,
    appended: AppendedBody,
};

/// Assign one body suffix its coordinator identities and reserve its rows,
/// appending its strings. All capacity is acquired before any logical
/// mutation, so allocation failure leaves destination lengths and contents
/// unchanged. The reserved rows hold nothing until `fillReservedBodyShard`
/// writes them.
pub fn reserveBodyShard(
    self: *Self,
    shard: BodyShard,
    root: ?CFStmtId,
    frame_locals: LocalSpan,
    relocation: ?JoinPointRelocation,
) AppendBodyError!ReservedBodyShard {
    const source = shard.store;
    const prefix = shard.prefix;
    const source_prefix: BodyPrefix = if (source.body_coordinator != null)
        std.mem.zeroes(BodyPrefix)
    else
        prefix;
    // Revalidate because a BodyShard is a borrowed suffix view.
    _ = try source.captureBodyShard(prefix);
    if (source.cf_stmts.len() != source.cf_stmt_sources.len() or
        source.cf_stmts.len() != source.cf_stmt_inline_scopes.len() or
        source.cf_stmts.len() != source.cf_stmt_origin_kinds.len() or
        source.locals.len() != source.local_names.len())
    {
        return error.InvalidBodyPrefix;
    }

    const bases: BodyRelocation = .{
        .cf_stmts = @intCast(self.cf_stmts.len()),
        .cf_switch_branches = @intCast(self.cf_switch_branches.len()),
        .str_match_steps = @intCast(self.str_match_steps.len()),
        .str_match_arms = @intCast(self.str_match_arms.len()),
        .join_points = @intCast(self.join_points.len()),
        .locals = @intCast(self.locals.len()),
        .local_ids = @intCast(self.local_ids.len()),
        .u64s = @intCast(self.u64s.len()),
        .u32s = @intCast(self.u32s.len()),
        .erased_call_arg_plans = @intCast(self.erased_call_arg_plans.len()),
        .stmt_rows = self.ownStmtRowLengths(),
        .inline_scopes = @intCast(self.inline_scopes.len()),
        .stmt_sources = @intCast(self.stmt_sources.len()),
        .string_bytes = self.ownStringByteCount(),
        .join_point_id_base = if (relocation) |joins| joins.offset else 0,
        .relocate_join_point_ids = relocation != null,
        .join_point_id_first_fresh = if (relocation) |joins| joins.first_fresh else 0,
    };
    const stmt_len = source.cf_stmts.len() - source_prefix.cf_stmts;
    if (stmt_len > lir_defs.max_cf_stmt_count - bases.cf_stmts) return error.OutOfMemory;
    const local_len = source.locals.len() - source_prefix.locals;
    const source_string_bytes = source.strings.encodedBytesFrom(source_prefix.string_bytes);
    const source_string_entries = source.stringEntryCountFrom(source_prefix.string_bytes) orelse
        return error.InvalidBodyPrefix;
    const source_string_len = std.math.cast(u32, source_string_bytes.len) orelse return error.OutOfMemory;
    _ = std.math.add(u32, bases.string_bytes, source_string_len) catch return error.OutOfMemory;

    // Reserve every destination before the first append. Parallel metadata
    // arrays are reserved and appended alongside their owner arrays.
    if (source_string_entries != 0) {
        try self.strings.ensureUnusedEncodedCapacity(self.allocator, source_string_bytes.len);
        try self.string_builder.ensureAdditionalCapacity(
            &self.strings,
            self.allocator,
            source_string_entries,
        );
    }
    try self.cf_stmts.ensureUnusedCapacity(self.allocator, stmt_len);
    try self.cf_stmt_sources.ensureUnusedCapacity(self.allocator, stmt_len);
    try self.stmt_sources.ensureUnusedCapacity(self.allocator, source.stmt_sources.len() - source_prefix.stmt_sources);
    try self.cf_stmt_inline_scopes.ensureUnusedCapacity(self.allocator, stmt_len);
    try self.cf_stmt_origin_kinds.ensureUnusedCapacity(self.allocator, stmt_len);
    try self.cf_switch_branches.ensureUnusedCapacity(self.allocator, source.cf_switch_branches.len() - source_prefix.cf_switch_branches);
    try self.str_match_steps.ensureUnusedCapacity(self.allocator, source.str_match_steps.len() - source_prefix.str_match_steps);
    try self.str_match_arms.ensureUnusedCapacity(self.allocator, source.str_match_arms.len() - source_prefix.str_match_arms);
    try self.join_points.ensureUnusedCapacity(self.allocator, source.join_points.len() - source_prefix.join_points);
    try self.locals.ensureUnusedCapacity(self.allocator, local_len);
    try self.local_names.ensureUnusedCapacity(self.allocator, local_len);
    try self.local_ids.ensureUnusedCapacity(self.allocator, source.local_ids.len() - source_prefix.local_ids);
    try self.u64s.ensureUnusedCapacity(self.allocator, source.u64s.len() - source_prefix.u64s);
    try self.u32s.ensureUnusedCapacity(self.allocator, source.u32s.len() - source_prefix.u32s);
    try self.erased_call_arg_plans.ensureUnusedCapacity(self.allocator, source.erased_call_arg_plans.len() - source_prefix.erased_call_arg_plans);
    inline for (0..stmt_row_column_count) |column| {
        try self.stmt_rows[column].ensureUnusedCapacity(self.allocator, source.stmt_rows[column].len() - source_prefix.stmt_rows[column]);
    }
    try self.inline_scopes.ensureUnusedCapacity(self.allocator, source.inline_scopes.len() - source_prefix.inline_scopes);

    self.strings.appendEncodedAssumeCapacity(source_string_bytes);
    var source_strings = source.strings.iterator();
    while (source_strings.next()) |entry| {
        if (entry.encoded_start < source_prefix.string_bytes) continue;
        const destination_id: base.StringLiteral.Idx = @fromBackingInt(@intCast(
            bases.string_bytes + @backingInt(entry.idx) - source_prefix.string_bytes,
        ));
        self.string_builder.registerExistingAssumeCapacity(&self.strings, destination_id);
    }
    self.inline_scopes.addManyUninitializedAssumeCapacity(source.inline_scopes.len() - source_prefix.inline_scopes);
    self.local_ids.addManyUninitializedAssumeCapacity(source.local_ids.len() - source_prefix.local_ids);
    self.u64s.addManyUninitializedAssumeCapacity(source.u64s.len() - source_prefix.u64s);
    self.u32s.addManyUninitializedAssumeCapacity(source.u32s.len() - source_prefix.u32s);
    self.erased_call_arg_plans.addManyUninitializedAssumeCapacity(source.erased_call_arg_plans.len() - source_prefix.erased_call_arg_plans);
    inline for (0..stmt_row_column_count) |column| {
        self.stmt_rows[column].addManyUninitializedAssumeCapacity(source.stmt_rows[column].len() - source_prefix.stmt_rows[column]);
    }
    self.locals.addManyUninitializedAssumeCapacity(local_len);
    self.local_names.addManyUninitializedAssumeCapacity(local_len);
    self.cf_switch_branches.addManyUninitializedAssumeCapacity(source.cf_switch_branches.len() - source_prefix.cf_switch_branches);
    self.str_match_steps.addManyUninitializedAssumeCapacity(source.str_match_steps.len() - source_prefix.str_match_steps);
    self.str_match_arms.addManyUninitializedAssumeCapacity(source.str_match_arms.len() - source_prefix.str_match_arms);
    self.join_points.addManyUninitializedAssumeCapacity(source.join_points.len() - source_prefix.join_points);
    self.cf_stmts.addManyUninitializedAssumeCapacity(stmt_len);
    self.stmt_sources.addManyUninitializedAssumeCapacity(source.stmt_sources.len() - source_prefix.stmt_sources);
    self.cf_stmt_sources.addManyUninitializedAssumeCapacity(stmt_len);
    self.cf_stmt_inline_scopes.addManyUninitializedAssumeCapacity(stmt_len);
    self.cf_stmt_origin_kinds.addManyUninitializedAssumeCapacity(stmt_len);

    return .{ .shard = shard, .source_prefix = source_prefix, .appended = .{
        .relocation = bases,
        .root = if (root) |id| relocateBodyValue(CFStmtId, id, prefix, bases) else null,
        .frame_locals = relocateBodyValue(LocalSpan, frame_locals, prefix, bases),
        .chunk = .{
            .cf_stmts = .{ .start = bases.cf_stmts, .len = @intCast(stmt_len) },
            .cf_switch_branches = .{ .start = bases.cf_switch_branches, .len = @intCast(source.cf_switch_branches.len() - source_prefix.cf_switch_branches) },
            .str_match_arms = .{ .start = bases.str_match_arms, .len = @intCast(source.str_match_arms.len() - source_prefix.str_match_arms) },
            .join_points = .{ .start = bases.join_points, .len = @intCast(source.join_points.len() - source_prefix.join_points) },
        },
    } };
}

/// Write the rows of a reserved body shard. The rows of different reserved
/// shards are disjoint, so once every shard of a batch is reserved their
/// fills may run on different threads; nothing may read the rows or grow the
/// store until every fill has returned.
pub fn fillReservedBodyShard(self: *Self, reserved: ReservedBodyShard) void {
    const source = reserved.shard.store;
    const prefix = reserved.shard.prefix;
    const source_prefix = reserved.source_prefix;
    const bases = reserved.appended.relocation;
    for (source.inline_scopes.unsafeRawItemsForView()[source_prefix.inline_scopes..], self.inline_scopes.unsafeRawItemsMutForStore()[bases.inline_scopes..][0 .. source.inline_scopes.len() - source_prefix.inline_scopes]) |item, *slot| {
        slot.* = relocateBodyValue(InlineScope, item, prefix, bases);
    }
    for (source.local_ids.unsafeRawItemsForView()[source_prefix.local_ids..], self.local_ids.unsafeRawItemsMutForStore()[bases.local_ids..][0 .. source.local_ids.len() - source_prefix.local_ids]) |item, *slot| {
        slot.* = relocateBodyValue(LocalId, item, prefix, bases);
    }
    @memcpy(self.u64s.unsafeRawItemsMutForStore()[bases.u64s..][0 .. source.u64s.len() - source_prefix.u64s], source.u64s.unsafeRawItemsForView()[source_prefix.u64s..]);
    @memcpy(self.u32s.unsafeRawItemsMutForStore()[bases.u32s..][0 .. source.u32s.len() - source_prefix.u32s], source.u32s.unsafeRawItemsForView()[source_prefix.u32s..]);
    for (source.erased_call_arg_plans.unsafeRawItemsForView()[source_prefix.erased_call_arg_plans..], self.erased_call_arg_plans.unsafeRawItemsMutForStore()[bases.erased_call_arg_plans..][0 .. source.erased_call_arg_plans.len() - source_prefix.erased_call_arg_plans]) |item, *slot| {
        slot.* = relocateBodyValue(ErasedCallArgsPlan, item, prefix, bases);
    }
    inline for (stmt_row_types, 0..) |Row, column| {
        for (source.stmt_rows[column].unsafeRawItemsForView()[source_prefix.stmt_rows[column]..], self.stmt_rows[column].unsafeRawItemsMutForStore()[bases.stmt_rows[column]..][0 .. source.stmt_rows[column].len() - source_prefix.stmt_rows[column]]) |item, *slot| {
            slot.* = relocateBodyValue(Row, item, prefix, bases);
        }
    }
    const local_len = source.locals.len() - source_prefix.locals;
    for (source.locals.unsafeRawItemsForView()[source_prefix.locals..], self.locals.unsafeRawItemsMutForStore()[bases.locals..][0..local_len]) |item, *slot| {
        slot.* = relocateBodyValue(StoredLocal, item, prefix, bases);
    }
    for (source.local_names.unsafeRawItemsForView()[source_prefix.locals..], self.local_names.unsafeRawItemsMutForStore()[bases.locals..][0..local_len]) |name, *slot| {
        slot.* = relocateBodyValue(base.StringLiteral.Idx, name, prefix, bases);
    }
    for (source.cf_switch_branches.unsafeRawItemsForView()[source_prefix.cf_switch_branches..], self.cf_switch_branches.unsafeRawItemsMutForStore()[bases.cf_switch_branches..][0 .. source.cf_switch_branches.len() - source_prefix.cf_switch_branches]) |item, *slot| {
        slot.* = relocateBodyValue(CFSwitchBranch, item, prefix, bases);
    }
    for (source.str_match_steps.unsafeRawItemsForView()[source_prefix.str_match_steps..], self.str_match_steps.unsafeRawItemsMutForStore()[bases.str_match_steps..][0 .. source.str_match_steps.len() - source_prefix.str_match_steps]) |item, *slot| {
        slot.* = relocateBodyValue(StrMatchStep, item, prefix, bases);
    }
    for (source.str_match_arms.unsafeRawItemsForView()[source_prefix.str_match_arms..], self.str_match_arms.unsafeRawItemsMutForStore()[bases.str_match_arms..][0 .. source.str_match_arms.len() - source_prefix.str_match_arms]) |item, *slot| {
        slot.* = relocateBodyValue(StrMatchArm, item, prefix, bases);
    }
    for (source.join_points.unsafeRawItemsForView()[source_prefix.join_points..], self.join_points.unsafeRawItemsMutForStore()[bases.join_points..][0 .. source.join_points.len() - source_prefix.join_points]) |item, *slot| {
        slot.* = relocateBodyValue(JoinPoint, item, prefix, bases);
    }
    const stmt_len = source.cf_stmts.len() - source_prefix.cf_stmts;
    for (source.cf_stmts.unsafeRawItemsForView()[source_prefix.cf_stmts..], self.cf_stmts.unsafeRawItemsMutForStore()[bases.cf_stmts..][0..stmt_len]) |item, *slot| {
        slot.* = relocateBodyValue(CFStmt, item, prefix, bases);
    }
    @memcpy(self.stmt_sources.unsafeRawItemsMutForStore()[bases.stmt_sources..][0 .. source.stmt_sources.len() - source_prefix.stmt_sources], source.stmt_sources.unsafeRawItemsForView()[source_prefix.stmt_sources..]);
    for (source.cf_stmt_sources.unsafeRawItemsForView()[source_prefix.cf_stmts..], self.cf_stmt_sources.unsafeRawItemsMutForStore()[bases.cf_stmts..][0..stmt_len]) |source_id, *slot| {
        slot.* = relocateBodyValue(StmtSourceId, source_id, prefix, bases);
    }
    for (source.cf_stmt_inline_scopes.unsafeRawItemsForView()[source_prefix.cf_stmts..], self.cf_stmt_inline_scopes.unsafeRawItemsMutForStore()[bases.cf_stmts..][0..stmt_len]) |scope, *slot| {
        slot.* = relocateBodyValue(InlineScopeId, scope, prefix, bases);
    }
    for (source.cf_stmt_origin_kinds.unsafeRawItemsForView()[source_prefix.cf_stmts..], self.cf_stmt_origin_kinds.unsafeRawItemsMutForStore()[bases.cf_stmts..][0..stmt_len]) |kind, *slot| {
        slot.* = relocateBodyValue(StoredOriginKind, kind, prefix, bases);
    }
}

/// Guarded immutable span borrow for a named `LirStore` backing list.
pub fn StoreSpanBorrow(comptime T: type, comptime field_name: []const u8) type {
    return GuardedList.BorrowSpan(T, "LirStore." ++ field_name);
}

/// Guarded mutable span borrow for a named `LirStore` backing list.
pub fn StoreSpanBorrowMut(comptime T: type, comptime field_name: []const u8) type {
    return GuardedList.BorrowSpanMut(T, "LirStore." ++ field_name);
}

/// Producer-owned execution capability, retained in serialized images.
runtime_contract: lir_defs.RuntimeContract = .specialized,

cf_stmts: GuardedList.List(CFStmt, "LirStore.cf_stmts"),
cf_switch_branches: GuardedList.List(CFSwitchBranch, "LirStore.cf_switch_branches"),
str_match_steps: GuardedList.List(StrMatchStep, "LirStore.str_match_steps"),
str_match_arms: GuardedList.List(StrMatchArm, "LirStore.str_match_arms"),
join_points: GuardedList.List(JoinPoint, "LirStore.join_points"),
/// Per local: its layout.
locals: GuardedList.List(StoredLocal, "LirStore.locals"),
local_ids: GuardedList.List(LocalId, "LirStore.local_ids"),
u64s: GuardedList.List(u64, "LirStore.u64s"),
u32s: GuardedList.List(u32, "LirStore.u32s"),
erased_call_arg_plans: GuardedList.List(ErasedCallArgsPlan, "LirStore.erased_call_arg_plans"),
/// Immutable out-of-line statement rows, one column per `stmt_row_types`
/// entry, named by `LIR.StmtRowId`s held in statements.
stmt_rows: StmtRowColumns,
proc_specs: GuardedList.List(LirProcSpec, "LirStore.proc_specs"),
/// Every procedure's body chunks (`procBodyChunks`), each procedure's in one
/// span named by its `LirProcSpec.body_chunks`.
body_chunks: GuardedList.List(BodyChunk, "LirStore.body_chunks"),
strings: base.StringLiteral.Store,
string_builder: base.StringLiteral.BuilderState,
allocator: Allocator,
next_synthetic_symbol: u64,
/// Source file table (module display names) for `SourceLoc.file`, flattened
/// as concatenated bytes plus per-entry end offsets so it can be mapped
/// zero-copy from a LIR image.
source_file_bytes: GuardedList.List(u8, "LirStore.source_file_bytes"),
source_file_ends: GuardedList.List(u32, "LirStore.source_file_ends"),
/// Package-qualified module name per source file table entry (e.g.
/// `pf.Utils`), flattened exactly like `source_file_bytes`/`source_file_ends`.
/// Display data that tells apart same-named modules of different packages.
source_file_qualified_bytes: GuardedList.List(u8, "LirStore.source_file_qualified_bytes"),
source_file_qualified_ends: GuardedList.List(u32, "LirStore.source_file_qualified_ends"),
/// Deep module content identity per source file table entry. Module identity
/// comparisons ("does this failed statement belong to the finalized
/// module?") must use these, never names.
source_file_identities: GuardedList.List([32]u8, "LirStore.source_file_identities"),
/// The identity code generation names each `LoweringModuleId` by in failure
/// meanings (`failureMeaning`), borrowed from the `Program.ModuleTables` of
/// the `Program.Result` holding this store: the checked artifact key in a program, and in a
/// module unit the module's link name, which the unit's object key covers, so
/// an object reused across compilations names no module by an identity that
/// changed without changing its key (design.md "Per-Module Output").
lowering_module_identities: GuardedList.List([32]u8, "LirStore.lowering_module_identities"),
/// Source location and checked source region per statement, parallel to
/// `cf_stmts`, as a row of `stmt_sources`. Reference-count statements always
/// record `SourceLoc.none` and `Region.zero`; they have no source counterpart.
cf_stmt_sources: GuardedList.List(StmtSourceId, "LirStore.cf_stmt_sources"),
/// Each distinct statement source. A source construct usually lowers to
/// several statements, and specializations repeat them, so statements share
/// rows.
stmt_sources: GuardedList.List(StmtSource, "LirStore.stmt_sources"),
/// Virtual inline scope per statement, parallel to `cf_stmts`.
cf_stmt_inline_scopes: GuardedList.List(InlineScopeId, "LirStore.cf_stmt_inline_scopes"),
/// Why each statement exists, parallel to `cf_stmts`. Together with
/// `cf_stmt_sources` and `cf_stmt_inline_scopes` this forms
/// the statement's `StmtOrigin` (see `stmtOrigin`).
cf_stmt_origin_kinds: GuardedList.List(StoredOriginKind, "LirStore.cf_stmt_origin_kinds"),
/// Interned virtual source-frame graph.
inline_scopes: GuardedList.List(InlineScope, "LirStore.inline_scopes"),
/// Immutable coordinator storage visible to a body worker. A null pointer
/// denotes a normal coordinator store.
body_coordinator: ?*const Self,
/// Logical lengths occupied by `body_coordinator` in a body worker.
body_prefix: BodyPrefix,
/// A body worker's synthetic symbol counter when it was cloned: a worker
/// allocates none, since symbol identities have no body-shard relocation
/// domain, while its coordinator may allocate them before the worker's
/// suffix is appended.
body_symbol_base: u64 = 0,
/// Private mutable prefix rows for an opt-in procedure rewrite.
proc_rewrite: ?ProcRewrite = null,
/// Source location per proc, parallel to `proc_specs`.
proc_locs: GuardedList.List(base.SourceLoc, "LirStore.proc_locs"),
/// Source-level debug name per proc, parallel to `proc_specs`: the name to
/// use when presenting a specialized LIR proc in debug output, or `.none`
/// for a proc with no source name.
proc_debug_names: GuardedList.List(base.StringLiteral.Idx, "LirStore.proc_debug_names"),
/// Source-level name per local, parallel to `locals`: an index into
/// `strings`, or `.none` for compiler-generated temporaries.
local_names: GuardedList.List(base.StringLiteral.Idx, "LirStore.local_names"),
/// Active procedure-construction scope. Never persisted in LIR images or
/// transferred into another body worker; completed proofs live in LIR itself.
tail_call_builder: ?*TailCallBuilder = null,
/// The row already holding each reference-count effect this store added, so
/// statements with equal effects share one row. A handful of distinct effects
/// covers every low-level statement. Never persisted; compaction renumbers
/// rows, so it clears this.
/// The row of `stmt_sources` holding each source this store added. Never
/// persisted.
stmt_source_rows: std.AutoHashMapUnmanaged(StmtSource, StmtSourceId) = .empty,
/// The source `internStmtSource` last interned and the row it returned,
/// which stays that source's row until `stmt_source_rows` is cleared.
last_stmt_source: ?struct { source: StmtSource, id: StmtSourceId } = null,
rc_effect_rows: std.AutoHashMapUnmanaged(lir_defs.LowLevel.RcEffect, lir_defs.StmtRowId(lir_defs.LowLevel.RcEffect)) = .empty,
/// Shapes of the statements appended to this store since the accumulator was
/// last reset: the body being lowered, or a procedure rewrite's additions.
shapes: lir_defs.ProcShapes = .{},

/// Initializes empty storage for statement-only LIR.
pub fn init(allocator: Allocator) Self {
    return .{
        .cf_stmts = .empty,
        .cf_switch_branches = .empty,
        .str_match_steps = .empty,
        .str_match_arms = .empty,
        .join_points = .empty,
        .locals = .empty,
        .local_ids = .empty,
        .u64s = .empty,
        .u32s = .empty,
        .erased_call_arg_plans = .empty,
        .stmt_rows = emptyStmtRows(),
        .proc_specs = .empty,
        .body_chunks = .empty,
        .strings = base.StringLiteral.Store{},
        .string_builder = .{},
        .allocator = allocator,
        .next_synthetic_symbol = 0xf000_0000_0000_0000,
        .source_file_bytes = .empty,
        .source_file_ends = .empty,
        .source_file_qualified_bytes = .empty,
        .source_file_qualified_ends = .empty,
        .source_file_identities = .empty,
        .lowering_module_identities = .empty,
        .cf_stmt_sources = .empty,
        .stmt_sources = .empty,
        .cf_stmt_inline_scopes = .empty,
        .cf_stmt_origin_kinds = .empty,
        .inline_scopes = .empty,
        .body_coordinator = null,
        .body_prefix = std.mem.zeroes(BodyPrefix),
        .proc_locs = .empty,
        .proc_debug_names = .empty,
        .local_names = .empty,
    };
}

/// Release every procedure body, leaving the procedure inventory as metadata.
///
/// A completed compile-time program's code has no reader once its evaluated
/// values are frozen and whoever needed them has read them: what stays
/// consulted is those values, their representation metadata, and the
/// procedures' own identities and names. Statement-level storage is nearly
/// all of a program's memory, so it is freed here rather than at teardown.
///
/// Every procedure is left in an explicit non-executable state: no body, no
/// arguments, no frame locals or join points, and no header reference into
/// released storage. What remains of a procedure is its name, identity, ABI,
/// declared return layout and the flags describing it. A released store is
/// metadata only; asking it for code is a missing-body bug, not a read of
/// stale storage.
pub fn releaseCode(self: *Self) void {
    if (self.body_coordinator != null) base.invariant("{s}", .{"LIR store invariant violated: a body shard cannot release program code"});
    for (0..self.proc_specs.len()) |index| {
        const spec = self.proc_specs.getPtrImmediate(@intCast(index));
        spec.body = .none;
        spec.body_chunks = .empty();
        spec.args = LocalSpan.empty();
        spec.frame_locals = LocalSpan.empty();
        spec.join_points = JoinPointSpan.empty();
        spec.erased_reuse_arg = .none;
        spec.erased_capture_arg = .none;
        spec.erased_call_args = .none;
        spec.tail_calls = .none;
        spec.tail_transform = .none;
    }
    inline for (.{
        "cf_stmts",
        "cf_switch_branches",
        "str_match_steps",
        "str_match_arms",
        "join_points",
        "locals",
        "local_ids",
        "u64s",
        "u32s",
        "erased_call_arg_plans",
        "cf_stmt_sources",
        "stmt_sources",
        "cf_stmt_inline_scopes",
        "cf_stmt_origin_kinds",
        "local_names",
        "body_chunks",
    }) |field| {
        @field(self, field).deinit(self.allocator);
        @field(self, field) = .empty;
    }
    inline for (0..stmt_row_column_count) |column| {
        self.stmt_rows[column].deinit(self.allocator);
        self.stmt_rows[column] = .empty;
    }
    self.rc_effect_rows.clearAndFree(self.allocator);
    self.stmt_source_rows.clearAndFree(self.allocator);
    self.last_stmt_source = null;
}

/// Releases all storage owned by this LIR store.
pub fn deinit(self: *Self) void {
    if (self.proc_rewrite) |*rewrite| rewrite.deinit(self.allocator);
    self.rc_effect_rows.deinit(self.allocator);
    self.cf_stmts.deinit(self.allocator);
    self.cf_switch_branches.deinit(self.allocator);
    self.str_match_steps.deinit(self.allocator);
    self.str_match_arms.deinit(self.allocator);
    self.join_points.deinit(self.allocator);
    self.locals.deinit(self.allocator);
    self.local_ids.deinit(self.allocator);
    self.u64s.deinit(self.allocator);
    self.u32s.deinit(self.allocator);
    self.erased_call_arg_plans.deinit(self.allocator);
    inline for (0..stmt_row_column_count) |column| self.stmt_rows[column].deinit(self.allocator);
    self.proc_specs.deinit(self.allocator);
    self.body_chunks.deinit(self.allocator);
    self.string_builder.deinit(self.allocator);
    self.strings.deinit(self.allocator);
    self.source_file_bytes.deinit(self.allocator);
    self.source_file_ends.deinit(self.allocator);
    self.source_file_qualified_bytes.deinit(self.allocator);
    self.source_file_qualified_ends.deinit(self.allocator);
    self.source_file_identities.deinit(self.allocator);
    self.lowering_module_identities.deinit(self.allocator);
    self.cf_stmt_sources.deinit(self.allocator);
    self.stmt_sources.deinit(self.allocator);
    self.stmt_source_rows.deinit(self.allocator);
    self.cf_stmt_inline_scopes.deinit(self.allocator);
    self.cf_stmt_origin_kinds.deinit(self.allocator);
    self.inline_scopes.deinit(self.allocator);
    self.proc_locs.deinit(self.allocator);
    self.proc_debug_names.deinit(self.allocator);
    self.local_names.deinit(self.allocator);
}

/// Record the source-level name of a local (empty means none).
pub fn setLocalName(self: *Self, id: LocalId, name: []const u8) Allocator.Error!void {
    if (name.len == 0) return;
    const idx = try self.insertString(name);
    const raw = @backingInt(id);
    const local_index = if (self.body_coordinator != null)
        raw - self.body_prefix.locals
    else
        raw;
    self.local_names.set(local_index, idx);
}

/// Source-level name of a local, or null for compiler-generated temporaries.
pub fn localName(self: *const Self, id: LocalId) ?[]const u8 {
    const name = self.getLocalNameRaw(id);
    if (name == .none) return null;
    return self.getString(name);
}

/// Record the source-level debug name of a proc.
pub fn setProcDebugName(self: *Self, id: LirProcSpecId, name: []const u8) Allocator.Error!void {
    if (name.len == 0) return;
    self.setProcDebugNameIndex(id, try self.insertString(name));
}

/// Record the source location of a proc added before its body was known.
pub fn setProcLoc(self: *Self, id: LirProcSpecId, loc: base.SourceLoc) void {
    self.assertBodyMetadataImmutable();
    self.proc_locs.set(@backingInt(id), loc);
}

/// Copy proc source metadata from one proc to another, for compiler-generated variants.
pub fn copyProcDebugInfo(self: *Self, dst: LirProcSpecId, src: LirProcSpecId) Allocator.Error!void {
    self.proc_locs.set(@backingInt(dst), self.proc_locs.get(@backingInt(src)));
    if (self.procDebugNameIndex(src)) |idx| {
        self.setProcDebugNameIndex(dst, idx);
    }
}

/// Source-level debug name of a proc, or null for compiler-generated procs.
pub fn procDebugName(self: *const Self, id: LirProcSpecId) ?[]const u8 {
    const idx = self.procDebugNameIndex(id) orelse return null;
    return self.getString(idx);
}

/// `id` as an ICE-context procedure whose source name resolves through this
/// store only when a crash report is printed.
pub fn iceContextProc(self: *const Self, id: LirProcSpecId) base.ice_context.Proc {
    return .{
        .id = @backingInt(id),
        .names = .{ .context = self, .nameFn = iceContextProcName },
    };
}

fn iceContextProcName(context: *const anyopaque, id: u32) ?[]const u8 {
    const self: *const Self = @ptrCast(@alignCast(context));
    return self.procDebugName(@fromBackingInt(id));
}

/// Stored debug-name string id for a proc, used when a procedure boundary is
/// replaced by an explicit virtual inline frame.
pub fn procDebugNameString(self: *const Self, id: LirProcSpecId) base.StringLiteral.Idx {
    return self.procDebugNameIndex(id) orelse base.StringLiteral.Idx.none;
}

fn procDebugNameIndex(self: *const Self, id: LirProcSpecId) ?base.StringLiteral.Idx {
    if (self.body_coordinator) |coordinator| return coordinator.procDebugNameIndex(id);
    const string = self.proc_debug_names.get(@backingInt(id));
    return if (string == base.StringLiteral.Idx.none) null else string;
}

fn setProcDebugNameIndex(self: *Self, id: LirProcSpecId, string: base.StringLiteral.Idx) void {
    std.debug.assert(self.body_coordinator == null);
    self.proc_debug_names.set(@backingInt(id), string);
}

/// The flattened form of a program's source files that a store's
/// `source_file_*` lists hold.
pub const SourceFileTable = struct {
    bytes: std.ArrayList(u8) = .empty,
    ends: std.ArrayList(u32) = .empty,
    qualified_bytes: std.ArrayList(u8) = .empty,
    qualified_ends: std.ArrayList(u32) = .empty,
    identities: std.ArrayList([32]u8) = .empty,

    pub fn build(allocator: Allocator, files: []const base.SourceFileEntry) Allocator.Error!SourceFileTable {
        var name_bytes: usize = 0;
        var qualified_name_bytes: usize = 0;
        for (files) |file| {
            name_bytes += file.name.len;
            qualified_name_bytes += file.qualified_name.len;
        }
        var table: SourceFileTable = .{};
        errdefer table.deinit(allocator);
        try table.bytes.ensureTotalCapacityPrecise(allocator, name_bytes);
        try table.ends.ensureTotalCapacityPrecise(allocator, files.len);
        try table.qualified_bytes.ensureTotalCapacityPrecise(allocator, qualified_name_bytes);
        try table.qualified_ends.ensureTotalCapacityPrecise(allocator, files.len);
        try table.identities.ensureTotalCapacityPrecise(allocator, files.len);
        for (files) |file| {
            table.bytes.appendSliceAssumeCapacity(file.name);
            table.ends.appendAssumeCapacity(@intCast(table.bytes.items.len));
            table.qualified_bytes.appendSliceAssumeCapacity(file.qualified_name);
            table.qualified_ends.appendAssumeCapacity(@intCast(table.qualified_bytes.items.len));
            table.identities.appendAssumeCapacity(file.module_identity);
        }
        return table;
    }

    pub fn deinit(self: *SourceFileTable, allocator: Allocator) void {
        self.bytes.deinit(allocator);
        self.ends.deinit(allocator);
        self.qualified_bytes.deinit(allocator);
        self.qualified_ends.deinit(allocator);
        self.identities.deinit(allocator);
        self.* = undefined;
    }
};

/// Gives this store its own source file table over `files`.
pub fn setSourceFiles(self: *Self, files: []const base.SourceFileEntry) Allocator.Error!void {
    std.debug.assert(self.source_file_ends.len() == 0);
    std.debug.assert(self.source_file_qualified_ends.len() == 0);
    const table = try SourceFileTable.build(self.allocator, files);
    self.source_file_bytes = .fromArrayList(table.bytes);
    self.source_file_ends = .fromArrayList(table.ends);
    self.source_file_qualified_bytes = .fromArrayList(table.qualified_bytes);
    self.source_file_qualified_ends = .fromArrayList(table.qualified_ends);
    self.source_file_identities = .fromArrayList(table.identities);
}

/// Reads the source files of `table`, which outlives this store.
pub fn borrowSourceFiles(self: *Self, table: *const SourceFileTable) void {
    std.debug.assert(self.source_file_ends.len() == 0);
    std.debug.assert(self.source_file_qualified_ends.len() == 0);
    self.source_file_bytes = .fromBorrowedSlice(table.bytes.items);
    self.source_file_ends = .fromBorrowedSlice(table.ends.items);
    self.source_file_qualified_bytes = .fromBorrowedSlice(table.qualified_bytes.items);
    self.source_file_qualified_ends = .fromBorrowedSlice(table.qualified_ends.items);
    self.source_file_identities = .fromBorrowedSlice(table.identities.items);
}

/// Number of entries in the source file table.
pub fn sourceFileCount(self: *const Self) u32 {
    if (self.body_coordinator) |coordinator| return coordinator.sourceFileCount();
    return @intCast(self.source_file_ends.len());
}

/// Display name of one source file table entry.
pub fn sourceFileName(self: *const Self, file: u32) []const u8 {
    if (self.body_coordinator) |coordinator| return coordinator.sourceFileName(file);
    const end = self.source_file_ends.get(file);
    const start = if (file == 0) 0 else self.source_file_ends.get(file - 1);
    return self.source_file_bytes.unsafeRawItemsForView()[start..end];
}

/// Package-qualified module name of one source file table entry.
pub fn sourceFileQualifiedName(self: *const Self, file: u32) []const u8 {
    if (self.body_coordinator) |coordinator| return coordinator.sourceFileQualifiedName(file);
    const end = self.source_file_qualified_ends.get(file);
    const start = if (file == 0) 0 else self.source_file_qualified_ends.get(file - 1);
    return self.source_file_qualified_bytes.unsafeRawItemsForView()[start..end];
}

/// What generated code failing at `stmt` means beyond a crash there, or null
/// for a plain crash. Code generation records it beside the failing call, and
/// the interpreter reports the statement it stopped at, so both evaluators
/// classify a failure from this one answer. Checked errors take precedence:
/// they own their diagnostic wherever they surface.
pub fn failureMeaning(self: *const Self, stmt: CFStmtId) ?lir_defs.FailureMeaning {
    return switch (self.getCFStmt(stmt)) {
        .crash => |crash| crash: {
            if (crash.checked_error) break :crash .checked_error;
            const extra = self.stmtRowOrDefault(crash.extra);
            if (extra.failed_value) |value| break :crash .{ .failed_value = .{ .module = self.loweringModuleIdentity(value.owner), .producer = value.producer } };
            if (extra.literal_rejection) |site| break :crash .{ .literal_rejection = .{ .module = self.loweringModuleIdentity(site.owner), .node = site.node, .kind = site.kind } };
            break :crash null;
        },
        .comptime_exhaustiveness_failed => |failed| .{ .exhaustiveness = .{
            .module = self.loweringModuleIdentity(failed.owner),
            .checked_site = failed.checked_site,
        } },
        .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
        .dyn,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        => null,
    };
}

/// Checked artifact key bytes of one lowering module.
pub fn loweringModuleIdentity(self: *const Self, module: lir_defs.LoweringModuleId) [32]u8 {
    if (self.body_coordinator) |coordinator| return coordinator.loweringModuleIdentity(module);
    return self.lowering_module_identities.get(@backingInt(module));
}

/// Deep module content identity of one source file table entry. Use this
/// whenever a location's owning module is compared against another module.
pub fn sourceFileModuleIdentity(self: *const Self, file: u32) [32]u8 {
    if (self.body_coordinator) |coordinator| return coordinator.sourceFileModuleIdentity(file);
    return self.source_file_identities.get(file);
}

/// A row of `stmt_sources`.
pub const StmtSourceId = enum(u32) { _ };

/// Where a statement comes from in the source.
pub const StmtSource = struct {
    loc: base.SourceLoc,
    region: base.Region,
};

fn stmtSourceId(self: *const Self, id: CFStmtId) StmtSourceId {
    const index = @backingInt(id);
    if (self.proc_rewrite) |*rewrite| {
        if (rewrite.cf_stmt_sources.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, index)) |private| return rewrite.cf_stmt_sources.rows.get(private);
        }
    }
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.cf_stmts) return coordinator.stmtSourceId(id);
        return self.cf_stmt_sources.get(index - self.body_prefix.cf_stmts);
    }
    return self.cf_stmt_sources.get(index);
}

fn stmtSource(self: *const Self, id: StmtSourceId) StmtSource {
    const index = @backingInt(id);
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.stmt_sources) return coordinator.stmtSource(id);
        return self.stmt_sources.get(index - self.body_prefix.stmt_sources);
    }
    return self.stmt_sources.get(index);
}

/// The row holding `source`, adding one when no visible row does.
fn internStmtSource(self: *Self, source: StmtSource) Allocator.Error!StmtSourceId {
    // A producer states one source for a run of statements, so the row the
    // last call returned answers most calls without a lookup.
    if (self.last_stmt_source) |last| {
        if (last.source.region.eq(source.region) and std.meta.eql(last.source.loc, source.loc)) return last.id;
    }
    const id = try self.lookupOrAddStmtSource(source);
    self.last_stmt_source = .{ .source = source, .id = id };
    return id;
}

fn lookupOrAddStmtSource(self: *Self, source: StmtSource) Allocator.Error!StmtSourceId {
    if (self.body_coordinator) |coordinator| {
        // A body worker reads its frozen coordinator's rows.
        if (coordinator.stmt_source_rows.get(source)) |existing| return existing;
    }
    const entry = try self.stmt_source_rows.getOrPut(self.allocator, source);
    if (entry.found_existing) return entry.value_ptr.*;
    errdefer self.stmt_source_rows.removeByPtr(entry.key_ptr);
    const index = self.stmt_sources.len() + if (self.body_coordinator != null) self.body_prefix.stmt_sources else 0;
    const index32 = std.math.cast(u32, index) orelse return error.OutOfMemory;
    try self.stmt_sources.append(self.allocator, source);
    entry.value_ptr.* = @fromBackingInt(index32);
    return entry.value_ptr.*;
}

/// Source location of a statement.
pub fn stmtLoc(self: *const Self, id: CFStmtId) base.SourceLoc {
    return self.stmtSource(self.stmtSourceId(id)).loc;
}

/// Virtual source frame associated with a statement.
pub fn stmtInlineScope(self: *const Self, id: CFStmtId) InlineScopeId {
    const index = @backingInt(id);
    if (self.proc_rewrite) |*rewrite| {
        if (rewrite.cf_stmt_inline_scopes.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, index)) |private| return rewrite.cf_stmt_inline_scopes.rows.get(private);
        }
    }
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.cf_stmts) return coordinator.stmtInlineScope(id);
        return self.cf_stmt_inline_scopes.get(index - self.body_prefix.cf_stmts);
    }
    return self.cf_stmt_inline_scopes.get(index);
}

/// Retrieve one virtual source frame.
pub fn inlineScope(self: *const Self, id: InlineScopeId) InlineScope {
    const index = id.row();
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.inline_scopes) return coordinator.inlineScope(id);
        return self.inline_scopes.get(index - self.body_prefix.inline_scopes);
    }
    return self.inline_scopes.get(index);
}

/// Number of inline scopes physically owned by this store.
pub fn bodyOwnedInlineScopeCount(self: *const Self) usize {
    return self.inline_scopes.len();
}

/// Intern one virtual source frame and return its identifier.
pub fn addInlineScope(self: *Self, scope: InlineScope) Allocator.Error!InlineScopeId {
    const id: InlineScopeId = .fromRow(@intCast(
        self.inline_scopes.len() + if (self.body_coordinator != null) self.body_prefix.inline_scopes else 0,
    ));
    try self.inline_scopes.append(self.allocator, scope);
    return id;
}

/// Checked source region of a statement.
pub fn stmtRegion(self: *const Self, id: CFStmtId) base.Region {
    return self.stmtSource(self.stmtSourceId(id)).region;
}

/// Origin kind recorded for a statement.
pub fn stmtOriginKind(self: *const Self, id: CFStmtId) OriginKind {
    const index = @backingInt(id);
    if (self.proc_rewrite) |*rewrite| {
        if (rewrite.cf_stmt_origin_kinds.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, index)) |private| return rewrite.cf_stmt_origin_kinds.rows.get(private).unpack();
        }
    }
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.cf_stmts) return coordinator.stmtOriginKind(id);
        return self.cf_stmt_origin_kinds.get(index - self.body_prefix.cf_stmts).unpack();
    }
    return self.cf_stmt_origin_kinds.get(index).unpack();
}

/// Complete provenance of a statement. Rewrites and copies pass this value to
/// the statement they create in place of the one they replace.
pub fn stmtOrigin(self: *const Self, id: CFStmtId) StmtOrigin {
    if (self.proc_rewrite) |*rewrite| {
        // `replaceCFStmt` writes the three provenance columns together, so
        // one position lookup serves all of them.
        if (rewrite.cf_stmt_sources.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, @backingInt(id))) |private| {
                std.debug.assert(rewrite.cf_stmt_inline_scopes.owned() and rewrite.cf_stmt_origin_kinds.owned());
                const source = self.stmtSource(rewrite.cf_stmt_sources.rows.get(private));
                return .{
                    .loc = source.loc,
                    .region = source.region,
                    .inline_scope = rewrite.cf_stmt_inline_scopes.rows.get(private),
                    .kind = rewrite.cf_stmt_origin_kinds.rows.get(private).unpack(),
                };
            }
        }
    }
    const source = self.stmtSource(self.stmtSourceId(id));
    return .{
        .loc = source.loc,
        .region = source.region,
        .inline_scope = self.stmtInlineScope(id),
        .kind = self.stmtOriginKind(id),
    };
}

/// Source location of a proc.
pub fn procLoc(self: *const Self, id: LirProcSpecId) base.SourceLoc {
    if (self.body_coordinator) |coordinator| return coordinator.procLoc(id);
    return self.proc_locs.get(@backingInt(id));
}

/// The 32-bit start and length of a span of `count` items appended after
/// `existing` stored items. Storage past 32-bit positions has exhausted the
/// representable memory.
fn spanRange(existing: usize, count: usize) Allocator.Error!struct { start: u32, len: u32 } {
    const start = std.math.cast(u32, existing) orelse return error.OutOfMemory;
    const len = std.math.cast(u32, count) orelse return error.OutOfMemory;
    _ = std.math.add(u32, start, len) catch return error.OutOfMemory;
    return .{ .start = start, .len = len };
}

/// Appends `values` to the `field` backing list and returns the span that
/// names them in this store's id space, which starts after the coordinator's
/// rows when this store is a body shard.
inline fn appendStoreSpan(self: *Self, comptime Span: type, comptime field: []const u8, values: anytype) Allocator.Error!Span {
    if (values.len == 0) return Span.empty();
    const range = try spanRange(@field(self, field).len() + if (self.body_coordinator != null) @field(self.body_prefix, field) else 0, values.len);
    try @field(self, field).appendSlice(self.allocator, values);
    return .{ .start = range.start, .len = range.len };
}

/// Resolves `span` in the `field` backing list. Rows below this store's body
/// prefix live in the coordinator, which `getter`, the list's public accessor,
/// reads.
inline fn borrowStoreSpan(self: *const Self, comptime T: type, comptime field: []const u8, comptime getter: anytype, span: anytype) StoreSpanBorrow(T, field) {
    if (self.body_coordinator) |coordinator| {
        if (span.start < @field(self.body_prefix, field)) return getter(coordinator, span);
        return @field(self, field).borrowSpan(span.start - @field(self.body_prefix, field), span.len);
    }
    return @field(self, field).borrowSpan(span.start, span.len);
}

/// `borrowStoreSpan` for a list whose rows a procedure rewrite may hold
/// private copies of, which take precedence.
inline fn borrowRewritableStoreSpan(self: *const Self, comptime T: type, comptime field: []const u8, comptime getter: anytype, span: anytype) StoreSpanBorrow(T, field) {
    if (self.proc_rewrite) |*rewrite| {
        if (@field(rewrite, field).owned()) {
            if (rewrite.preparedSpan(field, span.start, span.len)) |private| return @field(rewrite, field).rows.borrowSpan(private, span.len);
        } else if (builtin.mode == .debug) {
            // `preparedSpan` checks that a span starting at a prepared row
            // was prepared whole.
            _ = rewrite.preparedSpan(field, span.start, span.len);
        }
    }
    return self.borrowStoreSpan(T, field, getter, span);
}

/// Resolves `span` in the `field` backing list for mutation. A procedure
/// rewrite mutates a private copy of coordinator rows; without one, those
/// rows are immutable.
inline fn borrowStoreSpanMut(self: *Self, comptime T: type, comptime field: []const u8, span: anytype) StoreSpanBorrowMut(T, field) {
    if (span.len == 0) return @field(self, field).borrowSpanMut(0, 0);
    if (self.body_coordinator != null and span.start < @field(self.body_prefix, field)) {
        if (self.proc_rewrite) |*rewrite| {
            const private = rewrite.preparedSpan(field, span.start, span.len) orelse
                base.invariant("{s}", .{"LirStore invariant violated: unprepared prefix mutation"});
            @field(rewrite, field).mark(rewrite.chunks, self.body_coordinator.?, private, span.len);
            return @field(rewrite, field).rows.borrowSpanMut(private, span.len);
        }
        self.assertBodyMetadataImmutable();
    }
    return @field(self, field).borrowSpanMut(span.start - if (self.body_coordinator != null) @field(self.body_prefix, field) else 0, span.len);
}

/// Returns a fresh synthetic symbol for compiler-generated locals and procs.
pub fn freshSyntheticSymbol(self: *Self) Symbol {
    self.assertBodyMetadataImmutable();
    const symbol = Symbol.fromRaw(self.next_synthetic_symbol);
    self.next_synthetic_symbol += 1;
    return symbol;
}

/// Interns a string literal in the store-level string table.
pub fn insertString(self: *Self, text: []const u8) Allocator.Error!base.StringLiteral.Idx {
    return try self.insertStringAligned(text, 1);
}

/// Interns string backing bytes with the requested minimum alignment.
pub fn insertStringAligned(self: *Self, text: []const u8, alignment: u32) Allocator.Error!base.StringLiteral.Idx {
    const local = try self.string_builder.insertAligned(&self.strings, self.allocator, text, alignment);
    if (self.body_coordinator == null) return local;
    return @fromBackingInt(@intCast(std.math.add(
        u32,
        self.body_prefix.string_bytes,
        @backingInt(local),
    ) catch base.invariant("LirStore invariant violated: worker string identity overflow", .{})));
}

/// Interns string backing bytes and returns a literal view into them.
pub fn insertStringView(
    self: *Self,
    backing: []const u8,
    offset: u32,
    len: u32,
) Allocator.Error!lir_defs.StrLiteral {
    return try self.insertStringViewAligned(backing, offset, len, 1);
}

/// Interns shared literal backing bytes, raising their runtime alignment to the
/// maximum required by every string or packed-list view.
pub fn insertStringViewAligned(
    self: *Self,
    backing: []const u8,
    offset: u32,
    len: u32,
    alignment: u32,
) Allocator.Error!lir_defs.StrLiteral {
    const offset_usize: usize = offset;
    const len_usize: usize = len;
    if (offset_usize > backing.len or len_usize > backing.len - offset_usize) {
        base.invariant("LirStore invariant violated: string literal view exceeded backing bytes", .{});
    }

    return .{
        .backing = try self.insertStringAligned(backing, alignment),
        .offset = offset,
        .len = len,
    };
}

/// Returns the text for an interned string literal.
pub fn getString(self: *const Self, idx: base.StringLiteral.Idx) []const u8 {
    const raw = @backingInt(idx);
    if (self.body_coordinator) |coordinator| {
        if (idx.isInPrefix(self.body_prefix.string_bytes)) return coordinator.getString(idx);
        return self.strings.get(@fromBackingInt(@intCast(raw - self.body_prefix.string_bytes)));
    }
    return self.strings.get(idx);
}

/// Returns the bytes used by one string literal view.
pub fn getStringLiteral(self: *const Self, literal: lir_defs.StrLiteral) []const u8 {
    const backing = self.getString(literal.backing);
    const offset: usize = literal.offset;
    const len: usize = literal.len;
    if (offset > backing.len or len > backing.len - offset) {
        base.invariant("LirStore invariant violated: string literal view exceeded stored backing bytes", .{});
    }
    return backing[offset..][0..len];
}

/// Returns the full backing bytes for one string literal view.
pub fn getStringLiteralBacking(self: *const Self, literal: lir_defs.StrLiteral) []const u8 {
    return self.getString(literal.backing);
}

fn assertBodyMetadataImmutable(self: *const Self) void {
    if (self.body_coordinator == null) return;
    base.invariant("LirStore invariant violated: attempted to mutate coordinator metadata from body worker", .{});
}

/// A local as the store keeps it: the layout every consumer reads and, for a
/// dynamic local, its descriptor local and storage (`LIR.DynLocal`).
pub const StoredLocal = struct {
    layout_idx: layout.Idx,
    /// The descriptor local of a dynamic local; absent otherwise.
    dyn_desc: collections.OptionalId(LocalId) = .none,
    dyn_storage: lir_defs.DynStorage = .frame,
    product: lir_defs.StmtRowId(lir_defs.ProductShape) = .none,

    fn fromLocal(local: Local) StoredLocal {
        const dyn = local.dyn orelse return .{ .layout_idx = local.layout_idx };
        return .{ .layout_idx = local.layout_idx, .dyn_desc = .some(dyn.desc), .dyn_storage = dyn.storage, .product = local.product };
    }

    pub fn toLocal(self: StoredLocal) Local {
        const desc = self.dyn_desc.get() orelse return .{ .layout_idx = self.layout_idx };
        return .{ .layout_idx = self.layout_idx, .dyn = .{ .desc = desc, .storage = self.dyn_storage }, .product = self.product };
    }
};

/// Registers one LIR local and returns its id.
pub fn addLocal(self: *Self, local: Local) Allocator.Error!LocalId {
    const idx = self.locals.len() + if (self.body_coordinator != null) self.body_prefix.locals else 0;
    try self.locals.ensureUnusedCapacity(self.allocator, 1);
    try self.local_names.ensureUnusedCapacity(self.allocator, 1);
    self.locals.appendAssumeCapacity(StoredLocal.fromLocal(local));
    self.local_names.appendAssumeCapacity(.none);
    return @fromBackingInt(@intCast(@as(u32, @intCast(idx))));
}

/// Number of stored LIR locals.
pub fn localCount(self: *const Self) usize {
    return self.locals.len() + if (self.body_coordinator != null) self.body_prefix.locals else 0;
}

/// Returns all stored LIR locals.
pub fn getLocals(self: *const Self) []const StoredLocal {
    return self.locals.unsafeRawItemsForView();
}

fn storedLocal(self: *const Self, id: LocalId) StoredLocal {
    const index = @backingInt(id);
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.locals) return coordinator.storedLocal(id);
        return self.locals.get(index - self.body_prefix.locals);
    }
    return self.locals.get(index);
}

/// Returns one stored LIR local.
pub fn getLocal(self: *const Self, id: LocalId) Local {
    return self.storedLocal(id).toLocal();
}

/// The descriptor and storage of a dynamic local, or null for any other.
pub fn localDyn(self: *const Self, id: LocalId) ?lir_defs.DynLocal {
    return self.storedLocal(id).toLocal().dyn;
}

/// How a field read of the dynamic product `source` addresses its field
/// (`LIR.ProductShape.positions`).
pub const DynFieldAccess = union(enum) {
    /// The field at this descriptor position.
    index: lir_defs.DynIndex,
    /// The rest of an open row's record: the record's own bytes, which the
    /// rest's descriptor reads with the fields the row names as padding.
    rest,
};

/// How the field read `field_index` of the dynamic value `source` addresses
/// its field.
pub fn dynFieldAccess(self: *const Self, source: LocalId, field_index: u32) DynFieldAccess {
    const product = self.storedLocal(source).product;
    if (product == .none) return .{ .index = .{ .immediate = field_index } };
    const shape = self.stmtRow(product);
    if (shape.positions.len == 0) return .{ .index = .{ .immediate = field_index } };
    if (field_index + 1 == shape.positions.len) return .rest;
    return .{ .index = .{ .local = GuardedList.at(self.getLocalSpan(shape.positions), field_index) } };
}

/// The layout of one stored LIR local.
pub fn localLayout(self: *const Self, id: LocalId) layout.Idx {
    return self.storedLocal(id).layout_idx;
}

/// Returns a mutable pointer to one stored LIR local.
pub fn getLocalPtr(self: *Self, id: LocalId) *StoredLocal {
    const index = @backingInt(id);
    if (self.body_coordinator != null and index < self.body_prefix.locals) {
        self.assertBodyMetadataImmutable();
    }
    return self.locals.getPtrImmediate(index - if (self.body_coordinator != null) self.body_prefix.locals else 0);
}

/// Stores local ids and returns the corresponding flat-storage span.
pub fn addLocalSpan(self: *Self, ids: []const LocalId) Allocator.Error!LocalSpan {
    return self.appendStoreSpan(LocalSpan, "local_ids", ids);
}

/// Resolves a local-id span to its stored slice.
pub fn getLocalSpan(self: *const Self, span: LocalSpan) StoreSpanBorrow(LocalId, "local_ids") {
    return self.borrowStoreSpan(LocalId, "local_ids", getLocalSpan, span);
}

/// Stores u64 values and returns the corresponding flat-storage span.
pub fn addU64Span(self: *Self, values: []const u64) Allocator.Error!U64Span {
    return self.appendStoreSpan(U64Span, "u64s", values);
}

/// Resolves a u64 span to its stored slice.
pub fn getU64Span(self: *const Self, span: U64Span) StoreSpanBorrow(u64, "u64s") {
    return self.borrowStoreSpan(u64, "u64s", getU64Span, span);
}

/// Stores u32 values and returns the corresponding flat-storage span.
pub fn addU32Span(self: *Self, values: []const u32) Allocator.Error!U32Span {
    return self.appendStoreSpan(U32Span, "u32s", values);
}

/// Resolves a u32 span to its stored slice.
pub fn getU32Span(self: *const Self, span: U32Span) StoreSpanBorrow(u32, "u32s") {
    return self.borrowStoreSpan(u32, "u32s", getU32Span, span);
}

/// The slots of parameter `position` that `proc_spec.rc_param_unread_slots`
/// names unread, as a span of slot numbers. Empty for a position with no
/// group; the caller decides whether the position is borrowed.
pub fn paramUnreadSlots(self: *const Self, proc_spec: LirProcSpec, position: usize) U32Span {
    const words = self.getU32Span(proc_spec.rc_param_unread_slots);
    var cursor: u32 = 0;
    while (cursor < words.len) {
        const count = GuardedList.at(words, cursor + 1);
        if (GuardedList.at(words, cursor) == position) {
            return .{ .start = proc_spec.rc_param_unread_slots.start + cursor + 2, .len = count };
        }
        cursor += 2 + count;
    }
    return .empty();
}

/// Intern the canonical erased-call argument layout for an ordered signature.
pub fn internErasedCallArgsPlan(
    self: *Self,
    layouts: *const layout.Store,
    arg_layouts: []const layout.Idx,
) Allocator.Error!ErasedCallArgsPlanId {
    const offsets = try self.allocator.alloc(u32, arg_layouts.len);
    defer self.allocator.free(offsets);
    const metrics = layout.erased_call_abi.plan(layouts, arg_layouts, offsets);

    const prefix_plans = if (self.body_coordinator) |coordinator|
        coordinator.erased_call_arg_plans.unsafeRawItemsForView()
    else
        &.{};
    for (prefix_plans, 0..) |existing, index| {
        const existing_offsets = if (self.body_coordinator) |coordinator|
            coordinator.u32s.unsafeRawItemsForView()[existing.offsets.start..][0..existing.offsets.len]
        else
            self.u32s.unsafeRawItemsForView()[existing.offsets.start..][0..existing.offsets.len];
        if (existing.size == metrics.size and
            existing.alignment == metrics.alignment and
            std.mem.eql(u32, existing_offsets, offsets))
        {
            return @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        }
    }
    for (self.erased_call_arg_plans.unsafeRawItemsForView(), 0..) |existing, suffix_index| {
        const suffix_start = existing.offsets.start - if (self.body_coordinator != null) self.body_prefix.u32s else 0;
        const existing_offsets = self.u32s.unsafeRawItemsForView()[suffix_start..][0..existing.offsets.len];
        if (existing.size == metrics.size and
            existing.alignment == metrics.alignment and
            std.mem.eql(u32, existing_offsets, offsets))
        {
            return @fromBackingInt(@intCast(@as(u32, @intCast(suffix_index + prefix_plans.len))));
        }
    }

    const id: ErasedCallArgsPlanId = @fromBackingInt(@intCast(@as(u32, @intCast(self.erased_call_arg_plans.len() + prefix_plans.len))));
    try self.erased_call_arg_plans.append(self.allocator, .{
        .offsets = try self.addU32Span(offsets),
        .size = metrics.size,
        .alignment = metrics.alignment,
    });
    return id;
}

/// Return an interned erased-call argument layout plan.
pub fn getErasedCallArgsPlan(self: *const Self, id: ErasedCallArgsPlanId) ErasedCallArgsPlan {
    const index = @backingInt(id);
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.erased_call_arg_plans) return coordinator.getErasedCallArgsPlan(id);
        return self.erased_call_arg_plans.get(index - self.body_prefix.erased_call_arg_plans);
    }
    return self.erased_call_arg_plans.get(index);
}

/// Return the number of interned erased-call argument layout plans.
pub fn erasedCallArgsPlanCount(self: *const Self) usize {
    return self.erased_call_arg_plans.len() + if (self.body_coordinator != null) self.body_prefix.erased_call_arg_plans else 0;
}

/// Borrow the ordered field offsets named by an erased-call argument layout plan.
pub fn getErasedCallArgOffsets(self: *const Self, plan: ErasedCallArgsPlan) StoreSpanBorrow(u32, "u32s") {
    return self.getU32Span(plan.offsets);
}

fn emptyStmtRows() StmtRowColumns {
    var columns: StmtRowColumns = undefined;
    inline for (0..stmt_row_column_count) |column| columns[column] = .empty;
    return columns;
}

fn stmtRowLengths(self: *const Self) [stmt_row_column_count]u32 {
    var lengths: [stmt_row_column_count]u32 = undefined;
    inline for (0..stmt_row_column_count) |column| lengths[column] = @intCast(self.stmtRowCount(column));
    return lengths;
}

fn ownStmtRowLengths(self: *const Self) [stmt_row_column_count]u32 {
    var lengths: [stmt_row_column_count]u32 = undefined;
    inline for (0..stmt_row_column_count) |column| lengths[column] = @intCast(self.stmt_rows[column].len());
    return lengths;
}

fn stmtRowPrefixFits(self: *const Self, prefix: BodyPrefix) bool {
    inline for (0..stmt_row_column_count) |column| {
        if (prefix.stmt_rows[column] > self.stmt_rows[column].len()) return false;
    }
    return true;
}

/// Number of rows in one out-of-line statement row column, including a body
/// worker's coordinator prefix.
pub fn stmtRowCount(self: *const Self, comptime column: usize) usize {
    return self.stmt_rows[column].len() + if (self.body_coordinator != null) self.body_prefix.stmt_rows[column] else 0;
}

/// Adds an immutable out-of-line statement row and returns its id.
pub fn addStmtRow(self: *Self, comptime T: type, row: T) Allocator.Error!lir_defs.StmtRowId(T) {
    const column = comptime stmtRowColumn(T);
    const index = self.stmtRowCount(column);
    // A row's id is its position plus one, which must fit in a `u32`.
    if (std.math.cast(u32, index + 1) == null) return error.OutOfMemory;
    try self.stmt_rows[column].append(self.allocator, row);
    return .fromPosition(@intCast(index));
}

/// Replace the out-of-line statement row `id` names, in place, so the
/// statement naming it stays within its procedure's body chunk. Only a
/// lowering that fixes a row's contents after its body is recorded uses it,
/// before any pass reads the row (design.md "Loop Step Slots").
pub fn replaceStmtRow(self: *Self, id: anytype, row: @TypeOf(id).Row) void {
    const Id = @TypeOf(id);
    comptime std.debug.assert(isStmtRowId(Id));
    std.debug.assert(id != .none);
    std.debug.assert(self.body_coordinator == null);
    const column = comptime stmtRowColumn(Id.Row);
    self.stmt_rows[column].getPtrImmediate(id.position()).* = row;
}

/// The out-of-line statement row `id` names, which must not be `none`.
pub fn stmtRow(self: *const Self, id: anytype) @TypeOf(id).Row {
    const Id = @TypeOf(id);
    comptime std.debug.assert(isStmtRowId(Id));
    std.debug.assert(id != .none);
    const column = comptime stmtRowColumn(Id.Row);
    const index = id.position();
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.stmt_rows[column]) return coordinator.stmtRow(id);
        return self.stmt_rows[column].get(index - self.body_prefix.stmt_rows[column]);
    }
    return self.stmt_rows[column].get(index);
}

/// The optional out-of-line statement row `id` names, or null for `none`.
pub fn optionalStmtRow(self: *const Self, id: anytype) ?@TypeOf(id).Row {
    if (id == .none) return null;
    return self.stmtRow(id);
}

/// The optional out-of-line statement row `id` names. `none` means every field
/// of the row has its default.
pub fn stmtRowOrDefault(self: *const Self, id: anytype) @TypeOf(id).Row {
    if (id == .none) return .{};
    return self.stmtRow(id);
}

/// Adds an optional out-of-line statement row, or names none when every field
/// of `row` has its default.
pub fn addOptionalStmtRow(self: *Self, comptime T: type, row: T) Allocator.Error!lir_defs.StmtRowId(T) {
    if (std.meta.eql(row, T{})) return .none;
    return self.addStmtRow(T, row);
}

/// Adds a row for a present optional value, or names none for null.
pub fn addStmtRowIfPresent(self: *Self, comptime T: type, value: ?T) Allocator.Error!lir_defs.StmtRowId(T) {
    return if (value) |row| self.addStmtRow(T, row) else .none;
}

/// The list-of-copies facts of a literal read: set only for a static data
/// read of a compile-time list of copies.
pub fn literalExtra(self: *const Self, value: lir_defs.LiteralValue) lir_defs.LiteralExtra {
    if (value != .static_data) return .{};
    return self.stmtRowOrDefault(value.static_data.copies);
}

/// Adds the compact form of a reference-count helper for an `incref`,
/// `decref`, or `free`.
pub fn addRcHelperRef(_: *Self, helper: lir_defs.RcHelper) Allocator.Error!lir_defs.RcHelperRef {
    return switch (helper) {
        .concrete => |concrete| .{ .concrete = concrete },
    };
}

/// The reference-count helper a compact helper names.
pub fn rcHelper(_: *const Self, helper: lir_defs.RcHelperRef) lir_defs.RcHelper {
    return switch (helper) {
        .concrete => |concrete| .{ .concrete = concrete },
    };
}

/// Adds the reference-count effect of a low-level operation.
pub fn addRcEffect(self: *Self, effect: lir_defs.LowLevel.RcEffect) Allocator.Error!lir_defs.StmtRowId(lir_defs.LowLevel.RcEffect) {
    const entry = try self.rc_effect_rows.getOrPut(self.allocator, effect);
    if (entry.found_existing) return entry.value_ptr.*;
    errdefer self.rc_effect_rows.removeByPtr(entry.key_ptr);
    entry.value_ptr.* = try self.addStmtRow(lir_defs.LowLevel.RcEffect, effect);
    return entry.value_ptr.*;
}

// Statement provenance API (design.md "Statement Provenance").
//
// `addCFStmt` and `replaceCFStmt` are the only statement-creation and
// statement-replacement entry points; every producer states the origin of the
// statement it creates. There is no ambient location state.

/// Appends a statement with its explicit provenance and returns its id.
pub fn addCFStmt(self: *Self, stmt: CFStmt, origin: StmtOrigin) Allocator.Error!CFStmtId {
    const idx = self.cf_stmts.len() + if (self.body_coordinator != null) self.body_prefix.cf_stmts else 0;
    if (idx >= lir_defs.max_cf_stmt_count) return error.OutOfMemory;
    try self.cf_stmts.ensureUnusedCapacity(self.allocator, 1);
    try self.cf_stmt_sources.ensureUnusedCapacity(self.allocator, 1);
    try self.cf_stmt_inline_scopes.ensureUnusedCapacity(self.allocator, 1);
    try self.cf_stmt_origin_kinds.ensureUnusedCapacity(self.allocator, 1);
    const source = try self.internStmtSource(.{ .loc = origin.loc, .region = origin.region });
    self.cf_stmts.appendAssumeCapacity(stmt);
    self.cf_stmt_sources.appendAssumeCapacity(source);
    self.cf_stmt_inline_scopes.appendAssumeCapacity(origin.inline_scope);
    self.cf_stmt_origin_kinds.appendAssumeCapacity(origin.kind.pack());
    self.noteStmtShapes(stmt);
    const id: CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(idx))));
    if (self.tail_call_builder) |builder| try builder.record(id, stmt);
    return id;
}

/// Replaces a statement and its provenance. A procedure rewrite records the
/// origin of a replaced coordinator-prefix statement in its private rows and
/// publishes it on commit; any other body worker's prefix metadata is
/// immutable, so it must restate a prefix statement's existing origin.
pub fn replaceCFStmt(self: *Self, id: CFStmtId, stmt: CFStmt, origin: StmtOrigin) Allocator.Error!void {
    const source = try self.internStmtSource(.{ .loc = origin.loc, .region = origin.region });
    self.getCFStmtPtr(id).* = stmt;
    const index = @backingInt(id);
    if (self.body_coordinator != null and index < self.body_prefix.cf_stmts) {
        if (self.proc_rewrite) |*rewrite| {
            const coordinator = self.body_coordinator.?;
            const private = rewrite.preparedStmt(self.body_prefix.cf_stmts, index) orelse
                base.invariant("{s}", .{"LirStore invariant violated: unprepared prefix mutation"});
            rewrite.cf_stmt_sources.mark(rewrite.chunks, coordinator, private, 1);
            rewrite.cf_stmt_sources.rows.getPtrImmediate(private).* = source;
            rewrite.cf_stmt_inline_scopes.mark(rewrite.chunks, coordinator, private, 1);
            rewrite.cf_stmt_inline_scopes.rows.getPtrImmediate(private).* = origin.inline_scope;
            rewrite.cf_stmt_origin_kinds.mark(rewrite.chunks, coordinator, private, 1);
            rewrite.cf_stmt_origin_kinds.rows.getPtrImmediate(private).* = origin.kind.pack();
        } else if (!std.meta.eql(self.stmtOrigin(id), origin)) self.assertBodyMetadataImmutable();
    } else {
        const own = index - if (self.body_coordinator != null) self.body_prefix.cf_stmts else 0;
        self.cf_stmt_sources.getPtrImmediate(own).* = source;
        self.cf_stmt_inline_scopes.getPtrImmediate(own).* = origin.inline_scope;
        self.cf_stmt_origin_kinds.getPtrImmediate(own).* = origin.kind.pack();
    }
    if (self.tail_call_builder) |builder| try builder.record(id, stmt);
}

/// Number of stored control-flow statements.
pub fn cfStmtCount(self: *const Self) usize {
    return self.cf_stmts.len() + if (self.body_coordinator != null) self.body_prefix.cf_stmts else 0;
}

/// Returns all stored control-flow statements.
pub fn getCFStmts(self: *const Self) []const CFStmt {
    return self.cf_stmts.unsafeRawItemsForView();
}

/// Returns the stored statement for the given id.
pub fn getCFStmt(self: *const Self, id: CFStmtId) CFStmt {
    self.verifyCFStmtId(id);
    const index = @backingInt(id);
    if (self.proc_rewrite) |*rewrite| {
        if (rewrite.cf_stmts.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, index)) |private| return rewrite.cf_stmts.rows.get(private);
        }
    }
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.cf_stmts) return coordinator.getCFStmt(id);
        return self.cf_stmts.get(index - self.body_prefix.cf_stmts);
    }
    return self.cf_stmts.get(index);
}

/// A read-only pointer to the stored statement for the given id, which stays
/// valid until a statement is next added or a rewrite next materializes. A
/// caller that only switches on the statement reads it through this instead of
/// copying the whole statement union out with `getCFStmt`.
pub fn getCFStmtImmediate(self: *const Self, id: CFStmtId) *const CFStmt {
    self.verifyCFStmtId(id);
    const index = @backingInt(id);
    if (self.proc_rewrite) |*rewrite| {
        if (rewrite.cf_stmts.owned()) {
            if (rewrite.preparedStmt(self.body_prefix.cf_stmts, index)) |private| return rewrite.cf_stmts.rows.getPtrConstImmediate(private);
        }
    }
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.cf_stmts) return coordinator.getCFStmtImmediate(id);
        return self.cf_stmts.getPtrConstImmediate(index - self.body_prefix.cf_stmts);
    }
    return self.cf_stmts.getPtrConstImmediate(index);
}

/// Returns a mutable pointer to the stored statement for the given id.
pub fn getCFStmtPtr(self: *Self, id: CFStmtId) *CFStmt {
    self.verifyCFStmtId(id);
    const index = @backingInt(id);
    if (self.body_coordinator != null and index < self.body_prefix.cf_stmts) {
        if (self.proc_rewrite) |*rewrite| {
            const private = rewrite.preparedStmt(self.body_prefix.cf_stmts, index) orelse
                base.invariant("{s}", .{"LirStore invariant violated: unprepared prefix mutation"});
            rewrite.cf_stmts.mark(rewrite.chunks, self.body_coordinator.?, private, 1);
            return rewrite.cf_stmts.rows.getPtrImmediate(private);
        }
        self.assertBodyMetadataImmutable();
    }
    return self.cf_stmts.getPtrImmediate(index - if (self.body_coordinator != null) self.body_prefix.cf_stmts else 0);
}

fn verifyCFStmtId(self: *const Self, id: CFStmtId) void {
    if (builtin.mode == .debug) {
        const idx = @backingInt(id);
        if (idx >= self.cfStmtCount()) {
            base.invariant(
                "LirStore invariant violated: statement id {d} exceeds statement storage len {d}",
                .{ idx, self.cfStmtCount() },
            );
        }
    }
}

/// Appends `target = op(args)` followed by `next`, with the op's own RC effect.
pub fn addLowLevelStmt(
    self: *Self,
    target: LocalId,
    op: lir_defs.LowLevel,
    args: []const LocalId,
    next: CFStmtId,
    origin: StmtOrigin,
) Allocator.Error!CFStmtId {
    return self.addCFStmt(.{ .assign_low_level = .{
        .target = target,
        .op = op,
        .rc_effect = try self.addRcEffect(op.rcEffect()),
        .args = try self.addLocalSpan(args),
        .next = next,
    } }, origin);
}

/// Appends `target = op` (a `dyn` statement) followed by `next`.
pub fn addDynStmt(
    self: *Self,
    target: ?LocalId,
    op: lir_defs.DynOp,
    next: CFStmtId,
    origin: StmtOrigin,
) Allocator.Error!CFStmtId {
    return self.addCFStmt(.{ .dyn = .{
        .target = target,
        .data = try self.addStmtRow(lir_defs.DynOp, op),
        .next = next,
    } }, origin);
}

/// Appends switch branches and returns the corresponding flat-storage span.
pub fn addCFSwitchBranches(self: *Self, branches: []const CFSwitchBranch) Allocator.Error!CFSwitchBranchSpan {
    return self.appendStoreSpan(CFSwitchBranchSpan, "cf_switch_branches", branches);
}

/// Resolves a switch-branch span to its stored slice.
pub fn getCFSwitchBranches(self: *const Self, span: CFSwitchBranchSpan) StoreSpanBorrow(CFSwitchBranch, "cf_switch_branches") {
    return self.borrowRewritableStoreSpan(CFSwitchBranch, "cf_switch_branches", getCFSwitchBranches, span);
}

/// Resolves a switch-branch span to its stored mutable slice.
pub fn getCFSwitchBranchesMut(self: *Self, span: CFSwitchBranchSpan) StoreSpanBorrowMut(CFSwitchBranch, "cf_switch_branches") {
    return self.borrowStoreSpanMut(CFSwitchBranch, "cf_switch_branches", span);
}

/// Appends string-match steps and returns the corresponding flat-storage span.
pub fn addStrMatchSteps(self: *Self, steps: []const StrMatchStep) Allocator.Error!StrMatchStepSpan {
    return self.appendStoreSpan(StrMatchStepSpan, "str_match_steps", steps);
}

/// Resolves a string-match-step span to its stored slice.
pub fn getStrMatchSteps(self: *const Self, span: StrMatchStepSpan) StoreSpanBorrow(StrMatchStep, "str_match_steps") {
    return self.borrowStoreSpan(StrMatchStep, "str_match_steps", getStrMatchSteps, span);
}

/// Appends string-match arms and returns the corresponding flat-storage span.
pub fn addStrMatchArms(self: *Self, arms: []const StrMatchArm) Allocator.Error!StrMatchArmSpan {
    return self.appendStoreSpan(StrMatchArmSpan, "str_match_arms", arms);
}

/// Resolves a string-match-arm span to its stored slice.
pub fn getStrMatchArms(self: *const Self, span: StrMatchArmSpan) StoreSpanBorrow(StrMatchArm, "str_match_arms") {
    return self.borrowRewritableStoreSpan(StrMatchArm, "str_match_arms", getStrMatchArms, span);
}

/// Resolves a string-match-arm span to its stored mutable slice.
pub fn getStrMatchArmsMut(self: *Self, span: StrMatchArmSpan) StoreSpanBorrowMut(StrMatchArm, "str_match_arms") {
    return self.borrowStoreSpanMut(StrMatchArm, "str_match_arms", span);
}

/// Appends join-point entries and returns the corresponding flat-storage span.
pub fn addJoinPointSpan(self: *Self, join_points: []const JoinPoint) Allocator.Error!JoinPointSpan {
    return self.appendStoreSpan(JoinPointSpan, "join_points", join_points);
}

/// Resolves a join-point span to its stored slice.
pub fn getJoinPointSpan(self: *const Self, span: JoinPointSpan) StoreSpanBorrow(JoinPoint, "join_points") {
    return self.borrowRewritableStoreSpan(JoinPoint, "join_points", getJoinPointSpan, span);
}

/// Resolves a join-point span to its stored mutable slice.
pub fn getJoinPointSpanMut(self: *Self, span: JoinPointSpan) StoreSpanBorrowMut(JoinPoint, "join_points") {
    return self.borrowStoreSpanMut(JoinPoint, "join_points", span);
}

/// Appends a proc specification and returns its id.
pub fn addProcSpec(self: *Self, proc: LirProcSpec, loc: base.SourceLoc) Allocator.Error!LirProcSpecId {
    self.assertBodyMetadataImmutable();
    const idx = self.proc_specs.len();
    // A procedure created with a body was built from statements this store
    // has accumulated shapes for; a placeholder is overwritten exactly when
    // its body is lowered.
    var spec = proc;
    if (spec.body != .none) spec.shapes = spec.shapes.merged(self.shapes);
    try self.proc_specs.append(self.allocator, spec);
    try self.proc_locs.append(self.allocator, loc);
    try self.proc_debug_names.append(self.allocator, base.StringLiteral.Idx.none);
    return @fromBackingInt(@intCast(@as(u32, @intCast(idx))));
}

/// Record the statement-level procedure shapes one appended statement implies.
pub fn noteStmtShapes(self: *Self, stmt: CFStmt) void {
    switch (stmt) {
        .assign_call => |call| {
            // Only a tail-call builder names the procedure a statement belongs
            // to; without one, any direct call may be a call to itself.
            const may_call_self = if (self.tail_call_builder) |builder| builder.proc == call.proc else true;
            if (may_call_self) self.shapes.self_call = true;
            const result_layout = self.getLocal(call.target).layout_idx;
            if (result_layout == .str) self.shapes.str_call = true;
            if (result_layout.isInterned()) self.shapes.interned_call_result = true;
        },
        .join => |join| {
            const params = self.getLocalSpan(join.params);
            for (0..GuardedList.borrowLen(params)) |index| {
                self.shapes.join_param = true;
                const param_layout = self.getLocal(GuardedList.at(params, index)).layout_idx;
                if (param_layout == .zst or param_layout.isInterned()) self.shapes.join_aggregate_param = true;
            }
        },
        .assign_literal => |assign| switch (assign.value) {
            .static_data, .bytes_literal => self.shapes.static_literal = true,
            .str_literal => self.shapes.str_literal = true,
            .i128_literal, .dec_literal => self.shapes.wide_literal = true,
            .i64_literal, .f64_literal, .f32_literal, .proc_ref => {},
        },
        .assign_low_level => |assign| {
            if (assign.op == .box_box) self.shapes.box_box = true;
            if (CheckedArithmetic.isFamily(assign.op)) self.shapes.checked_arithmetic = true;
            if (assign.op == .num_div_by_checked or assign.op == .num_div_trunc_by_checked or assign.op == .num_rem_by_checked or assign.op == .num_mod_by_checked) self.shapes.checked_division = true;
            if (assign.op == .simd_concat_shift_bytes) self.shapes.simd_concat_shift = true;
            if (isLiteralOperandCandidate(assign.op)) self.shapes.literal_operand_arithmetic = true;
            if (assign.op == .num_is_eq or assign.op == .num_is_lt or assign.op == .num_is_lte or assign.op == .num_is_gt or assign.op == .num_is_gte) {
                const args = self.getLocalSpan(assign.args);
                if (GuardedList.borrowLen(args) != 0) {
                    const operand_layout = self.getLocal(GuardedList.at(args, 0)).layout_idx;
                    if (operand_layout == .u8 or operand_layout == .u16 or operand_layout == .u32 or operand_layout == .u64) self.shapes.unsigned_compare = true;
                }
            }
        },
        .switch_stmt => self.shapes.switch_stmt = true,
        .assign_struct => self.shapes.struct_build = true,
        .assign_tag => self.shapes.tag_build = true,
        // A type table word is static data.
        .dyn => |dyn| {
            const row = self.stmtRow(dyn.data);
            if (row == .table_entry) self.shapes.static_literal = true;
            if (row == .call_erased) self.shapes.erased_call = true;
            if (row == .closure or row == .erased_slot) self.shapes.erased_pack = true;
        },
        .assign_call_erased => self.shapes.erased_call = true,
        .assign_packed_erased_fn => self.shapes.erased_pack = true,
        .init_uninitialized,
        .assign_ref,
        .assign_list,
        .store_struct,
        .store_tag,
        .set_local,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .jump,
        .ret,
        .crash,
        => {},
    }
}

/// Number of stored proc specifications.
pub fn procSpecCount(self: *const Self) usize {
    return self.proc_specs.len() + if (self.body_coordinator != null) self.body_prefix.proc_specs else 0;
}

/// Number of rows in the proc debug-name column.
pub fn procDebugNameCount(self: *const Self) usize {
    return self.proc_debug_names.len();
}

/// Returns the stored proc specification for the given id.
pub fn getProcSpec(self: *const Self, idx: LirProcSpecId) LirProcSpec {
    const index = @backingInt(idx);
    if (self.proc_rewrite) |*rewrite| {
        if (idx == rewrite.proc_id) return rewrite.proc;
    }
    if (self.body_coordinator) |coordinator| return coordinator.getProcSpec(idx);
    return self.proc_specs.get(index);
}

/// Updates the body for a stored proc specification.
pub fn setProcSpecBody(self: *Self, idx: LirProcSpecId, body: ?CFStmtId) void {
    const proc = self.getProcSpecPtr(idx);
    proc.body = .of(body);
    proc.shapes = proc.shapes.merged(self.shapes);
}

/// Updates body and final join points after all fallible/appending work has completed.
pub fn setProcSpecBodyAndJoinPoints(self: *Self, idx: LirProcSpecId, body: ?CFStmtId, join_points: JoinPointSpan) void {
    const proc = self.getProcSpecPtr(idx);
    proc.body = .of(body);
    proc.join_points = join_points;
    proc.shapes = proc.shapes.merged(self.shapes);
}

/// A read-only pointer to the stored procedure specification, valid until a
/// procedure is next added or a rewrite next materializes. A caller that reads
/// a field or two goes through this instead of copying the whole
/// specification out with `getProcSpec`.
pub fn getProcSpecImmediate(self: *const Self, idx: LirProcSpecId) *const LirProcSpec {
    if (self.proc_rewrite) |*rewrite| {
        if (idx == rewrite.proc_id) return &rewrite.proc;
    }
    if (self.body_coordinator) |coordinator| return coordinator.getProcSpecImmediate(idx);
    return self.proc_specs.getPtrConstImmediate(@backingInt(idx));
}

/// Returns a mutable pointer to the stored proc specification for the given id.
pub fn getProcSpecPtr(self: *Self, idx: LirProcSpecId) *LirProcSpec {
    if (self.proc_rewrite) |*rewrite| {
        if (idx == rewrite.proc_id) return &rewrite.proc;
    }
    self.assertBodyMetadataImmutable();
    return self.proc_specs.getPtrImmediate(@backingInt(idx));
}

/// Returns all stored proc specifications.
pub fn getProcSpecs(self: *const Self) []const LirProcSpec {
    return self.proc_specs.unsafeRawItemsForView();
}

test "procedure rewrite shards preserve frozen prefixes and relocate ordered commits" {
    const allocator = std.testing.allocator;
    var coordinator = Self.init(allocator);
    defer coordinator.deinit();
    const old_local = try coordinator.addLocal(.{ .layout_idx = .u64 });
    const first_mark = coordinator.bodyMark();
    const ret = try coordinator.addCFStmt(.{ .ret = .{ .value = old_local } }, .test_fixture);
    const branches = try coordinator.addCFSwitchBranches(&.{.{ .value = 0, .body = ret }});
    const root = try coordinator.addCFStmt(.{ .switch_stmt = .{
        .cond = old_local,
        .branches = branches,
        .default_branch = ret,
    } }, .test_fixture);
    const joins = try coordinator.addJoinPointSpan(&.{.{
        .id = @fromBackingInt(@intCast(77)),
        .params = .empty(),
        .body = ret,
    }});
    const first = try coordinator.addProcSpec(.{
        .identity = lir_defs.ProcIdentity.forTest(@intCast(coordinator.procSpecCount())),
        .name = coordinator.freshSyntheticSymbol(),
        .args = .empty(),
        .ret_layout = .u64,
        .body = .some(root),
        .join_points = joins,
    }, .none);
    try coordinator.recordBodyChunk(first, first_mark);
    const second_mark = coordinator.bodyMark();
    const other_ret = try coordinator.addCFStmt(.{ .ret = .{ .value = old_local } }, .test_fixture);
    const second = try coordinator.addProcSpec(.{
        .identity = lir_defs.ProcIdentity.forTest(@intCast(coordinator.procSpecCount())),
        .name = coordinator.freshSyntheticSymbol(),
        .args = .empty(),
        .ret_layout = .u64,
        .body = .some(other_ret),
    }, .none);
    try coordinator.recordBodyChunk(second, second_mark);
    // Unrelated prefix size must not determine per-worker owned storage.
    for (0..10000) |_| _ = try coordinator.addCFStmt(.{ .ret = .{ .value = old_local } }, .test_fixture);
    var a = try coordinator.cloneForProcRewrite(allocator, first);
    defer a.deinit();
    var b = try coordinator.cloneForProcRewrite(allocator, second);
    defer b.deinit();
    try std.testing.expectEqual(@as(usize, 2), a.proc_rewrite.?.cf_stmts.rows.len());
    try std.testing.expectEqual(@as(usize, 1), b.proc_rewrite.?.cf_stmts.rows.len());
    try std.testing.expectEqual(@as(usize, 0), a.cf_stmts.len());
    try std.testing.expect(!a.procRewriteChanged());
    _ = a.getCFStmtPtr(ret);
    _ = a.getProcSpecPtr(first);
    try std.testing.expect(!a.procRewriteChanged());
    const local_a = try a.addLocal(.{ .layout_idx = .u64 });
    const appended_a = try a.addCFStmt(.{ .ret = .{ .value = local_a } }, .test_fixture);
    const span_a = try a.addLocalSpan(&.{local_a});
    a.getCFStmtPtr(ret).* = .{ .assign_call = .{
        .target = local_a,
        .proc = first,
        .args = span_a,
        .next = appended_a,
        .tail_call = .site(appended_a),
    } };
    GuardedList.atPtr(a.getCFSwitchBranchesMut(branches), 0).body = appended_a;
    GuardedList.atPtr(a.getJoinPointSpanMut(joins), 0).params = span_a;
    a.getProcSpecPtr(first).body = .some(appended_a);
    a.getProcSpecPtr(first).frame_locals = span_a;
    a.getProcSpecPtr(first).tail_calls = .some(.{ .head = appended_a });
    a.getProcSpecPtr(first).tail_transform = .tce;
    const local_b = try b.addLocal(.{ .layout_idx = .u64 });
    const appended_b = try b.addCFStmt(.{ .ret = .{ .value = local_b } }, .test_fixture);
    const span_b = try b.addLocalSpan(&.{local_b});
    b.getCFStmtPtr(other_ret).* = .{ .assign_call = .{
        .target = local_b,
        .proc = second,
        .args = span_b,
        .next = appended_b,
    } };
    b.getProcSpecPtr(second).body = .some(appended_b);
    b.getProcSpecPtr(second).frame_locals = span_b;
    try std.testing.expectEqual(root, coordinator.getProcSpec(first).body.get().?);
    try std.testing.expectEqual(old_local, coordinator.getCFStmt(ret).ret.value);
    try std.testing.expectEqual(ret, GuardedList.at(coordinator.getCFSwitchBranches(branches), 0).body);
    try std.testing.expectEqual(appended_a, GuardedList.at(a.getCFSwitchBranches(branches), 0).body);
    try std.testing.expectEqual(other_ret, a.getProcSpec(second).body.get().?);
    try std.testing.expect(a.procRewriteChanged());
    try std.testing.expect(b.procRewriteChanged());
    try coordinator.commitProcRewriteWithJoinRelocation(&a, null);
    try coordinator.commitProcRewriteWithJoinRelocation(&b, null);
    const committed_a = coordinator.getProcSpec(first);
    const committed_b = coordinator.getProcSpec(second);
    try std.testing.expectEqual(appended_a, committed_a.body.get().?);
    try std.testing.expectEqual(@backingInt(appended_b) + 1, @backingInt(committed_b.body.get().?));
    try std.testing.expectEqual(committed_a.body.get().?, coordinator.getCFStmt(ret).assign_call.next);
    try std.testing.expectEqual(committed_a.body.get().?, coordinator.getCFStmt(ret).assign_call.tail_call.next().?);
    try std.testing.expectEqual(committed_a.body.get().?, committed_a.tail_calls.get().?.head);
    try std.testing.expectEqual(lir_defs.TailTransform.tce, committed_a.tail_transform);
    try std.testing.expectEqual(committed_a.frame_locals, coordinator.getCFStmt(ret).assign_call.args);
    try std.testing.expectEqual(committed_a.frame_locals, GuardedList.at(coordinator.getJoinPointSpan(joins), 0).params);
    try std.testing.expectEqual(@backingInt(local_b) + 1, @backingInt(coordinator.getCFStmt(other_ret).assign_call.target));
    try std.testing.expectEqual(coordinator.getCFStmt(other_ret).assign_call.target, GuardedList.at(coordinator.getLocalSpan(committed_b.frame_locals), 0));
    try std.testing.expectEqual(committed_b.frame_locals, coordinator.getCFStmt(other_ret).assign_call.args);
    try std.testing.expectEqual(committed_b.body.get().?, coordinator.getCFStmt(other_ret).assign_call.next);
    // Each commit's suffix became the procedure's next chunk.
    const chunks_a = coordinator.procBodyChunks(first);
    try std.testing.expectEqual(@as(usize, 2), chunks_a.len);
    try std.testing.expectEqual(lir_defs.RowRange{ .start = @backingInt(committed_a.body.get().?), .len = 1 }, chunks_a[1].cf_stmts);
    const chunks_b = coordinator.procBodyChunks(second);
    try std.testing.expectEqual(@as(usize, 2), chunks_b.len);
    try std.testing.expectEqual(lir_defs.RowRange{ .start = @backingInt(other_ret), .len = 1 }, chunks_b[0].cf_stmts);
    try std.testing.expectEqual(lir_defs.RowRange{ .start = @backingInt(committed_b.body.get().?), .len = 1 }, chunks_b[1].cf_stmts);
    coordinator.releaseBodyChunks();
    try std.testing.expectEqual(@as(usize, 0), coordinator.procBodyChunks(first).len);
}

test "procedure rewrite relocates only generated joins across simultaneous shards" {
    const allocator = std.testing.allocator;
    var coordinator = Self.init(allocator);
    defer coordinator.deinit();
    const source: lir_defs.JoinPointId = @fromBackingInt(@intCast(99));
    const fresh: lir_defs.JoinPointId = @fromBackingInt(@intCast(100));
    var procs: [2]LirProcSpecId = undefined;
    var roots: [2]CFStmtId = undefined;
    var old_spans: [2]JoinPointSpan = undefined;
    for (0..2) |i| {
        const mark = coordinator.bodyMark();
        roots[i] = try coordinator.addCFStmt(.{ .jump = .{ .target = source } }, .test_fixture);
        old_spans[i] = try coordinator.addJoinPointSpan(&.{.{ .id = source, .params = .empty(), .body = roots[i] }});
        procs[i] = try coordinator.addProcSpec(.{
            .identity = lir_defs.ProcIdentity.forTest(@intCast(i)),
            .name = coordinator.freshSyntheticSymbol(),
            .args = .empty(),
            .ret_layout = .zst,
            .body = .some(roots[i]),
            .join_points = old_spans[i],
        }, .none);
        try coordinator.recordBodyChunk(procs[i], mark);
    }
    var a = try coordinator.cloneForProcRewrite(allocator, procs[0]);
    defer a.deinit();
    var b = try coordinator.cloneForProcRewrite(allocator, procs[1]);
    defer b.deinit();
    for ([_]*Self{ &a, &b }, 0..) |worker, i| {
        const external = try worker.addCFStmt(.{ .jump = .{ .target = source } }, .test_fixture);
        const clone_jump = try worker.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(@intCast(101)) } }, .test_fixture);
        const clone = try worker.addCFStmt(.{ .join = .{
            .id = @fromBackingInt(@intCast(101)),
            .params = .empty(),
            .body = external,
            .remainder = clone_jump,
        } }, .test_fixture);
        const destination = try worker.addCFStmt(.{ .join = .{
            .id = fresh,
            .params = .empty(),
            .body = clone,
            .remainder = external,
        } }, .test_fixture);
        worker.getCFStmtPtr(roots[i]).jump.target = fresh;
        // An old join row can point to generated statements without changing identity.
        GuardedList.atPtr(worker.getJoinPointSpanMut(old_spans[i]), 0).body = destination;
        worker.getProcSpecPtr(procs[i]).body = .some(destination);
        worker.getProcSpecPtr(procs[i]).join_points = try worker.addJoinPointSpan(&.{
            .{ .id = source, .params = .empty(), .body = external },
            .{ .id = fresh, .params = .empty(), .body = clone },
            .{ .id = @fromBackingInt(@intCast(101)), .params = .empty(), .body = external },
        });
    }
    try std.testing.expectEqualDeep(a.body_prefix, b.body_prefix);
    for ([_]*Self{ &a, &b }, 0..) |worker, i| {
        // Each worker explicitly allocated two IDs from the same phase boundary.
        const offset: u32 = @intCast(i * 2);
        try coordinator.commitProcRewriteWithJoinRelocation(worker, .{ .first_fresh = 100, .offset = offset });
        const proc = coordinator.getProcSpec(procs[i]);
        const destination = coordinator.getCFStmt(proc.body.get().?).join;
        const clone = coordinator.getCFStmt(destination.body).join;
        try std.testing.expectEqual(100 + offset, @backingInt(destination.id));
        try std.testing.expectEqual(101 + offset, @backingInt(clone.id));
        try std.testing.expectEqual(clone.id, coordinator.getCFStmt(clone.remainder).jump.target);
        try std.testing.expectEqual(source, coordinator.getCFStmt(clone.body).jump.target);
        try std.testing.expectEqual(source, coordinator.getCFStmt(destination.remainder).jump.target);
        try std.testing.expectEqual(destination.id, coordinator.getCFStmt(roots[i]).jump.target);
        const old = GuardedList.at(coordinator.getJoinPointSpan(old_spans[i]), 0);
        try std.testing.expectEqual(source, old.id);
        try std.testing.expectEqual(proc.body.get().?, old.body);
        const joins = coordinator.getJoinPointSpan(proc.join_points);
        try std.testing.expectEqual(source, GuardedList.at(joins, 0).id);
        try std.testing.expectEqual(destination.id, GuardedList.at(joins, 1).id);
        try std.testing.expectEqual(clone.id, GuardedList.at(joins, 2).id);
    }
}

test "procedure rewrite prepares tail chains and overlapping arm spans" {
    const allocator = std.testing.allocator;
    var coordinator = Self.init(allocator);
    defer coordinator.deinit();
    const local = try coordinator.addLocal(.{ .layout_idx = .str });
    const mark = coordinator.bodyMark();
    const ret = try coordinator.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const proc = try coordinator.addProcSpec(.{
        .identity = lir_defs.ProcIdentity.forTest(@intCast(coordinator.procSpecCount())),
        .name = coordinator.freshSyntheticSymbol(),
        .args = .empty(),
        .ret_layout = .str,
    }, .none);
    const tail = try coordinator.addCFStmt(.{ .assign_call = .{
        .target = local,
        .proc = proc,
        .args = .empty(),
        .next = ret,
        .tail_call = .site(null),
    } }, .test_fixture);
    const head = try coordinator.addCFStmt(.{ .assign_call = .{
        .target = local,
        .proc = proc,
        .args = .empty(),
        .next = ret,
        .tail_call = .site(tail),
    } }, .test_fixture);
    const text = try coordinator.insertString("prefix");
    const arm: StrMatchArm = .{
        .prefix = .{ .backing = text, .offset = 0, .len = 6 },
        .steps = .empty(),
        .end = .exact,
        .on_match = ret,
    };
    const arms = try coordinator.addStrMatchArms(&.{ arm, arm });
    const subset: StrMatchArmSpan = .{ .start = arms.start + 1, .len = 1 };
    const nested = try coordinator.addCFStmt(.{ .str_match_set = .{
        .source = local,
        .arms = subset,
        .on_miss = ret,
    } }, .test_fixture);
    const root = try coordinator.addCFStmt(.{ .str_match_set = .{
        .source = local,
        .arms = arms,
        .on_miss = nested,
    } }, .test_fixture);
    coordinator.getProcSpecPtr(proc).body = .some(root);
    coordinator.getProcSpecPtr(proc).tail_calls = .some(.{ .head = head });
    try coordinator.recordBodyChunk(proc, mark);
    var worker = try coordinator.cloneForProcRewrite(allocator, proc);
    defer worker.deinit();
    // The one chunk holds the statements the body reaches through the tail
    // chain and both arm spans.
    try std.testing.expectEqual(@as(u32, 5), worker.procRewriteStatementCount());
    try std.testing.expectEqual(lir_defs.RowRange{ .start = @backingInt(ret), .len = 5 }, worker.procRewriteChunks()[0].cf_stmts);
    try std.testing.expectEqual(@as(usize, 2), worker.proc_rewrite.?.str_match_arms.rows.len());
    const appended = try worker.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    GuardedList.atPtr(worker.getStrMatchArmsMut(subset), 0).on_match = appended;
    worker.getCFStmtPtr(tail).assign_call.tail_call = .site(appended);
    try std.testing.expectEqual(appended, GuardedList.at(worker.getStrMatchArms(arms), 1).on_match);
    try std.testing.expectEqual(ret, GuardedList.at(coordinator.getStrMatchArms(arms), 1).on_match);
    try std.testing.expect(coordinator.getCFStmt(tail).assign_call.tail_call.next() == null);
    try coordinator.commitProcRewriteWithJoinRelocation(&worker, null);
    try std.testing.expectEqual(appended, GuardedList.at(coordinator.getStrMatchArms(arms), 1).on_match);
    try std.testing.expectEqual(appended, coordinator.getCFStmt(tail).assign_call.tail_call.next().?);
}

test "procedure rewrite allocation failures leave coordinator unchanged" {
    const Helper = struct {
        fn run(allocator: Allocator) (AppendBodyError || error{TestExpectedEqual})!void {
            var coordinator = Self.init(allocator);
            defer coordinator.deinit();
            const local = try coordinator.addLocal(.{ .layout_idx = .u64 });
            const mark = coordinator.bodyMark();
            const ret = try coordinator.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
            const proc = try coordinator.addProcSpec(.{
                .identity = lir_defs.ProcIdentity.forTest(@intCast(coordinator.procSpecCount())),
                .name = coordinator.freshSyntheticSymbol(),
                .args = .empty(),
                .ret_layout = .u64,
                .body = .some(ret),
            }, .none);
            try coordinator.recordBodyChunk(proc, mark);
            const prefix = coordinator.captureBodyPrefix();
            const metadata = coordinator.getProcSpec(proc);
            var worker = try coordinator.cloneForProcRewrite(allocator, proc);
            defer worker.deinit();
            var appended = ret;
            for (0..100) |_| {
                const new_local = try worker.addLocal(.{ .layout_idx = .u64 });
                appended = try worker.addCFStmt(.{ .ret = .{ .value = new_local } }, .test_fixture);
            }
            worker.getCFStmtPtr(ret).* = .{ .init_uninitialized = .{ .target = local, .next = appended } };
            worker.getProcSpecPtr(proc).body = .some(appended);
            worker.getProcSpecPtr(proc).tail_calls = .some(.{ .head = appended });
            worker.getProcSpecPtr(proc).join_points = try worker.addJoinPointSpan(&.{.{
                .id = @fromBackingInt(@intCast(100)),
                .params = .empty(),
                .body = appended,
            }});
            coordinator.commitProcRewriteWithJoinRelocation(&worker, .{ .first_fresh = 100, .offset = 2 }) catch |err| {
                try std.testing.expectEqualDeep(prefix, coordinator.captureBodyPrefix());
                try std.testing.expectEqualDeep(metadata, coordinator.getProcSpec(proc));
                try std.testing.expectEqual(local, coordinator.getCFStmt(ret).ret.value);
                return err;
            };
            try std.testing.expectEqual(appended, coordinator.getProcSpec(proc).body.get().?);
            try std.testing.expectEqual(appended, coordinator.getProcSpec(proc).tail_calls.get().?.head);
        }
    };
    // Heap-layout dependent remaps would vary the allocation count between runs.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), Helper.run, .{});
}

test "body shard rejects generated symbol identities" {
    var coordinator = Self.init(std.testing.allocator);
    defer coordinator.deinit();
    var worker = try coordinator.cloneForBodyShard(std.testing.allocator);
    defer worker.deinit();
    const prefix = worker.captureBodyPrefix();
    // Even a bypass of the public symbol allocator must fail at the handoff
    // boundary; symbol identities have no body-shard relocation domain.
    worker.next_synthetic_symbol += 1;
    try std.testing.expectError(error.UnsupportedShardMetadata, worker.captureBodyShard(prefix));
}

test "body shard appends after its coordinator allocated a symbol" {
    var coordinator = Self.init(std.testing.allocator);
    defer coordinator.deinit();
    const local = try coordinator.addLocal(.{ .layout_idx = .zst });
    var worker = try coordinator.cloneForBodyShard(std.testing.allocator);
    defer worker.deinit();
    const prefix = worker.captureBodyPrefix();
    const root = try worker.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    _ = coordinator.freshSyntheticSymbol();
    const appended = try coordinator.appendBodyShard(try worker.captureBodyShard(prefix), root, .empty(), null);
    try std.testing.expect(coordinator.getCFStmtImmediate(appended.root.?).* == .ret);
}

test "body shard preserves a trailing coordinator empty literal backing index" {
    var coordinator = Self.init(std.testing.allocator);
    defer coordinator.deinit();
    const literal = try coordinator.insertStringView("", 0, 0);

    var worker = try coordinator.cloneForBodyShard(std.testing.allocator);
    defer worker.deinit();
    try std.testing.expectEqualStrings("", worker.getString(literal.backing));
    const local = try worker.addLocal(.{ .layout_idx = .str });
    const ret = try worker.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const root = try worker.addCFStmt(.{ .assign_literal = .{
        .target = local,
        .value = .{ .str_literal = literal },
        .next = ret,
    } }, .test_fixture);
    const shard = try worker.captureBodyShard(worker.captureBodyPrefix());

    // An earlier commit advanced the destination, but this backing belongs to the frozen prefix.
    _ = try coordinator.insertString("x");
    const appended = try coordinator.appendBodyShard(shard, root, .empty(), null);
    const relocated = coordinator.getCFStmt(appended.root.?).assign_literal.value.str_literal;
    try std.testing.expectEqual(literal.backing, relocated.backing);
}

test "body shard relocates nonzero local and body suffixes" {
    var coordinator = Self.init(std.testing.allocator);
    defer coordinator.deinit();
    const global = try coordinator.addLocal(.{ .layout_idx = .zst });
    _ = try coordinator.addLocalSpan(&.{global});
    const coordinator_name = try coordinator.insertString("coordinator");
    const body_inline_scope = try coordinator.addInlineScope(.{
        .source_identity = lir_defs.ProcIdentity.forTest(123),
        .copies_site_code = false,
        .source_name = coordinator_name,
        .source_loc = .{ .file = .some(1), .line = 2, .column = 3 },
        .call_site = .{ .file = .some(4), .line = 5, .column = 6 },
        .parent = .none,
    });

    var worker = try coordinator.cloneForBodyShard(std.testing.allocator);
    defer worker.deinit();
    const prefix = worker.captureBodyPrefix();
    try std.testing.expectEqual(@as(u32, 0), prefix.cf_stmts);
    try std.testing.expectEqual(@as(u32, 1), prefix.locals);

    const body_local = try worker.addLocal(.{ .layout_idx = .zst });
    try worker.setLocalName(body_local, "body_local");
    const body_name = worker.getLocalNameRaw(body_local);
    const worker_inline_scope = try worker.addInlineScope(.{
        .source_identity = lir_defs.ProcIdentity.forTest(456),
        .copies_site_code = false,
        .source_name = body_name,
        .source_loc = .{ .file = .some(2), .line = 3, .column = 4 },
        .call_site = .{ .file = .some(5), .line = 6, .column = 7 },
        .parent = body_inline_scope,
    });
    const frame = try worker.addLocalSpan(&.{ body_local, global });
    const masks = try worker.addU64Span(&.{9});
    const offsets = try worker.addU32Span(&.{ 0, 8 });
    try worker.erased_call_arg_plans.append(worker.allocator, .{
        .offsets = offsets,
        .size = 16,
        .alignment = 8,
    });
    const body_loc: base.SourceLoc = .{ .file = .some(7), .line = 8, .column = 9 };
    const body_region = base.Region.from_raw_offsets(10, 20);
    const ret = try worker.addCFStmt(.{ .ret = .{ .value = body_local } }, .{
        .loc = body_loc,
        .region = body_region,
        .inline_scope = worker_inline_scope,
        .kind = .source,
    });
    const branches = try worker.addCFSwitchBranches(&.{.{ .value = 1, .body = ret }});
    const steps = try worker.addStrMatchSteps(&.{.{
        .capture = .{ .view = body_local },
        .delimiter = .{ .backing = body_name, .offset = 0, .len = 4 },
    }});
    const arms = try worker.addStrMatchArms(&.{.{
        .prefix = .{ .backing = .none, .offset = 0, .len = 0 },
        .steps = steps,
        .end = .exact,
        .on_match = ret,
    }});
    const join_points = try worker.addJoinPointSpan(&.{.{
        .id = @fromBackingInt(@intCast(7)),
        .params = frame,
        .body = ret,
    }});

    const shard = try worker.captureBodyShard(prefix);
    // Give every destination body space a nonzero base.
    const destination_local = try coordinator.addLocal(.{ .layout_idx = .zst });
    _ = try coordinator.addLocalSpan(&.{destination_local});
    _ = try coordinator.addU64Span(&.{3});
    _ = try coordinator.addU32Span(&.{4});
    const destination_stmt = try coordinator.addCFStmt(.{ .ret = .{ .value = destination_local } }, .test_fixture);
    _ = try coordinator.addCFSwitchBranches(&.{.{ .value = 0, .body = destination_stmt }});
    _ = try coordinator.addStrMatchSteps(&.{.{
        .capture = .discard,
        .delimiter = .{ .backing = .none, .offset = 0, .len = 0 },
    }});
    _ = try coordinator.addStrMatchArms(&.{.{
        .prefix = .{ .backing = .none, .offset = 0, .len = 0 },
        .steps = .{ .start = 0, .len = 1 },
        .end = .tail,
        .on_match = destination_stmt,
    }});
    _ = try coordinator.addJoinPointSpan(&.{.{ .id = @fromBackingInt(@intCast(99)), .params = .empty(), .body = destination_stmt }});
    const destination_name = try coordinator.insertString("destination");
    _ = try coordinator.addInlineScope(.{
        .source_identity = lir_defs.ProcIdentity.forTest(789),
        .copies_site_code = false,
        .source_name = destination_name,
        .source_loc = .{ .file = .some(8), .line = 9, .column = 10 },
        .call_site = .{ .file = .some(11), .line = 12, .column = 13 },
        .parent = body_inline_scope,
    });

    const appended = try coordinator.appendBodyShard(shard, ret, frame, 100);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(appended.root.?));
    try std.testing.expectEqual(@as(u32, 2), appended.frame_locals.start);
    const relocated_ret = coordinator.getCFStmt(appended.root.?);
    const relocated_body_local = relocated_ret.ret.value;
    try std.testing.expectEqual(@as(u32, 2), @backingInt(relocated_body_local));
    try std.testing.expectEqualStrings("body_local", coordinator.localName(relocated_body_local).?);
    try std.testing.expectEqual(body_loc, coordinator.stmtLoc(appended.root.?));
    try std.testing.expectEqual(body_region, coordinator.stmtRegion(appended.root.?));
    const relocated_inline_scope = coordinator.stmtInlineScope(appended.root.?);
    try std.testing.expect(relocated_inline_scope != worker_inline_scope);
    const relocated_scope = coordinator.inlineScope(relocated_inline_scope);
    try std.testing.expectEqual(body_inline_scope, relocated_scope.parent);
    try std.testing.expectEqualStrings("body_local", coordinator.getString(relocated_scope.source_name));
    const relocated_frame = coordinator.getLocalSpan(appended.frame_locals);
    try std.testing.expectEqual(@as(u32, 2), @backingInt(GuardedList.at(relocated_frame, 0)));
    try std.testing.expectEqual(global, GuardedList.at(relocated_frame, 1));
    const relocated_branch = GuardedList.at(coordinator.getCFSwitchBranches(.{ .start = appended.relocation.cf_switch_branches, .len = branches.len }), 0);
    try std.testing.expectEqual(@as(u64, 1), relocated_branch.value);
    try std.testing.expectEqual(appended.root.?, relocated_branch.body);
    const relocated_step = GuardedList.at(coordinator.getStrMatchSteps(.{ .start = appended.relocation.str_match_steps, .len = steps.len }), 0);
    try std.testing.expectEqual(@as(u32, 2), @backingInt(relocated_step.capture.view));
    try std.testing.expectEqualStrings("body", coordinator.getStringLiteral(relocated_step.delimiter));
    const relocated_arm = GuardedList.at(coordinator.getStrMatchArms(.{ .start = appended.relocation.str_match_arms, .len = arms.len }), 0);
    try std.testing.expectEqual(appended.relocation.str_match_steps, relocated_arm.steps.start);
    try std.testing.expectEqual(appended.root.?, relocated_arm.on_match);
    const relocated_join = GuardedList.at(coordinator.getJoinPointSpan(.{ .start = appended.relocation.join_points, .len = join_points.len }), 0);
    try std.testing.expectEqual(@as(u32, 107), @backingInt(relocated_join.id));
    try std.testing.expectEqual(appended.frame_locals, relocated_join.params);
    try std.testing.expectEqual(appended.root.?, relocated_join.body);
    const relocated_plan = coordinator.erased_call_arg_plans.get(appended.relocation.erased_call_arg_plans);
    try std.testing.expectEqual(appended.relocation.u32s, relocated_plan.offsets.start);
    const relocated_offsets = coordinator.getErasedCallArgOffsets(relocated_plan);
    try std.testing.expectEqual(@as(u32, 0), GuardedList.at(relocated_offsets, 0));
    try std.testing.expectEqual(@as(u32, 8), GuardedList.at(relocated_offsets, 1));
    try std.testing.expectEqual(
        @as(u64, 9),
        GuardedList.at(coordinator.getU64Span(.{ .start = appended.relocation.u64s, .len = masks.len }), 0),
    );
    try std.testing.expectEqual(coordinator.cfStmtCount(), coordinator.cf_stmt_sources.len());
    try std.testing.expectEqual(coordinator.localCount(), coordinator.local_names.len());
}

test "body shard append preserves destination on every reserve-stage allocation failure" {
    const Helper = struct {
        fn run(fail_index: usize) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!bool {
            var source = Self.init(std.testing.allocator);
            defer source.deinit();
            const source_prefix = source.captureBodyPrefix();
            var destination = Self.init(std.testing.allocator);
            defer destination.deinit();

            const locals = @as([9]Local, @splat(.{ .layout_idx = .zst }));
            const u64s = @as([9]u64, @splat(7));
            const u32s = @as([9]u32, @splat(11));
            const steps = repeated: {
                const pattern = [_]StrMatchStep{.{ .capture = .discard, .delimiter = .{ .backing = .none, .offset = 0, .len = 0 } }};
                var result: [pattern.len * (9)]@TypeOf(pattern[0]) = undefined;
                for (0..(9)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
                break :repeated result;
            };
            const source_name = try source.insertString("source shard metadata");
            for (0..9) |index| {
                _ = try source.addInlineScope(.{
                    .source_identity = lir_defs.ProcIdentity.forTest(@intCast(index)),
                    .copies_site_code = false,
                    .source_name = source_name,
                    .source_loc = base.SourceLoc.none,
                    .call_site = base.SourceLoc.none,
                    .parent = .none,
                });
            }

            var local_ids: [locals.len]LocalId = undefined;
            for (locals, 0..) |local, index| local_ids[index] = try source.addLocal(local);
            _ = try source.addLocalSpan(&local_ids);
            _ = try source.addU64Span(&u64s);
            const offsets = try source.addU32Span(&u32s);
            for (0..9) |_| try source.erased_call_arg_plans.append(source.allocator, .{ .offsets = offsets, .size = 4, .alignment = 4 });
            var source_stmt: CFStmtId = undefined;
            for (0..9) |index| {
                const stmt = try source.addCFStmt(.{ .ret = .{ .value = local_ids[0] } }, .test_fixture);
                if (index == 0) source_stmt = stmt;
            }
            _ = try source.addCFSwitchBranches(&(repeated: {
                const pattern = [_]CFSwitchBranch{.{ .value = 1, .body = source_stmt }};
                var result: [pattern.len * (9)]@TypeOf(pattern[0]) = undefined;
                for (0..(9)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
                break :repeated result;
            }));
            _ = try source.addStrMatchSteps(&steps);
            _ = try source.addStrMatchArms(&(repeated: {
                const pattern = [_]StrMatchArm{.{
                    .prefix = .{ .backing = .none, .offset = 0, .len = 0 },
                    .steps = .{ .start = 0, .len = 1 },
                    .end = .exact,
                    .on_match = source_stmt,
                }};
                var result: [pattern.len * (9)]@TypeOf(pattern[0]) = undefined;
                for (0..(9)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
                break :repeated result;
            }));
            _ = try source.addJoinPointSpan(&(repeated: {
                const pattern = [_]JoinPoint{.{
                    .id = @fromBackingInt(@intCast(1)),
                    .params = .empty(),
                    .body = source_stmt,
                }};
                var result: [pattern.len * (9)]@TypeOf(pattern[0]) = undefined;
                for (0..(9)) |i| @memcpy(result[i * pattern.len ..][0..pattern.len], &pattern);
                break :repeated result;
            }));

            const destination_local = try destination.addLocal(.{ .layout_idx = .zst });
            _ = try destination.addLocalSpan(&.{destination_local});
            _ = try destination.addU64Span(&.{3});
            _ = try destination.addU32Span(&.{5});
            try destination.erased_call_arg_plans.append(destination.allocator, .{ .offsets = .{ .start = 0, .len = 1 }, .size = 4, .alignment = 4 });
            const destination_stmt = try destination.addCFStmt(.{ .ret = .{ .value = destination_local } }, .test_fixture);
            _ = try destination.addCFSwitchBranches(&.{.{ .value = 2, .body = destination_stmt }});
            _ = try destination.addStrMatchSteps(&.{.{ .capture = .discard, .delimiter = .{ .backing = .none, .offset = 0, .len = 0 } }});
            _ = try destination.addStrMatchArms(&.{.{
                .prefix = .{ .backing = .none, .offset = 0, .len = 0 },
                .steps = .{ .start = 0, .len = 1 },
                .end = .exact,
                .on_match = destination_stmt,
            }});
            _ = try destination.addJoinPointSpan(&.{.{
                .id = @fromBackingInt(@intCast(2)),
                .params = .empty(),
                .body = destination_stmt,
            }});
            const destination_name = try destination.insertString("destination metadata");
            _ = try destination.addInlineScope(.{
                .source_identity = lir_defs.ProcIdentity.forTest(99),
                .copies_site_code = false,
                .source_name = destination_name,
                .source_loc = base.SourceLoc.none,
                .call_site = base.SourceLoc.none,
                .parent = .none,
            });
            const destination_string_bytes = destination.ownStringByteCount();
            const destination_inline_scopes = destination.inline_scopes.len();

            const shard = source.captureBodyShard(source_prefix) catch return error.TestUnexpectedResult;
            var failing_allocator = std.testing.FailingAllocator.init(std.testing.allocator, .{
                .fail_index = fail_index,
            });
            destination.allocator = failing_allocator.allocator();
            defer destination.allocator = std.testing.allocator;
            _ = destination.appendBodyShard(shard, null, .empty(), null) catch |err| {
                try std.testing.expectEqual(error.OutOfMemory, err);
                try std.testing.expectEqual(@as(usize, 1), destination.cf_stmts.len());
                try std.testing.expectEqual(@as(usize, 1), destination.cf_stmt_sources.len());
                try std.testing.expectEqual(@as(usize, 1), destination.cf_stmt_inline_scopes.len());
                try std.testing.expectEqual(@as(usize, 1), destination.cf_stmt_origin_kinds.len());
                try std.testing.expectEqual(@as(usize, 1), destination.cf_switch_branches.len());
                try std.testing.expectEqual(@as(usize, 1), destination.str_match_steps.len());
                try std.testing.expectEqual(@as(usize, 1), destination.str_match_arms.len());
                try std.testing.expectEqual(@as(usize, 1), destination.join_points.len());
                try std.testing.expectEqual(@as(usize, 1), destination.locals.len());
                try std.testing.expectEqual(@as(usize, 1), destination.local_names.len());
                try std.testing.expectEqual(@as(usize, 1), destination.local_ids.len());
                try std.testing.expectEqual(@as(usize, 1), destination.u64s.len());
                try std.testing.expectEqual(@as(usize, 1), destination.u32s.len());
                try std.testing.expectEqual(@as(usize, 1), destination.erased_call_arg_plans.len());
                try std.testing.expectEqual(destination_string_bytes, destination.ownStringByteCount());
                try std.testing.expectEqual(destination_inline_scopes, destination.inline_scopes.len());
                try std.testing.expectEqual(@as(u64, 2), destination.cf_switch_branches.get(0).value);
                try std.testing.expectEqual(@as(u64, 3), destination.u64s.get(0));
                try std.testing.expectEqual(@as(u32, 5), destination.u32s.get(0));
                try std.testing.expectEqual(destination_local, destination.cf_stmts.get(0).ret.value);
                return true;
            };
            return false;
        }
    };
    var fail_index: usize = 0;
    while (try Helper.run(fail_index)) : (fail_index += 1) {}
    // Exhaust every allocation failure without depending on allocator growth
    // policy or on how many independently reserved body tables exist.
    try std.testing.expect(fail_index > 0);
}

test "body shard reads coordinator prefix without copying it" {
    var coordinator = Self.init(std.testing.allocator);
    defer coordinator.deinit();

    const global = try coordinator.addLocal(.{ .layout_idx = .zst });
    try coordinator.setLocalName(global, "global");
    const global_span = try coordinator.addLocalSpan(&.{global});
    const global_stmt = try coordinator.addCFStmt(.{ .ret = .{ .value = global } }, .test_fixture);
    const global_offsets = try coordinator.addU32Span(&.{4});
    const global_plan: ErasedCallArgsPlanId = @fromBackingInt(@intCast(@as(u32, @intCast(coordinator.erased_call_arg_plans.len()))));
    try coordinator.erased_call_arg_plans.append(coordinator.allocator, .{
        .offsets = global_offsets,
        .size = 4,
        .alignment = 4,
    });

    var worker = try coordinator.cloneForBodyShard(std.testing.allocator);
    defer worker.deinit();

    try std.testing.expectEqual(@as(usize, 0), worker.locals.len());
    try std.testing.expectEqual(@as(usize, 0), worker.local_ids.len());
    try std.testing.expectEqual(@as(usize, 0), worker.cf_stmts.len());
    try std.testing.expectEqual(global, GuardedList.at(worker.getLocalSpan(global_span), 0));
    try std.testing.expectEqual(global, worker.getCFStmt(global_stmt).ret.value);
    try std.testing.expectEqualStrings("global", worker.localName(global).?);
    try std.testing.expectEqual(coordinator.getLocalNameRaw(global), worker.getLocalNameRaw(global));
    try std.testing.expectEqual(@as(u32, 4), GuardedList.at(worker.getErasedCallArgOffsets(worker.getErasedCallArgsPlan(global_plan)), 0));

    const suffix_local = try worker.addLocal(.{ .layout_idx = .zst });
    const suffix_span = try worker.addLocalSpan(&.{suffix_local});
    const suffix_stmt = try worker.addCFStmt(.{ .ret = .{ .value = suffix_local } }, .test_fixture);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(suffix_local));
    try std.testing.expectEqual(@as(u32, 1), suffix_span.start);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(suffix_stmt));
    try std.testing.expectEqual(suffix_local, GuardedList.at(worker.getLocalSpan(suffix_span), 0));
    try std.testing.expectEqual(suffix_local, worker.getCFStmt(suffix_stmt).ret.value);
}

/// Returns the raw local-name table entry for the given local id.
pub fn getLocalNameRaw(self: *const Self, id: LocalId) base.StringLiteral.Idx {
    const index = @backingInt(id);
    if (self.body_coordinator) |coordinator| {
        if (index < self.body_prefix.locals) return coordinator.getLocalNameRaw(id);
        return self.local_names.get(index - self.body_prefix.locals);
    }
    return self.local_names.get(index);
}

/// Compacts proc specs and their parallel source-location and debug-name
/// tables in place.
pub fn compactProcSpecs(self: *Self, reachable: []const bool) void {
    std.debug.assert(reachable.len == self.proc_specs.len());
    std.debug.assert(self.proc_specs.len() == self.proc_locs.len());
    std.debug.assert(self.proc_specs.len() == self.proc_debug_names.len());

    var write: usize = 0;
    const proc_specs = self.proc_specs.unsafeRawItemsMutForStore();
    const proc_locs = self.proc_locs.unsafeRawItemsMutForStore();
    const proc_debug_names = self.proc_debug_names.unsafeRawItemsMutForStore();
    for (proc_specs, proc_locs, proc_debug_names, 0..) |proc, loc, debug_name, index| {
        if (!reachable[index]) continue;
        proc_specs[write] = proc;
        proc_locs[write] = loc;
        proc_debug_names[write] = debug_name;
        write += 1;
    }
    self.proc_specs.shrinkRetainingCapacity(write);
    self.proc_locs.shrinkRetainingCapacity(write);
    self.proc_debug_names.shrinkRetainingCapacity(write);
}

/// Compacts control-flow statements and their parallel debug metadata in place,
/// drops every out-of-line row no remaining statement or local names, and releases the
/// capacity the removed statements and rows occupied.
pub fn compactCFStmts(self: *Self, reachable: *const std.bit_set.DynamicBitSetUnmanaged) Allocator.Error!void {
    std.debug.assert(self.body_coordinator == null and self.proc_rewrite == null);
    std.debug.assert(reachable.bit_length == self.cf_stmts.len());
    std.debug.assert(self.cf_stmts.len() == self.cf_stmt_sources.len());
    std.debug.assert(self.cf_stmts.len() == self.cf_stmt_inline_scopes.len());
    std.debug.assert(self.cf_stmts.len() == self.cf_stmt_origin_kinds.len());

    var write: usize = 0;
    const cf_stmts = self.cf_stmts.unsafeRawItemsMutForStore();
    const cf_stmt_sources = self.cf_stmt_sources.unsafeRawItemsMutForStore();
    const cf_stmt_inline_scopes = self.cf_stmt_inline_scopes.unsafeRawItemsMutForStore();
    const cf_stmt_origin_kinds = self.cf_stmt_origin_kinds.unsafeRawItemsMutForStore();
    for (cf_stmts, cf_stmt_sources, cf_stmt_inline_scopes, cf_stmt_origin_kinds, 0..) |stmt, source, inline_scope, origin_kind, index| {
        if (!reachable.isSet(index)) continue;
        cf_stmts[write] = stmt;
        cf_stmt_sources[write] = source;
        cf_stmt_inline_scopes[write] = inline_scope;
        cf_stmt_origin_kinds[write] = origin_kind;
        write += 1;
    }
    self.cf_stmts.shrinkAndFree(self.allocator, write);
    self.cf_stmt_sources.shrinkAndFree(self.allocator, write);
    self.cf_stmt_inline_scopes.shrinkAndFree(self.allocator, write);
    self.cf_stmt_origin_kinds.shrinkAndFree(self.allocator, write);
    try self.compactStmtRows();
}

/// Drops every out-of-line row no statement or local names, renumbering the rest in
/// order. Every remap is allocated before any row moves, so allocation
/// failure leaves the store unchanged. A remap is absent for a row nothing
/// names; marking and the renumbering sweep read every entry, so each remap
/// starts cleared to absent (zero).
fn compactStmtRows(self: *Self) Allocator.Error!void {
    var remaps: [stmt_row_column_count][]OptionalU32 = undefined;
    var allocated: usize = 0;
    defer for (remaps[0..allocated]) |remap| self.allocator.free(remap);
    inline for (0..stmt_row_column_count) |column| {
        remaps[column] = try self.allocator.alloc(OptionalU32, self.stmt_rows[column].len());
        allocated += 1;
        @memset(remaps[column], .none);
    }
    for (self.cf_stmts.unsafeRawItemsMutForStore()) |*stmt| visitStmtRowIds(CFStmt, stmt, &remaps, .mark);
    for (self.locals.unsafeRawItemsMutForStore()) |*local| visitStmtRowIds(StoredLocal, local, &remaps, .mark);
    inline for (0..stmt_row_column_count) |column| {
        const rows = self.stmt_rows[column].unsafeRawItemsMutForStore();
        var write: u32 = 0;
        for (remaps[column], 0..) |*remap, index| {
            if (remap.* == .none) continue;
            remap.* = .some(write);
            rows[write] = rows[index];
            write += 1;
        }
        self.stmt_rows[column].shrinkAndFree(self.allocator, write);
    }
    for (self.cf_stmts.unsafeRawItemsMutForStore()) |*stmt| visitStmtRowIds(CFStmt, stmt, &remaps, .rename);
    for (self.locals.unsafeRawItemsMutForStore()) |*local| visitStmtRowIds(StoredLocal, local, &remaps, .rename);
    self.rc_effect_rows.clearRetainingCapacity();
}

/// Marks (`.mark`) or renames to their remapped ids (`.rename`) the
/// out-of-line row ids a statement value holds.
fn visitStmtRowIds(comptime T: type, value: *T, remaps: *[stmt_row_column_count][]OptionalU32, comptime action: enum { mark, rename }) void {
    if (comptime isStmtRowId(T)) {
        if (value.* == .none) return;
        const remap = remaps[comptime stmtRowColumn(T.Row)];
        switch (action) {
            // Any present value marks the row; the sweep renumbers it.
            .mark => remap[value.position()] = .some(0),
            .rename => value.* = .fromPosition(remap[value.position()].get().?),
        }
        return;
    }
    const info = @typeInfo(T);
    if (comptime info == .optional) {
        if (value.*) |*payload| visitStmtRowIds(info.optional.child, payload, remaps, action);
    } else if (comptime info == .@"struct") {
        inline for (info.@"struct".field_names, info.@"struct".field_types) |field_name, field_type| {
            if (comptime holdsStmtRowId(field_type)) visitStmtRowIds(field_type, &@field(value.*, field_name), remaps, action);
        }
    } else if (comptime info == .@"union") {
        const Tag = info.@"union".tag_type.?;
        inline for (info.@"union".field_names, info.@"union".field_types) |field_name, field_type| {
            if (comptime holdsStmtRowId(field_type)) {
                if (std.meta.activeTag(value.*) == @field(Tag, field_name)) {
                    visitStmtRowIds(field_type, &@field(value.*, field_name), remaps, action);
                }
            }
        }
    }
}

/// Whether a value of type `T` can hold an out-of-line row id.
fn holdsStmtRowId(comptime T: type) bool {
    @setEvalBranchQuota(100_000);
    if (isStmtRowId(T)) return true;
    return anyFieldType(T, holdsStmtRowId);
}

/// Reports whether any local in a span has a layout that requires stack probing.
pub fn localSpanNeedsStackProbe(self: *const Self, layouts: *const layout.Store, span: LocalSpan) bool {
    const locals = self.getLocalSpan(span);
    for (0..locals.len) |index| {
        const local = GuardedList.at(locals, index);
        if (lir_defs.layoutNeedsStackProbe(layouts, self.getLocal(local).layout_idx)) return true;
    }
    return false;
}

/// Reports whether a proc's args, frame locals, or return layout require stack probing.
pub fn procNeedsStackProbe(self: *const Self, layouts: *const layout.Store, proc: LirProcSpec) bool {
    if (self.localSpanNeedsStackProbe(layouts, proc.args)) return true;
    if (self.localSpanNeedsStackProbe(layouts, proc.frame_locals)) return true;
    if (lir_defs.layoutNeedsStackProbe(layouts, proc.ret_layout)) return true;
    return false;
}

test "source file table stores names and module identity per entry" {
    const gpa = std.testing.allocator;
    var store = Self.init(gpa);
    defer store.deinit();

    // Two modules with the SAME bare name from different packages stay
    // distinguishable through their qualified names and their identities: the
    // provenance comparison in compile-time failure reporting matches by
    // module identity, never by name.
    try store.setSourceFiles(&.{
        .{ .name = "Cfg", .qualified_name = "app.Cfg", .module_identity = @splat(1) },
        .{ .name = "Cfg", .qualified_name = "pf.Cfg", .module_identity = @splat(2) },
        .{ .name = "Utils", .qualified_name = "app.Utils", .module_identity = @splat(3) },
    });

    try std.testing.expectEqual(@as(u32, 3), store.sourceFileCount());
    try std.testing.expectEqualStrings("Cfg", store.sourceFileName(0));
    try std.testing.expectEqualStrings("Cfg", store.sourceFileName(1));
    try std.testing.expectEqualStrings("Utils", store.sourceFileName(2));
    try std.testing.expectEqualStrings("app.Cfg", store.sourceFileQualifiedName(0));
    try std.testing.expectEqualStrings("pf.Cfg", store.sourceFileQualifiedName(1));
    try std.testing.expectEqualStrings("app.Utils", store.sourceFileQualifiedName(2));
    try std.testing.expectEqual(@as([32]u8, @splat(1)), store.sourceFileModuleIdentity(0));
    try std.testing.expectEqual(@as([32]u8, @splat(2)), store.sourceFileModuleIdentity(1));
    try std.testing.expectEqual(@as([32]u8, @splat(3)), store.sourceFileModuleIdentity(2));
}

test "body shard relocates producer tail-call links" {
    const allocator = std.testing.allocator;
    var coordinator = Self.init(allocator);
    defer coordinator.deinit();
    const arg = try coordinator.addLocal(.{ .layout_idx = .u64 });
    const proc = try coordinator.addProcSpec(.{
        .name = coordinator.freshSyntheticSymbol(),
        .identity = lir_defs.ProcIdentity.forTest(0),
        .args = try coordinator.addLocalSpan(&.{arg}),
        .ret_layout = .u64,
    }, .none);
    var worker = try coordinator.cloneForBodyShard(allocator);
    defer worker.deinit();
    const prefix = worker.captureBodyPrefix();
    var builder = TailCallBuilder.init(allocator, proc);
    defer builder.deinit();
    worker.tail_call_builder = &builder;
    const result = try worker.addLocal(.{ .layout_idx = .u64 });
    const ret = try worker.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const first = try worker.addCFStmt(.{ .assign_call = .{
        .proc = proc,
        .args = try worker.addLocalSpan(&.{arg}),
        .target = result,
        .next = ret,
    } }, .test_fixture);
    const second = try worker.addCFStmt(.{ .assign_call = .{
        .proc = proc,
        .args = try worker.addLocalSpan(&.{arg}),
        .target = result,
        .next = ret,
    } }, .test_fixture);
    const body = try worker.addCFStmt(.{ .switch_stmt = .{
        .cond = arg,
        .branches = try worker.addCFSwitchBranches(&.{.{ .value = 0, .body = first }}),
        .default_branch = second,
    } }, .test_fixture);
    const frame = try worker.addLocalSpan(&.{ arg, result });
    const sites = (try builder.finish(&worker)).?;
    worker.tail_call_builder = null;
    _ = try coordinator.addCFStmt(.{ .ret = .{ .value = arg } }, .test_fixture);
    const appended = try coordinator.appendBodyShard(try worker.captureBodyShard(prefix), body, frame, 100);
    const relocated_sites = appended.relocation.tailCalls(prefix, sites);
    const head = relocated_sites.head;
    try std.testing.expectEqual(appended.relocation.stmt(prefix, second), head);
    const link = coordinator.getCFStmtImmediate(head).assign_call.tail_call.next().?;
    try std.testing.expectEqual(appended.relocation.stmt(prefix, first), link);
    try std.testing.expect(coordinator.getCFStmtImmediate(link).assign_call.tail_call.next() == null);
    try std.testing.expect(coordinator.tail_call_builder == null);
}

test "dynamic product metadata relocates with a body shard" {
    const allocator = std.testing.allocator;
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const dynamic = try layouts.dynamicLayout();
    var coordinator = Self.init(allocator);
    defer coordinator.deinit();
    _ = try coordinator.addLocal(.{ .layout_idx = .opaque_ptr });
    var worker = try coordinator.cloneForBodyShard(allocator);
    defer worker.deinit();
    const prefix = worker.captureBodyPrefix();
    const desc = try worker.addLocal(.{ .layout_idx = .opaque_ptr });
    const product = try worker.addLocal(.{
        .layout_idx = dynamic,
        .dyn = .{ .desc = desc, .storage = .param },
        .product = try worker.addStmtRow(lir_defs.ProductShape, .{
            .layouts = try worker.addU32Span(&.{@backingInt(dynamic)}),
            .slots = try worker.addU32Span(&.{ 0, 1 }),
            .descriptors = try worker.addLocalSpan(&.{desc}),
        }),
    });
    const frame = try worker.addLocalSpan(&.{ desc, product });
    const ret = try worker.addCFStmt(.{ .ret = .{ .value = product } }, .test_fixture);
    const shard = try worker.captureBodyShard(prefix);
    // Simulate a different worker committing first, shifting each suffix.
    for (0..3) |_| _ = try coordinator.addLocal(.{ .layout_idx = .u64 });
    _ = try coordinator.addU32Span(&.{99});
    _ = try coordinator.addStmtRow(lir_defs.ProductShape, .{ .layouts = .empty(), .slots = .empty(), .descriptors = .empty() });
    const appended = try coordinator.appendBodyShard(shard, ret, frame, null);
    const moved = coordinator.getLocalSpan(appended.frame_locals);
    const moved_desc = GuardedList.at(moved, 0);
    const moved_product = coordinator.getLocal(GuardedList.at(moved, 1));
    try std.testing.expect(moved_desc != desc);
    try std.testing.expectEqual(moved_desc, moved_product.dyn.?.desc);
    const shape = coordinator.stmtRow(moved_product.product);
    try std.testing.expectEqual(moved_desc, GuardedList.at(coordinator.getLocalSpan(shape.descriptors), 0));
    try std.testing.expectEqual(@as(u32, @backingInt(dynamic)), GuardedList.at(coordinator.getU32Span(shape.layouts), 0));
    try std.testing.expectEqual(@as(u32, 1), GuardedList.at(coordinator.getU32Span(shape.slots), 1));
}

test "dynamic product metadata survives statement row compaction" {
    const allocator = std.testing.allocator;
    var layouts = try layout.Store.init(allocator, .u64);
    defer layouts.deinit();
    const dynamic = try layouts.dynamicLayout();
    var store = Self.init(allocator);
    defer store.deinit();
    const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    // An unused row ahead of the shared live row forces its id to change.
    _ = try store.addStmtRow(lir_defs.ProductShape, .{ .layouts = .empty(), .slots = .empty(), .descriptors = .empty() });
    const shape = try store.addStmtRow(lir_defs.ProductShape, .{
        .layouts = try store.addU32Span(&.{@backingInt(dynamic)}),
        .slots = try store.addU32Span(&.{ 0, 1 }),
        .descriptors = try store.addLocalSpan(&.{desc}),
    });
    const value = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
    const alias = try store.addLocal(store.getLocal(value));
    _ = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    var reachable = try std.bit_set.DynamicBitSetUnmanaged.initFull(allocator, 1);
    defer reachable.deinit(allocator);
    try store.compactCFStmts(&reachable);
    const moved = store.getLocal(value).product;
    try std.testing.expect(moved != shape);
    try std.testing.expectEqual(moved, store.getLocal(alias).product);
    const product = store.stmtRow(moved);
    try std.testing.expectEqual(desc, GuardedList.at(store.getLocalSpan(product.descriptors), 0));
    try std.testing.expectEqual(@as(u32, @backingInt(dynamic)), GuardedList.at(store.getU32Span(product.layouts), 0));
    try std.testing.expectEqual(@as(u32, 1), GuardedList.at(store.getU32Span(product.slots), 1));
    // Repeated compaction preserves sharing and the already-renumbered id.
    try store.compactCFStmts(&reachable);
    try std.testing.expectEqual(moved, store.getLocal(value).product);
}

/// Whether `op` is a 128-bit division, remainder or modulo, or a Dec
/// multiplication, which the constant-operand pass (`constant_operands.zig`)
/// rewrites when an operand is a literal.
pub fn isLiteralOperandCandidate(op: lir_defs.LowLevel) bool {
    return op == .num_div_by or
        op == .num_div_by_checked or
        op == .num_div_trunc_by or
        op == .num_div_trunc_by_checked or
        op == .num_rem_by or
        op == .num_rem_by_checked or
        op == .num_mod_by or
        op == .num_mod_by_checked or
        op == .dec_mul;
}

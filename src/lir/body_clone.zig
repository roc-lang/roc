//! Shared machinery for the proc-specializing rewrite passes that clone a
//! source proc body into an internal variant with rewritten return handling.
//!
//! `StrAppend` and `ReturnSlot` both clone an existing proc body statement by
//! statement, remapping every local, while intercepting the body's returns to
//! emit their own destination-aware tail. This module owns the parts that do
//! not vary between them: the generic `BodyCloner(Rewriter)`, the reachable
//! successor walk, the alias-forwarding walk, the operand read counter used to
//! prove rewrite soundness, and the frame-local deduplication helpers.
//! Scratch is indexed only by encountered identities and can be owned by a
//! procedure task independently of the store receiving its cloned output.
//!
//! The passes that emit a second version of a loop share its treatment of
//! locals here: `renamableBodyLocals` names the locals a copy of a loop's body
//! may make its own, and `cloneLoop` is the plain copy, a join over the same
//! parameters whose back edges return to the copy.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const Allocator = std.mem.Allocator;
const core = @import("lir_core");
const layout_mod = @import("layout");

const LIR = core.LIR;
const LirStore = core.LirStore;
const DynOps = core.DynOps;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

/// Retains empty analysis storage up to the peak number of simultaneous leases.
/// Nodes stay at stable addresses even when nested analyses acquire more storage.
/// Returning a lease never allocates, including while unwinding an allocation failure.
fn ScratchPool(comptime T: type) type {
    return struct {
        const Self = @This();
        const Lease = struct {
            value: T,
            pool: *Self,
            next: ?*Lease = null,

            fn release(self: *Lease, value: T) void {
                self.value = value;
                self.value.clearRetainingCapacity();
                self.next = self.pool.free;
                self.pool.free = self;
                self.pool.active -= 1;
            }
        };

        allocator: Allocator,
        free: ?*Lease = null,
        active: usize = 0,

        fn acquire(self: *Self) Allocator.Error!*Lease {
            const lease = if (self.free) |entry| blk: {
                self.free = entry.next;
                break :blk entry;
            } else blk: {
                const entry = try self.allocator.create(Lease);
                entry.* = .{ .value = T.init(self.allocator), .pool = self };
                break :blk entry;
            };
            self.active += 1;
            return lease;
        }

        fn deinit(self: *Self) void {
            std.debug.assert(self.active == 0);
            while (self.free) |entry| {
                self.free = entry.next;
                entry.value.deinit();
                self.allocator.destroy(entry);
            }
            self.* = undefined;
        }
    };
}

const CountPool = ScratchPool(collections.DenseMap(LocalId, u32));
const WalkPool = ScratchPool(WalkStorage);

const WalkStorage = struct {
    work: std.ArrayList(CFStmtId) = .empty,
    visited: collections.DenseMap(CFStmtId, void),

    fn init(allocator: Allocator) WalkStorage {
        return .{ .visited = collections.DenseMap(CFStmtId, void).init(allocator) };
    }

    fn clearRetainingCapacity(self: *WalkStorage) void {
        self.work.clearRetainingCapacity();
        self.visited.clearRetainingCapacity();
    }

    fn deinit(self: *WalkStorage) void {
        self.work.deinit(self.visited.allocator);
        self.visited.deinit();
    }
};

/// Exclusive worker-owned storage. Leases contain current analysis results;
/// only empty capacity survives a procedure, a rewrite, or a compilation.
/// This owner must stay at a stable address and outlive every acquired result.
pub const AnalysisScratch = struct {
    counts: CountPool,
    walks: WalkPool,

    pub fn init(allocator: Allocator) AnalysisScratch {
        return .{ .counts = .{ .allocator = allocator }, .walks = .{ .allocator = allocator } };
    }

    pub fn deinit(self: *AnalysisScratch) void {
        self.counts.deinit();
        self.walks.deinit();
    }

    pub fn acquireCounts(self: *AnalysisScratch) Allocator.Error!ReadCounts {
        const lease = try self.counts.acquire();
        const counts = lease.value;
        lease.value = undefined;
        return .{ .counts = counts, .lease = lease };
    }
};

/// Reserve the source identity domain once before dispatching procedure work.
/// Include unreachable statements and borrowed prefixes, not just owned output.
pub fn firstFreshJoinPoint(store: *const LirStore) u32 {
    var next: u32 = 0;
    for (0..store.cfStmtCount()) |index| {
        const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(index)));
        if (stmt.* != .join) continue;
        next = @max(next, joinPointAfter(@backingInt(stmt.join.id)));
    }
    return next;
}

/// The join-point id after `raw`.
fn joinPointAfter(raw: u32) u32 {
    return std.math.add(u32, raw, 1) catch base.invariant("{s}", .{"join-point id space exhausted"});
}

/// A local reached by forwarding through `assign_ref .local` aliases, paired
/// with the first statement past the alias chain.
pub const ForwardedAlias = struct {
    value: LocalId,
    next: CFStmtId,
};

/// Runtime parameters associated with every join identity in the current LIR.
/// Index each procedure once before rewriting it and update the index as the
/// pass adds joins, so subtree clones can resolve external jump targets
/// without rescanning the procedure for every cloned branch.
pub const JoinParamIndex = struct {
    params: collections.DenseMap(LIR.JoinPointId, LIR.LocalSpan),
    /// Every local some recorded join takes as a parameter, with the number
    /// of recorded joins that take it.
    param_locals: collections.DenseMap(LocalId, u32),
    next_join_point: u32 = 0,

    pub fn init(allocator: Allocator) JoinParamIndex {
        return .{
            .params = collections.DenseMap(LIR.JoinPointId, LIR.LocalSpan).init(allocator),
            .param_locals = collections.DenseMap(LocalId, u32).init(allocator),
        };
    }

    pub fn deinit(self: *JoinParamIndex) void {
        self.param_locals.deinit();
        self.params.deinit();
    }

    pub fn record(self: *JoinParamIndex, store: *const LirStore, join: @FieldType(LIR.CFStmt, "join")) Allocator.Error!void {
        // Join identities are unique within a procedure, so an index shared
        // by several procedures replaces one procedure's join with another's.
        const params = store.getLocalSpan(join.params);
        for (0..params.len) |index| {
            const entry = try self.param_locals.getOrPut(GuardedList.at(params, index));
            entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
        }
        const entry = try self.params.getOrPut(join.id);
        const replaced: ?LIR.LocalSpan = if (entry.found_existing) entry.value_ptr.* else null;
        entry.value_ptr.* = join.params;
        if (replaced) |span| {
            const old = store.getLocalSpan(span);
            for (0..old.len) |index| {
                const local = GuardedList.at(old, index);
                const count = self.param_locals.getPtr(local) orelse continue;
                count.* -= 1;
                if (count.* == 0) _ = self.param_locals.remove(local);
            }
        }
        self.next_join_point = @max(self.next_join_point, joinPointAfter(@backingInt(join.id)));
    }

    /// Note that no join takes `local` as a parameter any longer, whichever
    /// recorded joins did.
    pub fn forgetParam(self: *JoinParamIndex, local: LocalId) void {
        _ = self.param_locals.remove(local);
    }

    /// Whether some recorded join takes `local` as a parameter.
    pub fn isParam(self: *const JoinParamIndex, local: LocalId) bool {
        return self.param_locals.contains(local);
    }

    /// Reserve an identity in the same domain used by subtree clones.
    pub fn freshJoinPoint(self: *JoinParamIndex) LIR.JoinPointId {
        const id: LIR.JoinPointId = @fromBackingInt(self.next_join_point);
        self.next_join_point = joinPointAfter(self.next_join_point);
        return id;
    }

    pub fn indexReachable(self: *JoinParamIndex, store: *LirStore, body: CFStmtId) Allocator.Error!void {
        var walk = try ReachableStmts.initWithAllocator(store, body, self.params.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .join) try self.record(store, stmt.join);
        }
    }

    pub fn get(self: *const JoinParamIndex, id: LIR.JoinPointId) ?LIR.LocalSpan {
        return self.params.get(id);
    }
};

/// Follow a straight-line chain of `assign_ref .local` aliases of `source`,
/// returning the final aliased local and the first statement that is not such
/// an alias. Only aliases that copy the tracked value into a same-layout local
/// are crossed.
pub fn forwardLocalAliasChain(store: *const LirStore, source: LocalId, first_stmt: CFStmtId) ForwardedAlias {
    return forwardLocalAliasChainImpl(store, undefined, source, first_stmt, null) catch unreachable; // with no chain list the walk never allocates
}

/// Like `forwardLocalAliasChain`, but also appends `source` and every crossed
/// alias local to `chain`, so a caller can require each consumed local is only
/// used by the chain before fusing the producer into the store.
pub fn forwardLocalAliasChainInto(
    store: *const LirStore,
    allocator: Allocator,
    source: LocalId,
    first_stmt: CFStmtId,
    chain: *std.ArrayList(LocalId),
) Allocator.Error!ForwardedAlias {
    return forwardLocalAliasChainImpl(store, allocator, source, first_stmt, chain);
}

fn forwardLocalAliasChainImpl(
    store: *const LirStore,
    allocator: Allocator,
    source: LocalId,
    first_stmt: CFStmtId,
    chain: ?*std.ArrayList(LocalId),
) Allocator.Error!ForwardedAlias {
    if (chain) |list| try list.append(allocator, source);
    var value = source;
    var current = first_stmt;
    while (true) {
        const stmt_node = store.getCFStmtImmediate(current);
        if (stmt_node.* != .assign_ref) return .{ .value = value, .next = current };
        const stmt = stmt_node.assign_ref;
        if (stmt.op.kind == .local) {
            const local = stmt.op.source;
            if (local == value and store.getLocal(stmt.target).layout_idx == store.getLocal(value).layout_idx) {
                if (chain) |list| try list.append(allocator, stmt.target);
                value = stmt.target;
                current = stmt.next;
                continue;
            }
        }
        return .{ .value = value, .next = current };
    }
}

/// Push every control-flow successor of `stmt_id` onto `work`, covering
/// straight-line `next` edges, switch branches and continuations, initialized
/// payload arms, string-match arms, and join bodies. This is the reachability
/// step shared by the proc walkers. `allocator` must be the one that owns
/// `work`.
pub fn appendSuccessors(
    store: *const LirStore,
    work: *std.ArrayList(CFStmtId),
    stmt_id: CFStmtId,
    allocator: Allocator,
) Allocator.Error!void {
    return appendSuccessorsInOrder(store, work, stmt_id, allocator, .{});
}

/// Which successor edges `forEachSuccessor` visits, and in what order.
pub const EdgeOrder = struct {
    /// A switch's edges: continuation, default, then branches in order;
    /// branches in order, default, then continuation; or branches in order
    /// and default without the continuation.
    switch_edges: enum { continuation_first, arms_first, arms_only } = .continuation_first,
    /// Whether a join's body is an edge of the join statement, before its
    /// remainder. Without it the body is entered only through jumps.
    join_body: bool = true,
};

/// `appendSuccessors` with an explicit edge order.
pub fn appendSuccessorsInOrder(
    store: *const LirStore,
    work: *std.ArrayList(CFStmtId),
    stmt_id: CFStmtId,
    allocator: Allocator,
    comptime order: EdgeOrder,
) Allocator.Error!void {
    var appender: SuccessorAppender = .{ .work = work, .allocator = allocator };
    forEachSuccessor(store, store.getCFStmtImmediate(stmt_id), order, &appender, SuccessorAppender.push);
    if (appender.failure) |err| return err;
}

const SuccessorAppender = struct {
    work: *std.ArrayList(CFStmtId),
    allocator: Allocator,
    failure: ?Allocator.Error = null,

    fn push(self: *SuccessorAppender, successor: CFStmtId) void {
        if (self.failure != null) return;
        self.work.append(self.allocator, successor) catch |err| {
            self.failure = err;
        };
    }
};

/// `appendSuccessors` for a statement's contents, which need not be stored
/// under any id.
pub fn appendStmtSuccessors(
    store: *const LirStore,
    work: *std.ArrayList(CFStmtId),
    stmt: LIR.CFStmt,
    allocator: Allocator,
) Allocator.Error!void {
    var appender: SuccessorAppender = .{ .work = work, .allocator = allocator };
    forEachSuccessor(store, &stmt, .{}, &appender, SuccessorAppender.push);
    if (appender.failure) |err| return err;
}

/// Call `visit(ctx, successor)` for every structural successor of `stmt` in
/// `order`: a straight-line `next`, switch branches, default and
/// continuation, both payload-initialization arms, match hits before misses,
/// and a join's body and remainder. A jump's target is not a structural
/// successor; callers resolve it through their own join index. `stmt` may
/// point into `store`, so `visit` must not add statements to it.
pub fn forEachSuccessor(
    store: *const LirStore,
    stmt: *const LIR.CFStmt,
    comptime order: EdgeOrder,
    ctx: anytype,
    comptime visit: fn (@TypeOf(ctx), CFStmtId) void,
) void {
    switch (stmt.*) {
        inline .assign_ref,
        .assign_literal,
        .init_uninitialized,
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
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .dyn,
        => |s| visit(ctx, s.next),

        .switch_stmt => |s| {
            const branches = store.getCFSwitchBranches(s.branches);
            switch (order.switch_edges) {
                .continuation_first => {
                    if (s.continuation) |continuation| visit(ctx, continuation);
                    visit(ctx, s.default_branch);
                    for (0..branches.len) |index| visit(ctx, GuardedList.at(branches, index).body);
                },
                .arms_first => {
                    for (0..branches.len) |index| visit(ctx, GuardedList.at(branches, index).body);
                    visit(ctx, s.default_branch);
                    if (s.continuation) |continuation| visit(ctx, continuation);
                },
                .arms_only => {
                    for (0..branches.len) |index| visit(ctx, GuardedList.at(branches, index).body);
                    visit(ctx, s.default_branch);
                },
            }
        },
        .switch_initialized_payload => |s| {
            visit(ctx, s.initialized_branch);
            visit(ctx, s.uninitialized_branch);
        },
        .str_match => |s| {
            visit(ctx, s.on_match);
            visit(ctx, s.on_miss);
        },
        .str_match_set => |s| {
            const arms = store.getStrMatchArms(s.arms);
            for (0..arms.len) |index| visit(ctx, GuardedList.at(arms, index).on_match);
            visit(ctx, s.on_miss);
        },
        .join => |s| {
            if (order.join_body) visit(ctx, s.body);
            visit(ctx, s.remainder);
        },
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .expect_err,
        .jump,
        .ret,
        .crash,
        => {},
    }
}

/// Replace every control-flow successor of `stmt_id` with
/// `resolve(ctx, successor)`, covering exactly the edges `appendSuccessors`
/// visits. A pass that deletes statements routes each incoming edge past the
/// deleted ones with this, instead of copying a successor over a deleted
/// statement (which would duplicate any join it copied).
pub fn redirectSuccessors(
    store: *LirStore,
    stmt_id: CFStmtId,
    ctx: anytype,
    comptime resolve: fn (@TypeOf(ctx), CFStmtId) CFStmtId,
) void {
    switch (store.getCFStmtPtr(stmt_id).*) {
        inline .init_uninitialized,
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
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .dyn,
        => |*s| s.next = resolve(ctx, s.next),
        .str_match => |*s| {
            s.on_match = resolve(ctx, s.on_match);
            s.on_miss = resolve(ctx, s.on_miss);
        },
        .str_match_set => |*s| {
            s.on_miss = resolve(ctx, s.on_miss);
            const arms = store.getStrMatchArmsMut(s.arms);
            for (0..arms.len) |arm_index| {
                const arm = GuardedList.atPtr(arms, arm_index);
                arm.on_match = resolve(ctx, arm.on_match);
            }
        },
        .switch_stmt => |*s| {
            s.default_branch = resolve(ctx, s.default_branch);
            if (s.continuation) |continuation| s.continuation = resolve(ctx, continuation);
            const branches = store.getCFSwitchBranchesMut(s.branches);
            for (0..branches.len) |branch_index| {
                const branch = GuardedList.atPtr(branches, branch_index);
                branch.body = resolve(ctx, branch.body);
            }
        },
        .switch_initialized_payload => |*s| {
            s.initialized_branch = resolve(ctx, s.initialized_branch);
            s.uninitialized_branch = resolve(ctx, s.uninitialized_branch);
        },
        .join => |*s| {
            s.body = resolve(ctx, s.body);
            s.remainder = resolve(ctx, s.remainder);
        },
        .jump,
        .ret,
        .crash,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => {},
    }
}

/// Per-local operand read counts over the statements reachable from one proc
/// body. A rewrite that fuses a producer into its consumer orphans the
/// producer's result local; these counts let a pass require that no other
/// statement still reads that local before it commits the fusion.
pub const ReadCounts = struct {
    counts: collections.DenseMap(LocalId, u32),
    lease: ?*CountPool.Lease = null,
    // Operand enumeration is also used by allocation-free dense callers.
    // Defer a sparse insertion failure until the end of that statement.
    failure: ?Allocator.Error = null,

    /// Release the backing count storage.
    pub fn deinit(self: *ReadCounts) void {
        if (self.lease) |lease| lease.release(self.counts) else self.counts.deinit();
        self.* = undefined;
    }

    /// Number of counted operand occurrences (or definitions) of `local`.
    pub fn get(self: *const ReadCounts, local: LocalId) u32 {
        return self.counts.get(local) orelse 0;
    }
};

/// Count operand reads of every local reachable from `body`, walking all
/// successor edges. Definitions (statement targets and join parameters) are not
/// reads; only operand positions count.
pub fn countReachableReads(store: *LirStore, body: CFStmtId) Allocator.Error!ReadCounts {
    return countReachableReadsWithAllocator(store, body, store.allocator);
}

/// Count only reachable operands, allocating scratch independently of output.
pub fn countReachableReadsWithAllocator(store: *LirStore, body: CFStmtId, allocator: Allocator) Allocator.Error!ReadCounts {
    return countReachable(store, body, allocator, null, .reads);
}

/// Count operands using retained worker storage, with an independent result lease.
pub fn countReachableReadsWithScratch(store: *LirStore, body: CFStmtId, scratch: *AnalysisScratch) Allocator.Error!ReadCounts {
    return countReachable(store, body, scratch.counts.allocator, scratch, .reads);
}

/// Add this statement's operand reads to an existing per-local count row.
/// Definitions are deliberately excluded, matching `countReachableReads`.
pub fn countStmtReads(store: *const LirStore, counts: []u32, stmt: LIR.CFStmt) void {
    forEachStmtRead(store, stmt, counts, noteRead);
}

/// Add one statement's operand reads to sparse counts, as
/// `countReachableReads` does for each statement it reaches.
pub fn addStmtReads(store: *const LirStore, counts: *ReadCounts, stmt: LIR.CFStmt) Allocator.Error!void {
    forEachStmtRead(store, stmt, counts, noteReachableRead);
    if (counts.failure) |err| return err;
}

/// Remove one statement's operand reads from sparse counts that hold them.
pub fn removeStmtReads(store: *const LirStore, counts: *ReadCounts, stmt: LIR.CFStmt) void {
    forEachStmtRead(store, stmt, counts, forgetRead);
}

fn forgetRead(counts: *ReadCounts, local: LocalId) void {
    const count = counts.counts.getPtr(local).?;
    count.* -= 1;
}

/// Add one statement's writes to sparse counts, as `countReachableDefs` does
/// for each statement it reaches.
pub fn addStmtDefs(store: *const LirStore, counts: *ReadCounts, stmt: LIR.CFStmt) Allocator.Error!void {
    forEachStmtDef(store, stmt, counts, noteReachableRead);
    if (counts.failure) |err| return err;
}

/// Call `note(ctx, local)` for every operand this statement reads, in the
/// one inventory every reader of operands shares; definitions are excluded.
pub fn forEachStmtRead(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    ctx: anytype,
    comptime note: fn (@TypeOf(ctx), LocalId) void,
) void {
    switch (stmt) {
        .assign_ref => |s| note(ctx, refOpSource(s.op)),
        .assign_call => |s| {
            const args = store.getLocalSpan(s.args);
            for (0..args.len) |index| note(ctx, GuardedList.at(args, index));
        },
        .assign_call_erased => |inline_stmt| {
            const s = store.stmtRow(inline_stmt.data);
            note(ctx, s.closure);
            emitSpan(store, ctx, note, s.args);
            if (s.reuse_source.get()) |reuse_source| note(ctx, reuse_source);
        },
        .assign_packed_erased_fn => |inline_stmt| {
            const s = store.stmtRow(inline_stmt.data);
            if (s.capture.get()) |capture| note(ctx, capture);
            if (s.reuse.get()) |reuse| note(ctx, reuse);
        },
        .assign_low_level => |s| {
            const args = store.getLocalSpan(s.args);
            for (0..args.len) |index| note(ctx, GuardedList.at(args, index));
        },
        .assign_list => |s| {
            const elems = store.getLocalSpan(s.elems);
            for (0..elems.len) |index| note(ctx, GuardedList.at(elems, index));
        },
        .assign_struct => |s| {
            const fields = store.getLocalSpan(s.fields);
            for (0..fields.len) |index| note(ctx, GuardedList.at(fields, index));
        },
        .assign_tag => |s| {
            if (s.payload) |payload| note(ctx, payload);
        },
        .dyn => |s| {
            const operands = DynOps.Operands.of(store.stmtRow(s.data));
            for (operands.singles[0..operands.single_count]) |local| note(ctx, local);
            for (operands.spans[0..operands.span_count]) |span| emitSpan(store, ctx, note, span);
        },
        .store_struct => |s| {
            note(ctx, s.dest);
            const fields = store.getLocalSpan(s.fields);
            for (0..fields.len) |index| note(ctx, GuardedList.at(fields, index));
        },
        .store_tag => |s| {
            note(ctx, s.dest);
            if (s.payload) |payload| note(ctx, payload);
        },
        inline .set_local, .ret, .incref, .decref, .free => |s| note(ctx, s.value),
        inline .debug, .expect_err => |s| note(ctx, s.message),
        .expect => |s| note(ctx, s.condition),
        .switch_stmt => |s| note(ctx, s.cond),
        .switch_initialized_payload => |s| {
            note(ctx, s.cond);
            note(ctx, s.payload);
        },
        inline .str_match, .str_match_set => |s| note(ctx, s.source),
        .crash => |s| if (s.msg.localId()) |message| note(ctx, message),
        .decref_if_initialized => |s| {
            note(ctx, s.cond);
            note(ctx, s.value);
        },
        .init_uninitialized,
        .assign_literal,
        .join,
        .jump,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => {},
    }
}

/// Have the statement `stmt_id` read `named(ctx, local)` wherever it reads a
/// refcounted `local` by name. For passes that run before ARC.
pub fn renameReads(
    allocator: Allocator,
    store: *LirStore,
    stmt_id: CFStmtId,
    ctx: anytype,
    comptime named: fn (@TypeOf(ctx), LocalId) LocalId,
) Allocator.Error!void {
    const Names = struct {
        allocator: Allocator,
        store: *LirStore,
        ctx: @TypeOf(ctx),
        found: bool = false,

        fn visit(self: *@This(), local: LocalId) void {
            if (named(self.ctx, local) != local) self.found = true;
        }

        fn operand(self: *@This(), local: LocalId) Allocator.Error!LocalId {
            return named(self.ctx, local);
        }

        fn span(self: *@This(), locals: LIR.LocalSpan) Allocator.Error!LIR.LocalSpan {
            const renamed = try self.allocator.alloc(LocalId, self.store.getLocalSpan(locals).len);
            defer self.allocator.free(renamed);
            for (renamed, 0..) |*local, index| local.* = named(self.ctx, GuardedList.at(self.store.getLocalSpan(locals), index));
            return self.store.addLocalSpan(renamed);
        }
    };
    var names = Names{ .allocator = allocator, .store = store, .ctx = ctx };
    var stmt = store.getCFStmt(stmt_id);
    forEachStmtRead(store, stmt, &names, Names.visit);
    if (!names.found) return;
    switch (stmt) {
        .assign_ref => |*assign| assign.op.source = named(ctx, assign.op.source),
        inline .assign_call, .assign_low_level => |*assign| assign.args = try names.span(assign.args),
        .assign_list => |*assign| assign.elems = try names.span(assign.elems),
        inline .assign_struct, .store_struct => |*assign| assign.fields = try names.span(assign.fields),
        inline .assign_tag, .store_tag => |*assign| assign.payload = named(ctx, assign.payload.?),
        .assign_call_erased => |assign| {
            var call = store.stmtRow(assign.data);
            call.closure = named(ctx, call.closure);
            call.args = try names.span(call.args);
            if (call.reuse_source.get()) |source| call.reuse_source = .some(named(ctx, source));
            store.replaceStmtRow(assign.data, call);
        },
        .assign_packed_erased_fn => |assign| {
            var callable = store.stmtRow(assign.data);
            if (callable.capture.get()) |capture| callable.capture = .some(named(ctx, capture));
            if (callable.reuse.get()) |reuse| callable.reuse = .some(named(ctx, reuse));
            store.replaceStmtRow(assign.data, callable);
        },
        .dyn => |assign| store.replaceStmtRow(assign.data, try DynOps.remapOperands(store, store.stmtRow(assign.data), &names, Names.operand)),
        inline .set_local, .ret => |*read| read.value = named(ctx, read.value),
        inline .debug, .expect_err => |*read| read.message = named(ctx, read.message),
        inline .str_match, .str_match_set => |*read| read.source = named(ctx, read.source),
        .crash => |*crash| crash.msg = .{ .local = named(ctx, crash.msg.local) },
        .expect,
        .switch_stmt,
        .switch_initialized_payload,
        .init_uninitialized,
        .assign_literal,
        .join,
        .jump,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => unreachable, // these read no refcounted value by name
        .incref, .decref, .decref_if_initialized, .free => unreachable, // only ARC adds these
    }
    store.getCFStmtPtr(stmt_id).* = stmt;
}

/// Like `countReachableDefs`, using the procedure task's scratch allocator.
pub fn countReachableDefsWithAllocator(store: *LirStore, body: CFStmtId, allocator: Allocator) Allocator.Error!ReadCounts {
    return countReachable(store, body, allocator, null, .defs);
}

/// Count writes using retained worker storage, independently of live read counts.
pub fn countReachableDefsWithScratch(store: *LirStore, body: CFStmtId, scratch: *AnalysisScratch) Allocator.Error!ReadCounts {
    return countReachable(store, body, scratch.counts.allocator, scratch, .defs);
}

fn countReachable(store: *LirStore, body: CFStmtId, allocator: Allocator, scratch: ?*AnalysisScratch, comptime kind: enum { reads, defs, binders }) Allocator.Error!ReadCounts {
    var counts: ReadCounts = if (scratch) |owner| try owner.acquireCounts() else .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) };
    errdefer counts.deinit();
    var walk = if (scratch) |owner| try ReachableStmts.initWithScratch(store, body, owner) else try ReachableStmts.initWithAllocator(store, body, allocator);
    defer walk.deinit();

    while (try walk.next()) |stmt_id| {
        switch (kind) {
            .reads => forEachStmtRead(store, store.getCFStmt(stmt_id), &counts, noteReachableRead),
            .defs => forEachStmtDef(store, store.getCFStmt(stmt_id), &counts, noteReachableRead),
            .binders => visitStmtDefinitions(store, &counts, stmt_id),
        }
        if (counts.failure) |err| return err;
    }
    return counts;
}

/// Call `note(ctx, local)` for every local this statement defines, in the
/// one inventory every reader of definitions shares; operand reads are
/// excluded.
pub fn forEachStmtDef(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    ctx: anytype,
    comptime note: fn (@TypeOf(ctx), LocalId) void,
) void {
    switch (stmt) {
        inline .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .set_local,
        => |s| note(ctx, s.target),
        .assign_call => |s| note(ctx, s.target),
        .assign_call_erased => |s| note(ctx, s.target),
        .dyn => |s| if (s.target) |target| note(ctx, target),
        .join => |s| emitSpan(store, ctx, note, s.params),
        .str_match => |s_stmt| blk_s: {
            const s = store.stmtRow(s_stmt.data);
            break :blk_s emitStepCaptures(store, ctx, note, s.steps);
        },
        .str_match_set => |s| {
            const arms = store.getStrMatchArms(s.arms);
            for (0..arms.len) |index| emitStepCaptures(store, ctx, note, GuardedList.at(arms, index).steps);
        },
        .store_struct,
        .store_tag,
        .debug,
        .expect,
        .expect_err,
        .switch_stmt,
        .switch_initialized_payload,
        .ret,
        .crash,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .jump,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => {},
    }
}

/// The one local a reference operation reads.
pub fn refOpSource(op: LIR.RefOp) LocalId {
    return switch (op.kind) {
        .local => op.source,
        inline .discriminant, .field, .tag_payload, .tag_payload_struct => op.source,
        inline .list_reinterpret, .nominal => op.source,
    };
}

/// Whether `stmt` reads `needle` as an operand.
pub fn stmtReadsLocal(store: *const LirStore, stmt: LIR.CFStmt, needle: LocalId) bool {
    var probe: LocalProbe = .{ .needle = needle };
    forEachStmtRead(store, stmt, &probe, LocalProbe.note);
    return probe.hit;
}

/// Whether `stmt` reads or defines `needle`.
pub fn stmtMentionsLocal(store: *const LirStore, stmt: LIR.CFStmt, needle: LocalId) bool {
    var probe: LocalProbe = .{ .needle = needle };
    forEachStmtRead(store, stmt, &probe, LocalProbe.note);
    forEachStmtDef(store, stmt, &probe, LocalProbe.note);
    return probe.hit;
}

const LocalProbe = struct {
    needle: LocalId,
    hit: bool = false,

    fn note(self: *LocalProbe, local: LocalId) void {
        if (local == self.needle) self.hit = true;
    }
};

/// `forEachStmtRead` with a fallible `note`; stops noting after the first
/// failure and returns it.
pub fn tryForEachStmtRead(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    ctx: anytype,
    comptime note: fn (@TypeOf(ctx), LocalId) Allocator.Error!void,
) Allocator.Error!void {
    var adapter: FallibleNote(@TypeOf(ctx), note) = .{ .ctx = ctx };
    forEachStmtRead(store, stmt, &adapter, @TypeOf(adapter).call);
    if (adapter.failure) |err| return err;
}

/// `forEachStmtDef` with a fallible `note`; stops noting after the first
/// failure and returns it.
pub fn tryForEachStmtDef(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    ctx: anytype,
    comptime note: fn (@TypeOf(ctx), LocalId) Allocator.Error!void,
) Allocator.Error!void {
    var adapter: FallibleNote(@TypeOf(ctx), note) = .{ .ctx = ctx };
    forEachStmtDef(store, stmt, &adapter, @TypeOf(adapter).call);
    if (adapter.failure) |err| return err;
}

fn FallibleNote(comptime Ctx: type, comptime note: fn (Ctx, LocalId) Allocator.Error!void) type {
    return struct {
        ctx: Ctx,
        failure: ?Allocator.Error = null,

        fn call(self: *@This(), local: LocalId) void {
            if (self.failure != null) return;
            note(self.ctx, local) catch |err| {
                self.failure = err;
            };
        }
    };
}

/// The one local an assigning statement writes: its `target`, including a
/// `set_local` rebinding. Statements that bind several locals (joins, string
/// matches), write through a pointer (`store_*`), or write nothing have none;
/// `forEachStmtDef` enumerates every binder.
pub fn definedTarget(stmt: LIR.CFStmt) ?LocalId {
    return switch (stmt) {
        inline .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .set_local,
        => |s| s.target,
        .dyn => |s| s.target,
        .join,
        .jump,
        .store_struct,
        .store_tag,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .ret,
        .crash,
        => null,
    };
}

/// `producer`, a statement that defines a local, defining `target` instead. A
/// write of a join parameter becomes the definition of `target`.
pub fn defining(producer: LIR.CFStmt, target: LocalId) LIR.CFStmt {
    var result = producer;
    switch (result) {
        .set_local => |write| return .{ .assign_ref = .{
            .target = target,
            .op = LIR.RefOp.local(write.value),
            .next = write.next,
        } },
        inline .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .dyn,
        => |*definition| definition.target = target,
        .join,
        .jump,
        .store_struct,
        .store_tag,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .ret,
        .crash,
        => base.invariant("body clone invariant violated: a {s} statement defines no local", .{@tagName(producer)}),
    }
    return result;
}

/// The one local a statement overwrites as a value: `definedTarget`, or the
/// destination a `store_struct`/`store_tag` writes through.
pub fn writtenLocal(stmt: LIR.CFStmt) ?LocalId {
    return switch (stmt) {
        inline .store_struct, .store_tag => |s| s.dest,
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
        .set_local,
        .dyn,
        .debug,
        .expect,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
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
        .crash,
        => definedTarget(stmt),
    };
}

/// The tag a statement constructs, if its discriminant is independent of the
/// instantiation. A descriptor-backed constructor may have a known tag even
/// though it cannot know the representation of its payload. A read of a
/// constant tag union constructs the tag its producer named.
pub fn constructedDiscriminant(store: *const LirStore, stmt: LIR.CFStmt) ?u32 {
    if (stmt == .assign_tag) return stmt.assign_tag.discriminant;
    if (stmt == .assign_literal) return store.literalExtra(stmt.assign_literal.value).discriminant;
    if (stmt != .dyn) return null;
    const op = store.stmtRow(stmt.dyn.data);
    if (op != .tag) return null;
    return switch (op.tag.discriminant) {
        .immediate => |index| index,
        .local => null,
    };
}

/// The local whose value a statement gives its target as it is.
pub fn copiedLocal(stmt: LIR.CFStmt) ?LocalId {
    if (stmt == .set_local) return stmt.set_local.value;
    if (stmt == .assign_ref and stmt.assign_ref.op.kind == .local) return stmt.assign_ref.op.source;
    return null;
}

/// Call `visit(ctx, successor)` for every statement control can transfer to
/// directly from `stmt`: a straight-line `next`, switch arms before the
/// default, both payload-initialization arms, match hits before misses, and
/// a join's remainder. A switch continuation is release-placement metadata
/// that the arms reach through their own chains, so it is not an edge; a
/// join body is entered only by jumps, and a jump's successor is its
/// target's body, which the caller resolves through its own join index.
/// Flow analyses that must not see dead join bodies walk these edges;
/// `appendSuccessors` covers every reachable statement instead.
pub fn forEachFlowSuccessor(
    store: *const LirStore,
    stmt: LIR.CFStmt,
    ctx: anytype,
    comptime visit: fn (@TypeOf(ctx), CFStmtId) Allocator.Error!void,
) Allocator.Error!void {
    const Visitor = struct {
        ctx: @TypeOf(ctx),
        failure: ?Allocator.Error = null,

        fn call(self: *@This(), successor: CFStmtId) void {
            if (self.failure != null) return;
            visit(self.ctx, successor) catch |err| {
                self.failure = err;
            };
        }
    };
    var visitor: Visitor = .{ .ctx = ctx };
    forEachSuccessor(store, &stmt, .{ .switch_edges = .arms_only, .join_body = false }, &visitor, Visitor.call);
    if (visitor.failure) |err| return err;
}

fn emitStepCaptures(store: *const LirStore, ctx: anytype, comptime note: fn (@TypeOf(ctx), LocalId) void, span: LIR.StrMatchStepSpan) void {
    const steps = store.getStrMatchSteps(span);
    for (0..steps.len) |index| switch (GuardedList.at(steps, index).capture) {
        .discard => {},
        .view => |local| note(ctx, local),
    };
}

fn noteRead(counts: []u32, local: LocalId) void {
    counts[@backingInt(local)] += 1;
}

fn noteReachableRead(counts: *ReadCounts, local: LocalId) void {
    if (counts.failure != null) return;
    const entry = counts.counts.getOrPut(local) catch |err| {
        counts.failure = err;
        return;
    };
    if (!entry.found_existing) entry.value_ptr.* = 0;
    entry.value_ptr.* += 1;
}

fn emitSpan(store: *const LirStore, ctx: anytype, comptime note: fn (@TypeOf(ctx), LocalId) void, span: LIR.LocalSpan) void {
    const locals = store.getLocalSpan(span);
    for (0..locals.len) |index| note(ctx, GuardedList.at(locals, index));
}

/// Compact a sorted slice of local ids in place, returning the length of the
/// deduplicated prefix. Callers sort with `localIdLessThan` first.
pub fn uniqueSortedLocals(items: []LocalId) usize {
    var unique_len: usize = 0;
    for (items, 0..) |local, idx| {
        if (idx > 0 and items[unique_len - 1] == local) continue;
        items[unique_len] = local;
        unique_len += 1;
    }
    return unique_len;
}

/// Order two local ids by their integer index, for `std.mem.sort`.
pub fn localIdLessThan(_: void, a: LocalId, b: LocalId) bool {
    return @backingInt(a) < @backingInt(b);
}

/// Add `locals`, the store's newest, to the frame of `proc_id`. The inventory
/// stays sorted.
pub fn addFrameLocals(allocator: Allocator, store: *LirStore, proc_id: LIR.LirProcSpecId, locals: []const LocalId) Allocator.Error!void {
    if (locals.len == 0) return;
    const old = store.getLocalSpan(store.getProcSpecImmediate(proc_id).frame_locals);
    const merged = try allocator.alloc(LocalId, old.len + locals.len);
    defer allocator.free(merged);
    for (merged[0..old.len], 0..) |*local, index| local.* = GuardedList.at(old, index);
    @memcpy(merged[old.len..], locals);
    const span = try store.addLocalSpan(merged);
    store.getProcSpecPtr(proc_id).frame_locals = span;
}

/// The body of a proc these passes may rewrite, or null when the proc has no
/// body of its own to clone: a hosted proc's implementation comes from the
/// host, and a non-Roc ABI proc's calling convention is fixed by its boundary.
pub fn rewritableProcBody(store: *const LirStore, proc_id: LIR.LirProcSpecId) ?CFStmtId {
    const proc = store.getProcSpecImmediate(proc_id);
    if (proc.hosted.get() != null or proc.abi != .roc) return null;
    return proc.body.get();
}

/// Whether the results of `proc` are one of several variants, so that what it
/// leaves of its parameters can depend on which one comes back.
pub fn returnsVariants(layouts: *const layout_mod.Store, proc: LIR.LirProcSpec) bool {
    if (proc.dyn_result != .none) return true;
    const result = layouts.getLayout(proc.ret_layout);
    return result.tag == .tag_union and layouts.getTagUnionInfo(result).variants.len >= 2;
}

/// The body of a proc whose statements a pass may change without changing what
/// it takes or returns, or null when it has none of its own.
pub fn editableProcBody(store: *const LirStore, proc_id: LIR.LirProcSpecId) ?CFStmtId {
    const proc = store.getProcSpecImmediate(proc_id);
    return if (proc.hosted.get() == null) proc.body.get() else null;
}

/// Every statement reachable from a proc body, visited exactly once. Shared
/// join targets are reached through whichever predecessor arrives first.
pub const ReachableStmts = struct {
    store: *const LirStore,
    allocator: Allocator,
    work: std.ArrayList(CFStmtId),
    visited: collections.DenseMap(CFStmtId, void),
    lease: ?*WalkPool.Lease = null,
    /// The work stack's length before `next` pushed the successors of the
    /// statement it returned last.
    last_successors_start: usize = 0,

    /// Start a walk rooted at `body`.
    pub fn init(store: *const LirStore, body: CFStmtId) Allocator.Error!ReachableStmts {
        return initWithAllocator(store, body, store.allocator);
    }

    pub fn initWithAllocator(store: *const LirStore, body: CFStmtId, allocator: Allocator) Allocator.Error!ReachableStmts {
        var work = std.ArrayList(CFStmtId).empty;
        errdefer work.deinit(allocator);
        try work.append(allocator, body);
        return .{
            .store = store,
            .allocator = allocator,
            .work = work,
            .visited = collections.DenseMap(CFStmtId, void).init(allocator),
        };
    }

    /// Lease an empty traversal, including its retained work stack and visited map.
    pub fn initWithScratch(store: *const LirStore, body: CFStmtId, scratch: *AnalysisScratch) Allocator.Error!ReachableStmts {
        const lease = try scratch.walks.acquire();
        var walk: ReachableStmts = .{
            .store = store,
            .allocator = scratch.walks.allocator,
            .work = lease.value.work,
            .visited = lease.value.visited,
            .lease = lease,
        };
        lease.value = undefined;
        errdefer walk.deinit();
        try walk.work.append(walk.allocator, body);
        return walk;
    }

    /// Release the walk's scratch storage.
    pub fn deinit(self: *ReachableStmts) void {
        if (self.lease) |lease| {
            lease.release(.{ .work = self.work, .visited = self.visited });
        } else {
            self.work.deinit(self.allocator);
            self.visited.deinit();
        }
        self.* = undefined;
    }

    /// The next unvisited statement, or null when the walk is done.
    pub fn next(self: *ReachableStmts) Allocator.Error!?CFStmtId {
        while (self.work.pop()) |stmt_id| {
            const entry = try self.visited.getOrPut(stmt_id);
            if (entry.found_existing) continue;
            self.last_successors_start = self.work.items.len;
            try appendSuccessors(self.store, &self.work, stmt_id, self.allocator);
            return stmt_id;
        }
        return null;
    }

    /// Return `stmt`, the statement `next` returned last, to the walk after
    /// its contents were replaced: the successors pushed for its old contents
    /// are dropped, and `next` returns it again, followed by its new
    /// successors.
    pub fn revisitLast(self: *ReachableStmts, stmt: CFStmtId) Allocator.Error!void {
        self.work.shrinkRetainingCapacity(self.last_successors_start);
        _ = self.visited.remove(stmt);
        try self.work.append(self.allocator, stmt);
    }
};

/// Body-local definitions a copy of a loop body may rename: locals defined
/// only inside the body and read only there, so the copy's stores and loads
/// never share a slot with the original's. Every other local, the loop's
/// parameters included, is shared by both versions of the loop.
pub fn renamableBodyLocals(store: *LirStore, body: CFStmtId, proc_body: CFStmtId, scratch: *AnalysisScratch, allocator: Allocator) Allocator.Error!collections.DenseMap(LocalId, void) {
    var body_reads = try countReachableReadsWithScratch(store, body, scratch);
    defer body_reads.deinit();
    var body_defs = try countReachableDefsWithScratch(store, body, scratch);
    defer body_defs.deinit();
    var proc_reads = try countReachableReadsWithScratch(store, proc_body, scratch);
    defer proc_reads.deinit();
    var proc_defs = try countReachableDefsWithScratch(store, proc_body, scratch);
    defer proc_defs.deinit();
    var renamable = collections.DenseMap(LocalId, void).init(allocator);
    errdefer renamable.deinit();
    var defs = body_defs.counts.iterator();
    while (defs.next()) |entry| {
        const local = entry.key_ptr.*;
        if (entry.value_ptr.* > 0 and
            entry.value_ptr.* == proc_defs.get(local) and
            body_reads.get(local) == proc_reads.get(local))
        {
            try renamable.put(local, {});
        }
    }
    return renamable;
}

/// Clones a loop's body into a second version of that loop. Joins the body
/// declares get fresh identities, every jump back to the loop goes to the
/// copy instead, and a jump to a join that encloses the loop keeps its
/// target, so the copy may be placed anywhere those joins are in scope.
pub const LoopCopyRewriter = struct {
    loop_id: LIR.JoinPointId,
    copy_id: LIR.JoinPointId,
    renamable: *const collections.DenseMap(LocalId, void),
    join_map: collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId),
    next_join_point: *u32,

    pub fn preserveLocal(self: *LoopCopyRewriter, local: LocalId) bool {
        return !self.renamable.contains(local);
    }

    pub fn cloneRet(_: *LoopCopyRewriter, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        return try cloner.store.addCFStmt(.{ .ret = .{ .value = try cloner.mapLocal(value) } }, origin);
    }

    pub fn interceptStmt(self: *LoopCopyRewriter, cloner: anytype, _: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) Allocator.Error!Intercept {
        switch (stmt) {
            .join => |s| {
                const fresh: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join_point.*));
                self.next_join_point.* += 1;
                try self.join_map.put(s.id, fresh);
                return Intercept.two(s.body, s.remainder);
            },
            .jump => |s| {
                const target = if (s.target == self.loop_id) self.copy_id else (self.join_map.get(s.target) orelse s.target);
                return .{ .done = try cloner.store.addCFStmt(.{ .jump = .{ .target = target } }, origin) };
            },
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
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .ret,
            .crash,
            => return .none,
        }
    }

    pub fn finishIntercept(
        self: *LoopCopyRewriter,
        cloner: anytype,
        _: CFStmtId,
        stmt: LIR.CFStmt,
        origin: LIR.StmtOrigin,
        cloned: []const CFStmtId,
    ) Allocator.Error!CFStmtId {
        const s = switch (stmt) {
            .join => |join| join,
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => unreachable, // interceptStmt returns children only for join
        };
        return try cloner.store.addCFStmt(.{ .join = .{
            .id = self.join_map.get(s.id).?,
            .params = try cloner.mapLocalSpan(s.params),
            .body = cloned[0],
            .remainder = cloned[1],
            .extra = try cloner.mapJoinExtra(s.extra),
        } }, origin);
    }
};

/// A second version of the loop `join` declares, as a join `copy_id` over
/// the same parameter locals whose body is a copy of the loop's and whose
/// remainder enters it. The locals the copy made are appended to
/// `new_locals`. `exits` are the loop's shared exits, whose parameters the
/// copy writes as the loop does. The caller places the result where every
/// join the loop's body jumps out to is in scope.
pub fn cloneLoop(
    store: *LirStore,
    join: @FieldType(LIR.CFStmt, "join"),
    copy_id: LIR.JoinPointId,
    proc_body: CFStmtId,
    next_join_point: *u32,
    scratch: *AnalysisScratch,
    allocator: Allocator,
    new_locals: *std.ArrayList(LocalId),
    exits: []const LoopExit,
    origin: LIR.StmtOrigin,
) Allocator.Error!CFStmtId {
    var renamable = try renamableBodyLocals(store, join.body, proc_body, scratch, allocator);
    defer renamable.deinit();
    keepExitParams(store, exits, &renamable);
    var cloner = try BodyCloner(LoopCopyRewriter).initWithAllocator(store, .{
        .loop_id = join.id,
        .copy_id = copy_id,
        .renamable = &renamable,
        .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
        .next_join_point = next_join_point,
    }, allocator);
    defer cloner.deinit();
    defer cloner.rewriter.join_map.deinit();
    const body_copy = try cloner.cloneStmt(join.body);
    try new_locals.appendSlice(allocator, cloner.new_locals.items);
    const enter = try store.addCFStmt(.{ .jump = .{ .target = copy_id } }, origin);
    return try store.addCFStmt(.{ .join = .{
        .id = copy_id,
        .params = join.params,
        .body = body_copy,
        .remainder = enter,
    } }, origin);
}

/// One exit `shareLoopExits` moved out of a loop's body: the join both
/// versions of the loop jump to, the locals that join receives, and the
/// statement its body begins at.
pub const LoopExit = struct {
    id: LIR.JoinPointId,
    params: LIR.LocalSpan,
    body: CFStmtId,
};

/// What sharing an exit adds to a procedure: the join that declares it and a
/// jump to it from each of the loop's two versions. Copying the exit adds
/// its statements once more, so sharing an exit of at most this many
/// statements would not leave the procedure any smaller.
const shared_exit_cost: usize = 3;

/// Move the statements a loop runs only after it has exited out of the
/// loop's body, so that a second version of the loop continues into the
/// same statements instead of a copy of them.
///
/// `join` declares the loop. A statement in its body is on the loop's cycle
/// when a jump back to `join` is reachable from it, following straight-line
/// successors, every arm of a branch, a join's remainder, and a jump to a
/// join the body declares into that join's body. Every other statement in
/// the body runs after the pass through the loop that reaches it has
/// decided to leave: nothing it does can lead back to the loop's head. An
/// exit begins at such a statement that a cycle statement leads to
/// directly (as a successor, a branch arm, a branch's continuation, or the
/// body or remainder of a join on the cycle), and consists of every
/// statement reachable from there.
///
/// An exit is shared when
///
/// - it has more than `shared_exit_cost` statements, so that sharing it
///   leaves fewer statements than copying it;
/// - it is entered only at its first statement: no other exit begins
///   inside it, no branch on the cycle has its continuation inside it (the
///   arms of such a branch reach the continuation without crossing a join,
///   so the exit shared in their place begins at the continuation), and no
///   statement outside it leads to a statement inside it other than the
///   first. Two exits that run together into the same statements are each
///   entered from the other's side there, so neither is shared; the
///   statements from where they meet are an exit of their own, which both
///   lead to, and the short stretches before it stay in the loop;
/// - it holds no statement of an exit already shared;
/// - every jump inside it targets a join it declares itself or a join in
///   scope where the loop is declared, so it can run outside the body;
/// - every local it carries out of the loop and also defines is dead
///   wherever the exit jumps out to (see below).
///
/// Each shared exit gets a fresh join, declared by `declareLoopExits`
/// around both versions of the loop. What the exit carries out of the loop
/// is explicit: every local it reads that the loop's parameters or the
/// rest of the body define becomes a parameter of the join, and the join's
/// body is a copy of the exit that reads those parameters. LIR initializes
/// a local on every path to a read, so each carried local is initialized
/// wherever the loop enters the exit. Every edge from the loop into the
/// exit's first statement becomes one sequence that writes the parameters
/// and jumps to the join, which is how a jump hands values to any join:
/// ownership of each carried value passes to the join at the write, in the
/// frame that holds it, and nothing outside the loop reads a local that
/// only the loop's joins bind. The locals the copies make are appended to
/// `new_locals`. An exit that is not shared stays in the body.
///
/// An exit may define a local the rest of the body also defines: a
/// variable the loop assigns and the code after it assigns again. If the
/// exit defines the local before any read of it, the exit never sees the
/// loop's value; the local is not carried and the copy keeps it. Otherwise
/// the loop's value is carried like any other, and the copy of the exit
/// defines the parameter wherever the exit defined the local, so inside
/// the copy every read sees what it saw before. The local itself is then
/// no longer written by the exit, which is the same procedure only if
/// nothing that runs after the exit reads what the exit left in it. An
/// exit ends by returning or stopping, which reads nothing afterwards, or
/// by jumping to a join outside itself. The condition is that from the
/// body of every such join, following the procedure's control flow, no
/// read of the local is reached before a definition of it. A variable of
/// an enclosing loop that the exit assigns and jumps back with is read by
/// that loop, and such an exit stays in the body.
///
/// The parameters are written in the body and read outside it, so the copy
/// of the loop must write the same ones: `keepExitParams` takes them out of
/// the locals `renamableBodyLocals` lets a copy make its own.
pub fn shareLoopExits(
    store: *LirStore,
    join: @FieldType(LIR.CFStmt, "join"),
    proc_body: CFStmtId,
    next_join_point: *u32,
    scratch: *AnalysisScratch,
    allocator: Allocator,
    exits: *std.ArrayList(LoopExit),
    new_locals: *std.ArrayList(LocalId),
    kind: LIR.OriginKind,
) Allocator.Error!void {
    const Edge = struct { from: u32, to: u32 };
    var stmts = std.ArrayList(CFStmtId).empty;
    defer stmts.deinit(allocator);
    var index_of = collections.DenseMap(CFStmtId, u32).init(allocator);
    defer index_of.deinit();
    var join_bodies = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator);
    defer join_bodies.deinit();
    var successors = std.ArrayList(CFStmtId).empty;
    defer successors.deinit(allocator);

    // Every statement of the body, numbered, and the joins it declares.
    try stmts.append(allocator, join.body);
    try index_of.put(join.body, 0);
    var cursor: usize = 0;
    while (cursor < stmts.items.len) : (cursor += 1) {
        const stmt = store.getCFStmt(stmts.items[cursor]);
        if (stmt == .join) try join_bodies.put(stmt.join.id, stmt.join.body);
        successors.clearRetainingCapacity();
        try appendSuccessors(store, &successors, stmts.items[cursor], allocator);
        for (successors.items) |next| {
            const entry = try index_of.getOrPut(next);
            if (entry.found_existing) continue;
            entry.value_ptr.* = @intCast(stmts.items.len);
            try stmts.append(allocator, next);
        }
    }
    const count = stmts.items.len;

    // The control-flow edges, reversed: a join statement leads to its
    // remainder only, and a jump to a join of the body leads to that
    // join's body.
    var edges = std.ArrayList(Edge).empty;
    defer edges.deinit(allocator);
    var pending = std.ArrayList(u32).empty;
    defer pending.deinit(allocator);
    const on_cycle = try allocator.alloc(bool, count);
    defer allocator.free(on_cycle);
    @memset(on_cycle, false);
    for (stmts.items, 0..) |stmt_id, from| {
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .jump) {
            if (stmt.jump.target == join.id) {
                on_cycle[from] = true;
                try pending.append(allocator, @intCast(from));
            } else if (join_bodies.get(stmt.jump.target)) |target_body| {
                try edges.append(allocator, .{ .from = @intCast(from), .to = index_of.get(target_body).? });
            }
            continue;
        }
        successors.clearRetainingCapacity();
        try appendSuccessorsInOrder(store, &successors, stmt_id, allocator, .{ .join_body = false });
        for (successors.items) |next| try edges.append(allocator, .{ .from = @intCast(from), .to = index_of.get(next).? });
    }
    if (pending.items.len == 0) return;
    const pred_start = try allocator.alloc(u32, count + 1);
    defer allocator.free(pred_start);
    @memset(pred_start, 0);
    for (edges.items) |edge| pred_start[edge.to + 1] += 1;
    for (1..pred_start.len) |i| pred_start[i] += pred_start[i - 1];
    const preds = try allocator.alloc(u32, edges.items.len);
    defer allocator.free(preds);
    const fill = try allocator.alloc(u32, count);
    defer allocator.free(fill);
    @memcpy(fill, pred_start[0..count]);
    for (edges.items) |edge| {
        preds[fill[edge.to]] = edge.from;
        fill[edge.to] += 1;
    }
    while (pending.pop()) |current| {
        for (preds[pred_start[current]..pred_start[current + 1]]) |pred| {
            if (on_cycle[pred]) continue;
            on_cycle[pred] = true;
            try pending.append(allocator, pred);
        }
    }
    if (!on_cycle[0]) return;

    // Where the loop enters an exit: the statements off the cycle that a
    // cycle statement leads to, and the continuations of the cycle's
    // branches, which their arms lead to. Statements where two exits run
    // together join them below.
    const entered = try allocator.alloc(bool, count);
    defer allocator.free(entered);
    @memset(entered, false);
    var starts = std.ArrayList(u32).empty;
    defer starts.deinit(allocator);
    // Every statement's structural parents.
    var links = std.ArrayList(Edge).empty;
    defer links.deinit(allocator);
    for (stmts.items, 0..) |stmt_id, from| {
        successors.clearRetainingCapacity();
        try appendSuccessors(store, &successors, stmt_id, allocator);
        for (successors.items) |next| {
            const to = index_of.get(next).?;
            try links.append(allocator, .{ .from = @intCast(from), .to = to });
            if (!on_cycle[from] or on_cycle[to] or entered[to]) continue;
            entered[to] = true;
            try starts.append(allocator, to);
        }
    }
    const parent_start = try allocator.alloc(u32, count + 1);
    defer allocator.free(parent_start);
    @memset(parent_start, 0);
    for (links.items) |link| parent_start[link.to + 1] += 1;
    for (1..parent_start.len) |i| parent_start[i] += parent_start[i - 1];
    const parents = try allocator.alloc(u32, links.items.len);
    defer allocator.free(parents);
    @memcpy(fill, parent_start[0..count]);
    for (links.items) |link| {
        parents[fill[link.to]] = link.from;
        fill[link.to] += 1;
    }

    // How many statements of the body define each local, the loop's own
    // parameters counted as defined by the loop.
    const LocalCounts = struct {
        counts: collections.DenseMap(LocalId, u32),
        order: ?*std.ArrayList(LocalId) = null,
        allocator: Allocator,
        failure: ?Allocator.Error = null,

        fn note(self: *@This(), local: LocalId) void {
            if (self.failure != null) return;
            const entry = self.counts.getOrPut(local) catch |err| {
                self.failure = err;
                return;
            };
            if (!entry.found_existing) {
                entry.value_ptr.* = 0;
                if (self.order) |order| order.append(self.allocator, local) catch |err| {
                    self.failure = err;
                    return;
                };
            }
            entry.value_ptr.* += 1;
        }
    };
    var body_defs = LocalCounts{ .counts = collections.DenseMap(LocalId, u32).init(allocator), .allocator = allocator };
    defer body_defs.counts.deinit();
    {
        const params = store.getLocalSpan(join.params);
        for (0..GuardedList.borrowLen(params)) |i| body_defs.note(GuardedList.at(params, i));
    }
    for (stmts.items) |stmt_id| forEachStmtDef(store, store.getCFStmt(stmt_id), &body_defs, LocalCounts.note);
    if (body_defs.failure) |err| return err;

    // The exits to share. `shared` maps an exit's first statement to the
    // statement that replaces every edge into it: the writes of the exit's
    // parameters, ending in the jump to its join.
    var shared = collections.DenseMap(CFStmtId, CFStmtId).init(allocator);
    defer shared.deinit();
    // The start of the exit region each statement was last gathered into.
    const in_region = try allocator.alloc(collections.OptionalU32, count);
    defer allocator.free(in_region);
    @memset(in_region, .none);
    const claimed = try allocator.alloc(bool, count);
    defer allocator.free(claimed);
    @memset(claimed, false);
    var declared = collections.DenseMap(LIR.JoinPointId, void).init(allocator);
    defer declared.deinit();
    var region_defs = LocalCounts{ .counts = collections.DenseMap(LocalId, u32).init(allocator), .allocator = allocator };
    defer region_defs.counts.deinit();
    var read_order = std.ArrayList(LocalId).empty;
    defer read_order.deinit(allocator);
    var region_reads = LocalCounts{ .counts = collections.DenseMap(LocalId, u32).init(allocator), .order = &read_order, .allocator = allocator };
    defer region_reads.counts.deinit();
    var carried = collections.DenseMap(LocalId, void).init(allocator);
    defer carried.deinit();
    // Every join of the procedure and its body, collected when the first
    // exit that redefines a carried local asks.
    var proc_joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator);
    defer proc_joins.deinit();
    var proc_joins_ready = false;
    var params = std.ArrayList(LocalId).empty;
    defer params.deinit(allocator);
    const first_exit = exits.items.len;
    var start_cursor: usize = 0;
    while (start_cursor < starts.items.len) : (start_cursor += 1) {
        const start = starts.items[start_cursor];
        // The exit's statements, and whether the loop enters it anywhere
        // but at its first.
        declared.clearRetainingCapacity();
        pending.clearRetainingCapacity();
        try pending.append(allocator, start);
        const region: collections.OptionalU32 = .some(start);
        in_region[start] = region;
        var entered_once = !claimed[start];
        var region_cursor: usize = 0;
        while (region_cursor < pending.items.len) : (region_cursor += 1) {
            const current = pending.items[region_cursor];
            const stmt = store.getCFStmt(stmts.items[current]);
            if (stmt == .join) try declared.put(stmt.join.id, {});
            successors.clearRetainingCapacity();
            try appendSuccessors(store, &successors, stmts.items[current], allocator);
            for (successors.items) |next| {
                const to = index_of.get(next).?;
                if (entered[to] or claimed[to]) entered_once = false;
                if (in_region[to] == region) continue;
                in_region[to] = region;
                try pending.append(allocator, to);
            }
        }
        // A statement inside that something outside leads to is where this
        // exit runs together with another: the statements from there on
        // are an exit of their own, entered from both.
        for (pending.items[1..]) |current| {
            for (parents[parent_start[current]..parent_start[current + 1]]) |parent| {
                if (in_region[parent] == region) continue;
                entered_once = false;
                if (entered[current]) continue;
                entered[current] = true;
                try starts.append(allocator, current);
            }
        }
        if (!entered_once or pending.items.len <= shared_exit_cost) continue;
        var in_scope = true;
        for (pending.items) |current| {
            const stmt = store.getCFStmt(stmts.items[current]);
            if (stmt != .jump) continue;
            if (join_bodies.contains(stmt.jump.target) and !declared.contains(stmt.jump.target)) in_scope = false;
        }
        if (!in_scope) continue;

        // What the exit carries out of the loop: the locals it reads that
        // the rest of the body defines. A local both sides define has no
        // one value to carry.
        region_defs.counts.clearRetainingCapacity();
        region_reads.counts.clearRetainingCapacity();
        read_order.clearRetainingCapacity();
        for (pending.items) |current| {
            const stmt = store.getCFStmt(stmts.items[current]);
            forEachStmtDef(store, stmt, &region_defs, LocalCounts.note);
            forEachStmtRead(store, stmt, &region_reads, LocalCounts.note);
        }
        if (region_defs.failure) |err| return err;
        if (region_reads.failure) |err| return err;
        carried.clearRetainingCapacity();
        params.clearRetainingCapacity();
        var carries = true;
        for (read_order.items) |local| {
            const in_body = body_defs.counts.get(local) orelse continue;
            const in_exit = region_defs.counts.get(local) orelse 0;
            if (in_body == in_exit) continue;
            if (in_exit != 0) {
                // The exit also defines the local. Where no read of it
                // comes before a definition, the exit never sees the
                // loop's value and there is nothing to carry.
                if (!try readsBeforeDefining(store, &join_bodies, stmts.items[start], local, &successors, allocator)) continue;
                // Its copy defines the parameter where the exit defined
                // the local, so what the exit leaves in the local must be
                // dead: wherever the exit jumps out to, no read of the
                // local comes before a definition of it.
                if (!proc_joins_ready) {
                    proc_joins_ready = true;
                    var walk = try ReachableStmts.initWithScratch(store, proc_body, scratch);
                    defer walk.deinit();
                    while (try walk.next()) |stmt_id| {
                        const stmt = store.getCFStmt(stmt_id);
                        if (stmt == .join) try proc_joins.put(stmt.join.id, stmt.join.body);
                    }
                }
                var dead_after = true;
                for (pending.items) |current| {
                    const stmt = store.getCFStmt(stmts.items[current]);
                    if (stmt != .jump or declared.contains(stmt.jump.target)) continue;
                    const target_body = proc_joins.get(stmt.jump.target) orelse {
                        dead_after = false;
                        break;
                    };
                    if (try readsBeforeDefining(store, &proc_joins, target_body, local, &successors, allocator)) {
                        dead_after = false;
                        break;
                    }
                }
                if (!dead_after) {
                    carries = false;
                    break;
                }
            }
            try carried.put(local, {});
        }
        if (!carries) continue;
        for (pending.items) |current| claimed[current] = true;

        // The exit as the body of its join: a copy that reads each carried
        // local as a parameter of the join.
        const exit_id: LIR.JoinPointId = @fromBackingInt(next_join_point.*);
        next_join_point.* += 1;
        var cloner = try BodyCloner(LoopCopyRewriter).initWithAllocator(store, .{
            .loop_id = join.id,
            .copy_id = join.id,
            .renamable = &carried,
            .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
            .next_join_point = next_join_point,
        }, allocator);
        defer cloner.deinit();
        defer cloner.rewriter.join_map.deinit();
        const exit_body = try cloner.cloneStmt(stmts.items[start]);
        for (read_order.items) |local| {
            if (carried.contains(local)) try params.append(allocator, try cloner.mapLocal(local));
        }
        try new_locals.appendSlice(allocator, cloner.new_locals.items);

        var origin = store.stmtOrigin(stmts.items[start]);
        origin.kind = kind;
        var leave = try store.addCFStmt(.{ .jump = .{ .target = exit_id } }, origin);
        var param_index: usize = 0;
        for (read_order.items) |local| {
            if (!carried.contains(local)) continue;
            leave = try store.addCFStmt(.{ .set_local = .{
                .target = params.items[param_index],
                .value = local,
                .mode = .initialize_join_param,
                .next = leave,
            } }, origin);
            param_index += 1;
        }
        try shared.put(stmts.items[start], leave);
        try exits.append(allocator, .{ .id = exit_id, .body = exit_body, .params = try store.addLocalSpan(params.items) });
    }
    if (exits.items.len == first_exit) return;

    // Every edge from the statements left in the body into a shared exit
    // becomes that exit's parameter writes and jump. Edges are redirected
    // before they are followed, so the walk stays in the body.
    const Redirect = struct {
        shared: *const collections.DenseMap(CFStmtId, CFStmtId),

        fn resolve(self: *const @This(), successor: CFStmtId) CFStmtId {
            return self.shared.get(successor) orelse successor;
        }
    };
    const redirect = Redirect{ .shared = &shared };
    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, join.body);
    while (work.pop()) |stmt_id| {
        if ((try seen.getOrPut(stmt_id)).found_existing) continue;
        redirectSuccessors(store, stmt_id, &redirect, Redirect.resolve);
        try appendSuccessors(store, &work, stmt_id, allocator);
    }
}

/// Whether some path from `from` reads `local` before defining it. The
/// walk follows control flow: straight-line successors, every arm of a
/// branch, a join's remainder, and a jump into the body `joins` gives for
/// its target; a jump to any other join ends its path. It stops at each
/// statement that defines the local without reading it.
fn readsBeforeDefining(
    store: *const LirStore,
    joins: *const collections.DenseMap(LIR.JoinPointId, CFStmtId),
    from: CFStmtId,
    local: LocalId,
    successors: *std.ArrayList(CFStmtId),
    allocator: Allocator,
) Allocator.Error!bool {
    const Defines = struct {
        local: LocalId,
        found: bool = false,

        fn note(self: *@This(), defined: LocalId) void {
            if (defined == self.local) self.found = true;
        }
    };
    var seen = collections.DenseMap(CFStmtId, void).init(allocator);
    defer seen.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);
    try work.append(allocator, from);
    while (work.pop()) |current| {
        if ((try seen.getOrPut(current)).found_existing) continue;
        const stmt = store.getCFStmt(current);
        switch (stmt) {
            .jump => |jump| {
                if (joins.get(jump.target)) |target_body| try work.append(allocator, target_body);
                continue;
            },
            // A join's parameters are written by the jumps to it.
            .join => {},
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .ret, .crash => {
                if (stmtReadsLocal(store, stmt, local)) return true;
                var defines = Defines{ .local = local };
                forEachStmtDef(store, stmt, &defines, Defines.note);
                if (defines.found) continue;
            },
        }
        successors.clearRetainingCapacity();
        try appendSuccessorsInOrder(store, successors, current, allocator, .{ .join_body = false });
        for (successors.items) |next| try work.append(allocator, next);
    }
    return false;
}

/// Take the parameters of a loop's shared exits out of the locals a copy of
/// the loop's body may make its own: the body writes them and the exits,
/// which the body does not hold, read them.
pub fn keepExitParams(store: *const LirStore, exits: []const LoopExit, renamable: *collections.DenseMap(LocalId, void)) void {
    for (exits) |exit| {
        const params = store.getLocalSpan(exit.params);
        for (0..GuardedList.borrowLen(params)) |i| _ = renamable.remove(GuardedList.at(params, i));
    }
}

/// Declare the exits `shareLoopExits` moved out of a loop around `inner`,
/// which holds every version of that loop, and return the statement that
/// declares them all. A jump to an exit's join targets an enclosing join
/// from anywhere in `inner`, and each exit's own jumps target joins in
/// scope where the loop was declared, which is where the exits now are.
pub fn declareLoopExits(store: *LirStore, exits: []const LoopExit, inner: CFStmtId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
    var head = inner;
    for (exits) |exit| {
        head = try store.addCFStmt(.{ .join = .{
            .id = exit.id,
            .params = exit.params,
            .body = exit.body,
            .remainder = head,
        } }, origin);
    }
    return head;
}

/// Like `collectReachableDefinitions`, with independently owned scratch.
pub fn collectReachableDefinitionsWithAllocator(store: *LirStore, body: CFStmtId, allocator: Allocator) Allocator.Error!ReadCounts {
    return countReachable(store, body, allocator, null, .binders);
}

/// Collect lexical binders using an independent lease from the worker's storage.
pub fn collectReachableDefinitionsWithScratch(store: *LirStore, body: CFStmtId, scratch: *AnalysisScratch) Allocator.Error!ReadCounts {
    return countReachable(store, body, scratch.counts.allocator, scratch, .binders);
}

/// Add exact lexical binders without allocating for unrelated local identities.
pub fn markStmtDefinitionsSparse(store: *const LirStore, defined: *ReadCounts, stmt_id: CFStmtId) Allocator.Error!void {
    visitStmtDefinitions(store, defined, stmt_id);
    if (defined.failure) |err| return err;
}

fn noteDefinition(defined: anytype, local: LocalId) void {
    const Defined = @TypeOf(defined);
    if (Defined == *ReadCounts) {
        noteReachableRead(defined, local);
    } else if (@typeInfo(Defined) == .pointer and @typeInfo(Defined).pointer.size == .one) {
        defined.noteDefinition(local);
    } else {
        defined[@backingInt(local)] = true;
    }
}

/// Mark every local `stmt_id` binds, in `defined` (a `*ReadCounts`, a
/// `[]bool` row, or a pointer to a marker with a `noteDefinition(local)`
/// method): statement targets, join parameters
/// including the maybe-uninitialized ones, and string-match captures. A
/// `set_local` rebinds an existing local and is not a binder.
pub fn visitStmtDefinitions(store: *const LirStore, defined: anytype, stmt_id: CFStmtId) void {
    switch (store.getCFStmtImmediate(stmt_id).*) {
        inline .init_uninitialized,
        .assign_ref,
        .assign_literal,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        => |stmt| noteDefinition(defined, stmt.target),
        .assign_call => |stmt| noteDefinition(defined, stmt.target),
        .assign_call_erased => |stmt| noteDefinition(defined, stmt.target),
        .dyn => |stmt| if (stmt.target) |target| noteDefinition(defined, target),
        .join => |join| {
            const params = store.getLocalSpan(join.params);
            for (0..params.len) |index| noteDefinition(defined, GuardedList.at(params, index));
            const maybe_uninitialized = store.getLocalSpan(store.stmtRowOrDefault(join.extra).maybe_uninitialized_params);
            for (0..maybe_uninitialized.len) |index| noteDefinition(defined, GuardedList.at(maybe_uninitialized, index));
        },
        .str_match => |str_match_stmt| blk_str_match: {
            const str_match = store.stmtRow(str_match_stmt.data);
            break :blk_str_match markStrMatchDefinitions(store, defined, str_match.steps);
        },
        .str_match_set => |str_match_set| {
            const arms = store.getStrMatchArms(str_match_set.arms);
            for (0..arms.len) |index| {
                markStrMatchDefinitions(store, defined, GuardedList.at(arms, index).steps);
            }
        },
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
        .switch_stmt,
        .switch_initialized_payload,
        .jump,
        .ret,
        .crash,
        => {},
    }
}

fn markStrMatchDefinitions(store: *const LirStore, defined: anytype, span: LIR.StrMatchStepSpan) void {
    const steps = store.getStrMatchSteps(span);
    for (0..steps.len) |index| switch (GuardedList.at(steps, index).capture) {
        .discard => {},
        .view => |local| noteDefinition(defined, local),
    };
}

/// Whether every local in `chain` has exactly one read in `reads`, the
/// read counts of the procedure's reachable statements.
///
/// This is the soundness guard for fusing a call with the statement that
/// consumes its result: the result is aliased or consumed exactly once, each
/// alias feeds the next link exactly once, and the final value is the matched
/// consumer's only reader. Any extra read means the fusion would orphan a
/// still-live local, so both fusion passes must ask exactly this question.
pub fn chainIsSingleUse(reads: *const ReadCounts, chain: []const LocalId) bool {
    for (chain) |local| {
        if (reads.get(local) != 1) return false;
    }
    return true;
}

/// The statements a subtree clone must copy when its rewriter changes only
/// `seeds`. A copy defines fresh locals and declares fresh join identities,
/// so every reader of a local a copied statement defines and every jump to a
/// join a copied statement declares is copied too, and every predecessor of a
/// copied statement is copied so it can point at the copy. A jump reads its
/// target's parameters: its arguments are those locals, which a copied jump
/// bridges back to the target when the copy renamed them. Every other
/// statement reachable from `root` is shared unchanged by the clone: it stays
/// reachable through its original predecessors as well, and copying it would
/// duplicate code the rewrite leaves identical.
pub fn collectCopiedStmts(
    store: *LirStore,
    root: CFStmtId,
    seeds: []const CFStmtId,
    join_params: *const JoinParamIndex,
    allocator: Allocator,
) Allocator.Error!collections.DenseMap(CFStmtId, void) {
    const Edge = struct {
        key: u32,
        stmt: CFStmtId,

        fn lessThan(_: void, a: @This(), b: @This()) bool {
            return a.key < b.key;
        }
    };
    const ReaderCollector = struct {
        edges: *std.ArrayList(Edge),
        stmt: CFStmtId,
        allocator: Allocator,
        failure: ?Allocator.Error = null,

        fn note(self: *@This(), local: LocalId) void {
            if (self.failure != null) return;
            self.edges.append(self.allocator, .{ .key = @backingInt(local), .stmt = self.stmt }) catch |err| {
                self.failure = err;
            };
        }
    };

    // Reverse edges of the region, keyed by the statement, local, or join
    // each one leads back from.
    var predecessors = std.ArrayList(Edge).empty;
    defer predecessors.deinit(allocator);
    var readers = std.ArrayList(Edge).empty;
    defer readers.deinit(allocator);
    var jumps = std.ArrayList(Edge).empty;
    defer jumps.deinit(allocator);
    var successors = std.ArrayList(CFStmtId).empty;
    defer successors.deinit(allocator);
    var walk = try ReachableStmts.initWithAllocator(store, root, allocator);
    defer walk.deinit();
    while (try walk.next()) |stmt_id| {
        successors.clearRetainingCapacity();
        try appendSuccessors(store, &successors, stmt_id, allocator);
        for (successors.items) |successor| {
            try predecessors.append(allocator, .{ .key = @backingInt(successor), .stmt = stmt_id });
        }
        const stmt = store.getCFStmtImmediate(stmt_id);
        var collector: ReaderCollector = .{ .edges = &readers, .stmt = stmt_id, .allocator = allocator };
        forEachStmtRead(store, stmt.*, &collector, ReaderCollector.note);
        if (stmt.* == .jump) {
            const params = join_params.get(stmt.jump.target) orelse
                base.invariant("{s}", .{"subtree copy plan found a jump to an unknown join"});
            emitSpan(store, &collector, ReaderCollector.note, params);
            try jumps.append(allocator, .{ .key = @backingInt(stmt.jump.target), .stmt = stmt_id });
        }
        if (collector.failure) |err| return err;
    }
    std.mem.sort(Edge, predecessors.items, {}, Edge.lessThan);
    std.mem.sort(Edge, readers.items, {}, Edge.lessThan);
    std.mem.sort(Edge, jumps.items, {}, Edge.lessThan);

    var copied = collections.DenseMap(CFStmtId, void).init(allocator);
    errdefer copied.deinit();
    var work = std.ArrayList(CFStmtId).empty;
    defer work.deinit(allocator);
    try work.appendSlice(allocator, seeds);
    var defined: ReadCounts = .{ .counts = collections.DenseMap(LocalId, u32).init(allocator) };
    defer defined.deinit();
    while (work.pop()) |stmt_id| {
        const entry = try copied.getOrPut(stmt_id);
        if (entry.found_existing) continue;
        try appendEdgeStmts(Edge, &work, predecessors.items, @backingInt(stmt_id), allocator);
        defined.counts.clearRetainingCapacity();
        try markStmtDefinitionsSparse(store, &defined, stmt_id);
        var defined_locals = defined.counts.keyIterator();
        while (defined_locals.next()) |local| {
            try appendEdgeStmts(Edge, &work, readers.items, @backingInt(local.*), allocator);
        }
        const stmt = store.getCFStmt(stmt_id);
        if (stmt == .join) try appendEdgeStmts(Edge, &work, jumps.items, @backingInt(stmt.join.id), allocator);
    }
    return copied;
}

fn appendEdgeStmts(
    comptime Edge: type,
    work: *std.ArrayList(CFStmtId),
    edges: []const Edge,
    key: u32,
    allocator: Allocator,
) Allocator.Error!void {
    var index = std.sort.lowerBound(Edge, edges, key, struct {
        fn order(target: u32, edge: Edge) std.math.Order {
            return std.math.order(target, edge.key);
        }
    }.order);
    while (index < edges.len and edges[index].key == key) : (index += 1) {
        try work.append(allocator, edges[index].stmt);
    }
}

/// What a cloned call variant adds to the proc it was cloned from.
pub const CallVariantSpec = struct {
    /// Locals prepended to the variant's argument list, ahead of the source
    /// proc's own arguments. The fused call passes these at the call site.
    leading_args: []const LocalId,
    /// Locals the variant's frame needs that are neither its arguments nor
    /// created by cloning the body.
    extra_frame_locals: []const LocalId = &.{},
    /// The variant's return layout, which the rewritten returns produce.
    ret_layout: layout_mod.Idx,
};

/// Identity of a call variant of `source`. The variant is determined by the
/// source procedure, the shape of the variant specification, and the layouts
/// of its leading arguments and return, which are digested by content so the
/// identity names the same variant in every program.
fn callVariantIdentity(
    store: *const LirStore,
    layouts: *const layout_mod.Store,
    source: LIR.ProcIdentity,
    spec: CallVariantSpec,
) Allocator.Error!LIR.ProcIdentity {
    var hasher = base.TypeDigestHasher.init();
    var counts: [8]u8 = undefined;
    std.mem.writeInt(u32, counts[0..4], @intCast(spec.leading_args.len), .little);
    std.mem.writeInt(u32, counts[4..8], @intCast(spec.extra_frame_locals.len), .little);
    hasher.update(&counts);
    for (spec.leading_args) |arg| {
        hasher.update(&try layouts.contentDigest(store.getLocal(arg).layout_idx));
    }
    hasher.update(&try layouts.contentDigest(spec.ret_layout));
    return source.derived("call-variant", &hasher.finalResult());
}

/// Clone `source` into an internal variant whose returns are rewritten by
/// `rewriter` and whose arguments are `spec.leading_args` followed by the
/// source's own. The source proc is left untouched; callers cache the result
/// so one variant serves every fused call site.
///
/// Whatever calls the source may call the variant, so the variant of a stable
/// procedure is stable, and its code is named by the source's.
pub fn cloneCallVariant(
    comptime Rewriter: type,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    source: LIR.LirProcSpecId,
    rewriter: Rewriter,
    spec: CallVariantSpec,
) Allocator.Error!LIR.LirProcSpecId {
    const identity = try callVariantIdentity(store, layouts, store.getProcSpecImmediate(source).identity, spec);
    const variant = try cloneInto(Rewriter, store, source, rewriter, spec, identity);
    store.getProcSpecPtr(variant).stable_signature = store.getProcSpecImmediate(source).stable_signature;
    return variant;
}

/// Clone `source` unchanged, under the identity `role` derives from its own.
pub fn cloneProc(store: *LirStore, source: LIR.LirProcSpecId, role: []const u8) Allocator.Error!LIR.LirProcSpecId {
    const spec = store.getProcSpec(source);
    const clone = try cloneInto(struct {}, store, source, .{}, .{ .leading_args = &.{}, .ret_layout = spec.ret_layout }, spec.identity.derived(role, ""));
    const cloned = store.getProcSpecPtr(clone);
    cloned.shapes = spec.shapes;
    cloned.stack_probe = spec.stack_probe;
    return clone;
}

fn cloneInto(
    comptime Rewriter: type,
    store: *LirStore,
    source: LIR.LirProcSpecId,
    rewriter: Rewriter,
    spec: CallVariantSpec,
    identity: LIR.ProcIdentity,
) Allocator.Error!LIR.LirProcSpecId {
    const source_spec = store.getProcSpec(source);
    const source_body = source_spec.body.get() orelse
        base.invariant("{s}", .{"call-variant clone reached a proc with no body"});
    const source_args = store.getLocalSpan(source_spec.args);

    var variant_args = try std.ArrayList(LocalId).initCapacity(
        store.allocator,
        source_args.len + spec.leading_args.len,
    );
    defer variant_args.deinit(store.allocator);
    variant_args.appendSliceAssumeCapacity(spec.leading_args);

    var cloner = try BodyCloner(Rewriter).init(store, rewriter);
    defer cloner.deinit();

    // The variant's parameters are the source's, so each keeps its dynamic
    // binding: callers pass a closed argument to a dynamic parameter by
    // address. The non-dynamic parameters are mapped first, so a dynamic
    // parameter whose descriptor is another parameter binds the variant's
    // own descriptor parameter. Mapping a local may add spans, so the
    // argument span is read again on every step.
    for (0..source_args.len) |index| {
        const source_arg = GuardedList.at(store.getLocalSpan(source_spec.args), index);
        if (store.getLocal(source_arg).dyn == null) _ = try cloner.mapLocal(source_arg);
    }
    for (0..source_args.len) |index| {
        const source_arg = GuardedList.at(store.getLocalSpan(source_spec.args), index);
        variant_args.appendAssumeCapacity(try cloner.mapLocal(source_arg));
    }

    try cloner.new_locals.appendSlice(store.allocator, spec.leading_args);
    try cloner.new_locals.appendSlice(store.allocator, spec.extra_frame_locals);

    const source_frame = store.getLocalSpan(source_spec.frame_locals);
    for (0..source_frame.len) |index| {
        _ = try cloner.mapLocal(GuardedList.at(store.getLocalSpan(source_spec.frame_locals), index));
    }

    const body = try cloner.cloneStmt(source_body);
    const erased_reuse_arg = if (source_spec.erased_reuse_arg.get()) |source_arg|
        try cloner.mapLocal(source_arg)
    else
        null;

    var frame_locals = try std.ArrayList(LocalId).initCapacity(store.allocator, cloner.new_locals.items.len);
    defer frame_locals.deinit(store.allocator);
    frame_locals.appendSliceAssumeCapacity(cloner.new_locals.items);
    std.mem.sort(LocalId, frame_locals.items, {}, localIdLessThan);
    const unique_len = uniqueSortedLocals(frame_locals.items);

    const variant = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = identity,
        .code_key = identity.derivedCodeKey(source_spec.code_key),
        .args = try store.addLocalSpan(variant_args.items),
        .erased_reuse_arg = .of(erased_reuse_arg),
        .frame_locals = try store.addLocalSpan(frame_locals.items[0..unique_len]),
        .body = .some(body),
        .ret_layout = spec.ret_layout,
        .abi = .roc,
    }, store.procLoc(source));
    try store.copyProcDebugInfo(variant, source);

    return variant;
}

/// A pass that fuses `result = call(args...)` with the one statement that
/// consumes `result`, reached through pure local aliases, into a call of a
/// variant of the callee that performs the consumption itself. `Spec` states
/// the consumer and the variant:
///
///   * `shape`: the `LirProcSpec.shapes` field whose bodies can hold the
///     caller shape. Debug builds also run the excluded procedures and fail
///     if one of them is rewritten.
///   * `origin_kind`: the `OriginKind` the fused call records.
///   * `State`: pass-wide input `resultEligible`, `match` and `createVariant`
///     read, such as the layout store.
///   * `VariantKey`: what identifies a variant, including its source proc.
///   * `resultEligible(state, result_layout) bool`: whether a call result of
///     this layout can be fused at all; the callee must also return it.
///   * `match(state, store, call, result_layout, forwarded) ?Match`: the
///     consumer at `forwarded.next` of the aliased result `forwarded.value`.
///   * `createVariant(state, store, key) !LirProcSpecId`: the variant proc,
///     built once per key.
///
/// The fusion drops the call-result local and the aliases between it and the
/// consumer, so it fires only when every one of those locals has exactly
/// one read in the procedure (`chainIsSingleUse`).
///
/// Each procedure takes one walk. At its first match the walk starts
/// counting reads, beginning with every statement it has already visited,
/// and it records each match. Once every reachable statement is counted, the
/// recorded matches whose chains pass `chainIsSingleUse` are fused in walk
/// order. Fusing after the walk gives each match the answer it would get at
/// its own turn: a fusion rewrites only its own call statement, which no
/// other match's alias chain or consumer can pass through, and the fused
/// call reads the call's arguments and the consumer's leading argument
/// exactly as the call and the consumer did, so the only counts a fusion
/// changes are its own chain's.
pub fn CallResultFusion(comptime Spec: type) type {
    return struct {
        const Self = @This();

        /// The consumer a spec recognized, and the fused call it yields.
        pub const Match = struct {
            key: Spec.VariantKey,
            /// The argument the variant takes ahead of the source's own.
            leading_arg: LocalId,
            /// The consumer's target, which the fused call now defines.
            target: LocalId,
            /// The statement after the consumer.
            next: CFStmtId,
        };

        /// A match recorded during a procedure's walk, fused after it.
        const Site = struct {
            call_stmt: CFStmtId,
            consumer: Match,
            /// This site's call result and aliases, in `chains`.
            chain_start: u32,
            chain_end: u32,
        };

        store: *LirStore,
        state: Spec.State,
        variants: std.AutoHashMap(Spec.VariantKey, LIR.LirProcSpecId),
        scratch: AnalysisScratch,
        sites: std.ArrayList(Site) = .empty,
        chains: std.ArrayList(LocalId) = .empty,
        args: std.ArrayList(LocalId) = .empty,

        /// Rewrite every admitted procedure in the store.
        pub fn run(store: *LirStore, state: Spec.State) Allocator.Error!void {
            var pass: Self = .{
                .store = store,
                .state = state,
                .variants = std.AutoHashMap(Spec.VariantKey, LIR.LirProcSpecId).init(store.allocator),
                .scratch = AnalysisScratch.init(store.allocator),
            };
            defer pass.variants.deinit();
            defer pass.scratch.deinit();
            defer pass.sites.deinit(store.allocator);
            defer pass.chains.deinit(store.allocator);
            defer pass.args.deinit(store.allocator);

            const proc_count = store.procSpecCount();
            for (0..proc_count) |proc_index| {
                const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
                const admitted = @field(store.getProcSpecImmediate(proc_id).shapes, Spec.shape);
                if (!admitted and builtin.mode != .debug) continue;
                const rewrote = try pass.transformProc(proc_id);
                if (rewrote and !admitted) base.invariant("{s}", .{Spec.name ++ " pass rewrote a procedure whose shapes excluded it"});
            }
        }

        fn transformProc(self: *Self, proc_id: LIR.LirProcSpecId) Allocator.Error!bool {
            const body = rewritableProcBody(self.store, proc_id) orelse return false;
            self.sites.clearRetainingCapacity();
            self.chains.clearRetainingCapacity();

            var reads: ?ReadCounts = null;
            defer if (reads) |*counts| counts.deinit();
            {
                var stmts = try ReachableStmts.initWithScratch(self.store, body, &self.scratch);
                defer stmts.deinit();
                while (try stmts.next()) |stmt_id| {
                    if (reads) |*counts| try self.countStmtReads(counts, stmt_id);
                    if (!try self.recordSite(stmt_id)) continue;
                    if (reads == null) {
                        reads = try self.scratch.acquireCounts();
                        var visited = stmts.visited.keyIterator();
                        while (visited.next()) |visited_id| try self.countStmtReads(&reads.?, visited_id.*);
                    }
                }
            }

            var rewrote = false;
            for (self.sites.items) |site| {
                if (!chainIsSingleUse(&reads.?, self.chains.items[site.chain_start..site.chain_end])) continue;
                try self.fuse(site);
                rewrote = true;
            }
            return rewrote;
        }

        fn countStmtReads(self: *Self, counts: *ReadCounts, stmt_id: CFStmtId) Allocator.Error!void {
            forEachStmtRead(self.store, self.store.getCFStmt(stmt_id), counts, noteReachableRead);
            if (counts.failure) |err| return err;
        }

        /// Record `call_stmt_id` as a site if it is a call the spec can fuse
        /// with its consumer; whether its chain is single-use is decided
        /// once the whole procedure has been counted.
        fn recordSite(self: *Self, call_stmt_id: CFStmtId) Allocator.Error!bool {
            const call_stmt_node = self.store.getCFStmtImmediate(call_stmt_id);
            if (call_stmt_node.* != .assign_call) return false;
            const call = call_stmt_node.assign_call;

            const result_layout = self.store.getLocal(call.target).layout_idx;
            if (!Spec.resultEligible(self.state, result_layout)) return false;

            const callee = self.store.getProcSpecImmediate(call.proc);
            if (callee.body == .none or callee.hosted.get() != null or callee.abi != .roc) return false;
            if (callee.ret_layout != result_layout) return false;

            const chain_start: u32 = @intCast(self.chains.items.len);
            const forwarded = try forwardLocalAliasChainInto(self.store, self.store.allocator, call.target, call.next, &self.chains);
            const consumer = Spec.match(self.state, self.store, call, result_layout, forwarded) orelse {
                self.chains.shrinkRetainingCapacity(chain_start);
                return false;
            };
            try self.sites.append(self.store.allocator, .{
                .call_stmt = call_stmt_id,
                .consumer = consumer,
                .chain_start = chain_start,
                .chain_end = @intCast(self.chains.items.len),
            });
            return true;
        }

        fn fuse(self: *Self, site: Site) Allocator.Error!void {
            const call = self.store.getCFStmtImmediate(site.call_stmt).assign_call;
            const variant_proc = try self.variant(site.consumer.key);

            self.args.clearRetainingCapacity();
            try self.args.append(self.store.allocator, site.consumer.leading_arg);
            const call_args = self.store.getLocalSpan(call.args);
            for (0..call_args.len) |index| {
                try self.args.append(self.store.allocator, GuardedList.at(call_args, index));
            }

            var origin = self.store.stmtOrigin(site.call_stmt);
            origin.kind = Spec.origin_kind;
            try self.store.replaceCFStmt(site.call_stmt, .{ .assign_call = .{
                .target = site.consumer.target,
                .proc = variant_proc,
                .args = try self.store.addLocalSpan(self.args.items),
                .extra = try self.store.addOptionalStmtRow(LIR.CallExtra, .{
                    .is_cold = self.store.stmtRowOrDefault(call.extra).is_cold,
                    .param_slots = try self.store.movePositionGroups(self.store.stmtRowOrDefault(call.extra).param_slots, AfterLeadingArg{}),
                }),
                .next = site.consumer.next,
            } }, origin);
        }

        /// Where a fused call's own arguments are, after its leading one.
        const AfterLeadingArg = struct {
            pub fn newPosition(_: AfterLeadingArg, position: u32) ?u32 {
                return position + 1;
            }
        };

        fn variant(self: *Self, key: Spec.VariantKey) Allocator.Error!LIR.LirProcSpecId {
            if (self.variants.get(key)) |existing| return existing;
            const created = try Spec.createVariant(self.state, self.store, key);
            try self.variants.put(key, created);
            return created;
        }
    };
}

/// Mapping and branch storage that a sequence of clones reuses. One clone at
/// a time borrows it and returns it empty, so each later clone starts with
/// the capacity an earlier one grew instead of growing its tables again.
pub const CloneScratch = struct {
    allocator: Allocator,
    local_map: collections.DenseMap(LocalId, LocalId),
    stmt_map: collections.DenseMap(CFStmtId, CFStmtId),
    new_locals: std.ArrayList(LocalId) = .empty,
    inline_scope_map: collections.DenseMap(LIR.InlineScopeId, LIR.InlineScopeId),
    declared_joins: collections.DenseMap(LIR.JoinPointId, void),
    join_map: collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId),
    branches: std.ArrayList(LIR.CFSwitchBranch) = .empty,
    arms: std.ArrayList(LIR.StrMatchArm) = .empty,
    borrowed: bool = false,

    pub fn init(allocator: Allocator) CloneScratch {
        return .{
            .allocator = allocator,
            .local_map = collections.DenseMap(LocalId, LocalId).init(allocator),
            .stmt_map = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
            .inline_scope_map = collections.DenseMap(LIR.InlineScopeId, LIR.InlineScopeId).init(allocator),
            .declared_joins = collections.DenseMap(LIR.JoinPointId, void).init(allocator),
            .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
        };
    }

    pub fn deinit(self: *CloneScratch) void {
        std.debug.assert(!self.borrowed);
        self.local_map.deinit();
        self.stmt_map.deinit();
        self.new_locals.deinit(self.allocator);
        self.inline_scope_map.deinit();
        self.declared_joins.deinit();
        self.join_map.deinit();
        self.branches.deinit(self.allocator);
        self.arms.deinit(self.allocator);
    }
};

/// Clone a source proc body into fresh statements and locals, delegating return
/// handling to `Rewriter`.
///
/// `Rewriter` carries the pass-specific destination state and supplies the
/// hooks that diverge between passes:
///
///   * `cloneRet(self: *Rewriter, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin)`—
///     optional. Produces the cloned tail for a source `ret value`; without
///     it the clone returns the mapped value with the source origin.
///   * `interceptStmt(self: *Rewriter, cloner: anytype, old_id: CFStmtId, stmt: LIR.CFStmt, origin: LIR.StmtOrigin)`—
///     optional. Returns a cloned statement id to short-circuit the default
///     clone, letting the pass fuse a direct constructor/concat return into
///     the tail or rewrite statements it identified up front, or `null` to
///     fall through to the ordinary clone.
///   * `preserveLocal(self: *Rewriter, old: LocalId) bool`—optional.
///     Retains an uncached local's original identity instead of allocating a
///     clone. This lets subtree rewrites preserve external inputs by default
///     without seeding a map over the entire store.
///
/// `origin` is the provenance of the source statement being cloned, with its
/// inline scope already mapped into the destination; a hook's statements
/// state it (with the pass's own kind where the hook rewrites) explicitly.
///
/// Both hooks receive the cloner and use its `mapLocal`, `mapLocalSpan`,
/// `addTemp`, `directReturnOf`, and `store` surface to build their statements.
pub fn BodyCloner(comptime Rewriter: type) type {
    return struct {
        const Self = @This();

        /// The store the clone is written into.
        store: *LirStore,
        /// Task-local storage, separate from the store-owned clone output.
        allocator: Allocator,
        /// Pass-specific return rewriter and its destination state.
        rewriter: Rewriter,
        /// Only locals encountered by this clone have entries.
        local_map: collections.DenseMap(LocalId, LocalId),
        product_map: collections.DenseMapUnmanaged(LIR.StmtRowId(LIR.ProductShape), LIR.StmtRowId(LIR.ProductShape)) = .empty,
        stmt_map: collections.DenseMap(CFStmtId, CFStmtId),
        /// Every local created by this clone, in creation order.
        new_locals: std.ArrayList(LocalId),
        /// Optional virtual frame under which cloned source scopes are rebased.
        inline_scope_outer: LIR.InlineScopeId,
        inline_scope_map: collections.DenseMap(LIR.InlineScopeId, LIR.InlineScopeId),
        /// Which join identities must be alpha-renamed. Whole-procedure
        /// inlining owns every jump target and remaps all of them. A cloned
        /// subtree remaps only declarations structurally contained in that
        /// subtree, preserving jumps to lexically enclosing joins.
        join_remap: enum { none, all, declared },
        declared_joins: collections.DenseMap(LIR.JoinPointId, void),
        join_params: ?*JoinParamIndex,
        join_map: collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId),
        next_join_point: u32,
        /// The source and cloned branches and arms of every open
        /// switch and string-match frame, each frame's runs above its
        /// enclosing frame's.
        branches: std.ArrayList(LIR.CFSwitchBranch),
        arms: std.ArrayList(LIR.StrMatchArm),
        /// Open clone frames, retained across `cloneStmt` calls.
        frames: std.ArrayList(CloneFrame) = .empty,
        /// The storage this clone borrowed, returned empty on `deinit`.
        scratch: ?*CloneScratch,

        /// Initialize clone state without allocating for unrelated procedures.
        /// Join identities are retained; use a destination-aware constructor
        /// when cloning into an existing join domain rather than a new proc.
        pub fn init(store: *LirStore, rewriter: Rewriter) Allocator.Error!Self {
            return initWithAllocator(store, rewriter, store.allocator);
        }

        /// Use task-owned scratch while emitting clone output into `store`.
        pub fn initWithAllocator(store: *LirStore, rewriter: Rewriter, allocator: Allocator) Allocator.Error!Self {
            return initInternal(store, rewriter, LIR.InlineScopeId.none, .none, null, allocator, null);
        }

        /// `initWithAllocator` borrowing `scratch`'s storage.
        pub fn initInScratch(store: *LirStore, rewriter: Rewriter, scratch: *CloneScratch) Allocator.Error!Self {
            return initInternal(store, rewriter, LIR.InlineScopeId.none, .none, null, scratch.allocator, scratch);
        }

        /// Inline under `outer` into a destination procedure whose join
        /// identities are all below `next_join_point`, borrowing `scratch`.
        pub fn initWithInlineScopeOuterInScratch(
            store: *LirStore,
            rewriter: Rewriter,
            outer: LIR.InlineScopeId,
            next_join_point: u32,
            scratch: *CloneScratch,
        ) Allocator.Error!Self {
            var self = try initInternal(store, rewriter, outer, .all, null, scratch.allocator, scratch);
            self.next_join_point = next_join_point;
            return self;
        }

        /// Allocate clone state and rebase every cloned source location below
        /// `outer`. Procedure variants pass `.none`; true call-site inlining
        /// supplies the virtual frame representing the removed call. The
        /// destination body defines the existing join identity domain.
        pub fn initWithInlineScopeOuter(
            store: *LirStore,
            rewriter: Rewriter,
            outer: LIR.InlineScopeId,
            destination_body: CFStmtId,
        ) Allocator.Error!Self {
            return initWithInlineScopeOuterAndAllocator(store, rewriter, outer, destination_body, store.allocator);
        }

        /// Inline into an existing destination using task-owned scratch.
        pub fn initWithInlineScopeOuterAndAllocator(
            store: *LirStore,
            rewriter: Rewriter,
            outer: LIR.InlineScopeId,
            destination_body: CFStmtId,
            allocator: Allocator,
        ) Allocator.Error!Self {
            var self = try initInternal(store, rewriter, outer, .all, null, allocator, null);
            errdefer self.deinit();
            var index = JoinParamIndex.init(self.allocator);
            defer index.deinit();
            try index.indexReachable(store, destination_body);
            self.next_join_point = index.next_join_point;
            return self;
        }

        /// Clone a control-flow subtree within its current procedure, with
        /// task-owned scratch and a destination join index. Join declarations
        /// owned by the subtree receive fresh identities, while jumps to
        /// lexically enclosing declarations retain their targets.
        pub fn initWithFreshDeclaredJoinsAndAllocator(
            store: *LirStore,
            rewriter: Rewriter,
            body: CFStmtId,
            join_params: *JoinParamIndex,
            allocator: Allocator,
        ) Allocator.Error!Self {
            return initWithFreshDeclaredJoinsImpl(store, rewriter, body, join_params, allocator, null);
        }

        /// `initWithFreshDeclaredJoinsAndAllocator` borrowing `scratch`.
        pub fn initWithFreshDeclaredJoinsInScratch(
            store: *LirStore,
            rewriter: Rewriter,
            body: CFStmtId,
            join_params: *JoinParamIndex,
            scratch: *CloneScratch,
        ) Allocator.Error!Self {
            return initWithFreshDeclaredJoinsImpl(store, rewriter, body, join_params, scratch.allocator, scratch);
        }

        fn initWithFreshDeclaredJoinsImpl(
            store: *LirStore,
            rewriter: Rewriter,
            body: CFStmtId,
            join_params: *JoinParamIndex,
            allocator: Allocator,
            scratch: ?*CloneScratch,
        ) Allocator.Error!Self {
            var self = try initInternal(store, rewriter, LIR.InlineScopeId.none, .declared, join_params, allocator, scratch);
            errdefer self.deinit();
            var walk = try ReachableStmts.initWithAllocator(store, body, allocator);
            defer walk.deinit();
            while (try walk.next()) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .join) try self.declared_joins.put(stmt.join.id, {});
            }
            return self;
        }

        fn initInternal(
            store: *LirStore,
            rewriter: Rewriter,
            outer: LIR.InlineScopeId,
            join_remap: @FieldType(Self, "join_remap"),
            join_params: ?*JoinParamIndex,
            allocator: Allocator,
            scratch: ?*CloneScratch,
        ) Allocator.Error!Self {
            if (scratch) |borrowed| {
                std.debug.assert(!borrowed.borrowed);
                borrowed.borrowed = true;
                return .{
                    .store = store,
                    .allocator = allocator,
                    .rewriter = rewriter,
                    .local_map = borrowed.local_map,
                    .stmt_map = borrowed.stmt_map,
                    .new_locals = borrowed.new_locals,
                    .inline_scope_outer = outer,
                    .inline_scope_map = borrowed.inline_scope_map,
                    .join_remap = join_remap,
                    .declared_joins = borrowed.declared_joins,
                    .join_params = join_params,
                    .join_map = borrowed.join_map,
                    .next_join_point = 0,
                    .branches = borrowed.branches,
                    .arms = borrowed.arms,
                    .scratch = borrowed,
                };
            }
            return .{
                .store = store,
                .allocator = allocator,
                .rewriter = rewriter,
                .local_map = collections.DenseMap(LocalId, LocalId).init(allocator),
                .stmt_map = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
                .new_locals = .empty,
                .inline_scope_outer = outer,
                .inline_scope_map = collections.DenseMap(LIR.InlineScopeId, LIR.InlineScopeId).init(allocator),
                .join_remap = join_remap,
                .declared_joins = collections.DenseMap(LIR.JoinPointId, void).init(allocator),
                .join_params = join_params,
                .join_map = collections.DenseMap(LIR.JoinPointId, LIR.JoinPointId).init(allocator),
                .next_join_point = 0,
                .branches = .empty,
                .arms = .empty,
                .scratch = null,
            };
        }

        /// Release the clone's scratch storage, or return it empty to the
        /// `CloneScratch` it was borrowed from.
        pub fn deinit(self: *Self) void {
            self.frames.deinit(self.allocator);
            self.product_map.deinit(self.allocator);
            if (self.scratch) |borrowed| {
                self.local_map.clearRetainingCapacity();
                self.stmt_map.clearRetainingCapacity();
                self.new_locals.clearRetainingCapacity();
                self.inline_scope_map.clearRetainingCapacity();
                self.declared_joins.clearRetainingCapacity();
                self.join_map.clearRetainingCapacity();
                self.branches.clearRetainingCapacity();
                self.arms.clearRetainingCapacity();
                borrowed.local_map = self.local_map;
                borrowed.stmt_map = self.stmt_map;
                borrowed.new_locals = self.new_locals;
                borrowed.inline_scope_map = self.inline_scope_map;
                borrowed.declared_joins = self.declared_joins;
                borrowed.join_map = self.join_map;
                borrowed.branches = self.branches;
                borrowed.arms = self.arms;
                borrowed.borrowed = false;
                return;
            }
            self.new_locals.deinit(self.allocator);
            self.stmt_map.deinit();
            self.join_map.deinit();
            self.declared_joins.deinit();
            self.inline_scope_map.deinit();
            self.local_map.deinit();
            self.branches.deinit(self.allocator);
            self.arms.deinit(self.allocator);
        }

        const CloneFrame = struct {
            old_id: CFStmtId,
            origin: LIR.StmtOrigin,
            source: LIR.CFStmt,
            built: LIR.CFStmt,
            intercepted: ?InterceptChildren,
            results: [2]CFStmtId = undefined,
            step: u32 = 0,
            /// Where this frame's source and cloned branches (or arms)
            /// start in the cloner's `branches` (or `arms`): `count` source
            /// entries, then `count` cloned ones.
            run_start: usize = 0,
            count: usize = 0,
            /// Whether this frame placed a run, which its finish releases.
            owns_run: bool = false,
        };

        const CloneStep = union(enum) {
            clone: CFStmtId,
            finished: CFStmtId,
        };

        /// Clone `old_id` and everything reachable from it, memoizing by
        /// original statement id so shared join targets are cloned once.
        /// Statement chains and nesting live on an explicit frame stack, so
        /// body length and branch depth never become thread call depth.
        pub fn cloneStmt(self: *Self, root: CFStmtId) Allocator.Error!CFStmtId {
            const frames = &self.frames;
            std.debug.assert(frames.items.len == 0);
            const branches_base = self.branches.items.len;
            const arms_base = self.arms.items.len;
            defer {
                frames.clearRetainingCapacity();
                self.branches.shrinkRetainingCapacity(branches_base);
                self.arms.shrinkRetainingCapacity(arms_base);
            }
            var pending: ?CFStmtId = root;
            var returned: ?CFStmtId = null;
            while (true) {
                if (pending) |old_id| {
                    pending = null;
                    returned = try self.openClone(frames, old_id);
                }
                if (frames.items.len == 0) return returned.?;
                const frame = &frames.items[frames.items.len - 1];
                switch (try self.advanceClone(frame, returned)) {
                    .clone => |child| {
                        pending = child;
                        returned = null;
                    },
                    .finished => |cloned| {
                        try self.stmt_map.put(frame.old_id, cloned);
                        if (frame.owns_run) switch (frame.source) {
                            .switch_stmt => self.branches.shrinkRetainingCapacity(frame.run_start),
                            .str_match_set => self.arms.shrinkRetainingCapacity(frame.run_start),
                            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_initialized_payload, .str_match, .join, .jump, .ret, .crash => {},
                        };
                        frames.items.len -= 1;
                        returned = cloned;
                    },
                }
            }
        }

        /// Clone a statement without successors directly, or push the frame
        /// that clones its successors. Returns null when a frame was pushed.
        fn openClone(self: *Self, frames: *std.ArrayList(CloneFrame), old_id: CFStmtId) Allocator.Error!?CFStmtId {
            if (self.stmt_map.get(old_id)) |existing| return existing;

            var origin = self.store.stmtOrigin(old_id);
            origin.inline_scope = try self.mapInlineScope(origin.inline_scope);

            const stmt = self.store.getCFStmt(old_id);
            var intercepted: ?InterceptChildren = null;
            if (@hasDecl(Rewriter, "interceptStmt")) {
                switch (try self.rewriter.interceptStmt(self, old_id, stmt, origin)) {
                    .none => {},
                    .done => |cloned| {
                        try self.stmt_map.put(old_id, cloned);
                        return cloned;
                    },
                    .children => |children| {
                        if (!@hasDecl(Rewriter, "finishIntercept")) base.invariant("body clone invariant violated: rewriter returned intercept children without defining finishIntercept", .{});
                        intercepted = children;
                    },
                }
            }
            var built = stmt;
            if (intercepted == null) {
                if (try self.cloneTerminal(stmt, origin)) |cloned| {
                    try self.stmt_map.put(old_id, cloned);
                    return cloned;
                }
                built = try self.mapLinearHead(stmt);
            }
            try frames.append(self.allocator, .{
                .old_id = old_id,
                .origin = origin,
                .source = stmt,
                .built = built,
                .intercepted = intercepted,
            });
            return null;
        }

        fn cloneTerminal(self: *Self, stmt: LIR.CFStmt, origin: LIR.StmtOrigin) Allocator.Error!?CFStmtId {
            return switch (stmt) {
                .expect_err => |s| try self.store.addCFStmt(.{ .expect_err = .{
                    .message = try self.mapLocal(s.message),
                    .region = s.region,
                } }, origin),
                .runtime_error => try self.store.addCFStmt(.runtime_error, origin),
                .comptime_exhaustiveness_failed => |s| try self.store.addCFStmt(.{ .comptime_exhaustiveness_failed = s }, origin),
                .jump => |s| try self.cloneJump(s, origin),
                .ret => |s| if (@hasDecl(Rewriter, "cloneRet"))
                    try self.rewriter.cloneRet(self, s.value, origin)
                else
                    try self.store.addCFStmt(.{ .ret = .{ .value = try self.mapLocal(s.value) } }, origin),
                .crash => |s| try self.store.addCFStmt(.{ .crash = .{
                    .msg = switch (s.msg) {
                        .literal => |literal| .{ .literal = literal },
                        .local => |local| .{ .local = try self.mapLocal(local) },
                    },
                    .extra = s.extra,
                } }, origin),
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join => null,
            };
        }

        /// Map every field of a single-successor statement except `next`,
        /// which the frame fills once the successor's clone returns.
        fn mapLinearHead(self: *Self, stmt: LIR.CFStmt) Allocator.Error!LIR.CFStmt {
            return switch (stmt) {
                .init_uninitialized => |s| .{ .init_uninitialized = .{
                    .target = try self.mapLocal(s.target),
                    .next = s.next,
                } },
                .assign_ref => |s| .{ .assign_ref = .{
                    .target = try self.mapLocal(s.target),
                    .op = try self.mapRefOp(s.op),
                    .extra = s.extra,
                    .next = s.next,
                } },
                .assign_literal => |s| .{ .assign_literal = .{
                    .target = try self.mapLocal(s.target),
                    .value = s.value,
                    .next = s.next,
                } },
                .assign_call => |s| .{ .assign_call = .{
                    .target = try self.mapLocal(s.target),
                    .proc = s.proc,
                    .args = try self.mapLocalSpan(s.args),
                    .extra = try self.mapCallExtra(s.extra),
                    .next = s.next,
                } },
                .assign_call_erased => |inline_stmt| blk: {
                    const s = self.store.stmtRow(inline_stmt.data);
                    break :blk .{ .assign_call_erased = .{
                        .target = try self.mapLocal(inline_stmt.target),
                        .data = try self.store.addStmtRow(LIR.ErasedCallData, .{
                            .closure = try self.mapLocal(s.closure),
                            .args = try self.mapLocalSpan(s.args),
                            .arg_plan = s.arg_plan,
                            .reuse_closure = s.reuse_closure,
                            .reuse_source = .of(try self.mapMaybeLocal(s.reuse_source.get())),
                            .result_reuse = s.result_reuse,
                        }),
                        .next = inline_stmt.next,
                    } };
                },
                .assign_packed_erased_fn => |inline_stmt| blk: {
                    const s = self.store.stmtRow(inline_stmt.data);
                    break :blk .{ .assign_packed_erased_fn = .{
                        .target = try self.mapLocal(inline_stmt.target),
                        .data = try self.store.addStmtRow(LIR.PackedErasedFnData, .{
                            .proc = s.proc,
                            .capture = .of(try self.mapMaybeLocal(s.capture.get())),
                            .capture_layout = s.capture_layout,
                            .on_drop = s.on_drop,
                            .on_copy = s.on_copy,
                            .frozen_capture_layout = s.frozen_capture_layout,
                            .reuse = .of(try self.mapMaybeLocal(s.reuse.get())),
                            .reuse_unique = s.reuse_unique,
                            .frame = s.frame,
                        }),
                        .next = inline_stmt.next,
                    } };
                },
                .assign_low_level => |s| .{ .assign_low_level = .{
                    .target = try self.mapLocal(s.target),
                    .op = s.op,
                    .rc_effect = s.rc_effect,
                    .extra = s.extra,
                    .args = try self.mapLocalSpan(s.args),
                    .next = s.next,
                } },
                .assign_list => |s| .{ .assign_list = .{
                    .target = try self.mapLocal(s.target),
                    .elems = try self.mapLocalSpan(s.elems),
                    .next = s.next,
                } },
                .assign_struct => |s| .{ .assign_struct = .{
                    .target = try self.mapLocal(s.target),
                    .fields = try self.mapLocalSpan(s.fields),
                    .next = s.next,
                } },
                .assign_tag => |s| .{ .assign_tag = .{
                    .target = try self.mapLocal(s.target),
                    .variant_index = s.variant_index,
                    .discriminant = s.discriminant,
                    .payload = try self.mapMaybeLocal(s.payload),
                    .next = s.next,
                } },
                .store_struct => |s| .{ .store_struct = .{
                    .dest = try self.mapLocal(s.dest),
                    .struct_layout = s.struct_layout,
                    .fields = try self.mapLocalSpan(s.fields),
                    .next = s.next,
                } },
                .store_tag => |s| .{ .store_tag = .{
                    .dest = try self.mapLocal(s.dest),
                    .tag_layout = s.tag_layout,
                    .variant_index = s.variant_index,
                    .discriminant = s.discriminant,
                    .payload = try self.mapMaybeLocal(s.payload),
                    .next = s.next,
                } },
                .set_local => |s| .{ .set_local = .{
                    .target = try self.mapLocal(s.target),
                    .value = try self.mapLocal(s.value),
                    .mode = s.mode,
                    .next = s.next,
                } },
                .debug => |s| .{ .debug = .{
                    .message = try self.mapLocal(s.message),
                    .next = s.next,
                } },
                .expect => |s| .{ .expect = .{
                    .condition = try self.mapLocal(s.condition),
                    .site = s.site,
                    .next = s.next,
                } },
                .incref => |s| .{ .incref = .{
                    .value = try self.mapLocal(s.value),
                    .rc = s.rc,
                    .count = s.count,
                    .atomicity = s.atomicity,
                    .next = s.next,
                } },
                .decref => |s| .{ .decref = .{
                    .value = try self.mapLocal(s.value),
                    .rc = s.rc,
                    .atomicity = s.atomicity,
                    .next = s.next,
                } },
                .decref_if_initialized => |inline_stmt| blk: {
                    const s = self.store.stmtRow(inline_stmt.data);
                    break :blk .{ .decref_if_initialized = .{
                        .cond = try self.mapLocal(inline_stmt.cond),
                        .value = try self.mapLocal(inline_stmt.value),
                        .data = try self.store.addStmtRow(LIR.DecrefIfInitializedData, .{
                            .cond_mask = s.cond_mask,
                            .rc = s.rc,
                            .atomicity = s.atomicity,
                        }),
                        .next = inline_stmt.next,
                    } };
                },
                .free => |s| .{ .free = .{
                    .value = try self.mapLocal(s.value),
                    .rc = s.rc,
                    .atomicity = s.atomicity,
                    .next = s.next,
                } },
                .dyn => |s| .{ .dyn = .{
                    .target = try self.mapMaybeLocal(s.target),
                    .data = try self.store.addStmtRow(LIR.DynOp, try DynOps.remapOperands(self.store, self.store.stmtRow(s.data), self, Self.mapLocal)),
                    .next = s.next,
                } },
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .jump,
                .ret,
                .crash,
                => stmt,
            };
        }

        fn advanceClone(self: *Self, frame: *CloneFrame, returned: ?CFStmtId) Allocator.Error!CloneStep {
            const step = frame.step;
            frame.step += 1;
            if (@hasDecl(Rewriter, "finishIntercept")) {
                if (frame.intercepted) |children| {
                    if (step > 0) frame.results[step - 1] = returned.?;
                    if (step < children.len) return .{ .clone = children.ids[step] };
                    return .{ .finished = try self.rewriter.finishIntercept(
                        self,
                        frame.old_id,
                        frame.source,
                        frame.origin,
                        frame.results[0..children.len],
                    ) };
                }
            }
            switch (frame.source) {
                .switch_stmt => |s| return try self.advanceSwitch(frame, s, step, returned),
                .str_match_set => |s| return try self.advanceStrMatchSet(frame, s, step, returned),
                .join => |s| switch (step) {
                    0 => {
                        frame.built = .{ .join = .{
                            .id = try self.mapJoinPoint(s.id),
                            .params = try self.mapLocalSpan(s.params),
                            .extra = try self.mapJoinExtra(s.extra),
                            .body = undefined,
                            .remainder = undefined,
                        } };
                        return .{ .clone = s.body };
                    },
                    1 => {
                        frame.built.join.body = returned.?;
                        return .{ .clone = s.remainder };
                    },
                    else => {
                        frame.built.join.remainder = returned.?;
                        const cloned = try self.store.addCFStmt(frame.built, frame.origin);
                        if (self.join_params) |params| try params.record(self.store, self.store.getCFStmtImmediate(cloned).join);
                        return .{ .finished = cloned };
                    },
                },
                .switch_initialized_payload => |s| switch (step) {
                    0 => {
                        frame.built = .{ .switch_initialized_payload = .{
                            .cond = try self.mapLocal(s.cond),
                            .cond_mask = s.cond_mask,
                            .payload = try self.mapLocal(s.payload),
                            .uninitialized_is_cold = s.uninitialized_is_cold,
                            .initialized_branch = undefined,
                            .uninitialized_branch = undefined,
                        } };
                        return .{ .clone = s.initialized_branch };
                    },
                    1 => {
                        frame.built.switch_initialized_payload.initialized_branch = returned.?;
                        return .{ .clone = s.uninitialized_branch };
                    },
                    else => {
                        frame.built.switch_initialized_payload.uninitialized_branch = returned.?;
                        return .{ .finished = try self.store.addCFStmt(frame.built, frame.origin) };
                    },
                },
                .str_match => |s_stmt| blk_s: {
                    const s = self.store.stmtRow(s_stmt.data);
                    break :blk_s switch (step) {
                        0 => {
                            frame.built = .{ .str_match = .{
                                .source = try self.mapLocal(s_stmt.source),
                                .data = try self.store.addStmtRow(LIR.StrMatchData, .{
                                    .prefix = s.prefix,
                                    .steps = try self.mapStrMatchSteps(s.steps),
                                    .end = s.end,
                                }),
                                .on_match = undefined,
                                .on_miss = undefined,
                            } };
                            return .{ .clone = s_stmt.on_match };
                        },
                        1 => {
                            frame.built.str_match.on_match = returned.?;
                            return .{ .clone = s_stmt.on_miss };
                        },
                        else => {
                            frame.built.str_match.on_miss = returned.?;
                            return .{ .finished = try self.store.addCFStmt(frame.built, frame.origin) };
                        },
                    };
                },
                .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .jump, .ret, .crash => {
                    if (step == 0) return .{ .clone = linearNext(frame.source) };
                    setLinearNext(&frame.built, returned.?);
                    return .{ .finished = try self.store.addCFStmt(frame.built, frame.origin) };
                },
            }
        }

        fn advanceSwitch(
            self: *Self,
            frame: *CloneFrame,
            s: @FieldType(LIR.CFStmt, "switch_stmt"),
            step: u32,
            returned: ?CFStmtId,
        ) Allocator.Error!CloneStep {
            if (step == 0) {
                // Cloning a branch body appends switch branches and can
                // therefore invalidate a guarded borrow of this same backing
                // list. Own the source descriptors before cloning any body.
                const source = self.store.getCFSwitchBranches(s.branches);
                const count = GuardedList.borrowLen(source);
                frame.run_start = self.branches.items.len;
                frame.count = count;
                frame.owns_run = true;
                try self.branches.ensureUnusedCapacity(self.allocator, 2 * count);
                for (0..count) |index| self.branches.appendAssumeCapacity(GuardedList.at(source, index));
                self.branches.appendNTimesAssumeCapacity(undefined, count);
            } else if (step <= frame.count) {
                const runs = self.branches.items[frame.run_start..][0 .. 2 * frame.count];
                runs[frame.count + step - 1] = .{
                    .value = runs[step - 1].value,
                    .body = returned.?,
                };
            }
            const branch_count = frame.count;
            if (step < branch_count) return .{ .clone = self.branches.items[frame.run_start + step].body };
            if (step == branch_count) {
                frame.built = .{ .switch_stmt = .{
                    .cond = try self.mapLocal(s.cond),
                    .branches = try self.store.addCFSwitchBranches(self.branches.items[frame.run_start + branch_count ..][0..branch_count]),
                    .default_branch = undefined,
                    .default_is_cold = s.default_is_cold,
                    .continuation = null,
                } };
                return .{ .clone = s.default_branch };
            }
            if (step == branch_count + 1) {
                frame.built.switch_stmt.default_branch = returned.?;
                if (s.continuation) |continuation| return .{ .clone = continuation };
            } else {
                frame.built.switch_stmt.continuation = returned.?;
            }
            return .{ .finished = try self.store.addCFStmt(frame.built, frame.origin) };
        }

        fn advanceStrMatchSet(
            self: *Self,
            frame: *CloneFrame,
            s: @FieldType(LIR.CFStmt, "str_match_set"),
            step: u32,
            returned: ?CFStmtId,
        ) Allocator.Error!CloneStep {
            if (step == 0) {
                // Cloning an arm can append nested string-match arms.
                // Snapshot the source descriptors so those appends cannot
                // invalidate the input.
                const source = self.store.getStrMatchArms(s.arms);
                const count = GuardedList.borrowLen(source);
                frame.run_start = self.arms.items.len;
                frame.count = count;
                frame.owns_run = true;
                try self.arms.ensureUnusedCapacity(self.allocator, 2 * count);
                for (0..count) |index| self.arms.appendAssumeCapacity(GuardedList.at(source, index));
                self.arms.appendNTimesAssumeCapacity(undefined, count);
            } else if (step <= frame.count) {
                self.arms.items[frame.run_start + frame.count + step - 1].on_match = returned.?;
            }
            const arm_count = frame.count;
            if (step < arm_count) {
                const old = self.arms.items[frame.run_start + step];
                self.arms.items[frame.run_start + arm_count + step] = .{
                    .prefix = old.prefix,
                    .steps = try self.mapStrMatchSteps(old.steps),
                    .end = old.end,
                    .on_match = undefined,
                };
                return .{ .clone = old.on_match };
            }
            if (step == arm_count) {
                frame.built = .{ .str_match_set = .{
                    .source = try self.mapLocal(s.source),
                    .arms = try self.store.addStrMatchArms(self.arms.items[frame.run_start + arm_count ..][0..arm_count]),
                    .on_miss = undefined,
                } };
                return .{ .clone = s.on_miss };
            }
            frame.built.str_match_set.on_miss = returned.?;
            return .{ .finished = try self.store.addCFStmt(frame.built, frame.origin) };
        }
        /// A declared-subtree clone can alpha-rename a local that is also a
        /// parameter of an enclosing join. Jumps encode their arguments as
        /// preceding writes, so bridge each remapped value back into the
        /// enclosing join's original parameter before leaving the clone.
        fn cloneJump(self: *Self, jump: @FieldType(LIR.CFStmt, "jump"), origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
            var next = try self.store.addCFStmt(.{ .jump = .{ .target = try self.mapJoinPoint(jump.target) } }, origin);
            if (self.join_remap != .declared or self.declared_joins.contains(jump.target)) return next;

            const params = self.join_params.?.get(jump.target) orelse
                base.invariant("{s}", .{"subtree clone jumped to an unknown external join"});
            next = try self.bridgeExternalJoinParams(params, origin, next);
            return next;
        }

        fn bridgeExternalJoinParams(self: *Self, span: LIR.LocalSpan, origin: LIR.StmtOrigin, tail: CFStmtId) Allocator.Error!CFStmtId {
            var next = tail;
            const params = self.store.getLocalSpan(span);
            var index = params.len;
            while (index > 0) {
                index -= 1;
                const param = GuardedList.at(params, index);
                const mapped = self.local_map.get(param) orelse {
                    try self.local_map.put(param, param);
                    continue;
                };
                if (mapped == param) continue;
                next = try self.store.addCFStmt(.{ .set_local = .{
                    .target = param,
                    .value = mapped,
                    .mode = .initialize_join_param,
                    .next = next,
                } }, origin);
            }
            return next;
        }

        /// True when `next` is a `ret` of exactly `value`, marking a direct
        /// constructor/concat return the rewriter may fuse into its tail.
        pub fn directReturnOf(self: *const Self, next: CFStmtId, value: LocalId) bool {
            const stmt = self.store.getCFStmtImmediate(next);
            return stmt.* == .ret and stmt.ret.value == value;
        }

        fn mapStrMatchSteps(self: *Self, span: LIR.StrMatchStepSpan) Allocator.Error!LIR.StrMatchStepSpan {
            const old_steps = self.store.getStrMatchSteps(span);
            const steps = try self.allocator.alloc(LIR.StrMatchStep, old_steps.len);
            defer self.allocator.free(steps);
            for (0..old_steps.len) |index| {
                const old = GuardedList.at(old_steps, index);
                const new = &steps[index];
                new.* = old;
                new.capture = switch (old.capture) {
                    .discard => .discard,
                    .view => |local| .{ .view = try self.mapLocal(local) },
                };
            }
            return try self.store.addStrMatchSteps(steps);
        }

        fn mapRefOp(self: *Self, op: LIR.RefOp) Allocator.Error!LIR.RefOp {
            return switch (op.kind) {
                .local => LIR.RefOp.local(try self.mapLocal(op.source)),
                .discriminant => LIR.RefOp.discriminant(try self.mapLocal(op.source)),
                .field => LIR.RefOp.field(try self.mapLocal(op.source), op.index),
                .tag_payload => LIR.RefOp.tagPayload(try self.mapLocal(op.source), op.index, op.variant_index, op.tag_discriminant),
                .tag_payload_struct => LIR.RefOp.tagPayloadStruct(try self.mapLocal(op.source), op.variant_index, op.tag_discriminant),
                .list_reinterpret => LIR.RefOp.listReinterpret(try self.mapLocal(op.source)),
                .nominal => LIR.RefOp.nominal(try self.mapLocal(op.source)),
            };
        }

        /// Clone a local-id span, remapping each element.
        pub fn mapLocalSpan(self: *Self, span: LIR.LocalSpan) Allocator.Error!LIR.LocalSpan {
            const old_locals = self.store.getLocalSpan(span);
            const locals = try self.allocator.alloc(LocalId, old_locals.len);
            defer self.allocator.free(locals);
            for (0..old_locals.len) |index| {
                locals[index] = try self.mapLocal(GuardedList.at(self.store.getLocalSpan(span), index));
            }
            return try self.store.addLocalSpan(locals);
        }

        /// Remap an optional local, preserving `null`.
        pub fn mapMaybeLocal(self: *Self, maybe: ?LocalId) Allocator.Error!?LocalId {
            return if (maybe) |local| try self.mapLocal(local) else null;
        }

        /// The extra fields a call's clone carries: its cold-path flag and
        /// where its arguments' slots lie in the callee's parameters.
        pub fn mapCallExtra(self: *Self, id: LIR.StmtRowId(LIR.CallExtra)) Allocator.Error!LIR.StmtRowId(LIR.CallExtra) {
            const extra = self.store.stmtRowOrDefault(id);
            return self.store.addOptionalStmtRow(LIR.CallExtra, .{
                .is_cold = extra.is_cold,
                .param_slots = extra.param_slots,
            });
        }

        pub fn mapJoinExtra(self: *Self, id: LIR.StmtRowId(LIR.JoinExtra)) Allocator.Error!LIR.StmtRowId(LIR.JoinExtra) {
            const extra = self.store.stmtRowOrDefault(id);
            return self.store.addOptionalStmtRow(LIR.JoinExtra, .{
                .retained = try self.mapLocalSpan(extra.retained),
                .maybe_uninitialized_params = try self.mapLocalSpan(extra.maybe_uninitialized_params),
                .maybe_uninitialized_conditions = try self.mapLocalSpan(extra.maybe_uninitialized_conditions),
                .maybe_uninitialized_condition_masks = extra.maybe_uninitialized_condition_masks,
            });
        }

        /// Map an old local to its clone, allocating a fresh same-layout local
        /// on first encounter.
        pub fn mapLocal(self: *Self, old: LocalId) Allocator.Error!LocalId {
            if (self.local_map.get(old)) |existing| return existing;
            if (@hasDecl(Rewriter, "preserveLocal")) {
                if (self.rewriter.preserveLocal(old)) {
                    try self.local_map.put(old, old);
                    return old;
                }
            }
            const old_local = self.store.getLocal(old);
            // A dynamic local's descriptor is an `opaque_ptr` local, never
            // itself dynamic, so this maps at most one more level.
            const dyn: ?LIR.DynLocal = if (old_local.dyn) |old_dyn| .{ .desc = try self.mapLocal(old_dyn.desc), .storage = old_dyn.storage } else null;
            const product = try self.mapProduct(old_local.product);
            const fresh = try self.store.addLocal(.{ .layout_idx = old_local.layout_idx, .dyn = dyn, .product = product });
            try self.local_map.put(old, fresh);
            try self.new_locals.append(self.allocator, fresh);
            return fresh;
        }

        fn mapProduct(self: *Self, old: LIR.StmtRowId(LIR.ProductShape)) Allocator.Error!LIR.StmtRowId(LIR.ProductShape) {
            if (old == .none) return .none;
            if (self.product_map.get(old)) |mapped| return mapped;
            const shape = self.store.stmtRow(old);
            const mapped = try self.store.addStmtRow(LIR.ProductShape, .{
                .layouts = shape.layouts,
                .slots = shape.slots,
                .descriptors = try self.mapLocalSpan(shape.descriptors),
                .boxable = shape.boxable,
                .positions = try self.mapLocalSpan(shape.positions),
            });
            try self.product_map.put(self.allocator, old, mapped);
            return mapped;
        }

        /// Allocate a fresh local of `layout_idx` owned by the clone.
        pub fn addTemp(self: *Self, layout_idx: layout_mod.Idx) Allocator.Error!LocalId {
            const local = try self.store.addLocal(.{ .layout_idx = layout_idx });
            try self.new_locals.append(self.allocator, local);
            return local;
        }

        /// Map an inline scope to its clone. A scope's parent chain is
        /// cloned outermost first, so every clone's parent exists before it.
        fn mapInlineScope(self: *Self, root: LIR.InlineScopeId) Allocator.Error!LIR.InlineScopeId {
            if (self.inline_scope_outer == LIR.InlineScopeId.none) return root;
            var chain = std.ArrayList(LIR.InlineScopeId).empty;
            defer chain.deinit(self.allocator);
            var old = root;
            var parent = while (true) {
                if (old == LIR.InlineScopeId.none) break self.inline_scope_outer;
                if (self.inline_scope_map.get(old)) |existing| break existing;
                try chain.append(self.allocator, old);
                old = self.store.inlineScope(old).parent;
            };
            while (chain.pop()) |scope| {
                const source = self.store.inlineScope(scope);
                const mapped = try self.store.addInlineScope(.{
                    .source_identity = source.source_identity,
                    .copies_site_code = source.copies_site_code,
                    .source_name = source.source_name,
                    .source_loc = source.source_loc,
                    .call_site = source.call_site,
                    .parent = parent,
                });
                try self.inline_scope_map.put(scope, mapped);
                parent = mapped;
            }
            return parent;
        }

        fn mapJoinPoint(self: *Self, old: LIR.JoinPointId) Allocator.Error!LIR.JoinPointId {
            switch (self.join_remap) {
                .none => return old,
                .all => {},
                .declared => if (!self.declared_joins.contains(old)) return old,
            }
            const entry = try self.join_map.getOrPut(old);
            if (!entry.found_existing) {
                if (self.join_params) |params| {
                    entry.value_ptr.* = params.freshJoinPoint();
                } else {
                    entry.value_ptr.* = @fromBackingInt(self.next_join_point);
                    self.next_join_point = joinPointAfter(self.next_join_point);
                }
            }
            return entry.value_ptr.*;
        }
    };
}

/// A rewriter's decision for one source statement: clone it normally, use a
/// finished replacement, or clone the listed source statements in order and
/// hand their clones to the rewriter's `finishIntercept`.
pub const Intercept = union(enum) {
    none,
    done: CFStmtId,
    children: InterceptChildren,

    pub fn one(child: CFStmtId) Intercept {
        return .{ .children = .{ .ids = .{ child, child }, .len = 1 } };
    }

    pub fn two(first: CFStmtId, second: CFStmtId) Intercept {
        return .{ .children = .{ .ids = .{ first, second }, .len = 2 } };
    }
};

/// Source statements an intercepted statement needs cloned before the
/// rewriter can build its replacement.
pub const InterceptChildren = struct {
    ids: [2]CFStmtId,
    len: u2,
};

/// The `next` of a straight-line statement. Every other kind has no single
/// successor, and asking for one is a compiler bug.
pub fn linearNext(stmt: LIR.CFStmt) CFStmtId {
    return linearNextOrNull(stmt) orelse base.invariant("body clone invariant violated: linearNext asked for the successor of a {s} statement", .{@tagName(stmt)});
}

/// The `next` of a straight-line statement, or null for a statement with no
/// single successor (branches, joins, and terminals).
pub fn linearNextOrNull(stmt: LIR.CFStmt) ?CFStmtId {
    var copy = stmt;
    const next = linearNextPtr(&copy) orelse return null;
    return next.*;
}

/// Replace the `next` of a straight-line statement; see `linearNext`.
pub fn setLinearNext(stmt: *LIR.CFStmt, next: CFStmtId) void {
    const next_ptr = linearNextPtr(stmt) orelse base.invariant("body clone invariant violated: setLinearNext asked to replace the successor of a {s} statement", .{@tagName(stmt.*)});
    next_ptr.* = next;
}

/// The `next` field of a straight-line statement, or null for a statement
/// with no single successor.
pub fn linearNextPtr(stmt: *LIR.CFStmt) ?*CFStmtId {
    return switch (stmt.*) {
        inline .init_uninitialized,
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
        .debug,
        .expect,
        .incref,
        .decref,
        .decref_if_initialized,
        .free,
        .dyn,
        => |*s| &s.next,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        .switch_stmt,
        .switch_initialized_payload,
        .str_match,
        .str_match_set,
        .join,
        .jump,
        .ret,
        .crash,
        => null,
    };
}

const TestRetRewriter = struct {};

test "subtree clone bridges renamed parameters before an external join" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const shared_param = try store.addLocal(.{ .layout_idx = .u64 });
    const external_id: LIR.JoinPointId = @fromBackingInt(@intCast(1));
    const internal_id: LIR.JoinPointId = @fromBackingInt(@intCast(2));

    const ret = try store.addCFStmt(.{ .ret = .{ .value = shared_param } }, .test_fixture);
    const jump_external = try store.addCFStmt(.{ .jump = .{ .target = external_id } }, .test_fixture);
    const jump_internal = try store.addCFStmt(.{ .jump = .{ .target = internal_id } }, .test_fixture);
    const internal_stmt = try store.addCFStmt(.{ .join = .{
        .id = internal_id,
        .params = try store.addLocalSpan(&.{shared_param}),
        .body = jump_external,
        .remainder = jump_internal,
    } }, .test_fixture);
    const external_stmt = try store.addCFStmt(.{ .join = .{
        .id = external_id,
        .params = try store.addLocalSpan(&.{shared_param}),
        .body = ret,
        .remainder = internal_stmt,
    } }, .test_fixture);

    var join_params = JoinParamIndex.init(testing.allocator);
    defer join_params.deinit();
    try join_params.indexReachable(&store, external_stmt);
    var cloner = try BodyCloner(TestRetRewriter).initWithFreshDeclaredJoinsAndAllocator(&store, .{}, internal_stmt, &join_params, testing.allocator);
    defer cloner.deinit();
    const cloned_stmt = try cloner.cloneStmt(internal_stmt);
    const cloned = store.getCFStmtImmediate(cloned_stmt).join;
    const cloned_param = GuardedList.at(store.getLocalSpan(cloned.params), 0);

    try testing.expect(cloned.id != internal_id);
    try testing.expect(cloned_param != shared_param);
    try testing.expectEqual(cloned.id, store.getCFStmtImmediate(cloned.remainder).jump.target);

    const bridge = store.getCFStmtImmediate(cloned.body).set_local;
    try testing.expectEqual(shared_param, bridge.target);
    try testing.expectEqual(cloned_param, bridge.value);
    try testing.expectEqual(LIR.SetLocalWriteMode.initialize_join_param, bridge.mode);
    try testing.expectEqual(external_id, store.getCFStmtImmediate(bridge.next).jump.target);
}

fn testChainIsSingleUse(store: *LirStore, proc_body: CFStmtId, chain: []const LocalId) Allocator.Error!bool {
    var reads = try countReachableReads(store, proc_body);
    defer reads.deinit();
    return chainIsSingleUse(&reads, chain);
}

test "chainIsSingleUse rejects an extra read of any link" {
    // The soundness guard both fusion passes depend on: a chain link read more
    // than once means the fusion would orphan a still-live local. Each case
    // below is one shape that must be refused, and one that must be allowed.
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();

    const a = try store.addLocal(.{ .layout_idx = .str });
    const b = try store.addLocal(.{ .layout_idx = .str });
    const unit = try store.addLocal(.{ .layout_idx = .zst });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = b } }, .test_fixture);
    const alias = try store.addCFStmt(.{ .assign_ref = .{
        .target = b,
        .op = .local(a),
        .next = ret,
    } }, .test_fixture);

    // `a` is read once (by the alias) and `b` once (by the return).
    try std.testing.expect(try testChainIsSingleUse(&store, alias, &.{ a, b }));

    // A second read of the head link refuses the chain.
    const extra_head = try store.addCFStmt(.{ .assign_ref = .{
        .target = unit,
        .op = .local(a),
        .next = alias,
    } }, .test_fixture);
    try std.testing.expect(!try testChainIsSingleUse(&store, extra_head, &.{ a, b }));

    // A second read of the tail link refuses it just the same.
    const extra_tail = try store.addCFStmt(.{ .assign_ref = .{
        .target = unit,
        .op = .local(b),
        .next = alias,
    } }, .test_fixture);
    try std.testing.expect(!try testChainIsSingleUse(&store, extra_tail, &.{ a, b }));

    // A local with no reads at all is not "exactly one" either.
    const unread = try store.addLocal(.{ .layout_idx = .str });
    try std.testing.expect(!try testChainIsSingleUse(&store, alias, &.{unread}));
}

test "rewritableProcBody refuses procs whose body is not the compiler's to clone" {
    const gpa = std.testing.allocator;
    var store = LirStore.init(gpa);
    defer store.deinit();

    const unit = try store.addLocal(.{ .layout_idx = .zst });
    const body = try store.addCFStmt(.{ .ret = .{ .value = unit } }, .test_fixture);

    const roc_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{unit}),
        .body = .some(body),
        .ret_layout = .zst,
        .abi = .roc,
    }, .none);
    try std.testing.expectEqual(body, rewritableProcBody(&store, roc_proc).?);

    const bodyless = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{}),
        .body = .none,
        .ret_layout = .zst,
        .abi = .roc,
    }, .none);
    try std.testing.expect(rewritableProcBody(&store, bodyless) == null);

    const erased = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&.{}),
        .frame_locals = try store.addLocalSpan(&.{unit}),
        .body = .some(body),
        .ret_layout = .zst,
        .abi = .erased_callable,
    }, .none);
    try std.testing.expect(rewritableProcBody(&store, erased) == null);
}

test "call variant identity digests layouts by content, not by index" {
    const allocator = std.testing.allocator;
    const native = base.target.TargetUsize.native;
    var first_layouts = try layout_mod.Store.init(allocator, native);
    defer first_layouts.deinit();
    var second_layouts = try layout_mod.Store.init(allocator, native);
    defer second_layouts.deinit();
    _ = try first_layouts.insertPtr(.u8);
    const first_ptr = try first_layouts.insertPtr(.u64);
    const second_ptr = try second_layouts.insertPtr(.u64);
    try std.testing.expect(first_ptr != second_ptr);

    var first_store = LirStore.init(allocator);
    defer first_store.deinit();
    var second_store = LirStore.init(allocator);
    defer second_store.deinit();
    const first_arg = try first_store.addLocal(.{ .layout_idx = first_ptr });
    const second_arg = try second_store.addLocal(.{ .layout_idx = second_ptr });

    const source = LIR.ProcIdentity.forTest(1);
    const first = try callVariantIdentity(&first_store, &first_layouts, source, .{ .leading_args = &.{first_arg}, .ret_layout = first_ptr });
    const second = try callVariantIdentity(&second_store, &second_layouts, source, .{ .leading_args = &.{second_arg}, .ret_layout = second_ptr });
    try std.testing.expectEqual(first.bytes, second.bytes);

    const other = try callVariantIdentity(&second_store, &second_layouts, source, .{ .leading_args = &.{second_arg}, .ret_layout = .u64 });
    try std.testing.expect(!std.mem.eql(u8, &first.bytes, &other.bytes));
}

test "call-result fusion machinery has one definition" {
    // `return_slot` and `str_append` are the same pass with different consumer
    // matches. The walk, the liveness guard, and the variant clone live here so
    // a fix to any of them cannot land on one pass and miss the other.
    const sources = [_][]const u8{
        @embedFile("return_slot.zig"),
        @embedFile("str_append.zig"),
        @embedFile("box_reuse.zig"),
    };
    const shared = [_][]const u8{
        "fn chainIsSingleUse(",
        "fn cloneCallVariant(",
        "fn rewritableProcBody(",
    };
    for (sources) |source| {
        for (shared) |decl| {
            try std.testing.expect(std.mem.find(u8, source, decl) == null);
        }
    }
    const own = @embedFile("body_clone.zig");
    for (shared) |decl| {
        try std.testing.expect(std.mem.find(u8, own, decl) != null);
    }
}

test "body_clone scratch is bounded by reachable locals and scopes" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const scope: LIR.InlineScope = .{
        .source_identity = LIR.ProcIdentity.forTest(1),
        .copies_site_code = false,
        .source_name = .none,
        .source_loc = .none,
        .call_site = .none,
        .parent = .none,
    };
    for (0..65536) |_| {
        _ = try store.addLocal(.{ .layout_idx = .u64 });
        _ = try store.addCFStmt(.runtime_error, .test_fixture);
        _ = try store.addInlineScope(scope);
    }
    const pair = try store.addLocal(.{ .layout_idx = .u64 });
    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const alias = try store.addLocal(.{ .layout_idx = .u64 });
    const parent_scope = try store.addInlineScope(scope);
    var child_scope = scope;
    child_scope.parent = parent_scope;
    const source_scope = try store.addInlineScope(child_scope);
    var source_origin = LIR.StmtOrigin.test_fixture;
    source_origin.inline_scope = source_scope;
    const ret = try store.addCFStmt(.{ .ret = .{ .value = alias } }, source_origin);
    const copy = try store.addCFStmt(.{ .assign_ref = .{
        .target = alias,
        .op = .local(value),
        .next = ret,
    } }, source_origin);
    const body = try store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try store.addLocalSpan(&.{ value, value }),
        .next = copy,
    } }, source_origin);
    var scratch: [32768]u8 = undefined;
    var fba = std.heap.FixedBufferAllocator.init(&scratch);
    const allocator = fba.allocator();
    var reads = try countReachableReadsWithAllocator(&store, body, allocator);
    defer reads.deinit();
    var defs = try countReachableDefsWithAllocator(&store, body, allocator);
    defer defs.deinit();
    var flags = try collectReachableDefinitionsWithAllocator(&store, body, allocator);
    defer flags.deinit();
    try testing.expectEqual(@as(usize, 2), reads.counts.count());
    try testing.expectEqual(@as(u32, 3), reads.get(value));
    try testing.expectEqual(@as(u32, 1), reads.get(alias));
    try testing.expectEqual(@as(u32, 0), reads.get(pair));
    try testing.expectEqual(@as(u32, 1), defs.get(pair));
    try testing.expectEqual(@as(u32, 1), flags.get(alias));

    const dense = try testing.allocator.alloc(u32, store.localCount());
    defer testing.allocator.free(dense);
    @memset(dense, 0);
    for ([_]CFStmtId{ body, copy, ret }) |stmt| countStmtReads(&store, dense, store.getCFStmt(stmt));
    for (dense, 0..) |count, index| try testing.expectEqual(count, reads.get(@fromBackingInt(@intCast(index))));
    @memset(dense, 0);
    for ([_]CFStmtId{ body, copy, ret }) |stmt| forEachStmtDef(&store, store.getCFStmt(stmt), dense, noteRead);
    for (dense, 0..) |count, index| try testing.expectEqual(count, defs.get(@fromBackingInt(@intCast(index))));

    var cloner = try BodyCloner(TestRetRewriter).initWithAllocator(&store, .{}, allocator);
    defer cloner.deinit();
    cloner.inline_scope_outer = try store.addInlineScope(scope);
    const cloned = try cloner.cloneStmt(body);
    try testing.expectEqual(cloned, try cloner.cloneStmt(body));
    try testing.expectEqual(@as(usize, 3), cloner.local_map.count());
    try testing.expectEqual(@as(usize, 2), cloner.inline_scope_map.count());
    const cloned_scope = store.stmtInlineScope(cloned);
    const cloned_parent = store.inlineScope(cloned_scope).parent;
    try testing.expectEqual(cloner.inline_scope_outer, store.inlineScope(cloned_parent).parent);
    try testing.expect(cloned_scope != source_scope);
}

test "body_clone sparse maps preserve loop back jumps and local reuse" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const param = try store.addLocal(.{ .layout_idx = .u64 });
    const id: LIR.JoinPointId = @fromBackingInt(@intCast(9));
    const jump = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
    const write = try store.addCFStmt(.{ .set_local = .{ .target = param, .value = param, .mode = .initialize_join_param, .next = jump } }, .test_fixture);
    const body = try store.addCFStmt(.{ .join = .{
        .id = id,
        .params = try store.addLocalSpan(&.{param}),
        .body = write,
        .remainder = write,
    } }, .test_fixture);
    var cloner = try BodyCloner(TestRetRewriter).init(&store, .{});
    defer cloner.deinit();
    const cloned = store.getCFStmtImmediate(try cloner.cloneStmt(body)).join;
    try testing.expectEqual(cloned.body, cloned.remainder);
    const cloned_write = store.getCFStmtImmediate(cloned.body).set_local;
    try testing.expectEqual(cloned_write.target, cloned_write.value);
    try testing.expectEqual(cloned_write.target, GuardedList.at(store.getLocalSpan(cloned.params), 0));
    try testing.expectEqual(cloned.id, store.getCFStmtImmediate(cloned_write.next).jump.target);
    try testing.expectEqual(@as(usize, 1), cloner.local_map.count());
}

test "body_clone join allocation belongs to the destination procedure" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const end = try store.addCFStmt(.runtime_error, .test_fixture);
    _ = try store.addCFStmt(.{ .join = .{
        .id = @fromBackingInt(@intCast(9000)),
        .params = LIR.LocalSpan.empty(),
        .body = end,
        .remainder = end,
    } }, .test_fixture);
    const destination = try store.addCFStmt(.{ .join = .{
        .id = @fromBackingInt(@intCast(40)),
        .params = LIR.LocalSpan.empty(),
        .body = end,
        .remainder = end,
    } }, .test_fixture);
    const jump = try store.addCFStmt(.{ .jump = .{ .target = @fromBackingInt(@intCast(2)) } }, .test_fixture);
    const source = try store.addCFStmt(.{ .join = .{
        .id = @fromBackingInt(@intCast(2)),
        .params = LIR.LocalSpan.empty(),
        .body = jump,
        .remainder = jump,
    } }, .test_fixture);
    var inliner = try BodyCloner(TestRetRewriter).initWithInlineScopeOuter(&store, .{}, .none, destination);
    defer inliner.deinit();
    const cloned = store.getCFStmtImmediate(try inliner.cloneStmt(source)).join;
    try testing.expectEqual(@as(u32, 41), @backingInt(cloned.id));
    try testing.expectEqual(cloned.id, store.getCFStmtImmediate(cloned.body).jump.target);

    var index = JoinParamIndex.init(testing.allocator);
    defer index.deinit();
    try index.indexReachable(&store, destination);
    for (41..43) |expected| {
        var subtree = try BodyCloner(TestRetRewriter).initWithFreshDeclaredJoinsAndAllocator(&store, .{}, source, &index, testing.allocator);
        defer subtree.deinit();
        const clone = store.getCFStmtImmediate(try subtree.cloneStmt(source)).join;
        try testing.expectEqual(@as(u32, @intCast(expected)), @backingInt(clone.id));
    }
}

fn testSparseCountAllocations(allocator: Allocator, store: *LirStore, body: CFStmtId) Allocator.Error!void {
    var reads = try countReachableReadsWithAllocator(store, body, allocator);
    defer reads.deinit();
    var defs = try countReachableDefsWithAllocator(store, body, allocator);
    defer defs.deinit();
    var binders = try collectReachableDefinitionsWithAllocator(store, body, allocator);
    defer binders.deinit();
}

test "body_clone sparse counting propagates allocation failures" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const local = try store.addLocal(.{ .layout_idx = .u64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_ref = .{
        .target = local,
        .op = .local(local),
        .next = ret,
    } }, .test_fixture);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testSparseCountAllocations, .{ &store, body });
}

test "body_clone preserves external locals without preseeded map entries" {
    const Rewriter = struct {
        renamed: LocalId,

        pub fn preserveLocal(self: *@This(), local: LocalId) bool {
            return local != self.renamed;
        }
    };
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const value = try store.addLocal(.{ .layout_idx = .u64 });
    var cloner = try BodyCloner(Rewriter).init(&store, .{ .renamed = value });
    defer cloner.deinit();
    const cloned = try cloner.mapLocal(value);
    try std.testing.expect(cloned != value);
    try std.testing.expectEqual(cloned, try cloner.mapLocal(value));
    try std.testing.expectEqual(@as(usize, 1), cloner.new_locals.items.len);
    try std.testing.expectEqual(@as(usize, 1), cloner.local_map.count());
}

test "body_clone retained counts isolate nested inventories and clear only live entries" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const low = try store.addLocal(.{ .layout_idx = .u64 });
    for (0..100000) |_| _ = try store.addLocal(.{ .layout_idx = .u64 });
    const high = try store.addLocal(.{ .layout_idx = .u64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = high } }, .test_fixture);
    const copy = try store.addCFStmt(.{ .assign_ref = .{ .target = high, .op = .local(low), .next = ret } }, .test_fixture);
    // Both successors share a suffix: count its statements once, but count
    // both operand occurrences of low (the condition and the copy).
    const body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = low,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 0, .body = copy }}),
        .default_branch = copy,
    } }, .test_fixture);
    var meter = testing.FailingAllocator.init(testing.allocator, .{});
    var scratch = AnalysisScratch.init(meter.allocator());
    defer scratch.deinit();
    var inventories: [20]?ReadCounts = @splat(null);
    defer for (&inventories) |*inventory| {
        if (inventory.*) |*counts| counts.deinit();
    };
    var warmed_bytes: usize = 0;
    for (0..3) |round| {
        for (&inventories, 0..) |*inventory, index| {
            inventory.* = try countReachableReadsWithScratch(&store, if (index % 2 == round % 2) body else copy, &scratch);
        }
        for (&inventories, 0..) |*inventory, index| {
            const counts = &inventory.*.?;
            try testing.expectEqual(@as(u32, if (index % 2 == round % 2) 2 else 1), counts.get(low));
            try testing.expectEqual(@as(u32, 1), counts.get(high));
            try testing.expectEqual(@as(u32, 0), counts.get(@fromBackingInt(@intCast(1))));
        }
        if (round == 0) {
            warmed_bytes = meter.allocated_bytes;
        } else {
            try testing.expectEqual(warmed_bytes, meter.allocated_bytes);
        }
        // Release in non-stack order. More than eight inventories must keep
        // their capacity, and no result may borrow another result's counts.
        for (0..2) |parity| {
            for (&inventories, 0..) |*inventory, index| {
                if (index % 2 != parity) continue;
                inventory.*.?.deinit();
                inventory.* = null;
            }
        }
    }
    // Returning a partially consumed traversal must discard its work stack.
    {
        var walk = try ReachableStmts.initWithScratch(&store, body, &scratch);
        defer walk.deinit();
        try testing.expectEqual(body, (try walk.next()).?);
    }
    var walk = try ReachableStmts.initWithScratch(&store, ret, &scratch);
    defer walk.deinit();
    try testing.expectEqual(ret, (try walk.next()).?);
    try testing.expectEqual(@as(?CFStmtId, null), try walk.next());

    // Same IDs in a different store are different values, not cached facts.
    var other = LirStore.init(testing.allocator);
    defer other.deinit();
    const other_low = try other.addLocal(.{ .layout_idx = .u64 });
    const other_ret = try other.addCFStmt(.{ .ret = .{ .value = other_low } }, .test_fixture);
    var reads = try countReachableReadsWithScratch(&other, other_ret, &scratch);
    defer reads.deinit();
    try testing.expectEqual(@as(u32, 1), reads.get(low));
    try testing.expectEqual(@as(u32, 0), reads.get(high));
}

fn testRetainedCountAllocations(allocator: Allocator, store: *LirStore, body: CFStmtId) Allocator.Error!void {
    var scratch = AnalysisScratch.init(allocator);
    defer scratch.deinit();
    var reads = try countReachableReadsWithScratch(store, body, &scratch);
    defer reads.deinit();
    var defs = try countReachableDefsWithScratch(store, body, &scratch);
    defer defs.deinit();
    var binders = try collectReachableDefinitionsWithScratch(store, body, &scratch);
    defer binders.deinit();
}

test "body_clone retained counting returns every lease on allocation failure" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const local = try store.addLocal(.{ .layout_idx = .u64 });
    for (0..256) |_| _ = try store.addLocal(.{ .layout_idx = .u64 });
    const distant = try store.addLocal(.{ .layout_idx = .u64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_low_level = .{
        .target = local,
        .op = .num_int_add_wrap,
        .rc_effect = try store.addRcEffect(.none()),
        .args = try store.addLocalSpan(&.{ local, distant }),
        .next = ret,
    } }, .test_fixture);
    try std.testing.checkAllAllocationFailures(std.testing.allocator, testRetainedCountAllocations, .{ &store, body });

    // Retry with the same owner after each possible allocation failure. An
    // aborted count may have inserted rows before its deferred failure surfaced.
    var fail_index: usize = 0;
    while (true) : (fail_index += 1) {
        var meter = std.testing.FailingAllocator.init(std.testing.allocator, .{ .fail_index = fail_index });
        var scratch = AnalysisScratch.init(meter.allocator());
        defer scratch.deinit();
        if (countReachableReadsWithScratch(&store, body, &scratch)) |result| {
            var counts = result;
            counts.deinit();
            break;
        } else |err| {
            try std.testing.expectEqual(error.OutOfMemory, err);
            meter.fail_index = std.math.maxInt(usize);
            var retry = try countReachableReadsWithScratch(&store, body, &scratch);
            defer retry.deinit();
            try std.testing.expectEqual(@as(u32, 2), retry.get(local));
            try std.testing.expectEqual(@as(u32, 1), retry.get(distant));
        }
    }
}

test "body cloning preserves committed list map output layout" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const target = try store.addLocal(.{ .layout_idx = .u8 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = target } }, .test_fixture);
    const source = try store.addCFStmt(.{ .assign_low_level = .{
        .target = target,
        .op = .list_map_can_reuse,
        .rc_effect = try store.addRcEffect(LIR.LowLevel.list_map_can_reuse.rcEffect()),
        .args = try store.addLocalSpan(&.{}),
        .extra = try store.addOptionalStmtRow(LIR.LowLevelExtra, .{
            .map_output_elem = .some(.u64),
        }),
        .next = ret,
    } }, .test_fixture);
    var cloner = try BodyCloner(TestRetRewriter).init(&store, .{});
    defer cloner.deinit();
    const cloned = store.getCFStmt(try cloner.cloneStmt(source)).assign_low_level;
    try std.testing.expectEqual(@as(?layout_mod.Idx, .u64), store.stmtRowOrDefault(cloned.extra).map_output_elem.get());
}

test "dynamic product metadata clones descriptors and preserves shared shapes" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const dynamic = try layouts.dynamicLayout();
    var store = LirStore.init(allocator);
    defer store.deinit();
    const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const shape = try store.addStmtRow(LIR.ProductShape, .{
        .layouts = try store.addU32Span(&.{@backingInt(dynamic)}),
        .slots = try store.addU32Span(&.{ 0, 1 }),
        .descriptors = try store.addLocalSpan(&.{desc}),
    });
    const first = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
    const second = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .frame }, .product = shape });
    var cloner = try BodyCloner(TestRetRewriter).init(&store, .{});
    defer cloner.deinit();
    const copy_first = store.getLocal(try cloner.mapLocal(first));
    const copy_second = store.getLocal(try cloner.mapLocal(second));
    try std.testing.expect(copy_first.dyn.?.desc != desc);
    try std.testing.expectEqual(copy_first.dyn.?.desc, copy_second.dyn.?.desc);
    try std.testing.expectEqual(copy_first.product, copy_second.product);
    const copy_shape = store.stmtRow(copy_first.product);
    try std.testing.expectEqual(copy_first.dyn.?.desc, GuardedList.at(store.getLocalSpan(copy_shape.descriptors), 0));
}

test "dynamic product metadata survives call variant cloning" {
    const allocator = std.testing.allocator;
    var layouts = try layout_mod.Store.init(allocator, .u64);
    defer layouts.deinit();
    const dynamic = try layouts.dynamicLayout();
    var store = LirStore.init(allocator);
    defer store.deinit();
    const desc = try store.addLocal(.{ .layout_idx = .opaque_ptr });
    const shape = try store.addStmtRow(LIR.ProductShape, .{
        .layouts = try store.addU32Span(&.{@backingInt(dynamic)}),
        .slots = try store.addU32Span(&.{ 0, 1 }),
        .descriptors = try store.addLocalSpan(&.{desc}),
    });
    const value = try store.addLocal(.{ .layout_idx = dynamic, .dyn = .{ .desc = desc, .storage = .param }, .product = shape });
    const unit = try store.addLocal(.{ .layout_idx = .zst });
    const body = try store.addCFStmt(.{ .ret = .{ .value = unit } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        // Descriptor after its value also exercises forward references.
        .args = try store.addLocalSpan(&.{ value, desc }),
        .frame_locals = try store.addLocalSpan(&.{ value, desc, unit }),
        .body = .some(body),
        .ret_layout = .zst,
        .abi = .roc,
    }, .none);
    const variant = try cloneCallVariant(TestRetRewriter, &store, &layouts, proc, .{}, .{ .leading_args = &.{}, .ret_layout = .zst });
    const args = store.getLocalSpan(store.getProcSpec(variant).args);
    const copy = store.getLocal(GuardedList.at(args, 0));
    const copy_desc = GuardedList.at(args, 1);
    try std.testing.expect(copy_desc != desc);
    try std.testing.expectEqual(copy_desc, copy.dyn.?.desc);
    try std.testing.expectEqual(LIR.DynStorage.param, copy.dyn.?.storage);
    try std.testing.expectEqual(copy_desc, GuardedList.at(store.getLocalSpan(store.stmtRow(copy.product).descriptors), 0));
}

test "body_clone finds a read of a local before its definition across a jump" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();
    const local = try store.addLocal(.{ .layout_idx = .u64 });
    const other = try store.addLocal(.{ .layout_idx = .u64 });
    var join_ids = JoinParamIndex.init(testing.allocator);
    defer join_ids.deinit();
    const join_id = join_ids.freshJoinPoint();
    var joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(testing.allocator);
    defer joins.deinit();
    var successors = std.ArrayList(CFStmtId).empty;
    defer successors.deinit(testing.allocator);

    // `ret local` reads it; behind a definition it does not.
    const read = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const defined_first = try store.addCFStmt(.{ .assign_ref = .{ .target = local, .op = .local(other), .next = read } }, .test_fixture);
    try testing.expect(try readsBeforeDefining(&store, &joins, read, local, &successors, testing.allocator));
    try testing.expect(!try readsBeforeDefining(&store, &joins, defined_first, local, &successors, testing.allocator));

    // A jump leads into the body of a join the walk knows, and nowhere
    // otherwise.
    const leave = try store.addCFStmt(.{ .jump = .{ .target = join_id } }, .test_fixture);
    try testing.expect(!try readsBeforeDefining(&store, &joins, leave, local, &successors, testing.allocator));
    try joins.put(join_id, read);
    try testing.expect(try readsBeforeDefining(&store, &joins, leave, local, &successors, testing.allocator));
    try joins.put(join_id, defined_first);
    try testing.expect(!try readsBeforeDefining(&store, &joins, leave, local, &successors, testing.allocator));
}

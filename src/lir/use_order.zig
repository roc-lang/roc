//! Control-flow ordering of explicit LIR value uses and definitions.
//! Shared by value-flow rewrites and ARC; this module makes no ownership decisions.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const task_executor = @import("base").post_check_task_executor;
const invariant = @import("base").invariant;
const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const StmtColumn = collections.OptionalIndexColumn(LIR.CFStmtId);

/// Exact topology construction count for reuse tests.
pub threadlocal var topology_builds: usize = 0;

/// Memoized `usesAfter` and `valueUsedAfter` answers keyed by `(stmt, local)`.
pub const UseAnswers = struct {
    pub const Key = struct {
        stmt: LIR.CFStmtId,
        local: LIR.LocalId,
    };

    allocator: Allocator,
    answers: std.AutoArrayHashMapUnmanaged(Key, bool) = .empty,
    /// `valueUsedAfter` answers. They differ from the `usesAfter` ones for a
    /// join parameter whose value reaches a jump into its join, whether a
    /// write before the jump gave it that value or the jump leaves it in
    /// place: only these count the reads in the join's body.
    value_answers: std.AutoArrayHashMapUnmanaged(Key, bool) = .empty,

    pub fn init(allocator: Allocator) UseAnswers {
        return .{ .allocator = allocator };
    }

    pub fn deinit(self: *UseAnswers) void {
        self.answers.deinit(self.allocator);
        self.value_answers.deinit(self.allocator);
    }

    pub fn get(self: *const UseAnswers, stmt: LIR.CFStmtId, local: LIR.LocalId) ?bool {
        return self.answers.get(.{ .stmt = stmt, .local = local });
    }

    /// Records the answer for a query `get` has not answered.
    pub fn put(self: *UseAnswers, stmt: LIR.CFStmtId, local: LIR.LocalId, answer: bool) Allocator.Error!void {
        try self.answers.putNoClobber(self.allocator, .{ .stmt = stmt, .local = local }, answer);
    }
};

/// Orders the uses of a local along control flow. A consuming use takes the
/// value's single ownership unit with it, so the value is unique at that use
/// exactly when no other use of the same value can execute afterwards: a
/// read before the consume has finished with the allocation, and two
/// consumes on exclusive branches never both run. A query walks the
/// procedure's successor edges from a statement, following jumps through
/// the procedure's joins and stopping at a statement that defines the
/// local, and reports whether it meets a statement that reads the local.
///
/// A join declares its parameters and defines none of them. A jump that
/// writes a parameter defines it with that write; a jump that leaves it in
/// place (a tail call passing an argument along, a loop round that rebinds
/// only some of its variables) hands the join's body the value the
/// parameter already holds. The order answers three questions:
///
/// - The value queries (`valueUsedAfter`, `anyValueUsedAfterBatch`,
///   `markHeldAmong`) follow the value the local has once the statement has
///   run, across the edge from a jump into the body of a join that declares
///   the local, until a statement defines the local again. A read in the
///   body, or in a later round of a loop, is a use of that value. Whether a
///   value is still referenced is this question, so every uniqueness
///   decision asks it. At a statement that defines the local it is about
///   the value the statement gives: a borrowed result is a member of its
///   operand's ownership place, and its reads are reads of the place.
/// - `operandUsedAfter` follows the value the local held as the statement
///   ran. It differs at a statement that defines the local, where that
///   value ends: a write that hands a list on to a join parameter starts
///   the parameter's next value, and the reads of that value are not
///   further uses of the one handed on. Loop-append promotion asks it.
/// - `usesAfter` stays inside one binding of the local and stops at the edge
///   into a join that declares it: entering the join binds the parameter for
///   the body, whatever the jump wrote. A borrow handed to a join parameter
///   is read through the parameter from there on, so the parameter's reads
///   in the body are not reads of the lender that follow the hand-over. The
///   borrow solver asks it, and where it misses a read the borrow takes a
///   unit of its own.
///
/// Statement inventories are per procedure; variants sharing a body resolve
/// its jumps to the same joins.
pub const UseOrder = struct {
    allocator: Allocator,
    topology: Topology,
    /// Component views borrow immutable CSR topology and own only compact marks.
    component: ?struct {
        stmt_to_dense: []const collections.OptionalU32,
        stmt_owner: []const collections.OptionalU32,
        id: u32,
        unresolved: []const u32,
    } = null,
    /// Block-first statements marked for the current local. Whole orders
    /// borrow the topology's stamps; compact component orders own their domain.
    marks: collections.EpochSet(u32, .stamps, .internal),
    /// The local the current marks describe, and whether they were made
    /// from its reads (rather than a caller's statement set).
    marked_local: collections.OptionalId(LIR.LocalId),
    marked_uses: bool,
    /// Whether the marks follow the local's value into a join that declares
    /// the local (the value queries) or stop there (`usesAfter`).
    marked_held: bool,
    work: std.ArrayList(u32),
    mark_blocks: std.ArrayList(u32) = .empty,
    /// The current marking's initial statements and the marked local's
    /// definitions, as sorted `blockKey`s, so a query inside a block is a
    /// binary search rather than a walk.
    mark_initial: std.ArrayList(u64) = .empty,
    mark_defs: std.ArrayList(u64) = .empty,
    /// Only the fixed-point workspace enables this cache. Each key names
    /// an immutable ordered-use question, independent of signatures/takes.
    use_answers: ?*UseAnswers = null,
    backward_visits: usize = 0,

    /// Explicit compact domains for one procedure. Whole-program ARC already
    /// owns dense store-wide domains and leaves this absent.
    const Domain = struct {
        stmts: collections.DenseMap(LIR.CFStmtId, u32),
        locals: collections.DenseMap(LIR.LocalId, u32),

        fn create(allocator: Allocator, store: *const LirStore, lists: []const []const LIR.CFStmtId) Allocator.Error!*Domain {
            const self = try allocator.create(Domain);
            self.* = .{ .stmts = .init(allocator), .locals = .init(allocator) };
            errdefer self.destroy(allocator);
            const Locals = struct {
                domain: *Domain,
                err: ?Allocator.Error = null,
                fn note(ctx: *@This(), local: LIR.LocalId) void {
                    if (ctx.err != null or ctx.domain.locals.contains(local)) return;
                    ctx.domain.locals.put(local, @intCast(ctx.domain.locals.count())) catch |err| {
                        ctx.err = err;
                    };
                }
            };
            var locals = Locals{ .domain = self };
            for (lists) |list| for (list) |id| {
                if (self.stmts.contains(id)) continue;
                try self.stmts.put(id, @intCast(self.stmts.count()));
                const stmt = store.getCFStmtImmediate(id);
                body_clone.forEachStmtRead(store, stmt.*, &locals, Locals.note);
                body_clone.forEachStmtDef(store, stmt.*, &locals, Locals.note);
                if (locals.err) |err| return err;
            };
            return self;
        }

        fn destroy(self: *Domain, allocator: Allocator) void {
            self.stmts.deinit();
            self.locals.deinit();
            allocator.destroy(self);
        }
    };

    /// Immutable control-flow and ordered-use topology over a set of
    /// statement inventories. Component orders borrow it; all marking and
    /// query-cache state lives separately.
    pub const Topology = struct {
        store: *const LirStore,
        /// Store-indexed tables holding this topology's entries.
        tables: *Scratch,
        /// Whether `tables` belongs to this topology alone. Otherwise they are
        /// a caller's reusable scratch, and releasing the topology resets
        /// exactly the entries it wrote.
        owns_tables: bool,
        /// Each inventoried statement once, retained only to reset a
        /// caller's scratch on release.
        members: []u32,
        /// Statements reading and defining each local.
        reads_of: Rows,
        defs_of: Rows,
        /// The join statement each jump targets, when it targets one.
        jump_join: StmtColumn.View,
        /// Reverse edges of `forEachSuccessor`.
        preds: Rows,
        /// Straight-line blocks: the first statement of each statement's
        /// block, its position there, and (at block-first statements) the
        /// block's last statement. Inside a block every statement's only
        /// successor is the next one, reached by no other edge, so marking
        /// and queries move between blocks and resolve positions inside one.
        block_first: StmtColumn.View,
        block_pos: []u32,
        block_last: StmtColumn.View,
        /// Unknown successors conservatively count as used.
        unresolved: std.bit_set.DynamicBitSetUnmanaged,
        unresolved_list: []u32,

        pub fn deinit(self: *@This(), allocator: Allocator) void {
            if (self.owns_tables) {
                if (self.tables.domain) |domain| domain.destroy(allocator);
                self.tables.deinit(allocator);
                allocator.destroy(self.tables);
            } else {
                for (self.members) |stmt| {
                    self.tables.jump_join.clear(self.tables.stmtIndex(stmt));
                    self.tables.mark_gen[self.tables.stmtIndex(stmt)] = 0;
                    self.tables.unresolved.unset(self.tables.stmtIndex(stmt));
                    self.tables.block_first.clear(self.tables.stmtIndex(stmt));
                    self.tables.block_pos[self.tables.stmtIndex(stmt)] = 0;
                    self.tables.block_last.clear(self.tables.stmtIndex(stmt));
                }
                self.reads_of.clearIndex();
                self.defs_of.clearIndex();
                self.preds.clearIndex();
            }
            self.reads_of.deinit();
            self.defs_of.deinit();
            self.preds.deinit();
            allocator.free(self.unresolved_list);
            allocator.free(self.members);
        }
    };

    /// Store-indexed tables for building topologies. A caller that builds
    /// many small topologies over one store (one per procedure) allocates
    /// these once; each build writes and later resets only its own entries,
    /// so its cost is proportional to its inventories, not to the store.
    /// Between builds every row is empty, every jump is unresolved, and
    /// every mark is zero.
    pub const Scratch = struct {
        domain: ?*Domain = null,
        jump_join: StmtColumn,
        reads_index: RowIndex,
        defs_index: RowIndex,
        preds_index: RowIndex,
        seen: std.bit_set.DynamicBitSetUnmanaged,
        unresolved: std.bit_set.DynamicBitSetUnmanaged,
        mark_gen: []u32,
        block_first: StmtColumn,
        block_pos: []u32,
        block_last: StmtColumn,

        pub fn init(allocator: Allocator, store: *const LirStore) Allocator.Error!Scratch {
            return initTables(allocator, store, .with_marks);
        }

        /// Component orders keep their own compact marks, so a topology built
        /// only for them needs no store-indexed marks.
        fn initTables(allocator: Allocator, store: *const LirStore, marks: Marks) Allocator.Error!Scratch {
            return initTablesInDomain(allocator, store, marks, null);
        }

        fn stmtIndex(self: *const Scratch, raw: u32) u32 {
            return if (self.domain) |domain| domain.stmts.get(@fromBackingInt(@intCast(raw))).? else raw;
        }

        fn initTablesInDomain(allocator: Allocator, store: *const LirStore, marks: Marks, domain: ?*Domain) Allocator.Error!Scratch {
            const stmt_count = if (domain) |d| d.stmts.count() else store.cfStmtCount();
            const local_count = if (domain) |d| d.locals.count() else store.localCount();
            var jump_join = try StmtColumn.initFilled(allocator, stmt_count);
            errdefer jump_join.deinit(allocator);
            var reads_index = try RowIndex.init(allocator, local_count, domain, false);
            errdefer reads_index.deinit(allocator);
            var defs_index = try RowIndex.init(allocator, local_count, domain, false);
            errdefer defs_index.deinit(allocator);
            var preds_index = try RowIndex.init(allocator, stmt_count, domain, true);
            errdefer preds_index.deinit(allocator);
            var seen = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, stmt_count);
            errdefer seen.deinit(allocator);
            var unresolved = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, stmt_count);
            errdefer unresolved.deinit(allocator);
            const mark_gen = try allocator.alloc(u32, if (marks == .with_marks) stmt_count else 0);
            errdefer allocator.free(mark_gen);
            @memset(mark_gen, 0);
            var block_first = try StmtColumn.initFilled(allocator, stmt_count);
            errdefer block_first.deinit(allocator);
            const block_pos = try allocator.alloc(u32, stmt_count);
            errdefer allocator.free(block_pos);
            @memset(block_pos, 0);
            const block_last = try StmtColumn.initFilled(allocator, stmt_count);
            return .{
                .domain = domain,
                .jump_join = jump_join,
                .reads_index = reads_index,
                .defs_index = defs_index,
                .preds_index = preds_index,
                .seen = seen,
                .unresolved = unresolved,
                .mark_gen = mark_gen,
                .block_first = block_first,
                .block_pos = block_pos,
                .block_last = block_last,
            };
        }

        pub fn deinit(self: *Scratch, allocator: Allocator) void {
            self.jump_join.deinit(allocator);
            self.reads_index.deinit(allocator);
            self.defs_index.deinit(allocator);
            self.preds_index.deinit(allocator);
            self.seen.deinit(allocator);
            self.unresolved.deinit(allocator);
            allocator.free(self.mark_gen);
            self.block_first.deinit(allocator);
            allocator.free(self.block_pos);
            self.block_last.deinit(allocator);
        }
    };

    /// Key-indexed row placement; a key with no statements has length zero.
    pub const RowIndex = struct {
        start: []u32,
        len: []u32,
        domain: ?*const Domain,
        statement_keys: bool,

        fn keyIndex(self: *const RowIndex, raw: u32) ?u32 {
            return if (self.domain) |domain|
                if (self.statement_keys) domain.stmts.get(@fromBackingInt(@intCast(raw))) else domain.locals.get(@fromBackingInt(@intCast(raw)))
            else
                raw;
        }

        pub fn init(allocator: Allocator, key_count: usize, domain: ?*const Domain, statement_keys: bool) Allocator.Error!RowIndex {
            const start = try allocator.alloc(u32, key_count);
            errdefer allocator.free(start);
            const len = try allocator.alloc(u32, key_count);
            @memset(start, 0);
            @memset(len, 0);
            return .{ .start = start, .len = len, .domain = domain, .statement_keys = statement_keys };
        }

        pub fn deinit(self: *RowIndex, allocator: Allocator) void {
            allocator.free(self.start);
            allocator.free(self.len);
        }
    };

    /// Sorted rows of statement ids per key, placed through a shared index.
    /// A row table may be built on a worker lane, so it keeps the allocator
    /// that owns its storage.
    pub const Rows = struct {
        allocator: Allocator,
        index: *RowIndex,
        /// The keys whose rows are nonempty.
        keys: []u32,
        stmts: []u32,

        pub fn row(self: *const Rows, local: LIR.LocalId) []const u32 {
            return self.rowAt(@backingInt(local));
        }

        pub fn rowAt(self: *const Rows, key: u32) []const u32 {
            const dense = self.index.keyIndex(key) orelse return &.{};
            if (dense >= self.index.len.len) return &.{};
            // An empty row's start is not maintained.
            const len = self.index.len[dense];
            if (len == 0) return &.{};
            return self.stmts[self.index.start[dense]..][0..len];
        }

        fn clearIndex(self: *Rows) void {
            for (self.keys) |key| self.index.len[key] = 0;
        }

        pub fn deinit(self: *Rows) void {
            self.allocator.free(self.keys);
            self.allocator.free(self.stmts);
        }
    };

    const RowKind = enum { reads, defs };

    pub fn init(allocator: Allocator, store: *const LirStore, lists: []const []const LIR.CFStmtId) Allocator.Error!UseOrder {
        return fromTopology(allocator, try initTopology(allocator, store, lists, .{ .owned = .with_marks }, null, null));
    }

    /// An order over `lists` whose store-indexed tables are the caller's
    /// reusable `scratch`, which must outlive the order.
    pub fn initInScratch(allocator: Allocator, store: *const LirStore, lists: []const []const LIR.CFStmtId, scratch: *Scratch) Allocator.Error!UseOrder {
        return fromTopology(allocator, try initTopology(allocator, store, lists, .{ .scratch = scratch }, null, null));
    }

    fn fromTopology(allocator: Allocator, topology: Topology) UseOrder {
        return .{
            .allocator = allocator,
            .topology = topology,
            .marks = .borrow(topology.tables.mark_gen),
            .marked_local = .none,
            .marked_uses = false,
            .marked_held = false,
            .work = .empty,
        };
    }

    /// Whether a topology's tables include store-indexed marks for a whole order.
    pub const Marks = enum { with_marks, without_marks };

    /// Where a topology's store-indexed tables come from: fresh tables it
    /// owns, or a caller's reusable scratch.
    pub const Tables = union(enum) {
        owned: Marks,
        scratch: *Scratch,
        compact: *Domain,
    };

    /// With an executor of more than one lane, the three row tables are built
    /// as one session of three tasks; each table then belongs to the output
    /// allocator of the lane that built it.
    /// Exact count of the row-table tasks a topology build submitted to an
    /// executor and received back from it.
    pub const TopologyTaskMetrics = struct {
        submitted: u64 = 0,
        committed: u64 = 0,
    };

    pub fn initTopology(
        allocator: Allocator,
        store: *const LirStore,
        lists: []const []const LIR.CFStmtId,
        source: Tables,
        executor: ?*const task_executor.Executor,
        task_metrics: ?*TopologyTaskMetrics,
    ) Allocator.Error!Topology {
        if (builtin.is_test) topology_builds += 1;
        const scratch: ?*Scratch = switch (source) {
            .owned, .compact => null,
            .scratch => |tables| tables,
        };
        const tables = scratch orelse owned: {
            const owned = try allocator.create(Scratch);
            errdefer allocator.destroy(owned);
            owned.* = switch (source) {
                .owned => |marks| try Scratch.initTables(allocator, store, marks),
                .compact => |domain| try Scratch.initTablesInDomain(allocator, store, .with_marks, domain),
                .scratch => unreachable, // scratch is null only for owned and compact sources
            };
            break :owned owned;
        };
        errdefer if (scratch == null) {
            tables.deinit(allocator);
            allocator.destroy(tables);
        };

        var member_list = std.ArrayList(u32).empty;
        defer member_list.deinit(allocator);
        {
            errdefer for (member_list.items) |stmt| tables.seen.unset(tables.stmtIndex(stmt));
            for (lists) |list| {
                for (list) |stmt_id| {
                    const index = @backingInt(stmt_id);
                    if (tables.seen.isSet(tables.stmtIndex(index))) continue;
                    try member_list.append(allocator, index);
                    tables.seen.set(tables.stmtIndex(index));
                }
            }
        }
        for (member_list.items) |stmt| tables.seen.unset(tables.stmtIndex(stmt));
        const members = try member_list.toOwnedSlice(allocator);
        errdefer allocator.free(members);
        errdefer if (scratch != null) for (members) |stmt| {
            tables.jump_join.clear(tables.stmtIndex(stmt));
        };

        var joins = collections.DenseMap(LIR.JoinPointId, u32).init(allocator);
        defer joins.deinit();
        for (lists) |list| {
            joins.clearRetainingCapacity();
            for (list) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .join) try joins.put(stmt.join.id, @backingInt(stmt_id));
            }
            for (list) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .jump) continue;
                if (joins.get(stmt.jump.target)) |join_stmt| {
                    tables.jump_join.set(tables.stmtIndex(@backingInt(stmt_id)), @fromBackingInt(join_stmt));
                }
            }
        }

        var row_tables = [_]RowTableTask{
            .{ .store = store, .members = members, .tables = tables, .table = .reads },
            .{ .store = store, .members = members, .tables = tables, .table = .defs },
            .{ .store = store, .members = members, .tables = tables, .table = .preds },
        };
        errdefer for (&row_tables) |*table| table.release();
        try RowTableTask.buildAll(allocator, &row_tables, executor, task_metrics);
        const owned_unresolved = try allocator.dupe(u32, row_tables[2].unresolved.items);
        // Nothing below fails: the topology takes every row table.
        row_tables[2].unresolved.deinit(row_tables[2].allocator.?);
        const reads_of = row_tables[0].rows.?;
        const defs_of = row_tables[1].rows.?;
        const preds = row_tables[2].rows.?;
        buildBlocks(store, members, tables, &preds);
        // Only a reusable scratch needs `seen` for a later build, or the
        // member inventory to reset its entries on release.
        if (scratch == null) {
            tables.seen.deinit(allocator);
            tables.seen = .{};
            allocator.free(members);
        }
        return .{
            .store = store,
            .tables = tables,
            .owns_tables = scratch == null,
            .members = if (scratch == null) &.{} else members,
            .reads_of = reads_of,
            .defs_of = defs_of,
            .jump_join = tables.jump_join.view(),
            .preds = preds,
            .block_first = tables.block_first.view(),
            .block_pos = tables.block_pos,
            .block_last = tables.block_last.view(),
            .unresolved = tables.unresolved,
            .unresolved_list = owned_unresolved,
        };
    }

    /// The statement a straight-line block continues with after `stmt`: its
    /// only successor, when that edge is not a jump (the edge `usesAfter`
    /// stops at for a parameter of the join, so it stays an edge between
    /// blocks) and no other edge reaches the successor.
    fn blockContinuation(store: *const LirStore, tables: *const Scratch, preds: *const Rows, stmt: u32) ?u32 {
        if (tables.unresolved.isSet(tables.stmtIndex(stmt))) return null;
        if (store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt))).* == .jump) return null;
        const Single = struct {
            count: u32 = 0,
            /// The last successor noted; read only when `count` is one.
            succ: u32 = undefined,
            fn note(self_single: *@This(), succ: u32) void {
                self_single.count += 1;
                self_single.succ = succ;
            }
        };
        var single = Single{};
        _ = forEachSuccessor(store, tables, stmt, &single, Single.note);
        if (single.count != 1) return null;
        if (preds.rowAt(single.succ).len != 1) return null;
        return single.succ;
    }

    fn isBlockStart(store: *const LirStore, tables: *const Scratch, preds: *const Rows, stmt: u32) bool {
        const row = preds.rowAt(stmt);
        if (row.len != 1) return true;
        return blockContinuation(store, tables, preds, row[0]) != stmt;
    }

    /// Partition `members` into straight-line blocks. A cycle of statements
    /// each continuing the next has no natural start, so any statement left
    /// unassigned starts its own block.
    fn buildBlocks(store: *const LirStore, members: []const u32, tables: *Scratch, preds: *const Rows) void {
        for (members) |stmt| {
            if (isBlockStart(store, tables, preds, stmt)) fillBlock(store, tables, preds, stmt);
        }
        for (members) |stmt| {
            if (!tables.block_first.isPresent(tables.stmtIndex(stmt))) fillBlock(store, tables, preds, stmt);
        }
    }

    fn fillBlock(store: *const LirStore, tables: *Scratch, preds: *const Rows, first: u32) void {
        var current = first;
        var position: u32 = 0;
        while (true) {
            tables.block_first.set(tables.stmtIndex(current), @fromBackingInt(first));
            tables.block_pos[tables.stmtIndex(current)] = position;
            const next = blockContinuation(store, tables, preds, current) orelse break;
            if (tables.block_first.isPresent(tables.stmtIndex(next))) break;
            if (isBlockStart(store, tables, preds, next)) break;
            current = next;
            position += 1;
        }
        tables.block_last.set(tables.stmtIndex(first), @fromBackingInt(current));
    }

    /// Whether a statement contributes to the rows of `kind`.
    /// Reference-counting statements are ARC's bookkeeping, not uses of the
    /// value: the analysis runs before they exist, and the certifier
    /// re-derives it from the emitted procedure where they do. A join
    /// declares its parameters and defines none: the writes before a jump
    /// define the ones that jump passes.
    fn rowsInclude(stmt: LIR.CFStmt, comptime kind: RowKind) bool {
        return switch (stmt) {
            .incref, .decref, .decref_if_initialized, .free => false,
            .join => kind == .reads,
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
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => true,
        };
    }

    /// Counts, places, and sorts one row per key reached from `members`.
    /// Only reached keys are written, so the index's other entries stay empty.
    fn RowBuilder(comptime Key: type, comptime keyIndex: fn (Key) u32) type {
        return struct {
            allocator: Allocator,
            index: *RowIndex,
            keys: std.ArrayList(u32) = .empty,
            stmts: []u32 = &.{},
            stmt: u32 = 0,
            failed: bool = false,

            fn count(self: *@This(), key: Key) void {
                const raw = self.index.keyIndex(keyIndex(key)).?;
                if (self.index.len[raw] == 0) {
                    self.keys.append(self.allocator, raw) catch {
                        self.failed = true;
                        return;
                    };
                }
                self.index.len[raw] += 1;
            }

            fn place(self: *@This()) Allocator.Error!void {
                if (self.failed) return error.OutOfMemory;
                var total: u32 = 0;
                for (self.keys.items) |raw| {
                    self.index.start[raw] = total;
                    total += self.index.len[raw];
                    self.index.len[raw] = 0;
                }
                self.stmts = try self.allocator.alloc(u32, total);
            }

            fn fill(self: *@This(), key: Key) void {
                const raw = self.index.keyIndex(keyIndex(key)).?;
                self.stmts[self.index.start[raw] + self.index.len[raw]] = self.stmt;
                self.index.len[raw] += 1;
            }

            fn finish(self: *@This()) Allocator.Error!Rows {
                for (self.keys.items) |raw| {
                    std.mem.sortUnstable(u32, self.stmts[self.index.start[raw]..][0..self.index.len[raw]], {}, std.sort.asc(u32));
                }
                return .{
                    .allocator = self.allocator,
                    .index = self.index,
                    .keys = try self.keys.toOwnedSlice(self.allocator),
                    .stmts = self.stmts,
                };
            }

            fn abandon(self: *@This()) void {
                for (self.keys.items) |raw| self.index.len[raw] = 0;
                self.keys.deinit(self.allocator);
                self.allocator.free(self.stmts);
            }
        };
    }

    fn localKey(local: LIR.LocalId) u32 {
        return @backingInt(local);
    }

    fn stmtKey(stmt: u32) u32 {
        return stmt;
    }

    fn buildRows(allocator: Allocator, store: *const LirStore, members: []const u32, index: *RowIndex, comptime kind: RowKind) Allocator.Error!Rows {
        const Builder = RowBuilder(LIR.LocalId, localKey);
        var builder = Builder{ .allocator = allocator, .index = index };
        errdefer builder.abandon();
        for (members) |raw| {
            const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(raw)));
            if (!rowsInclude(stmt.*, kind)) continue;
            switch (kind) {
                .reads => body_clone.forEachStmtRead(store, stmt.*, &builder, Builder.count),
                .defs => body_clone.forEachStmtDef(store, stmt.*, &builder, Builder.count),
            }
        }
        try builder.place();
        for (members) |raw| {
            const stmt = store.getCFStmtImmediate(@fromBackingInt(@intCast(raw)));
            if (!rowsInclude(stmt.*, kind)) continue;
            builder.stmt = raw;
            switch (kind) {
                .reads => body_clone.forEachStmtRead(store, stmt.*, &builder, Builder.fill),
                .defs => body_clone.forEachStmtDef(store, stmt.*, &builder, Builder.fill),
            }
        }
        return try builder.finish();
    }

    /// One of a topology's three row tables over fixed members and jump
    /// targets. Each table writes only its own row index (predecessors also
    /// the unresolved set), so the three are independent tasks.
    const RowTableTask = struct {
        store: *const LirStore,
        members: []const u32,
        tables: *Scratch,
        table: enum { reads, defs, preds },
        /// The allocator owning `rows` and `unresolved`, once executed.
        allocator: ?Allocator = null,
        rows: ?Rows = null,
        unresolved: std.ArrayList(u32) = .empty,
        failed: bool = false,
        completed: bool = false,

        fn run(context: *anyopaque, worker: task_executor.Worker) ?*anyopaque {
            const self: *@This() = @ptrCast(@alignCast(context));
            self.execute(worker.allocator) catch {
                self.failed = true;
            };
            return self;
        }

        fn execute(self: *@This(), allocator: Allocator) Allocator.Error!void {
            self.allocator = allocator;
            self.rows = switch (self.table) {
                .reads => try buildRows(allocator, self.store, self.members, &self.tables.reads_index, .reads),
                .defs => try buildRows(allocator, self.store, self.members, &self.tables.defs_index, .defs),
                .preds => try buildPreds(allocator, self.store, self.members, self.tables, &self.unresolved),
            };
        }

        /// Frees whatever this table built and resets the entries it wrote.
        fn release(self: *@This()) void {
            const allocator = self.allocator orelse return;
            if (self.rows) |*rows| {
                rows.clearIndex();
                rows.deinit();
                self.rows = null;
            }
            for (self.unresolved.items) |stmt| self.tables.unresolved.unset(self.tables.stmtIndex(stmt));
            self.unresolved.deinit(allocator);
            self.allocator = null;
        }

        /// Builds every table, on lanes when there are several. A failed
        /// table leaves the others built for the caller to release.
        fn buildAll(allocator: Allocator, row_tables: *[3]RowTableTask, executor: ?*const task_executor.Executor, task_metrics: ?*TopologyTaskMetrics) Allocator.Error!void {
            const lanes = executor orelse return buildInline(allocator, row_tables);
            if (lanes.worker_count <= 1) return buildInline(allocator, row_tables);
            var session = try lanes.begin();
            var submitted: usize = 0;
            var received: usize = 0;
            var failed = false;
            while (received < submitted or (!failed and submitted < row_tables.len)) {
                while (!failed and submitted < row_tables.len and session.canSubmit()) {
                    session.submit(.{ .id = submitted, .context = &row_tables[submitted], .run = run }) catch {
                        failed = true;
                        break;
                    };
                    submitted += 1;
                    if (task_metrics) |metrics| metrics.submitted += 1;
                }
                if (received < submitted) {
                    const completion = session.receive();
                    if (completion.id >= submitted or completion.worker_id >= lanes.lane_count) topologyInvariant("row table received invalid task identity");
                    const context = &row_tables[completion.id];
                    if (context.completed or completion.value != @as(*anyopaque, @ptrCast(context))) topologyInvariant("row table received invalid task completion");
                    context.completed = true;
                    if (task_metrics) |metrics| metrics.committed += 1;
                    received += 1;
                    if (context.failed) failed = true;
                }
            }
            session.end();
            if (failed) return error.OutOfMemory;
            for (row_tables) |context| if (context.failed) return error.OutOfMemory;
        }

        fn buildInline(allocator: Allocator, row_tables: *[3]RowTableTask) Allocator.Error!void {
            for (row_tables) |*context| try context.execute(allocator);
        }
    };

    fn topologyInvariant(comptime message: []const u8) noreturn {
        invariant(message, .{});
    }

    /// Predecessor rows over the successor edges of every member, and the
    /// members whose successors are unknown.
    fn buildPreds(
        allocator: Allocator,
        store: *const LirStore,
        members: []const u32,
        tables: *Scratch,
        unresolved: *std.ArrayList(u32),
    ) Allocator.Error!Rows {
        const Builder = RowBuilder(u32, stmtKey);
        var builder = Builder{ .allocator = allocator, .index = &tables.preds_index };
        errdefer builder.abandon();
        for (members) |stmt| {
            if (forEachSuccessor(store, tables, stmt, &builder, Builder.count)) {
                try unresolved.append(allocator, stmt);
                tables.unresolved.set(tables.stmtIndex(stmt));
            }
        }
        try builder.place();
        for (members) |stmt| {
            builder.stmt = stmt;
            _ = forEachSuccessor(store, tables, stmt, &builder, Builder.fill);
        }
        return try builder.finish();
    }

    /// Statement inventories walked structurally from each procedure body,
    /// for callers that hold no per-procedure lists of their own.
    pub fn initFromStore(allocator: Allocator, store: *const LirStore, only_proc: ?LIR.LirProcSpecId) Allocator.Error!UseOrder {
        // Every procedure's inventory is one run of a shared buffer.
        var stmts = std.ArrayList(LIR.CFStmtId).empty;
        defer stmts.deinit(allocator);
        var ends = std.ArrayList(usize).empty;
        defer ends.deinit(allocator);
        var seen = collections.DenseMap(LIR.CFStmtId, void).init(allocator);
        defer seen.deinit();
        var stack = std.ArrayList(LIR.CFStmtId).empty;
        defer stack.deinit(allocator);
        const first: usize = if (only_proc) |id| @backingInt(id) else 0;
        const end = if (only_proc != null) first + 1 else store.procSpecCount();
        for (first..end) |proc_index| {
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            const body = proc.arcBody() orelse continue;
            seen.clearRetainingCapacity();
            stack.clearRetainingCapacity();
            try stack.append(allocator, body);
            while (stack.pop()) |current| {
                if (seen.contains(current)) continue;
                try seen.put(current, {});
                try stmts.append(allocator, current);
                try body_clone.appendSuccessorsInOrder(store, &stack, current, allocator, .{ .switch_edges = .arms_first });
            }
            try ends.append(allocator, stmts.items.len);
        }
        const lists = try allocator.alloc([]const LIR.CFStmtId, ends.items.len);
        defer allocator.free(lists);
        var start: usize = 0;
        for (lists, ends.items) |*list, end_index| {
            list.* = stmts.items[start..end_index];
            start = end_index;
        }
        if (only_proc == null) return init(allocator, store, lists);
        const domain = try Domain.create(allocator, store, lists);
        errdefer domain.destroy(allocator);
        return fromTopology(allocator, try initTopology(allocator, store, lists, .{ .compact = domain }, null, null));
    }

    pub fn deinit(self: *UseOrder) void {
        // A whole order's marks live in its topology's tables.
        if (self.component == null) self.topology.deinit(self.allocator);
        self.marks.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.mark_blocks.deinit(self.allocator);
        self.mark_initial.deinit(self.allocator);
        self.mark_defs.deinit(self.allocator);
    }

    fn markIndex(self: *const UseOrder, stmt: u32) u32 {
        if (self.component) |component| {
            std.debug.assert(component.stmt_owner[stmt] == collections.OptionalU32.some(component.id));
            return component.stmt_to_dense[stmt].get().?;
        }
        return self.topology.tables.stmtIndex(stmt);
    }

    fn contains(row: []const u32, stmt: u32) bool {
        var lo: usize = 0;
        var hi: usize = row.len;
        while (lo < hi) {
            const mid = lo + (hi - lo) / 2;
            if (row[mid] == stmt) return true;
            if (row[mid] < stmt) lo = mid + 1 else hi = mid;
        }
        return false;
    }

    pub fn reads(self: *const UseOrder, stmt: u32, local: LIR.LocalId) bool {
        return contains(self.topology.reads_of.row(local), stmt);
    }

    pub fn defines(self: *const UseOrder, stmt: u32, local: LIR.LocalId) bool {
        return contains(self.topology.defs_of.row(local), stmt);
    }

    /// Whether another use of `local` can execute after the use at `from`
    /// before `local` is redefined or a join that declares it is entered.
    /// Marks from the local's reads once and answers every later query about
    /// the same local from those marks.
    pub fn usesAfter(self: *UseOrder, from: u32, local: LIR.LocalId) Allocator.Error!bool {
        const from_stmt: LIR.CFStmtId = @fromBackingInt(@intCast(from));
        if (self.use_answers) |answers| if (answers.get(from_stmt, local)) |answer| return answer;
        if (self.marked_local != collections.OptionalId(LIR.LocalId).some(local) or !self.marked_uses or self.marked_held) {
            self.marked_held = false;
            try self.markFrom(local, self.topology.reads_of.row(local));
            self.marked_local = .some(local);
            self.marked_uses = true;
        }
        const answer = self.after(from, local);
        if (self.use_answers) |answers| try answers.put(from_stmt, local, answer);
        return answer;
    }

    /// Whether a read of the value `local` holds once `from` has run can
    /// execute before a statement defines `local` again. A jump into a join
    /// that declares `local` hands the join's body the value `local` holds
    /// at the jump, so this query crosses the edge `usesAfter` stops at. When
    /// `from` defines `local`, the value is the one `from` gives it.
    pub fn valueUsedAfter(self: *UseOrder, from: u32, local: LIR.LocalId) Allocator.Error!bool {
        const key: UseAnswers.Key = .{ .stmt = @fromBackingInt(@intCast(from)), .local = local };
        if (self.use_answers) |answers| if (answers.value_answers.get(key)) |answer| return answer;
        if (self.marked_local != collections.OptionalId(LIR.LocalId).some(local) or !self.marked_uses or !self.marked_held) {
            self.marked_held = true;
            try self.markFrom(local, self.topology.reads_of.row(local));
            self.marked_local = .some(local);
            self.marked_uses = true;
        }
        const answer = self.after(from, local);
        if (self.use_answers) |answers| try answers.value_answers.putNoClobber(answers.allocator, key, answer);
        return answer;
    }

    /// Whether the value `local` held as `from` ran is read afterwards,
    /// before a statement defines `local` again. This is `valueUsedAfter`
    /// except at a statement that defines `local`, which ends the value the
    /// local held until then.
    pub fn operandUsedAfter(self: *UseOrder, from: u32, local: LIR.LocalId) Allocator.Error!bool {
        if (self.defines(from, local)) return false;
        return self.valueUsedAfter(from, local);
    }

    /// Marks `out_used[i]` true iff some local in `locals` has `valueUsedAfter(query_stmts[i], local)`.
    /// Resolves all queries per local over block intervals without polluting `UseAnswers`.
    pub fn anyValueUsedAfterBatch(
        self: *UseOrder,
        allocator: Allocator,
        locals: []const LIR.LocalId,
        query_stmts: []const u32,
        out_used: []bool,
    ) Allocator.Error!void {
        const QueryEntry = struct {
            block_key: u64,
            out_idx: u32,
        };
        const Helper = struct {
            fn findActive(next_active: []u32, idx: usize) usize {
                var root = idx;
                while (next_active[root] != root) root = next_active[root];
                var cur = idx;
                while (cur != root) {
                    const next = next_active[cur];
                    next_active[cur] = @intCast(root);
                    cur = next;
                }
                return root;
            }

            fn lowerBound(items: []const QueryEntry, key: u64) usize {
                var lo: usize = 0;
                var hi: usize = items.len;
                while (lo < hi) {
                    const mid = lo + (hi - lo) / 2;
                    if (items[mid].block_key < key) lo = mid + 1 else hi = mid;
                }
                return lo;
            }

            fn prevInBlock(keys: []const u64, max_key: u64) ?u64 {
                var lo: usize = 0;
                var hi: usize = keys.len;
                while (lo < hi) {
                    const mid = lo + (hi - lo) / 2;
                    if (keys[mid] <= max_key) lo = mid + 1 else hi = mid;
                }
                if (lo == 0 or (keys[lo - 1] >> 32) != (max_key >> 32)) return null;
                return keys[lo - 1];
            }

            fn markRange(
                items: []const QueryEntry,
                next_active: []u32,
                used: []bool,
                remaining: *usize,
                lo_key: u64,
                hi_key: u64,
                inclusive: bool,
            ) void {
                var i = findActive(next_active, lowerBound(items, lo_key));
                while (i < items.len) {
                    const k = items[i].block_key;
                    if (if (inclusive) k > hi_key else k >= hi_key) break;
                    used[items[i].out_idx] = true;
                    remaining.* -= 1;
                    const next = findActive(next_active, i + 1);
                    next_active[i] = @intCast(next);
                    i = next;
                }
            }
        };

        std.debug.assert(query_stmts.len == out_used.len);
        @memset(out_used, false);
        if (locals.len == 0 or query_stmts.len == 0) return;

        var entries = std.ArrayList(QueryEntry).empty;
        defer entries.deinit(allocator);
        try entries.ensureTotalCapacity(allocator, query_stmts.len);
        for (query_stmts, 0..) |stmt, out_idx| {
            if (self.topology.unresolved.isSet(self.topology.tables.stmtIndex(stmt))) {
                out_used[out_idx] = true;
                continue;
            }
            entries.appendAssumeCapacity(.{
                .block_key = self.stmtBlockKey(stmt),
                .out_idx = @intCast(out_idx),
            });
        }
        var remaining = entries.items.len;
        if (remaining == 0) return;

        std.mem.sortUnstable(QueryEntry, entries.items, {}, struct {
            fn lessThan(_: void, a: QueryEntry, b: QueryEntry) bool {
                return a.block_key < b.block_key;
            }
        }.lessThan);

        const next_active = try allocator.alloc(u32, entries.items.len + 1);
        defer allocator.free(next_active);
        for (0..next_active.len) |idx| next_active[idx] = @intCast(idx);

        for (locals) |local| {
            if (remaining == 0) break;
            self.marked_held = true;
            try self.markFrom(local, self.topology.reads_of.row(local));
            self.marked_local = .some(local);
            self.marked_uses = true;

            var def_idx: usize = 0;
            var last_end_key: u64 = 0;
            for (self.mark_initial.items) |init_key| {
                if (remaining == 0) break;
                const r_pos: u32 = @truncate(init_key);
                if (r_pos == 0) continue;
                const b_prefix = init_key >> 32;
                while (def_idx < self.mark_defs.items.len and self.mark_defs.items[def_idx] < init_key) : (def_idx += 1) {}
                const prev_def_key = if (def_idx > 0 and (self.mark_defs.items[def_idx - 1] >> 32) == b_prefix)
                    self.mark_defs.items[def_idx - 1]
                else
                    b_prefix << 32;
                const lo_key = @max(prev_def_key, last_end_key);
                if (lo_key < init_key) {
                    Helper.markRange(entries.items, next_active, out_used, &remaining, lo_key, init_key, false);
                    last_end_key = init_key;
                }
            }

            if (remaining > 0 and self.mark_blocks.items.len > 0) {
                for (self.mark_blocks.items) |marked_first| {
                    if (remaining == 0) break;
                    for (self.topology.preds.rowAt(marked_first)) |pred| {
                        const pred_idx = self.topology.tables.stmtIndex(pred);
                        const pred_first: u32 = @backingInt(self.topology.block_first.get(pred_idx).?);
                        if (@backingInt(self.topology.block_last.get(self.topology.tables.stmtIndex(pred_first)).?) != pred) continue;
                        const b_prefix = @as(u64, self.markIndex(pred_first)) << 32;
                        const pred_pos = self.topology.block_pos[pred_idx];
                        const hi_key = b_prefix | pred_pos;
                        const lo_key = Helper.prevInBlock(self.mark_defs.items, hi_key) orelse b_prefix;
                        Helper.markRange(entries.items, next_active, out_used, &remaining, lo_key, hi_key, true);
                        if (remaining == 0) break;
                    }
                }
            }
        }
    }

    /// Marks the statements from which one of `among` can execute while
    /// `local` still holds the value it has there, for `after` queries about
    /// that local. A jump into a join that declares `local` hands the join's
    /// body the value `local` holds at the jump, so these marks cross that
    /// edge; only a statement that defines `local` ends the value.
    pub fn markHeldAmong(self: *UseOrder, local: LIR.LocalId, among: []const u32) Allocator.Error!void {
        self.marked_held = true;
        try self.markFrom(local, among);
        self.marked_local = .some(local);
        self.marked_uses = false;
    }

    /// Whether a marked statement can execute after `stmt` while the marked
    /// local still holds the value it has once `stmt` has run.
    pub fn after(self: *const UseOrder, stmt: u32, local: LIR.LocalId) bool {
        if (self.topology.unresolved.isSet(self.topology.tables.stmtIndex(stmt))) return true;
        const index = self.topology.tables.stmtIndex(stmt);
        const first: u32 = @backingInt(self.topology.block_first.get(index).?);
        if (@backingInt(self.topology.block_last.get(self.topology.tables.stmtIndex(first)).?) != stmt) {
            return self.markedWithin(first, self.topology.block_pos[index] + 1, local);
        }
        return self.exitMarked(stmt, local);
    }

    /// Whether the statement at `position` of the block starting at `first`
    /// is marked: an initial statement at or after it comes before any
    /// redefinition, or nothing in the rest of the block redefines the local
    /// and the block's exit reaches a marked block.
    fn markedWithin(self: *const UseOrder, first: u32, position: u32, local: LIR.LocalId) bool {
        const key = self.blockKey(first, position);
        const initial = nextInBlock(self.mark_initial.items, key);
        const def = nextInBlock(self.mark_defs.items, key);
        if (initial) |initial_key| {
            if (def == null or initial_key <= def.?) return true;
        }
        if (def != null) return false;
        return self.exitMarked(@backingInt(self.topology.block_last.get(self.topology.tables.stmtIndex(first)).?), local);
    }

    /// Whether an edge out of a block's last statement reaches a marked block.
    fn exitMarked(self: *const UseOrder, last: u32, local: LIR.LocalId) bool {
        const Probe = struct {
            order: *const UseOrder,
            stmt: u32,
            local: LIR.LocalId,
            hit: bool,
            fn note(self_probe: *@This(), succ: u32) void {
                if (self_probe.order.cutEdge(self_probe.stmt, succ, self_probe.local)) return;
                if (self_probe.order.blockMarked(succ)) self_probe.hit = true;
            }
        };
        var probe = Probe{ .order = self, .stmt = last, .local = local, .hit = false };
        _ = forEachSuccessor(self.topology.store, self.topology.tables, last, &probe, Probe.note);
        return probe.hit;
    }

    /// The first key of `keys` (sorted) at or after `key` in the same block.
    fn nextInBlock(keys: []const u64, key: u64) ?u64 {
        var lo: usize = 0;
        var hi: usize = keys.len;
        while (lo < hi) {
            const mid = lo + (hi - lo) / 2;
            if (keys[mid] < key) lo = mid + 1 else hi = mid;
        }
        if (lo == keys.len or keys[lo] >> 32 != key >> 32) return null;
        return keys[lo];
    }

    fn blockKey(self: *const UseOrder, first: u32, position: u32) u64 {
        return (@as(u64, self.markIndex(first)) << 32) | position;
    }

    fn stmtBlockKey(self: *const UseOrder, stmt: u32) u64 {
        const index = self.topology.tables.stmtIndex(stmt);
        return self.blockKey(@backingInt(self.topology.block_first.get(index).?), self.topology.block_pos[index]);
    }

    fn blockMarked(self: *const UseOrder, first: u32) bool {
        std.debug.assert(@backingInt(self.topology.block_first.get(self.topology.tables.stmtIndex(first)).?) == first);
        return self.marks.contains(self.markIndex(first));
    }

    /// Backward reachability from `initial` and the unresolved statements:
    /// a statement is marked when executing from it reaches one of them
    /// before `local` is redefined. Marks are kept per block, on the block's
    /// first statement; positions inside a block are resolved by `after`.
    fn markFrom(self: *UseOrder, local: LIR.LocalId, initial: []const u32) Allocator.Error!void {
        self.marked_local = .none;
        self.marks.reset();
        self.work.clearRetainingCapacity();
        self.mark_blocks.clearRetainingCapacity();
        self.mark_initial.clearRetainingCapacity();
        self.mark_defs.clearRetainingCapacity();
        const unresolved = if (self.component) |component| component.unresolved else self.topology.unresolved_list;
        try self.mark_initial.ensureUnusedCapacity(self.allocator, initial.len + unresolved.len);
        for (initial) |stmt| self.mark_initial.appendAssumeCapacity(self.stmtBlockKey(stmt));
        for (unresolved) |stmt| self.mark_initial.appendAssumeCapacity(self.stmtBlockKey(stmt));
        std.mem.sortUnstable(u64, self.mark_initial.items, {}, std.sort.asc(u64));
        const defs = self.topology.defs_of.row(local);
        try self.mark_defs.ensureUnusedCapacity(self.allocator, defs.len);
        for (defs) |stmt| self.mark_defs.appendAssumeCapacity(self.stmtBlockKey(stmt));
        std.mem.sortUnstable(u64, self.mark_defs.items, {}, std.sort.asc(u64));

        // A block is marked from its own initial statements when the first
        // of them comes before any redefinition in the block.
        for (initial) |stmt| try self.seedBlock(stmt);
        for (unresolved) |stmt| try self.seedBlock(stmt);
        while (self.work.pop()) |first| {
            if (builtin.is_test) self.backward_visits += 1;
            for (self.topology.preds.rowAt(first)) |pred| {
                if (self.cutEdge(pred, first, local)) continue;
                const pred_first: u32 = @backingInt(self.topology.block_first.get(self.topology.tables.stmtIndex(pred)).?);
                if (self.blockMarked(pred_first)) continue;
                // A redefinition anywhere in the predecessor block stops the
                // value from reaching its first statement through its exit.
                if (nextInBlock(self.mark_defs.items, self.blockKey(pred_first, 0)) != null) continue;
                try self.markBlock(pred_first);
            }
        }
    }

    fn seedBlock(self: *UseOrder, stmt: u32) Allocator.Error!void {
        const first: u32 = @backingInt(self.topology.block_first.get(self.topology.tables.stmtIndex(stmt)).?);
        if (self.blockMarked(first)) return;
        const key = self.blockKey(first, 0);
        const initial_key = nextInBlock(self.mark_initial.items, key).?;
        if (nextInBlock(self.mark_defs.items, key)) |def_key| {
            if (def_key < initial_key) return;
        }
        try self.markBlock(first);
    }

    fn markBlock(self: *UseOrder, first: u32) Allocator.Error!void {
        try self.work.ensureUnusedCapacity(self.allocator, 1);
        try self.mark_blocks.ensureUnusedCapacity(self.allocator, 1);
        self.marks.insert(self.markIndex(first));
        self.work.appendAssumeCapacity(first);
        self.mark_blocks.appendAssumeCapacity(first);
    }

    /// Whether the current marks stop at the edge from `from` to `to`: the
    /// edge from a jump into the body of a join that declares `local`, for
    /// marks that stay inside one binding of the local. Marks that follow
    /// the local's value keep the edge.
    fn cutEdge(self: *const UseOrder, from: u32, to: u32, local: LIR.LocalId) bool {
        if (self.marked_held) return false;
        return self.entersJoinDeclaring(from, to, local);
    }

    /// Whether `from` is a jump, `to` the body of the join it enters, and
    /// `local` a parameter of that join.
    fn entersJoinDeclaring(self: *const UseOrder, from: u32, to: u32, local: LIR.LocalId) bool {
        const node = self.topology.store.getCFStmtImmediate(@fromBackingInt(@intCast(from)));
        if (node.* != .jump) return false;
        const join_stmt = self.topology.jump_join.get(self.topology.tables.stmtIndex(from)) orelse return false;
        const join = self.topology.store.getCFStmtImmediate(join_stmt).join;
        if (@backingInt(join.body) != to) return false;
        const params = self.topology.store.getLocalSpan(join.params);
        for (0..GuardedList.borrowLen(params)) |index| {
            if (GuardedList.at(params, index) == local) return true;
        }
        return false;
    }

    /// Calls `note(ctx, successor)` for each control-flow successor of
    /// `stmt`; returns true when an edge cannot be resolved.
    fn forEachSuccessor(store: *const LirStore, tables: *const Scratch, stmt: u32, ctx: anytype, comptime note: fn (@TypeOf(ctx), u32) void) bool {
        const Visitor = struct {
            ctx: @TypeOf(ctx),

            fn call(self: @This(), successor: LIR.CFStmtId) void {
                note(self.ctx, @backingInt(successor));
            }
        };
        const node = store.getCFStmtImmediate(@fromBackingInt(@intCast(stmt)));
        switch (node.*) {
            .jump => {
                const join_stmt = tables.jump_join.get(tables.stmtIndex(stmt)) orelse return true;
                note(ctx, @backingInt(store.getCFStmtImmediate(join_stmt).join.body));
            },
            // A join's body runs only when jumped to; declaring the join
            // continues with its remainder.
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
            .join,
            .ret,
            .crash,
            => body_clone.forEachSuccessor(store, node, .{ .join_body = false }, Visitor{ .ctx = ctx }, Visitor.call),
        }
        return false;
    }
};

test "use order compact procedure domain matches dense queries and excludes unrelated rows" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    // A high store ID is not a large procedure domain.
    for (0..1024) |_| {
        const unused = try store.addLocal(.{ .layout_idx = .u64 });
        _ = try store.addCFStmt(.{ .ret = .{ .value = unused } }, .test_fixture);
    }
    const input = try store.addLocal(.{ .layout_idx = .u64 });
    const view = try store.addLocal(.{ .layout_idx = .u64 });
    const done = try store.addCFStmt(.{ .ret = .{ .value = view } }, .test_fixture);
    const alias = try store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(input), .next = done } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11661),
        .args = try store.addLocalSpan(&.{input}),
        .body = .some(alias),
        .ret_layout = .u64,
    }, .none);
    var compact = try UseOrder.initFromStore(allocator, &store, proc);
    defer compact.deinit();
    var dense = try UseOrder.init(allocator, &store, &.{&.{ alias, done }});
    defer dense.deinit();
    try testing.expectEqual(@as(usize, 2), compact.marks.len());
    try testing.expectEqual(@as(usize, 2), compact.topology.reads_of.index.len.len);
    try testing.expectEqual(@as(usize, 2), compact.topology.preds.index.len.len);
    for ([_]LIR.CFStmtId{ alias, done }) |stmt| {
        for ([_]LIR.LocalId{ input, view }) |local| {
            try testing.expectEqual(try dense.usesAfter(@backingInt(stmt), local), try compact.usesAfter(@backingInt(stmt), local));
        }
    }
    try testing.expect(try compact.usesAfter(@backingInt(alias), view));
    try testing.expect(!try compact.usesAfter(@backingInt(alias), input));

    // Compact domains own both their remapping and topology storage. Every
    // partial construction and query must release both after allocation failure.
    const Probe = struct {
        fn run(probe_allocator: Allocator, source: *const LirStore, id: LIR.LirProcSpecId, stmt: LIR.CFStmtId, local: LIR.LocalId) Allocator.Error!void {
            var order = try UseOrder.initFromStore(probe_allocator, source, id);
            defer order.deinit();
            _ = try order.usesAfter(@backingInt(stmt), local);
        }
    };
    try testing.checkAllAllocationFailures(allocator, Probe.run, .{ &store, proc, alias, view });
}

test "use order follows a join parameter's value into the join body and around a loop" {
    const testing = std.testing;
    const allocator = testing.allocator;
    var store = LirStore.init(allocator);
    defer store.deinit();
    // join loop(bound, written, kept) {
    //   body: view = bound; other = written; switch input {
    //     1: copy = kept; set written := copy; jump loop
    //     default: last = kept; ret other } }
    // remainder: bound = input; set written := input; kept = input; jump loop
    const input = try store.addLocal(.{ .layout_idx = .u64 });
    const bound = try store.addLocal(.{ .layout_idx = .u64 });
    const written = try store.addLocal(.{ .layout_idx = .u64 });
    const kept = try store.addLocal(.{ .layout_idx = .u64 });
    const view = try store.addLocal(.{ .layout_idx = .u64 });
    const other = try store.addLocal(.{ .layout_idx = .u64 });
    const copy = try store.addLocal(.{ .layout_idx = .u64 });
    const last = try store.addLocal(.{ .layout_idx = .u64 });
    var join_ids = body_clone.JoinParamIndex.init(allocator);
    defer join_ids.deinit();
    const loop = join_ids.freshJoinPoint();
    const done = try store.addCFStmt(.{ .ret = .{ .value = other } }, .test_fixture);
    const read_last = try store.addCFStmt(.{ .assign_ref = .{ .target = last, .op = .local(kept), .next = done } }, .test_fixture);
    const again = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const rewrite = try store.addCFStmt(.{ .set_local = .{ .target = written, .value = copy, .mode = .initialize_join_param, .next = again } }, .test_fixture);
    const read_kept = try store.addCFStmt(.{ .assign_ref = .{ .target = copy, .op = .local(kept), .next = rewrite } }, .test_fixture);
    const choose = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = input,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = read_kept }}),
        .default_branch = read_last,
        .default_is_cold = false,
        .continuation = null,
    } }, .test_fixture);
    const read_written = try store.addCFStmt(.{ .assign_ref = .{ .target = other, .op = .local(written), .next = choose } }, .test_fixture);
    const read_bound = try store.addCFStmt(.{ .assign_ref = .{ .target = view, .op = .local(bound), .next = read_written } }, .test_fixture);
    const jump = try store.addCFStmt(.{ .jump = .{ .target = loop } }, .test_fixture);
    const keep = try store.addCFStmt(.{ .assign_ref = .{ .target = kept, .op = .local(input), .next = jump } }, .test_fixture);
    const write = try store.addCFStmt(.{ .set_local = .{ .target = written, .value = input, .mode = .initialize_join_param, .next = keep } }, .test_fixture);
    const bind = try store.addCFStmt(.{ .assign_ref = .{ .target = bound, .op = .local(input), .next = write } }, .test_fixture);
    const join = try store.addCFStmt(.{ .join = .{
        .id = loop,
        .params = try store.addLocalSpan(&.{ bound, written, kept }),
        .body = read_bound,
        .remainder = bind,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(11699),
        .args = try store.addLocalSpan(&.{input}),
        .body = .some(join),
        .ret_layout = .u64,
    }, .none);
    var order = try UseOrder.initFromStore(allocator, &store, proc);
    defer order.deinit();

    // The value a statement gives a parameter is read in the join's body,
    // whether the statement assigns the parameter or writes it. Inside the
    // binding the statement belongs to, nothing reads the parameter: the
    // jump into the join starts another.
    try order.markHeldAmong(bound, &.{@backingInt(read_bound)});
    try testing.expect(order.after(@backingInt(bind), bound));
    try order.markHeldAmong(written, &.{@backingInt(read_written)});
    try testing.expect(order.after(@backingInt(write), written));
    // The two queries about a local's reads differ the same way, and
    // neither answers from the other's marks.
    try testing.expect(!try order.usesAfter(@backingInt(bind), bound));
    try testing.expect(try order.valueUsedAfter(@backingInt(bind), bound));
    try testing.expect(!try order.usesAfter(@backingInt(bind), bound));
    try testing.expect(!try order.usesAfter(@backingInt(write), written));
    try testing.expect(try order.valueUsedAfter(@backingInt(write), written));
    // The value the parameter held before the write ends at the write.
    try testing.expect(!try order.operandUsedAfter(@backingInt(write), written));
    try testing.expect(!try order.operandUsedAfter(@backingInt(rewrite), written));
    // A value query at a statement after the write and before the jump
    // still finds the body's read of what the write gave.
    try testing.expect(try order.valueUsedAfter(@backingInt(keep), written));
    try testing.expect(!try order.usesAfter(@backingInt(keep), written));
    // A read the body makes before the marked statement is not after it.
    try order.markHeldAmong(bound, &.{});
    try testing.expect(!order.after(@backingInt(bind), bound));
    // A later statement that defines the local ends the value it held, and
    // a query at the defining statement follows the value it gives.
    try order.markHeldAmong(view, &.{@backingInt(done)});
    try testing.expect(!order.after(@backingInt(bind), view));
    try testing.expect(order.after(@backingInt(read_bound), view));
    try testing.expect(!try order.valueUsedAfter(@backingInt(read_bound), other));
    try testing.expect(try order.valueUsedAfter(@backingInt(read_written), other));
    try testing.expect(try order.usesAfter(@backingInt(read_written), other));
    // A jump that leaves a parameter in place hands the body the value the
    // parameter already holds: the round that copies `kept` is followed by
    // a round that reads it again, which only the value query crosses the
    // jump to find. Neither finds a read after the read the loop leaves by.
    try testing.expect(try order.valueUsedAfter(@backingInt(read_kept), kept));
    try testing.expect(try order.operandUsedAfter(@backingInt(read_kept), kept));
    try testing.expect(!try order.usesAfter(@backingInt(read_kept), kept));
    try testing.expect(!try order.valueUsedAfter(@backingInt(read_last), kept));
    try testing.expect(!try order.usesAfter(@backingInt(read_last), kept));
    // The parameter the jump writes is not read again with its old value.
    try testing.expect(!try order.valueUsedAfter(@backingInt(read_written), written));
    try testing.expect(try order.usesAfter(@backingInt(bind), input));
    // Batched queries follow the value: across the jump that leaves `kept`
    // in place, and from a statement that defines one of the locals.
    var used: [4]bool = undefined;
    try order.anyValueUsedAfterBatch(
        allocator,
        &.{ kept, written },
        &.{ @backingInt(read_kept), @backingInt(read_last), @backingInt(write), @backingInt(rewrite) },
        &used,
    );
    try testing.expectEqualSlices(bool, &.{ true, false, true, true }, &used);
    var defined: [2]bool = undefined;
    try order.anyValueUsedAfterBatch(allocator, &.{other}, &.{ @backingInt(read_written), @backingInt(read_bound) }, &defined);
    try testing.expectEqualSlices(bool, &.{ true, false }, &defined);
}

test "use order block queries agree with a statement-level search on random bodies" {
    const testing = std.testing;
    const allocator = testing.allocator;
    const Gen = struct {
        store: *LirStore,
        random: std.Random,
        locals: [4]LIR.LocalId,
        scope: std.ArrayList(LIR.JoinPointId) = .empty,
        next_join: u32 = 0,

        fn local(self: *@This()) LIR.LocalId {
            return self.locals[self.random.uintLessThan(usize, self.locals.len)];
        }

        fn body(self: *@This(), depth: u32) Allocator.Error!LIR.CFStmtId {
            const choice = self.random.uintLessThan(u32, 10);
            if (depth == 0 or choice < 2) {
                if (self.scope.items.len != 0 and choice % 2 == 0) {
                    const target = self.scope.items[self.random.uintLessThan(usize, self.scope.items.len)];
                    return try self.store.addCFStmt(.{ .jump = .{ .target = target } }, .test_fixture);
                }
                return try self.store.addCFStmt(.{ .ret = .{ .value = self.local() } }, .test_fixture);
            }
            if (choice < 6) {
                var next = try self.body(depth - 1);
                for (0..self.random.uintLessThan(usize, 4) + 1) |_| {
                    next = try self.store.addCFStmt(.{ .assign_ref = .{
                        .target = self.local(),
                        .op = .local(self.local()),
                        .next = next,
                    } }, .test_fixture);
                }
                return next;
            }
            if (choice < 8) {
                const branch = try self.body(depth - 1);
                const default_branch = try self.body(depth - 1);
                return try self.store.addCFStmt(.{ .switch_stmt = .{
                    .cond = self.local(),
                    .branches = try self.store.addCFSwitchBranches(&.{.{ .value = 0, .body = branch }}),
                    .default_branch = default_branch,
                } }, .test_fixture);
            }
            const id: LIR.JoinPointId = @fromBackingInt(@intCast(self.next_join));
            self.next_join += 1;
            try self.scope.append(testing.allocator, id);
            defer _ = self.scope.pop();
            const join_body = try self.body(depth - 1);
            const remainder = try self.body(depth - 1);
            return try self.store.addCFStmt(.{ .join = .{
                .id = id,
                .params = try self.store.addLocalSpan(&.{self.local()}),
                .body = join_body,
                .remainder = remainder,
            } }, .test_fixture);
        }
    };
    var prng = std.Random.DefaultPrng.init(0x11698);
    var visited = std.AutoHashMap(u32, void).init(allocator);
    defer visited.deinit();
    var stack = std.ArrayList(u32).empty;
    defer stack.deinit(allocator);
    var members = std.ArrayList(LIR.CFStmtId).empty;
    defer members.deinit(allocator);
    for (0..300) |_| {
        var store = LirStore.init(allocator);
        defer store.deinit();
        var gen = Gen{ .store = &store, .random = prng.random(), .locals = undefined };
        defer gen.scope.deinit(allocator);
        for (&gen.locals) |*local| local.* = try store.addLocal(.{ .layout_idx = .u64 });
        const body = try gen.body(6);
        const proc = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(11698),
            .args = try store.addLocalSpan(gen.locals[0..1]),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);
        var order = try UseOrder.initFromStore(allocator, &store, proc);
        defer order.deinit();
        members.clearRetainingCapacity();
        for (0..store.cfStmtCount()) |index| try members.append(allocator, @fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        for (gen.locals) |local| {
            for (members.items) |stmt| {
                const expected = try referenceAfter(&order, &visited, &stack, @backingInt(stmt), local, null, false);
                try testing.expectEqual(expected, try order.usesAfter(@backingInt(stmt), local));
                const expected_value = try referenceAfter(&order, &visited, &stack, @backingInt(stmt), local, null, true);
                try testing.expectEqual(expected_value, try order.valueUsedAfter(@backingInt(stmt), local));
            }
            // An explicit statement set marks the same way as a local's reads.
            const among = [_]u32{ @backingInt(members.items[0]), @backingInt(members.items[members.items.len / 2]) };
            try order.markHeldAmong(local, &among);
            for (members.items) |stmt| {
                const expected = try referenceAfter(&order, &visited, &stack, @backingInt(stmt), local, &among, true);
                try testing.expectEqual(expected, order.after(@backingInt(stmt), local));
            }
        }
        // Batch group queries agree with per-local `valueUsedAfter` across arbitrary local subsets.
        const query_stmts = try allocator.alloc(u32, members.items.len);
        defer allocator.free(query_stmts);
        for (members.items, 0..) |stmt, idx| query_stmts[idx] = @backingInt(stmt);
        const batch_used = try allocator.alloc(bool, members.items.len);
        defer allocator.free(batch_used);
        const subsets = [_][]const LIR.LocalId{
            gen.locals[0..2],
            gen.locals[1..4],
            gen.locals[0..4],
        };
        for (subsets) |subset| {
            var use_answers = UseAnswers.init(allocator);
            defer use_answers.deinit();
            order.use_answers = &use_answers;
            defer order.use_answers = null;
            try order.anyValueUsedAfterBatch(allocator, subset, query_stmts, batch_used);
            try testing.expectEqual(@as(usize, 0), use_answers.answers.count());
            try testing.expectEqual(@as(usize, 0), use_answers.value_answers.count());
            for (query_stmts, batch_used) |stmt, actual| {
                var expected = false;
                for (subset) |local| {
                    if (try order.valueUsedAfter(stmt, local)) {
                        expected = true;
                        break;
                    }
                }
                try testing.expectEqual(expected, actual);
            }
        }
    }
}

/// Statement-level forward search: whether a target statement (a read of
/// `local`, or a member of `among` when given) or an unresolved statement can
/// execute after `stmt` before `local` is redefined. With `held` the search
/// follows the local's value into a join that declares it; without, it stops
/// at that edge.
fn referenceAfter(
    order: *const UseOrder,
    visited: *std.AutoHashMap(u32, void),
    stack: *std.ArrayList(u32),
    stmt: u32,
    local: LIR.LocalId,
    among: ?[]const u32,
    held: bool,
) Allocator.Error!bool {
    const topology = &order.topology;
    if (topology.unresolved.isSet(topology.tables.stmtIndex(stmt))) return true;
    visited.clearRetainingCapacity();
    stack.clearRetainingCapacity();
    const Push = struct {
        order: *const UseOrder,
        stack: *std.ArrayList(u32),
        from: u32,
        local: LIR.LocalId,
        held: bool,
        failed: bool = false,
        fn note(self_push: *@This(), succ: u32) void {
            if (!self_push.held and self_push.order.entersJoinDeclaring(self_push.from, succ, self_push.local)) return;
            self_push.stack.append(std.testing.allocator, succ) catch {
                self_push.failed = true;
            };
        }
    };
    var push = Push{ .order = order, .stack = stack, .from = stmt, .local = local, .held = held };
    _ = UseOrder.forEachSuccessor(topology.store, topology.tables, stmt, &push, Push.note);
    while (stack.pop()) |current| {
        if (push.failed) return error.OutOfMemory;
        if (visited.contains(current)) continue;
        try visited.put(current, {});
        const target = if (among) |members| std.mem.findScalar(u32, members, current) != null else order.reads(current, local);
        if (target or topology.unresolved.isSet(topology.tables.stmtIndex(current))) return true;
        if (order.defines(current, local)) continue;
        push.from = current;
        _ = UseOrder.forEachSuccessor(topology.store, topology.tables, current, &push, Push.note);
    }
    if (push.failed) return error.OutOfMemory;
    return false;
}

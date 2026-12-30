//! Finds the one switch that decides a tag union some earlier statement made.

const std = @import("std");
const core = @import("lir_core");
const collections = @import("collections");
const body_clone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;

/// The statement after `stmt` when `stmt` is bookkeeping ARC places between
/// the program's own statements: an RC statement, the count of a field in its
/// slot (`DynOp.count_field`), or a component read whose unit one of them
/// counts (`LIR.TakeKind`) or through which only some of a component's units
/// are reached (`LIR.RefExtra.residual_shell_absent_fields`). None of them
/// writes a scalar or a call's result.
pub fn rcBookkeepingNext(store: *const LirStore, stmt: LIR.CFStmt) ?LIR.CFStmtId {
    return switch (stmt) {
        inline .incref, .decref, .decref_if_initialized, .free => |rc| rc.next,
        .assign_ref => |assign| switch (assign.op.kind) {
            .field, .tag_payload, .tag_payload_struct => read: {
                const extra = store.stmtRowOrDefault(assign.extra);
                const is_bookkeeping = extra.take_kind != .none or extra.residual_shell_absent_fields.len != 0;
                break :read if (is_bookkeeping) assign.next else null;
            },
            .local, .discriminant, .list_reinterpret, .nominal => null,
        },
        .dyn => |dyn_stmt| if (store.stmtRow(dyn_stmt.data) == .count_field) dyn_stmt.next else null,
        .init_uninitialized,
        .assign_literal,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .set_local,
        .store_struct,
        .store_tag,
        .debug,
        .expect,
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

/// Finds the switch that decides a union: every path from a statement either
/// never goes on with the program or comes to one read of the union's
/// discriminant, which feeds that switch. Until the switch nothing uses the union,
/// except to give it another name. A name is written before it is read on every
/// path, so the walk meets the alias before any use of the name.
pub const ResultWalk = struct {
    allocator: Allocator,
    store: *const LirStore,
    /// The union, under each name it goes by, in the order they were given.
    names: std.ArrayList(LIR.LocalId) = .empty,
    /// The statements that gave the names after the first, in order.
    aliases: std.ArrayList(LIR.CFStmtId) = .empty,
    /// The bodies of the joins declared since the start. Every jump to one of
    /// them comes from a path that passed the start.
    joins: collections.DenseMapUnmanaged(LIR.JoinPointId, LIR.CFStmtId) = .empty,
    /// The statements walked since the first branch.
    seen: collections.DenseMapUnmanaged(LIR.CFStmtId, void) = .empty,
    work: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Where the statements control can pass before the read are appended.
    between: ?*std.ArrayList(LIR.CFStmtId),
    out_of_memory: bool = false,

    /// The read of the discriminant, and the switch on it.
    pub const Found = struct { read: LIR.CFStmtId, switch_stmt: LIR.CFStmtId };

    pub fn init(allocator: Allocator, store: *const LirStore, between: ?*std.ArrayList(LIR.CFStmtId)) ResultWalk {
        return .{ .allocator = allocator, .store = store, .between = between };
    }

    pub fn deinit(self: *ResultWalk) void {
        self.names.deinit(self.allocator);
        self.aliases.deinit(self.allocator);
        self.joins.deinit(self.allocator);
        self.seen.deinit(self.allocator);
        self.work.deinit(self.allocator);
    }

    /// The switch that decides `target` from `next` on.
    pub fn find(self: *ResultWalk, target: LIR.LocalId, next: LIR.CFStmtId) Allocator.Error!?Found {
        try self.names.append(self.allocator, target);
        try self.work.append(self.allocator, next);
        var branched = false;
        var read: ?LIR.CFStmtId = null;
        while (self.work.pop()) |cursor| {
            if (branched and (try self.seen.getOrPut(self.allocator, cursor)).found_existing) continue;
            const stmt = self.store.getCFStmtImmediate(cursor);
            if (self.readsDiscriminant(stmt)) {
                if (read != null) return null;
                read = cursor;
                continue;
            }
            if (self.between) |between| try between.append(self.allocator, cursor);
            switch (stmt.*) {
                .ret, .expect_err => return null,
                .crash, .runtime_error, .comptime_exhaustiveness_failed => continue,
                .jump => |jump| {
                    try self.work.append(self.allocator, self.joins.get(jump.target) orelse return null);
                    continue;
                },
                .join => |join| try self.joins.put(self.allocator, join.id, join.body),
                .incref, .decref, .decref_if_initialized, .free => {},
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
                .debug,
                .expect,
                .dyn,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                => for (self.names.items) |name| {
                    if (!body_clone.stmtMentionsLocal(self.store, stmt.*, name)) continue;
                    if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .local) return null;
                    if (!self.isName(stmt.assign_ref.op.source)) return null;
                    try self.aliases.append(self.allocator, cursor);
                    if (!self.isName(stmt.assign_ref.target)) try self.names.append(self.allocator, stmt.assign_ref.target);
                    break;
                },
            }
            const waiting = self.work.items.len;
            body_clone.forEachSuccessor(self.store, stmt, .{ .switch_edges = .arms_only, .join_body = false }, self, addWork);
            if (self.out_of_memory) return error.OutOfMemory;
            branched = branched or self.work.items.len > waiting + 1;
        }
        const found = read orelse return null;
        return .{ .read = found, .switch_stmt = try self.switchAfter(found) orelse return null };
    }

    fn addWork(self: *ResultWalk, stmt: LIR.CFStmtId) void {
        self.work.append(self.allocator, stmt) catch {
            self.out_of_memory = true;
        };
    }

    fn isName(self: *const ResultWalk, local: LIR.LocalId) bool {
        return std.mem.findScalar(LIR.LocalId, self.names.items, local) != null;
    }

    /// Whether `stmt` reads the discriminant of the union.
    fn readsDiscriminant(self: *const ResultWalk, stmt: *const LIR.CFStmt) bool {
        if (stmt.* == .assign_ref) return stmt.assign_ref.op.kind == .discriminant and self.isName(stmt.assign_ref.op.source);
        // A union known by its descriptor reads its discriminant through it; one
        // with a closed row switches on the same constant positions its
        // producer's `dyn.tag` constructs.
        if (stmt.* != .dyn) return false;
        const op = self.store.stmtRow(stmt.dyn.data);
        return op == .tag_discriminant and self.isName(op.tag_discriminant.base);
    }

    /// The switch the discriminant `read` reads decides, when only statements
    /// in a straight line come before it and none of them names the union or
    /// its discriminant.
    fn switchAfter(self: *const ResultWalk, read: LIR.CFStmtId) Allocator.Error!?LIR.CFStmtId {
        const stmt = self.store.getCFStmtImmediate(read);
        const discriminant = if (stmt.* == .dyn) stmt.dyn.target.? else stmt.assign_ref.target;
        var cursor = if (stmt.* == .dyn) stmt.dyn.next else stmt.assign_ref.next;
        while (true) {
            const after = self.store.getCFStmtImmediate(cursor);
            if (after.* == .switch_stmt) return if (after.switch_stmt.cond == discriminant) cursor else null;
            if (rcBookkeepingNext(self.store, after.*)) |next| {
                cursor = next;
                continue;
            }
            if (body_clone.stmtMentionsLocal(self.store, after.*, discriminant)) return null;
            for (self.names.items) |name| if (body_clone.stmtMentionsLocal(self.store, after.*, name)) return null;
            if (self.between) |between| try between.append(self.allocator, cursor);
            cursor = body_clone.linearNextOrNull(after.*) orelse return null;
        }
    }
};

const TestProgram = @import("test_program.zig");

/// What stands between a call and the match on its result in `callThenMatch`.
const Between = enum {
    nothing,
    /// The result gets another name, and the match is on that.
    alias,
    /// Two arms that both go on to a join holding the match.
    branch,
    /// As `branch`, with one arm that crashes.
    crash,
    /// As `branch`, with one arm that returns.
    ret,
    /// Something else is done with the result first.
    use,
    /// Each arm has a match of its own.
    two_matches,
    /// A jump out of a join declared in front of the call.
    outer_join,
};

/// `call(); between; match result { ... }`. Returns whether the walk from the
/// call finds the switch, and that it is the one the match makes.
fn callThenMatch(between: Between) Allocator.Error!bool {
    var program = try TestProgram.init();
    defer program.deinit();
    const change = try program.fallible(program.list);
    const list = try program.local(program.list);
    const cond = try program.local(.u64);
    const outcome = try program.local(change.result);
    const name = try program.local(change.result);
    const changed = try program.local(program.list);

    const failed = try program.ret(list);
    const matched = if (between == .alias) name else outcome;
    const match = try program.match(matched, try program.payload(changed, matched, try program.ret(changed)), failed);
    const next = switch (between) {
        .nothing, .outer_join => match,
        .alias => try program.alias(name, outcome, match),
        .use => try program.payload(changed, outcome, match),
        .branch => try program.join(0, &.{}, match, try program.branch(cond, try program.jump(0), try program.jump(0))),
        .crash => try program.join(0, &.{}, match, try program.branch(cond, try program.jump(0), try program.add(.{ .crash = .{ .msg = .{ .literal = try program.store.insertString("no") } } }))),
        .ret => try program.join(0, &.{}, match, try program.branch(cond, try program.jump(0), try program.ret(list))),
        .two_matches => try program.branch(cond, match, try program.match(outcome, failed, failed)),
    };
    const start = if (between == .outer_join) try program.jump(0) else next;
    const call = try program.call(outcome, change.proc, &.{ list, cond }, start);
    _ = try program.proc(&.{ list, cond }, if (between == .outer_join) try program.join(0, &.{}, match, call) else call, program.list);

    var walk = ResultWalk.init(std.testing.allocator, &program.store, null);
    defer walk.deinit();
    const found = try walk.find(outcome, start) orelse return false;
    const read = program.store.getCFStmt(match).assign_ref;
    return found.read == match and found.switch_stmt == read.next;
}

test "one match decides a call's result past other names, branches and crashes" {
    for ([_]Between{ .nothing, .alias, .branch, .crash }) |between| try std.testing.expect(try callThenMatch(between));
}

test "no one match decides a result something else uses, or some path leaves behind" {
    for ([_]Between{ .ret, .use, .two_matches, .outer_join }) |between| try std.testing.expect(!try callThenMatch(between));
}

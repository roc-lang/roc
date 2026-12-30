//! Substitutes the body of a small procedure that only arranges its arguments
//! in its result at each direct call of it (design.md "Record Helpers").
//!
//! A call hides where the parts of its result came from. After
//! `x = mk(s.a, s.b)` a caller cannot tell that `x.a` is the list `s.a`, so
//! passing `x` on and keeping `s` for a failure path would need a second
//! reference to the list, and an update of it would copy it. Substituting
//! `mk`'s body leaves a record built from `s.a` and `s.b`, which every later
//! step reads as such.
//!
//! A builder goes one way from its entry to a return: every other arm of a
//! branch in it only crashes. It is made of reads of its parameters, literals,
//! at most one operation, calls of other builders on what it was given, and
//! records and tags each used exactly once, inside the next one built or as the
//! result. What a call returns is such a record, so each call makes a part of
//! the result of its own. A builder's work is therefore bounded by its result,
//! whatever builders it calls in turn, and substituting it never makes a chain
//! of helpers grow faster than their results do. Passing one builder's result
//! to another would: a chain of helpers each calling the one before twice in a
//! row, as `f(f(x))` does, doubles with every helper while its result stays the
//! same.
//!
//! A reader is a builder that builds nothing: its result is a part of what it
//! was given, such as the payload of a tag, a literal, or what one other reader
//! returned. It calls at most that one reader, so a chain of readers grows by
//! one body with every helper, and a call of one is a read like any other: any
//! number of statements may use what it returns.

const std = @import("std");
const base = @import("base");
const layout_mod = @import("layout");
const core = @import("lir_core");
const collections = @import("collections");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const GuardedList = collections.GuardedList;
const LIR = core.LIR;
const LirStore = core.LirStore;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;

/// Substitute every builder at every direct call that may depend on its body.
/// Runs while each procedure's body chunks are recorded.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) Allocator.Error!void {
    const proc_count = store.procSpecCount();
    const kinds = try allocator.alloc(Kind, proc_count);
    defer allocator.free(kinds);
    @memset(kinds, .unknown);
    var pass: Pass = .{
        .allocator = allocator,
        .store = store,
        .layouts = layouts,
        .kinds = kinds,
        .values = .init(allocator),
        .clones = .init(allocator),
    };
    defer pass.deinit();

    var any = false;
    for (0..proc_count) |index| {
        if (try pass.classify(@fromBackingInt(@intCast(index)))) any = true;
    }
    if (!any) return;
    for (0..proc_count) |index| try pass.rewriteProc(@fromBackingInt(@intCast(index)));
}

const Kind = enum {
    unknown,
    open,
    reader,
    builder,
    other,

    fn substituted(self: Kind) bool {
        return switch (self) {
            .reader, .builder => true,
            .unknown, .open, .other => false,
        };
    }
};

/// What one local of a procedure being classified holds.
const Value = enum {
    /// A parameter, a part of one, a literal, or an operation's or a reader's
    /// result: any number of statements may use it.
    given,
    /// A record or tag the procedure built and has not used yet.
    built,
    /// A built value that is now part of another.
    placed,
};

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    /// By procedure.
    kinds: []Kind,
    /// The procedures being classified, each waiting on the one above it.
    open: std.ArrayList(LirProcSpecId) = .empty,
    /// The locals of the procedure being classified.
    values: collections.DenseMap(LocalId, Value),
    /// How many of them hold a `built` value.
    unplaced: u32 = 0,
    /// The calls of the procedure being classified, in order.
    calls: std.ArrayList(CFStmtId) = .empty,
    clones: BodyClone.CloneScratch,
    /// The locals added to the procedure being rewritten, in creation order.
    added: std.ArrayList(LocalId) = .empty,

    fn deinit(self: *Pass) void {
        self.open.deinit(self.allocator);
        self.values.deinit();
        self.calls.deinit(self.allocator);
        self.clones.deinit();
        self.added.deinit(self.allocator);
    }

    /// Whether `root` is a builder. A builder calls only builders, whose
    /// bodies then take the place of its calls, so it ends up calling nothing on
    /// the way to its return.
    fn classify(self: *Pass, root: LirProcSpecId) Allocator.Error!bool {
        if (self.kinds[@backingInt(root)] == .unknown) try self.enter(root);
        while (self.open.getLastOrNull()) |proc_id| {
            const kind: Kind = switch (try self.examine(proc_id)) {
                .waits_for => |callee| {
                    try self.enter(callee);
                    continue;
                },
                .reader => .reader,
                .builder => .builder,
                .other => .other,
            };
            if (kind.substituted() and self.calls.items.len != 0) {
                self.added.clearRetainingCapacity();
                for (self.calls.items) |call| try self.substitute(proc_id, call);
                try self.finishProc(proc_id);
            }
            self.kinds[@backingInt(proc_id)] = kind;
            _ = self.open.pop();
        }
        return self.kinds[@backingInt(root)].substituted();
    }

    fn enter(self: *Pass, proc_id: LirProcSpecId) Allocator.Error!void {
        self.kinds[@backingInt(proc_id)] = .open;
        try self.open.append(self.allocator, proc_id);
    }

    const Finding = union(enum) { reader, builder, other, waits_for: LirProcSpecId };

    fn examine(self: *Pass, proc_id: LirProcSpecId) Allocator.Error!Finding {
        const store = self.store;
        const proc = store.getProcSpecImmediate(proc_id);
        const body = proc.body.get() orelse return .other;
        if (proc.abi != .roc or proc.hosted.get() != null or proc.is_static_initializer or proc.dyn_result != .none) return .other;
        if (!self.layouts.layoutContainsRefcounted(self.layouts.getLayout(proc.ret_layout))) return .other;

        self.values.clearRetainingCapacity();
        self.unplaced = 0;
        self.calls.clearRetainingCapacity();
        const params = store.getLocalSpan(proc.args);
        for (0..params.len) |index| {
            if (!try self.define(GuardedList.at(params, index), .given)) return .other;
        }
        var operations: u32 = 0;
        var builds = false;
        var next = body;
        while (true) {
            const stmt_id = next;
            switch (store.getCFStmt(stmt_id)) {
                .assign_ref => |ref| {
                    const value = self.values.get(ref.op.source) orelse return .other;
                    const kind: Value = switch (value) {
                        .given => .given,
                        .built => switch (ref.op.kind) {
                            .local, .nominal, .list_reinterpret => built: {
                                _ = try self.place(ref.op.source);
                                break :built .built;
                            },
                            .discriminant, .field, .tag_payload, .tag_payload_struct => return .other,
                        },
                        .placed => return .other,
                    };
                    if (!try self.define(ref.target, kind)) return .other;
                    next = ref.next;
                },
                .assign_literal => |literal| {
                    if (!try self.define(literal.target, .given)) return .other;
                    next = literal.next;
                },
                .assign_low_level => |operation| {
                    operations += 1;
                    if (operations > 1 or !self.areGiven(operation.args)) return .other;
                    if (!try self.define(operation.target, .given)) return .other;
                    next = operation.next;
                },
                .assign_list => |list| {
                    if (list.elems.len != 0 or !try self.define(list.target, .given)) return .other;
                    next = list.next;
                },
                .assign_struct => |record| {
                    if (!try self.placeAll(record.fields)) return .other;
                    if (!try self.define(record.target, .built)) return .other;
                    builds = true;
                    next = record.next;
                },
                .assign_tag => |tag| {
                    if (tag.payload) |payload| if (!try self.place(payload)) return .other;
                    if (!try self.define(tag.target, .built)) return .other;
                    builds = true;
                    next = tag.next;
                },
                .assign_call => |call| {
                    if (!self.mayDependOn(proc_id, call.proc)) return .other;
                    const result: Value = switch (self.kinds[@backingInt(call.proc)]) {
                        .unknown => return .{ .waits_for = call.proc },
                        .open, .other => return .other,
                        .reader => .given,
                        .builder => .built,
                    };
                    if (result == .built) builds = true;
                    if (!self.fits(call.proc, call.target, call.args)) return .other;
                    if (!self.areGiven(call.args)) return .other;
                    if (!try self.define(call.target, result)) return .other;
                    try self.calls.append(self.allocator, stmt_id);
                    next = call.next;
                },
                .ret => |ret| {
                    if (!try self.place(ret.value) or self.unplaced != 0) return .other;
                    return if (builds or operations != 0 or self.calls.items.len > 1) .builder else .reader;
                },
                .switch_stmt => |branch| {
                    if (self.values.get(branch.cond) != .given) return .other;
                    next = self.onlyArm(branch) orelse return .other;
                },
                .init_uninitialized,
                .assign_call_erased,
                .assign_packed_erased_fn,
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
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .crash,
                => return .other,
            }
        }
    }

    /// The one arm of `branch` that goes on, where every other only crashes.
    fn onlyArm(self: *const Pass, branch: @FieldType(LIR.CFStmt, "switch_stmt")) ?CFStmtId {
        var going_on: ?CFStmtId = if (self.onlyCrashes(branch.default_branch)) null else branch.default_branch;
        const branches = self.store.getCFSwitchBranches(branch.branches);
        for (0..branches.len) |index| {
            const arm = GuardedList.at(branches, index).body;
            if (arm == going_on or self.onlyCrashes(arm)) continue;
            if (going_on != null) return null;
            going_on = arm;
        }
        return going_on;
    }

    /// Whether the code from `start` only makes a message and crashes with it.
    fn onlyCrashes(self: *const Pass, start: CFStmtId) bool {
        var next = start;
        while (true) switch (self.store.getCFStmt(next)) {
            inline .assign_ref, .assign_literal, .assign_call, .assign_low_level, .assign_list, .assign_struct, .assign_tag => |assign| {
                if (!self.isPlain(assign.target)) return false;
                next = assign.next;
            },
            .crash, .runtime_error, .comptime_exhaustiveness_failed => return true,
            .init_uninitialized,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .store_struct,
            .store_tag,
            .set_local,
            .dyn,
            .debug,
            .expect,
            .expect_err,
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
            => return false,
        };
    }

    /// Note what `local` holds; false when a builder cannot hold it, because
    /// its storage or layout is decided by another local.
    fn define(self: *Pass, local: LocalId, value: Value) Allocator.Error!bool {
        if (!self.isPlain(local)) return false;
        try self.values.put(local, value);
        if (value == .built) self.unplaced += 1;
        return true;
    }

    fn isPlain(self: *const Pass, local: LocalId) bool {
        const info = self.store.getLocal(local);
        return info.dyn == null and info.product == .none;
    }

    /// Use `local` as a part of a built value, or as the result.
    fn place(self: *Pass, local: LocalId) Allocator.Error!bool {
        switch (self.values.get(local) orelse return false) {
            .given => return true,
            .built => {
                try self.values.put(local, .placed);
                self.unplaced -= 1;
                return true;
            },
            .placed => return false,
        }
    }

    fn placeAll(self: *Pass, span: LIR.LocalSpan) Allocator.Error!bool {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| {
            if (!try self.place(GuardedList.at(locals, index))) return false;
        }
        return true;
    }

    fn areGiven(self: *const Pass, span: LIR.LocalSpan) bool {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| {
            if (self.values.get(GuardedList.at(locals, index)) != .given) return false;
        }
        return true;
    }

    /// Whether the code of `caller` may hold a copy of `callee`'s body: both
    /// are compiled together, and an edit of the body recompiles the caller
    /// (design.md "Procedure Signatures And Edits").
    fn mayDependOn(self: *const Pass, caller: LirProcSpecId, callee: LirProcSpecId) bool {
        const from = self.store.getProcSpecImmediate(caller);
        const to = self.store.getProcSpecImmediate(callee);
        return from.emission_unit.shares(to.emission_unit) and (to.code_key == null or from.code_key != null);
    }

    /// Whether the arguments and target of a call have exactly the layouts of
    /// the parameters and result they stand for.
    fn fits(self: *const Pass, callee: LirProcSpecId, target: LocalId, args: LIR.LocalSpan) bool {
        const store = self.store;
        const proc = store.getProcSpecImmediate(callee);
        if (!self.isPlain(target) or store.getLocal(target).layout_idx != proc.ret_layout) return false;
        const params = store.getLocalSpan(proc.args);
        const locals = store.getLocalSpan(args);
        std.debug.assert(params.len == locals.len);
        for (0..params.len) |index| {
            const arg = GuardedList.at(locals, index);
            if (!self.isPlain(arg)) return false;
            if (store.getLocal(arg).layout_idx != store.getLocal(GuardedList.at(params, index)).layout_idx) return false;
        }
        return true;
    }

    fn rewriteProc(self: *Pass, proc_id: LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        const proc = store.getProcSpecImmediate(proc_id);
        if (proc.body.get() == null or proc.is_static_initializer) return;
        self.added.clearRetainingCapacity();
        var substituted = false;
        // Substituting appends statements after every recorded chunk. The only
        // calls among them make the message of a crash.
        for (store.procBodyChunks(proc_id)) |chunk| {
            for (chunk.cf_stmts.start..chunk.cf_stmts.start + chunk.cf_stmts.len) |row| {
                const stmt_id: CFStmtId = @fromBackingInt(@intCast(row));
                const stmt = store.getCFStmtImmediate(stmt_id);
                if (stmt.* != .assign_call) continue;
                const call = stmt.assign_call;
                if (!self.kinds[@backingInt(call.proc)].substituted()) continue;
                if (!self.mayDependOn(proc_id, call.proc) or !self.fits(call.proc, call.target, call.args)) continue;
                try self.substitute(proc_id, stmt_id);
                substituted = true;
            }
        }
        if (substituted) try self.finishProc(proc_id);
    }

    /// Put the body of the builder that `call_id` calls in the call's place.
    fn substitute(self: *Pass, caller: LirProcSpecId, call_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const call = store.getCFStmt(call_id).assign_call;
        const callee = store.getProcSpec(call.proc);
        const origin = store.stmtOrigin(call_id);
        const scope = try store.addInlineScope(.{
            .source_identity = callee.identity,
            .copies_site_code = callee.code_key != null,
            .source_name = store.procDebugNameString(call.proc),
            .source_loc = store.procLoc(call.proc),
            .call_site = origin.loc,
            .parent = origin.inline_scope,
        });
        // A builder declares no join, so no join identity is drawn.
        var cloner = try BodyClone.BodyCloner(CallTail).initWithInlineScopeOuterInScratch(
            store,
            .{ .target = call.target, .next = call.next },
            scope,
            0,
            &self.clones,
        );
        defer cloner.deinit();
        const params = store.getLocalSpan(callee.args);
        const args = store.getLocalSpan(call.args);
        for (0..params.len) |index| {
            try cloner.local_map.put(GuardedList.at(params, index), GuardedList.at(args, index));
        }
        const first = try cloner.cloneStmt(callee.body.get().?);
        try store.replaceCFStmt(call_id, store.getCFStmt(first), store.stmtOrigin(first));
        try self.added.appendSlice(self.allocator, cloner.new_locals.items);
        const spec = store.getProcSpecPtr(caller);
        spec.shapes = spec.shapes.merged(callee.shapes);
    }

    /// Record what the substitutions added to the frame of `proc_id`.
    fn finishProc(self: *Pass, proc_id: LirProcSpecId) Allocator.Error!void {
        const store = self.store;
        try BodyClone.addFrameLocals(self.allocator, store, proc_id, self.added.items);
        const spec = store.getProcSpecPtr(proc_id);
        if (store.procNeedsStackProbe(self.layouts, spec.*)) spec.stack_probe = .required;
    }
};

/// Ends a substituted body by naming its result as the call's and going on
/// after the call.
const CallTail = struct {
    target: LocalId,
    next: CFStmtId,

    pub fn cloneRet(self: *CallTail, cloner: anytype, value: LocalId, origin: LIR.StmtOrigin) Allocator.Error!CFStmtId {
        return cloner.store.addCFStmt(.{ .assign_ref = .{
            .target = self.target,
            .op = LIR.RefOp.local(try cloner.mapLocal(value)),
            .next = self.next,
        } }, origin);
    }
};

const TestProgram = @import("test_program.zig");

test "a helper that only builds a record takes the place of its calls" {
    var program = try TestProgram.init();
    defer program.deinit();
    const pair = try program.record(&.{ program.list, program.list });

    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const made = try program.local(pair);
    const make = try program.proc(&.{ a, b }, try program.build(made, &.{ a, b }, try program.ret(made)), pair);

    // A helper that calls the first with what it was given is one too.
    const c = try program.local(program.list);
    const swapped = try program.local(pair);
    const make_twice = try program.proc(&.{c}, try program.call(swapped, make, &.{ c, c }, try program.ret(swapped)), pair);

    const d = try program.local(program.list);
    const first = try program.local(pair);
    const second = try program.local(pair);
    const both = try program.record(&.{ pair, pair });
    const result = try program.local(both);
    const caller = try program.proc(&.{d}, try program.call(first, make, &.{ d, d }, try program.call(second, make_twice, &.{d}, try program.build(result, &.{ first, second }, try program.ret(result)))), both);
    try run(std.testing.allocator, &program.store, &program.layouts);

    try std.testing.expectEqual(0, try program.count(make_twice, .assign_call));
    try std.testing.expectEqual(0, try program.count(caller, .assign_call));
    try std.testing.expectEqual(3, try program.count(caller, .assign_struct));
}

test "a helper that hands one helper's result to another stays a call" {
    var program = try TestProgram.init();
    defer program.deinit();
    // Each `wrap` doubles what it is given, so substituting a chain of helpers
    // that each call the one before twice in a row would double with every one.
    const leaf = try program.record(&.{program.list});
    const a = try program.local(leaf);
    const made = try program.local(leaf);
    const items = try program.local(program.list);
    var step = try program.proc(&.{a}, try program.field(items, a, 0, try program.build(made, &.{items}, try program.ret(made))), leaf);
    const plain = step;
    for (0..3) |_| {
        const given = try program.local(leaf);
        const once = try program.local(leaf);
        const twice = try program.local(leaf);
        step = try program.proc(&.{given}, try program.call(once, step, &.{given}, try program.call(twice, step, &.{once}, try program.ret(twice))), leaf);
    }
    const given = try program.local(leaf);
    const made_plain = try program.local(leaf);
    const result = try program.local(leaf);
    const caller = try program.proc(&.{given}, try program.call(made_plain, plain, &.{given}, try program.call(result, step, &.{made_plain}, try program.ret(result))), leaf);
    const before = program.store.cfStmtCount();
    try run(std.testing.allocator, &program.store, &program.layouts);

    try std.testing.expectEqual(1, try program.count(caller, .assign_call));
    // Only calls of the first helper went away: two in the helper that calls
    // it twice, and one in the caller.
    try std.testing.expect(program.store.cfStmtCount() - before <= 3 * 4);
}

test "a helper that decides something stays a call" {
    var program = try TestProgram.init();
    defer program.deinit();
    const leaf = try program.record(&.{program.list});
    const cond = try program.local(.u64);
    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const from_a = try program.local(leaf);
    const from_b = try program.local(leaf);
    const choose = try program.proc(&.{ cond, a, b }, try program.branch(cond, try program.build(from_a, &.{a}, try program.ret(from_a)), try program.build(from_b, &.{b}, try program.ret(from_b))), leaf);

    const c = try program.local(.u64);
    const d = try program.local(program.list);
    const result = try program.local(leaf);
    const caller = try program.proc(&.{ c, d }, try program.call(result, choose, &.{ c, d, d }, try program.ret(result)), leaf);
    try run(std.testing.allocator, &program.store, &program.layouts);
    try std.testing.expectEqual(1, try program.count(caller, .assign_call));
}

test "a helper that reads one tag and crashes on the others takes the place of its calls" {
    var program = try TestProgram.init();
    defer program.deinit();
    const outcome = try program.result(program.list);

    // `|t| match t { Has(items) => items, Gone => crash "gone" }`
    const given = try program.local(outcome);
    const items = try program.local(program.list);
    const message = try program.local(.str);
    const crash = try program.add(.{ .assign_literal = .{
        .target = message,
        .value = .{ .str_literal = try program.store.insertStringView("gone", 0, 4) },
        .next = try program.add(.{ .crash = .{ .msg = .{ .local = message } } }),
    } });
    const read = try program.proc(&.{given}, try program.match(given, try program.payload(items, given, try program.ret(items)), crash), program.list);

    // A helper that reads what another one read is a reader too, and more than
    // one statement may use what it returns.
    const holder = try program.record(&.{ outcome, program.list });
    const held = try program.local(holder);
    const field = try program.local(outcome);
    const read_field = try program.local(program.list);
    const read_held = try program.proc(&.{held}, try program.field(field, held, 0, try program.call(read_field, read, &.{field}, try program.ret(read_field))), program.list);

    const pair = try program.record(&.{ program.list, program.list });
    const passed = try program.local(holder);
    const found = try program.local(program.list);
    const twice = try program.local(pair);
    const caller = try program.proc(&.{passed}, try program.call(found, read_held, &.{passed}, try program.build(twice, &.{ found, found }, try program.ret(twice))), pair);
    try run(std.testing.allocator, &program.store, &program.layouts);
    try std.testing.expectEqual(0, try program.count(read_held, .assign_call));
    try std.testing.expectEqual(0, try program.count(caller, .assign_call));
    try std.testing.expectEqual(1, try program.count(caller, .crash));
}

test "a helper that drops what a helper returned stays a call" {
    var program = try TestProgram.init();
    defer program.deinit();
    const wrapped = try program.record(&.{program.list});
    const from = try program.local(wrapped);
    const items = try program.local(program.list);
    // Each helper calls the one before twice and drops one result, so
    // substituting them would double the code with every helper.
    var step = try program.proc(&.{from}, try program.field(items, from, 0, try program.ret(items)), program.list);
    for (0..4) |_| {
        const given = try program.local(wrapped);
        const dropped = try program.local(program.list);
        const kept = try program.local(program.list);
        step = try program.proc(&.{given}, try program.call(dropped, step, &.{given}, try program.call(kept, step, &.{given}, try program.ret(kept))), program.list);
    }
    try run(std.testing.allocator, &program.store, &program.layouts);
    // The first two read a field once or twice. The third drops what a helper
    // that made two reads returned.
    try std.testing.expectEqual(2, try program.count(step, .assign_call));
}

test "a helper that chooses between two values stays a call" {
    var program = try TestProgram.init();
    defer program.deinit();
    // `|t| match t { Has(items) => items, Gone => [] }`
    const outcome = try program.result(program.list);
    const given = try program.local(outcome);
    const held = try program.local(program.list);
    const empty = try program.local(program.list);
    const none = try program.add(.{ .assign_list = .{ .target = empty, .elems = LIR.LocalSpan.empty(), .next = try program.ret(empty) } });
    const choose = try program.proc(&.{given}, try program.match(given, try program.payload(held, given, try program.ret(held)), none), program.list);
    const passed = try program.local(outcome);
    const chosen = try program.local(program.list);
    const caller = try program.proc(&.{passed}, try program.call(chosen, choose, &.{passed}, try program.ret(chosen)), program.list);
    try run(std.testing.allocator, &program.store, &program.layouts);
    try std.testing.expectEqual(1, try program.count(caller, .assign_call));
}

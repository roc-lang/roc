//! Which locals hold data that lives in the program image.
//!
//! `static_data` and `bytes_literal` values are laid into the image with their
//! refcount word set to `REFCOUNT_STATIC_DATA` (zero), and both `increfRcPtr`
//! and `decrefRcPtr` return without touching a count when they read that
//! value. A retain or release on such a value is therefore a call, a load and
//! a compare that can only ever decide to do nothing. A word read from a
//! `.boxy` type table (`DynOp.table_entry`) is the same: a table is static
//! data, and every word it holds addresses image data too.
//!
//! This is deliberately not an ARC question. ARC still gives these values an
//! ownership unit, still places the retains and releases, and the debug
//! certifier still verifies that placement; `elide` runs after all of that and
//! drops the statements the placement made redundant. Keeping it out of the
//! ownership model is what makes it safe: no accounting changes, so no
//! placement changes.
//!
//! The elision happens here, in the LIR, and not in the backends: a backend
//! follows the `incref` and `decref` statements it is given and does not
//! reason about reference counting itself.
//!
//! A `str_literal` value is the same: one longer than a small string reads its
//! backing in the image, and a shorter one is held inline with no count at
//! all. Nearly every program holds one, so counting them means classifying the
//! locals of nearly every program. `Literals` lets a consumer choose: an
//! optimized build counts them, and the rest leave their retains and releases
//! in place and skip the analysis for a program with no other image data.
//!
//! A local qualifies only when every write to it is a static-backed literal or
//! a read of all or part of a local that qualifies, so a loop that carries a
//! constant list in a join parameter releases it for free. A procedure's
//! parameter holds what its caller passed, which is a write no statement
//! shows, so it does not qualify even when every statement that writes it
//! does; a self tail call compiled to a loop writes its parameters that way.
//! `writers` marks the writes that are not binders and classifies literals
//! and copies; every other binder comes from the shared definition walk,
//! whose exhaustive switch forces a decision for each new statement kind.

const std = @import("std");
const invariant = @import("base").invariant;
const collections = @import("collections");
const core = @import("lir_core");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const LocalId = LIR.LocalId;
const Body = @import("body_clone.zig");

/// Which literals count as image data.
pub const Literals = enum {
    /// `static_data` and `bytes_literal` literals, and type table reads.
    static_data,
    /// Those and `str_literal` literals.
    static_data_and_strings,
};

/// Locals that hold image data on every path.
pub const ImmortalLocals = struct {
    immortal: std.DynamicBitSetUnmanaged,

    pub const empty: ImmortalLocals = .{ .immortal = .{} };

    pub fn deinit(self: *ImmortalLocals, allocator: Allocator) void {
        self.immortal.deinit(allocator);
        self.* = .empty;
    }

    /// Whether reference-count traffic on `local` can only ever be a no-op.
    pub fn contains(self: *const ImmortalLocals, local: LocalId) bool {
        const index = @backingInt(local);
        if (index >= self.immortal.bit_length) return false;
        return self.immortal.isSet(index);
    }
};

/// Classify every local the store's statements write.
///
/// A local holds image data when every write to it does: a static-backed
/// literal, or a read of all or part of a local that holds image data (a
/// `set_local`, such as a join parameter's initialization, or an
/// `assign_ref`). Every allocation a frozen value reaches is frozen with it,
/// so a part of image data is image data too. A procedure's parameter is
/// written by its callers, so it never qualifies, whatever the body writes
/// to it afterwards.
///
/// Copies form cycles through loop-carried join parameters, so a local is
/// ruled out only when one of its writes is something else, or copies a
/// local that is ruled out. Of the locals that remain, those a static-backed
/// literal reaches through copies are immortal; any other can only copy a
/// value no write ever supplies.
pub fn compute(allocator: Allocator, store: *const LirStore, literals: Literals) Allocator.Error!ImmortalLocals {
    const count = store.localCount();
    var pass: Pass = .{
        .store = store,
        .literals = literals,
        .static_written = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count),
        .copy_written = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count),
        .other_written = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count),
    };
    defer pass.deinit(allocator);
    // Every caller writes a procedure's parameters, with whatever it passes:
    // its arguments, an erased callable's hidden reuse and capture inputs,
    // and the address of a dynamic result's storage. No statement stands for
    // that write, and the body may write a parameter too: a tail call turned
    // into a loop makes each one a join parameter the jumps initialize.
    for (0..store.procSpecCount()) |index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
        const args = store.getLocalSpan(proc.args);
        for (0..args.len) |arg_index| pass.markOther(GuardedList.at(args, arg_index));
        for ([_]collections.OptionalId(LocalId){ proc.erased_reuse_arg, proc.erased_capture_arg, proc.dyn_result }) |hidden| {
            if (hidden.get()) |local| pass.markOther(local);
        }
    }
    for (0..store.cfStmtCount()) |index| try pass.writers(allocator, @fromBackingInt(@intCast(@as(u32, @intCast(index)))));

    var copies = try CopyTargets.init(allocator, count, pass.copies.items);
    defer copies.deinit(allocator);
    var work: std.ArrayList(u32) = .empty;
    defer work.deinit(allocator);

    // A local with no write at all has no image data written to it.
    var ruled_out = try pass.static_written.clone(allocator);
    defer ruled_out.deinit(allocator);
    ruled_out.setUnion(pass.copy_written);
    ruled_out.toggleAll();
    ruled_out.setUnion(pass.other_written);
    var ruled_out_it = ruled_out.iterator(.{});
    while (ruled_out_it.next()) |index| try work.append(allocator, @intCast(index));
    while (work.pop()) |source| {
        for (copies.of(source)) |target| {
            if (ruled_out.isSet(target)) continue;
            ruled_out.set(target);
            try work.append(allocator, target);
        }
    }

    var immortal = try std.DynamicBitSetUnmanaged.initEmpty(allocator, count);
    errdefer immortal.deinit(allocator);
    var static_it = pass.static_written.iterator(.{});
    while (static_it.next()) |index| {
        if (ruled_out.isSet(index)) continue;
        immortal.set(index);
        try work.append(allocator, @intCast(index));
    }
    while (work.pop()) |source| {
        for (copies.of(source)) |target| {
            if (ruled_out.isSet(target) or immortal.isSet(target)) continue;
            immortal.set(target);
            try work.append(allocator, target);
        }
    }
    return .{ .immortal = immortal };
}

/// A write of `target` that reads all or part of `source`.
const Copy = struct {
    source: u32,
    target: u32,
};

/// The targets of every copy, grouped by source local in one counting pass.
const CopyTargets = struct {
    /// `targets[starts[s]..starts[s + 1]]` are the locals copying local `s`.
    starts: []u32,
    targets: []u32,

    fn init(allocator: Allocator, local_count: usize, copies: []const Copy) Allocator.Error!CopyTargets {
        const starts = try allocator.alloc(u32, local_count + 1);
        errdefer allocator.free(starts);
        const targets = try allocator.alloc(u32, copies.len);
        errdefer allocator.free(targets);
        @memset(starts, 0);
        for (copies) |copy| starts[copy.source + 1] += 1;
        for (1..starts.len) |index| starts[index] += starts[index - 1];
        // Fill each group from its end. Slot `s + 1` ends at the start of
        // group `s`, so shifting the slots down one leaves every start in
        // place, and the last group ends at the last copy.
        for (copies) |copy| {
            const next = &starts[copy.source + 1];
            next.* -= 1;
            targets[next.*] = copy.target;
        }
        std.mem.copyForwards(u32, starts[0..local_count], starts[1..]);
        starts[local_count] = @intCast(copies.len);
        return .{ .starts = starts, .targets = targets };
    }

    fn deinit(self: *CopyTargets, allocator: Allocator) void {
        allocator.free(self.starts);
        allocator.free(self.targets);
    }

    fn of(self: *const CopyTargets, source: u32) []const u32 {
        return self.targets[self.starts[source]..self.starts[source + 1]];
    }
};

const Pass = struct {
    store: *const LirStore,
    literals: Literals,
    /// Written at least once by a literal `Literals` counts as image data.
    static_written: std.DynamicBitSetUnmanaged,
    /// Written at least once by a read of another local.
    copy_written: std.DynamicBitSetUnmanaged,
    /// Written by something that is neither a static-backed literal nor a
    /// copy. A local several static literals write on different paths still
    /// holds image data on every path, so only such a write rules it out.
    other_written: std.DynamicBitSetUnmanaged,
    copies: std.ArrayList(Copy) = .empty,

    fn deinit(self: *Pass, allocator: Allocator) void {
        self.static_written.deinit(allocator);
        self.copy_written.deinit(allocator);
        self.other_written.deinit(allocator);
        self.copies.deinit(allocator);
    }

    fn markStatic(self: *Pass, local: LocalId) void {
        const index = @backingInt(local);
        if (index >= self.static_written.bit_length) return;
        self.static_written.set(index);
    }

    fn markOther(self: *Pass, local: LocalId) void {
        const index = @backingInt(local);
        if (index >= self.other_written.bit_length) return;
        self.other_written.set(index);
    }

    fn markCopy(self: *Pass, allocator: Allocator, target: LocalId, source: LocalId) Allocator.Error!void {
        const index = @backingInt(target);
        if (index >= self.copy_written.bit_length) return;
        self.copy_written.set(index);
        try self.copies.append(allocator, .{ .source = @backingInt(source), .target = index });
    }

    /// Record every local this statement writes: a static-backed literal as a
    /// static write, a read of another local as a copy, and everything else as
    /// another write. The shared binder walk covers every statement that binds
    /// a local; the arms here are the writes it does not count as binders, the
    /// binders that are not writes, and the literal and copy classification.
    fn writers(self: *Pass, allocator: Allocator, stmt_id: LIR.CFStmtId) Allocator.Error!void {
        switch (self.store.getCFStmt(stmt_id)) {
            .assign_literal => |s| switch (s.value) {
                // Image data, refcount word zero.
                .static_data, .bytes_literal => self.markStatic(s.target),
                // Image data, or held inline with no count.
                .str_literal => switch (self.literals) {
                    .static_data => self.markOther(s.target),
                    .static_data_and_strings => self.markStatic(s.target),
                },
                .i64_literal,
                .i128_literal,
                .f64_literal,
                .f32_literal,
                .dec_literal,
                .proc_ref,
                => self.markOther(s.target),
            },
            // A type table word is image data, as a static-data literal is.
            .dyn => |s| if (self.store.stmtRow(s.data) == .table_entry)
                self.markStatic(s.target.?)
            else
                Body.visitStmtDefinitions(self.store, self, stmt_id),
            .set_local => |s| try self.markCopy(allocator, s.target, s.value),
            .assign_ref => |s| try self.markCopy(allocator, s.target, s.op.source),
            inline .store_struct, .store_tag => |s| self.markOther(s.dest),
            // A join binds its parameters without giving them a value: the
            // statements that initialize them before each jump are their
            // writes. Its maybe-uninitialized locals start as the
            // uninitialized marker.
            .join => |s| {
                const maybe_uninitialized = self.store.getLocalSpan(self.store.stmtRowOrDefault(s.extra).maybe_uninitialized_params);
                for (0..maybe_uninitialized.len) |index| self.markOther(GuardedList.at(maybe_uninitialized, index));
            },
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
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
            .jump,
            .ret,
            .crash,
            => Body.visitStmtDefinitions(self.store, self, stmt_id),
        }
    }

    /// `visitStmtDefinitions` marker: every binder is another write.
    pub fn noteDefinition(self: *Pass, local: LocalId) void {
        self.markOther(local);
    }
};

/// Drops every `incref` and `decref` on a local that only image data writes.
///
/// Runs after ARC has placed reference counts and the debug certifier has
/// checked that placement, so the ledger it verified is the one ARC produced;
/// what is removed here is only the runtime no-ops that placement implies.
/// A `free` is left alone: releasing image data would be a placement bug
/// rather than a no-op worth eliding, and removing it would hide that.
///
/// Returns how many statements were dropped.
pub fn elide(gpa: Allocator, store: *LirStore, literals: Literals) Allocator.Error!usize {
    if (!anyStaticLiteral(store, literals)) {
        if (@import("builtin").mode == .debug) try verifyNothingToElide(gpa, store, literals);
        return 0;
    }
    var immortal = try compute(gpa, store, literals);
    defer immortal.deinit(gpa);

    const count = store.cfStmtCount();
    // `next` of each dropped statement, or itself when it is kept.
    const successor = try gpa.alloc(LIR.CFStmtId, count);
    defer gpa.free(successor);
    const dropped = try gpa.alloc(bool, count);
    defer gpa.free(dropped);
    @memset(dropped, false);

    var drop_count: usize = 0;
    for (store.getCFStmts(), 0..) |stmt, index| {
        const id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        successor[index] = id;
        const value, const next = referenceCount(stmt) orelse continue;
        if (!immortal.contains(value)) continue;
        dropped[index] = true;
        successor[index] = next;
        drop_count += 1;
    }
    if (drop_count == 0) return 0;

    // Collapse runs of dropped statements so every edge lands on a kept one.
    // Following `next` terminates because it only ever moves forward through
    // the run and the last statement of a run is kept.
    for (0..count) |index| {
        if (!dropped[index]) continue;
        var target = successor[index];
        var guard: usize = 0;
        while (dropped[@backingInt(target)]) {
            target = successor[@backingInt(target)];
            guard += 1;
            if (guard > count) immortalInvariant("dropped reference-count statements form a cycle");
        }
        successor[index] = target;
    }

    const resolve = struct {
        fn call(table: []const LIR.CFStmtId, id: LIR.CFStmtId) LIR.CFStmtId {
            return table[@backingInt(id)];
        }
    }.call;

    for (0..count) |index| {
        Body.redirectSuccessors(store, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), successor, resolve);
    }

    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
        const proc = store.getProcSpecPtr(proc_id);
        if (proc.body.get()) |body| proc.body = .some(resolve(successor, body));
        const joins = store.getJoinPointSpanMut(proc.join_points);
        for (0..joins.len) |join_index| {
            const join = GuardedList.atPtr(joins, join_index);
            join.body = resolve(successor, join.body);
        }
    }

    return drop_count;
}

/// Whether any procedure's shapes record a literal `literals` counts as image
/// data; without one no local can be immortal.
fn anyStaticLiteral(store: *const LirStore, literals: Literals) bool {
    for (0..store.procSpecCount()) |index| {
        const shapes = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(index))))).shapes;
        if (shapes.static_literal) return true;
        if (literals == .static_data_and_strings and shapes.str_literal) return true;
    }
    return false;
}

/// The local a reference-count statement retains or releases, and the
/// statement after it; null for every other statement.
fn referenceCount(stmt: LIR.CFStmt) ?struct { LocalId, LIR.CFStmtId } {
    return switch (stmt) {
        inline .incref, .decref, .decref_if_initialized => |s| .{ s.value, s.next },
        .init_uninitialized,
        .str_match,
        .str_match_set,
        .switch_stmt,
        .switch_initialized_payload,
        .join,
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
        .free,
        .jump,
        .ret,
        .crash,
        .expect_err,
        .runtime_error,
        .comptime_exhaustiveness_failed,
        => null,
    };
}

/// A store whose procedures record no static-backed literal must give elision
/// nothing to drop. Statements no procedure reaches are left behind by earlier
/// rewrites and are not part of the program, so only procedure bodies count.
fn verifyNothingToElide(gpa: Allocator, store: *LirStore, literals: Literals) Allocator.Error!void {
    var immortal = try compute(gpa, store, literals);
    defer immortal.deinit(gpa);
    for (0..store.procSpecCount()) |index| {
        const body = store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(index))))).body.get() orelse continue;
        var walk = try Body.ReachableStmts.initWithAllocator(store, body, gpa);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const value, _ = referenceCount(store.getCFStmt(stmt_id)) orelse continue;
            if (immortal.contains(value)) immortalInvariant("a program without static-literal shapes counted references on an immortal local");
        }
    }
}

fn immortalInvariant(comptime message: []const u8) noreturn {
    invariant("{s}", .{"immortal locals invariant violated: " ++ message});
}

test {
    std.testing.refAllDecls(@This());
}

/// `join j [carried] { alias = carried; carried := alias; [carried := extra;] jump j }`
/// entered with `carried := s` after `s = static_data`, optionally followed
/// by the copy of `extra`, a local no statement writes.
fn loopCarriedFixture(store: *LirStore, also_copies_unwritten: bool) Allocator.Error!struct { static: LocalId, carried: LocalId, alias: LocalId } {
    const static = try store.addLocal(.{ .layout_idx = .str });
    const carried = try store.addLocal(.{ .layout_idx = .str });
    const alias = try store.addLocal(.{ .layout_idx = .str });
    const extra = try store.addLocal(.{ .layout_idx = .str });
    var joins = Body.JoinParamIndex.init(std.testing.allocator);
    defer joins.deinit();
    const id = joins.freshJoinPoint();
    var back = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
    if (also_copies_unwritten) back = try store.addCFStmt(.{ .set_local = .{ .target = carried, .value = extra, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    back = try store.addCFStmt(.{ .set_local = .{ .target = carried, .value = alias, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    back = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = LIR.RefOp.local(carried), .next = back } }, .test_fixture);
    var enter = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
    enter = try store.addCFStmt(.{ .set_local = .{ .target = carried, .value = static, .mode = .initialize_join_param, .next = enter } }, .test_fixture);
    // Only the literal's kind decides immortality, so its slot is never read.
    enter = try store.addCFStmt(.{ .assign_literal = .{ .target = static, .value = .{ .static_data = .{ .id = undefined } }, .next = enter } }, .test_fixture);
    _ = try store.addCFStmt(.{ .join = .{ .id = id, .params = try store.addLocalSpan(&.{carried}), .body = back, .remainder = enter } }, .test_fixture);
    return .{ .static = static, .carried = carried, .alias = alias };
}

test "a join parameter that only copies of a static literal reach holds image data" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const fixture = try loopCarriedFixture(&store, false);
    var immortal = try compute(std.testing.allocator, &store, .static_data);
    defer immortal.deinit(std.testing.allocator);
    try std.testing.expect(immortal.contains(fixture.static));
    try std.testing.expect(immortal.contains(fixture.carried));
    try std.testing.expect(immortal.contains(fixture.alias));
}

test "a join parameter that also copies an unwritten local does not hold image data" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const fixture = try loopCarriedFixture(&store, true);
    var immortal = try compute(std.testing.allocator, &store, .static_data);
    defer immortal.deinit(std.testing.allocator);
    try std.testing.expect(immortal.contains(fixture.static));
    try std.testing.expect(!immortal.contains(fixture.carried));
    // The alias copies the parameter around the back edge, so it is ruled
    // out with it.
    try std.testing.expect(!immortal.contains(fixture.alias));
}

test "a procedure parameter a loop rewrites with a static literal does not hold image data" {
    // join j [carried] { alias = carried; carried := alias; jump j }, entered
    // with `carried := s` after `s = static_data`, in a procedure that
    // declares `carried` as a parameter. Every statement that writes
    // `carried` gives it image data, but each caller writes it too, so a
    // count on it or on `alias` is real. The same holds for each hidden
    // parameter.
    const Declared = enum { argument, erased_reuse, erased_capture, dyn_result };
    for ([_]Declared{ .argument, .erased_reuse, .erased_capture, .dyn_result }) |declared| {
        var store = LirStore.init(std.testing.allocator);
        defer store.deinit();
        const fixture = try loopCarriedFixture(&store, false);
        const proc = try store.addProcSpec(.{
            .identity = LIR.ProcIdentity.forTest(0),
            .name = store.freshSyntheticSymbol(),
            .args = try store.addLocalSpan(if (declared == .argument) &.{fixture.carried} else &.{}),
            .ret_layout = .str,
        }, .none);
        const spec = store.getProcSpecPtr(proc);
        switch (declared) {
            .argument => {},
            .erased_reuse => spec.erased_reuse_arg = .some(fixture.carried),
            .erased_capture => spec.erased_capture_arg = .some(fixture.carried),
            .dyn_result => spec.dyn_result = .some(fixture.carried),
        }
        var immortal = try compute(std.testing.allocator, &store, .static_data);
        defer immortal.deinit(std.testing.allocator);
        try std.testing.expect(immortal.contains(fixture.static));
        try std.testing.expect(!immortal.contains(fixture.carried));
        try std.testing.expect(!immortal.contains(fixture.alias));
    }
}

test "a procedure argument that a loop also writes a static literal to does not hold image data" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const static = try store.addLocal(.{ .layout_idx = .str });
    const arg = try store.addLocal(.{ .layout_idx = .str });
    var joins = Body.JoinParamIndex.init(std.testing.allocator);
    defer joins.deinit();
    const id = joins.freshJoinPoint();
    var back = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
    back = try store.addCFStmt(.{ .set_local = .{ .target = arg, .value = static, .mode = .initialize_join_param, .next = back } }, .test_fixture);
    // Only the literal's kind decides immortality, so its slot is never read.
    back = try store.addCFStmt(.{ .assign_literal = .{ .target = static, .value = .{ .static_data = .{ .id = undefined } }, .next = back } }, .test_fixture);
    const enter = try store.addCFStmt(.{ .jump = .{ .target = id } }, .test_fixture);
    const args = try store.addLocalSpan(&.{arg});
    const body = try store.addCFStmt(.{ .join = .{ .id = id, .params = args, .body = back, .remainder = enter } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(0),
        .args = args,
        .body = .some(body),
        .ret_layout = .str,
    }, .none);
    var immortal = try compute(std.testing.allocator, &store, .static_data);
    defer immortal.deinit(std.testing.allocator);
    try std.testing.expect(immortal.contains(static));
    try std.testing.expect(!immortal.contains(arg));
}

test "copy targets are grouped by source" {
    const copies = [_]Copy{
        .{ .source = 3, .target = 0 },
        .{ .source = 1, .target = 2 },
        .{ .source = 3, .target = 4 },
        .{ .source = 0, .target = 1 },
        .{ .source = 3, .target = 1 },
    };
    var grouped = try CopyTargets.init(std.testing.allocator, 5, &copies);
    defer grouped.deinit(std.testing.allocator);
    try std.testing.expectEqualSlices(u32, &.{1}, grouped.of(0));
    try std.testing.expectEqualSlices(u32, &.{2}, grouped.of(1));
    try std.testing.expectEqualSlices(u32, &.{}, grouped.of(2));
    try std.testing.expectEqual(@as(usize, 3), grouped.of(3).len);
    for ([_]u32{ 0, 4, 1 }) |target| try std.testing.expect(std.mem.findScalar(u32, grouped.of(3), target) != null);
    try std.testing.expectEqualSlices(u32, &.{}, grouped.of(4));
}

test "locals that only copy each other hold no image data" {
    var store = LirStore.init(std.testing.allocator);
    defer store.deinit();
    const first = try store.addLocal(.{ .layout_idx = .str });
    const second = try store.addLocal(.{ .layout_idx = .str });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = second } }, .test_fixture);
    const back = try store.addCFStmt(.{ .set_local = .{ .target = first, .value = second, .mode = .replace_existing, .next = ret } }, .test_fixture);
    _ = try store.addCFStmt(.{ .set_local = .{ .target = second, .value = first, .mode = .replace_existing, .next = back } }, .test_fixture);
    var immortal = try compute(std.testing.allocator, &store, .static_data);
    defer immortal.deinit(std.testing.allocator);
    try std.testing.expect(!immortal.contains(first));
    try std.testing.expect(!immortal.contains(second));
}

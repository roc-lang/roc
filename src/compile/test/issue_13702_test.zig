//! Repro for https://github.com/roc-lang/roc/issues/13702
//!
//! `advance` takes the whole record but reads only `s.tick`, so passing `s`
//! to it must not retain `s.bytes`. The list handed to `List.set` therefore
//! stays unique and is updated in place. This holds regardless of how large
//! `advance`'s body is: the trailing `+ 0` must not change whether the list is
//! retained before `List.set`. It holds in every build, whether or not it
//! optimizes or specializes.
const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const GuardedList = collections.GuardedList;

fn source(comptime advance_result: []const u8) []const u8 {
    return
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\advance = |s| {
    \\    x = s.tick + 1
    \\
    ++ "    " ++ advance_result ++ "\n" ++
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(s)
        \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}")
        \\    Ok({})
        \\}
    ;
}

/// Whether a direct call of `proc` is a call of a `List.set` worker, which
/// unspecialized code calls where specialized code has the low-level itself.
fn isListSetWorker(store: *const lir.LirStore, proc: lir.LIR.LirProcSpecId) bool {
    const name = store.procDebugName(proc) orelse return false;
    return std.mem.eql(u8, name, "Builtin.List.set") or std.mem.startsWith(u8, name, "Builtin.List.set@");
}

/// Where each local that names another value got it: the local it renames, the
/// field of a record it reads, or the argument a procedure it calls returns.
const ValueSources = struct {
    const Source = struct { local: lir.LIR.LocalId, field: ?u32 };
    const Call = struct { proc: lir.LIR.LirProcSpecId, args: lir.LIR.LocalSpan };
    const Param = struct { proc: lir.LIR.LirProcSpecId, position: usize };
    const Returned = struct { position: usize, dynamic: bool };

    reads: collections.DenseMap(lir.LIR.LocalId, Source),
    records: collections.DenseMap(lir.LIR.LocalId, lir.LIR.LocalSpan),
    calls: collections.DenseMap(lir.LIR.LocalId, Call),
    params: collections.DenseMap(lir.LIR.LocalId, Param),
    /// The parameter each procedure returns as it was given.
    returned: collections.DenseMap(lir.LIR.LirProcSpecId, Returned),

    fn init(allocator: std.mem.Allocator) ValueSources {
        return .{ .reads = .init(allocator), .records = .init(allocator), .calls = .init(allocator), .params = .init(allocator), .returned = .init(allocator) };
    }

    fn deinit(self: *ValueSources) void {
        self.reads.deinit();
        self.records.deinit();
        self.calls.deinit();
        self.params.deinit();
        self.returned.deinit();
    }

    fn noteParams(self: *ValueSources, store: *const lir.LirStore, proc: lir.LIR.LirProcSpecId) std.mem.Allocator.Error!void {
        const params = store.getLocalSpan(store.getProcSpec(proc).args);
        for (0..GuardedList.borrowLen(params)) |position| {
            try self.params.put(GuardedList.at(params, position), .{ .proc = proc, .position = position });
        }
    }

    fn noteReturn(self: *ValueSources, store: *const lir.LirStore, value: lir.LIR.LocalId) std.mem.Allocator.Error!void {
        var name = value;
        while (self.sourceOf(store, name)) |renamed| name = renamed;
        const param = self.params.get(name) orelse return;
        try self.returned.put(param.proc, .{ .position = param.position, .dynamic = store.localDyn(name) != null });
    }

    /// The parameter a procedure returned as it was given to define `local`.
    /// A procedure that knows the parameter only by its descriptor has none: it
    /// retains the list for each method it calls on it, which releases it.
    fn returnedParam(self: *const ValueSources, store: *const lir.LirStore, local: lir.LIR.LocalId) ?lir.LIR.LocalId {
        const call = self.calls.get(local) orelse return null;
        const returned = self.returned.get(call.proc) orelse return null;
        if (returned.dynamic) return null;
        return GuardedList.at(store.getLocalSpan(store.getProcSpec(call.proc).args), returned.position);
    }

    fn note(self: *ValueSources, store: *const lir.LirStore, stmt: lir.LIR.CFStmt) std.mem.Allocator.Error!void {
        if (stmt == .assign_struct) try self.records.put(stmt.assign_struct.target, stmt.assign_struct.fields);
        if (stmt == .assign_call) try self.calls.put(stmt.assign_call.target, .{ .proc = stmt.assign_call.proc, .args = stmt.assign_call.args });
        if (stmt == .dyn) {
            const op = store.stmtRow(stmt.dyn.data);
            if (op == .copy) try self.reads.put(stmt.dyn.target.?, .{ .local = op.copy.src, .field = null });
        }
        if (stmt != .assign_ref) return;
        const op = stmt.assign_ref.op;
        const field: ?u32 = switch (op.kind) {
            .local, .nominal, .list_reinterpret => null,
            .field => op.index,
            .discriminant, .tag_payload, .tag_payload_struct => return,
        };
        try self.reads.put(stmt.assign_ref.target, .{ .local = op.source, .field = field });
    }

    /// The local `local` renames, through any record it was stored in and
    /// read back out of and any procedure that returned it as it was given,
    /// or null when it names its own value.
    fn sourceOf(self: *const ValueSources, store: *const lir.LirStore, local: lir.LIR.LocalId) ?lir.LIR.LocalId {
        if (self.calls.get(local)) |call| {
            const returned = self.returned.get(call.proc) orelse return null;
            return GuardedList.at(store.getLocalSpan(call.args), returned.position);
        }
        const read = self.reads.get(local) orelse return null;
        const field = read.field orelse return read.local;
        var record = read.local;
        while (self.records.get(record) == null) {
            const outer = self.reads.get(record) orelse return null;
            if (outer.field != null) return null;
            record = outer.local;
        }
        return GuardedList.at(store.getLocalSpan(self.records.get(record).?), field);
    }
};

/// How many reachable `incref`s retain the list passed to `List.set`, under
/// any local that names it.
fn listSetRetains(store: *const lir.LirStore) harness.LowerToLirHarnessError!usize {
    const allocator = std.testing.allocator;
    var set_lists = collections.DenseMap(lir.LIR.LocalId, void).init(allocator);
    defer set_lists.deinit();
    var set_args: std.ArrayList(lir.LIR.LocalId) = .empty;
    defer set_args.deinit(allocator);
    var increfs: std.ArrayList(lir.LIR.LocalId) = .empty;
    defer increfs.deinit(allocator);
    var returns: std.ArrayList(lir.LIR.LocalId) = .empty;
    defer returns.deinit(allocator);
    var sources: ValueSources = .init(allocator);
    defer sources.deinit();

    var pending: std.ArrayList(lir.LIR.CFStmtId) = .empty;
    defer pending.deinit(allocator);
    var seen = collections.DenseMap(lir.LIR.CFStmtId, void).init(allocator);
    defer seen.deinit();
    for (store.getProcSpecs(), 0..) |proc, index| {
        try sources.noteParams(store, @fromBackingInt(@as(u32, @intCast(index))));
        if (proc.body.get()) |body| try pending.append(allocator, body);
    }
    while (pending.pop()) |id| {
        if ((try seen.getOrPut(id)).found_existing) continue;
        const stmt = store.getCFStmt(id);
        try sources.note(store, stmt);
        if (stmt == .incref) try increfs.append(allocator, stmt.incref.value);
        if (stmt == .ret) try returns.append(allocator, stmt.ret.value);
        if (stmt == .assign_low_level and stmt.assign_low_level.op == .list_set) {
            try set_args.append(allocator, GuardedList.at(store.getLocalSpan(stmt.assign_low_level.args), 0));
        }
        if (stmt == .assign_call and isListSetWorker(store, stmt.assign_call.proc)) {
            try set_args.append(allocator, GuardedList.at(store.getLocalSpan(stmt.assign_call.args), 0));
        }
        try lir.BodyClone.appendSuccessors(store, &pending, id, allocator);
    }
    try std.testing.expect(set_args.items.len > 0);
    for (returns.items) |value| try sources.noteReturn(store, value);
    for (set_args.items) |arg| {
        var name: ?lir.LIR.LocalId = arg;
        while (name) |local| : (name = sources.sourceOf(store, local)) {
            if ((try set_lists.getOrPut(local)).found_existing) break;
            // A procedure that returned the list may have retained it.
            if (sources.returnedParam(store, local)) |param| try set_lists.put(param, {});
        }
    }

    var retained: usize = 0;
    for (increfs.items) |value| {
        // The retain may be of a copy of the reference `List.set` takes.
        var name: ?lir.LIR.LocalId = value;
        while (name) |local| : (name = sources.sourceOf(store, local)) {
            if (set_lists.get(local) == null) continue;
            retained += 1;
            break;
        }
    }
    return retained;
}

/// Fails when a reachable statement retains `List.set`'s list argument.
fn expectListSetListNotRetained(
    store: *const lir.LirStore,
    _: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 0), try listSetRetains(store));
}

/// `--opt=speed` and `--opt=size --specialize=yes` compile specialized code.
/// `--opt=dev --specialize=yes`, the third entry, does so unoptimized.
/// `--opt=size`, `--opt=speed --specialize=no` and `--opt=dev`, the last entry,
/// compile unspecialized code.
const modes = [_]harness.LirLoweringOptions{
    .{ .inline_mode = .wrappers },
    .{ .inline_mode = .wrappers, .optimized_lir = true },
    .{ .dev_lir = true },
    .{ .specialization_strategy = .boxy, .optimized_lir = true },
    .{ .specialization_strategy = .boxy },
};

fn expectInPlace(roc_source: []const u8) harness.LowerToLirHarnessError!void {
    for (modes) |mode| try harness.expectLirInspectionWithOptions(roc_source, mode, expectListSetListNotRetained);
}

fn expectRetained(roc_source: []const u8) harness.LowerToLirHarnessError!void {
    for (modes) |mode| try harness.expectLirInspectionWithOptions(roc_source, mode, expectListSetListRetained);
}

test "issue 13702: a helper reading only tick does not retain the list before List.set" {
    try expectInPlace(source("x |> pad |> pad |> pad |> pad |> pad"));
}

test "issue 13702: a trailing + 0 in the helper does not retain the list before List.set" {
    try expectInPlace(source("(x |> pad |> pad |> pad |> pad |> pad) + 0"));
}

/// The recursive shape from the issue: each step sets one byte of the
/// record's list and then passes the old record to a helper that reads only
/// its `tick`.
const recursive_source =
    \\State : { bytes : List(U8), tick : U32 }
    \\
    \\advance_tick = |state, n| {
    \\    x = state.tick.plus_wrap(n)
    \\    match x.bitwise_and(7) {
    \\        0 => x.plus_wrap(1).bitwise_xor(x.shr_wrap(1))
    \\        1 => x.plus_wrap(2).bitwise_xor(x.shr_wrap(2))
    \\        2 => x.plus_wrap(3).bitwise_xor(x.shr_wrap(3))
    \\        3 => x.plus_wrap(4).bitwise_xor(x.shr_wrap(4))
    \\        4 => x.plus_wrap(5).bitwise_xor(x.shr_wrap(5))
    \\        5 => x.plus_wrap(6).bitwise_xor(x.shr_wrap(6))
    \\        6 => x.plus_wrap(7).bitwise_xor(x.shr_wrap(7))
    \\        7 => x.plus_wrap(8).bitwise_xor(x.shr_wrap(1))
    \\        8 => x.plus_wrap(9).bitwise_xor(x.shr_wrap(2))
    \\        9 => x.plus_wrap(10).bitwise_xor(x.shr_wrap(3))
    \\        10 => x.plus_wrap(11).bitwise_xor(x.shr_wrap(4))
    \\        11 => x.plus_wrap(12).bitwise_xor(x.shr_wrap(5))
    \\        12 => x.plus_wrap(13).bitwise_xor(x.shr_wrap(6))
    \\        13 => x.plus_wrap(14).bitwise_xor(x.shr_wrap(7))
    \\        14 => x.plus_wrap(15).bitwise_xor(x.shr_wrap(1))
    \\        15 => x.plus_wrap(16).bitwise_xor(x.shr_wrap(2))
    \\        16 => x.plus_wrap(17).bitwise_xor(x.shr_wrap(3))
    \\        17 => x.plus_wrap(18).bitwise_xor(x.shr_wrap(4))
    \\        18 => x.plus_wrap(19).bitwise_xor(x.shr_wrap(5))
    \\        19 => x.plus_wrap(20).bitwise_xor(x.shr_wrap(6))
    \\        _ => x
    \\    }
    \\}
    \\
    \\run : State, U32 -> Try(State, [OutOfBounds])
    \\run = |state, n| {
    \\    if n == 0 return Ok(state)
    \\    index = n.bitwise_and(65535).to_u64()
    \\    bytes = state.bytes.set(index, n.to_u8_wrap())?
    \\    tick = advance_tick(state, n)
    \\    run({ bytes, tick }, n - 1)
    \\}
    \\
    \\main! = |args| {
    \\    n = U32.from_str(args.get(0) ?? "512")?
    \\    state = run({ bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }, n)?
    \\    byte = state.bytes.get(1)?
    \\    echo!("${byte.to_str()}/${state.tick.to_str()}")
    \\    Ok({})
    \\}
;

/// A record a call returns has no shape SpecConstr can see at the helper's
/// call, so the helper receives it whole and reads only its `tick`.
const returned_record_source =
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\make = |n| { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: (n |> pad |> pad |> pad |> pad |> pad) + 0 }
    \\
    \\advance = |s| {
    \\    x = s.tick + 1
    \\    (x |> pad |> pad |> pad |> pad |> pad) + 0
    \\}
    \\
    \\main! = |args| {
    \\    s = make(args.len())
    \\    bytes = s.bytes.set(1, 3)?
    \\    tick = advance(s)
    \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}")
    \\    Ok({})
    \\}
;

/// Fails unless some reachable statement increfs a local that is later
/// passed as `List.set`'s list argument.
fn expectListSetListRetained(
    store: *const lir.LirStore,
    _: *const layout.Store,
) harness.LowerToLirHarnessError!void {
    try std.testing.expect(try listSetRetains(store) > 0);
}

test "issue 13702: a recursive step lending its old state to a tick-only helper does not retain the list" {
    try expectInPlace(recursive_source);
}

test "issue 13702: a helper receiving a returned record whole and reading only tick does not retain the list" {
    try expectInPlace(returned_record_source);
}

/// A record `main!` builds itself, whose parts lowering also knows by name.
fn builtRecordSource(comptime helper: []const u8, comptime use: []const u8) []const u8 {
    return
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\
    ++ helper ++
        \\
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    list = List.repeat(n.to_u8_wrap(), 98304)
        \\
    ++ "    " ++ use ++
        \\
        \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}")
        \\    Ok({})
        \\}
    ;
}

const advance_helper =
    \\advance = |s| ((s.tick + 1) |> pad |> pad |> pad |> pad |> pad) + 0
;

test "issue 13702: the newest version of a built record gives up a shared list" {
    try expectInPlace(comptime builtRecordSource(advance_helper,
        \\s = { bytes: list, tick: n }
        \\    t = { ..s, tick: n + 1 }
        \\    bytes = t.bytes.set(1, 3)?
        \\    tick = advance(s) + advance(t)
    ));
}

test "issue 13702: a field moved into a newer version and read again from the older one is shared" {
    // The certifier rejects an unchecked update of `t.name` here, since
    // `s.name` still names the same string.
    for (modes) |mode| try harness.expectLowersToLirWithOptions(comptime builtRecordSource(advance_helper,
        \\s = { bytes: list, name: Str.repeat("ab", n + 12), tick: n }
        \\    t = { ..s, tick: n + 1 }
        \\    named = t.name.concat("!")
        \\    v = { ..t, name: named }
        \\    tick = advance(s) + advance(t) + advance(v)
        \\    echo!("${v.name}/${s.name}")
        \\    bytes = v.bytes
    ), mode);
}

test "issue 13702: another name of a built record does not retain its list" {
    try expectInPlace(comptime builtRecordSource(advance_helper,
        \\s = { bytes: list, tick: n }
        \\    t = s
        \\    bytes = t.bytes.set(1, 3)?
        \\    tick = advance(s)
    ));
}

test "issue 13702: a list inside a built record's record is not retained" {
    try expectInPlace(comptime builtRecordSource(
        \\advance = |s| ((s.inner.tick + 1) |> pad |> pad |> pad |> pad |> pad) + s.count + 0
    ,
        \\s = { inner: { bytes: list, tick: n }, count: n }
        \\    bytes = s.inner.bytes.set(1, 3)?
        \\    tick = advance(s)
    ));
}

test "issue 13702: a built record read again whole keeps the retain before List.set" {
    try expectRetained(comptime builtRecordSource(
        \\advance = |s| ((s.tick + (s.bytes.get(0) ?? 0).to_u64()) |> pad |> pad |> pad |> pad |> pad) + 0
    ,
        \\s = { bytes: list, tick: n }
        \\    t = { ..s, tick: n + 1 }
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(t)
    ));
}

test "issue 13702: a helper that reads the list keeps the retain before List.set" {
    try expectRetained(
        source("(x |> pad |> pad |> pad |> pad |> pad) + (s.bytes.get(0) ?? 0).to_u64() + 0"),
    );
}

test "issue 13702: a helper that lends the record to one reading the list keeps the retain" {
    try expectRetained(
        comptime source("(x |> pad |> pad |> pad |> pad |> pad) + first(s) + 0") ++
            \\
            \\first = |s| ((s.bytes.get(0) ?? 0).to_u64() |> pad |> pad |> pad |> pad |> pad) + 0
            \\
        ,
    );
}

test "issue 13702: a helper passing the record on to one reading only tick does not retain the list" {
    try expectInPlace(comptime source("(x |> pad |> pad |> pad |> pad |> pad) + ticks(s) + 0") ++
        \\
        \\ticks = |s| (s.tick |> pad |> pad |> pad |> pad |> pad) + 0
        \\
    );
}

test "issue 13702: a helper over any item type reading only tick does not retain the list" {
    try expectInPlace(
        \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
        \\
        \\advance : { items : List(item), tick : U64 } -> U64
        \\advance = |s| (s.tick |> pad |> pad |> pad |> pad |> pad) + 0
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = { items: List.repeat(n.to_u8_wrap(), 98304), tick: n }
        \\    items = s.items.set(1, 3)?
        \\    tick = advance(s)
        \\    echo!("${items.get(1)?.to_str()}/${tick.to_str()}")
        \\    Ok({})
        \\}
    );
}

test "issue 13702: a helper over any record also takes one that holds nothing refcounted" {
    try expectInPlace(
        \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
        \\
        \\advance = |s| (s.tick |> pad |> pad |> pad |> pad |> pad) + 0
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(s)
        \\    total = advance({ extra: n, tick })
        \\    echo!("${bytes.get(1)?.to_str()}/${total.to_str()}")
        \\    Ok({})
        \\}
    );
}

test "issue 13702: a step over any record with the fields does not retain the list" {
    try expectInPlace(
        \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
        \\
        \\advance = |s| (s.tick |> pad |> pad |> pad |> pad |> pad) + 0
        \\
        \\step = |s, n| {
        \\    if n == 0 return Ok(s)
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(s)
        \\    step({ ..s, bytes, tick }, n - 1)
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = step({ bytes: List.repeat(n.to_u8_wrap(), 98304), name: Str.repeat("a", n), tick: n }, n)?
        \\    echo!("${s.bytes.get(1)?.to_str()}/${s.tick.to_str()}/${s.name}")
        \\    Ok({})
        \\}
    );
}

/// A record no pass can split, whose helper consumes `name` and reads
/// neither list.
fn consumingHelperSource(comptime helper: []const u8, comptime use: []const u8) []const u8 {
    return
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\make = |n| {
    \\    size = (n |> pad |> pad |> pad |> pad |> pad) + 0
    \\    { bytes: List.repeat(n.to_u8_wrap(), 98304), inner: { marks: List.repeat(n.to_u8_wrap(), 98304), name: Str.repeat("ab", size) }, name: Str.repeat("a", size) }
    \\}
    \\
    \\
    ++ helper ++
        \\
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = make(n)
        \\
    ++ "    " ++ use ++
        \\
        \\    Ok({})
        \\}
    ;
}

test "issue 13702: a helper consuming one field does not retain the list in another" {
    try expectInPlace(comptime consumingHelperSource(
        \\rename = |s, n| s.name.concat(((n |> pad |> pad |> pad |> pad |> pad) + 0).to_str())
    ,
        \\bytes = s.bytes.set(1, 3)?
        \\    name = rename(s, n)
        \\    echo!("${bytes.get(1)?.to_str()}/${name}")
    ));
}

test "issue 13702: a helper consuming a field of any record does not retain the list in the rest" {
    try expectInPlace(comptime consumingHelperSource(
        \\rename : { name : Str, .. }, U64 -> Str
        \\rename = |s, n| s.name.concat(((n |> pad |> pad |> pad |> pad |> pad) + 0).to_str())
    ,
        \\bytes = s.bytes.set(1, 3)?
        \\    name = rename(s, n)
        \\    echo!("${bytes.get(1)?.to_str()}/${name}")
    ));
}

test "issue 13702: a caller and its helper each update a list of one record in place" {
    try expectInPlace(comptime consumingHelperSource(
        \\mark = |s, n| {
        \\    x = (n |> pad |> pad |> pad |> pad |> pad) + 0
        \\    match s.inner.marks.set(x, 1) {
        \\        Ok(marks) => marks
        \\        Err(_) => []
        \\    }
        \\}
    ,
        \\bytes = s.bytes.set(1, 3)?
        \\    marks = mark(s, n)
        \\    echo!("${bytes.get(1)?.to_str()}/${marks.len().to_str()}")
    ));
}

test "issue 13702: a list updated after the helper consumed another field is not retained" {
    try expectInPlace(comptime consumingHelperSource(
        \\rename = |s, n| s.inner.name.concat(((n |> pad |> pad |> pad |> pad |> pad) + 0).to_str())
    ,
        \\name = rename(s, n)
        \\    bytes = s.bytes.set(1, 3)?
        \\    marks = s.inner.marks.set(1, 3)?
        \\    echo!("${bytes.get(1)?.to_str()}/${marks.get(1)?.to_str()}/${name}/${s.name}")
    ));
}

test "issue 13702: releasing a record a consuming helper read part of" {
    // The helper takes `name`; the caller releases everything else.
    for (modes) |mode| try harness.expectLirInspectionWithOptions(comptime consumingHelperSource(
        \\rename = |s, n| s.inner.name.concat(((n |> pad |> pad |> pad |> pad |> pad) + 0).to_str())
    ,
        \\echo!(rename(s, n))
        \\    echo!(rename(make(n + 1), n))
        \\    t = make(n + 2)
        \\    echo!(rename(t, n))
        \\    echo!(rename(t, n))
    ), mode, struct {
        fn inspect(_: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {}
    }.inspect);
}

test "issue 13702: a helper also passed to a builtin does not retain the list where the app calls it" {
    // The code `List.map` compiles to calls `advance` with the signature its
    // types determine. The app's own call still leaves the list to `List.set`.
    try expectInPlace(
        \\advance = |s| {
        \\    x = s.tick + 1
        \\    (x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0) + 0
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    s = { bytes: List.repeat(n.to_u8_wrap(), 98304), tick: n }
        \\    others = List.map([{ bytes: List.repeat(n.to_u8_wrap(), 4), tick: n }], advance)
        \\    bytes = s.bytes.set(1, 3)?
        \\    tick = advance(s)
        \\    echo!("${bytes.get(1)?.to_str()}/${tick.to_str()}/${others.len().to_str()}")
        \\    Ok({})
        \\}
    );
}

/// `checked` returns the list it was given, from a body too large to inline.
fn returnedParameterSource(comptime use: []const u8) []const u8 {
    return
    \\pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0
    \\
    \\checked = |bytes, n| {
    \\    x = (n |> pad |> pad |> pad |> pad |> pad) + 0
    \\    if bytes.len() < x {
    \\        crash "too few bytes"
    \\    }
    \\    bytes
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    bytes = List.repeat(n.to_u8_wrap(), 98304)
    \\
    ++ "    " ++ use ++ "\n" ++
        \\    Ok({})
        \\}
    ;
}

test "issue 13702: a list a helper returns as it was given is not retained" {
    try expectInPlace(comptime returnedParameterSource(
        \\echo!(checked(bytes, n).set(1, 3)?.get(1)?.to_str())
    ));
}

test "issue 13702: a list a helper returns as it was given is retained when the caller reads it again" {
    try expectRetained(comptime returnedParameterSource(
        \\changed = checked(bytes, n).set(1, 3)?
        \\    echo!("${changed.get(1)?.to_str()}/${bytes.get(1)?.to_str()}")
    ));
}

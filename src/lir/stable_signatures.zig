//! Gives calls from code compiled with a stable procedure's body a version of
//! the procedure whose ownership signature ARC infers from that body.
//!
//! Code without a code key keeps its identity across an edit of a stable
//! procedure's body (`LIR.LirProcSpec.stable_signature`), so the signature it
//! calls through is the one the procedure's types determine: every argument
//! arrives owned and whole. Code with a code key is compiled again whenever
//! the body changes, so nothing keeps its calls to that signature. Where both
//! call one procedure, a caller with a code key would otherwise retain every
//! field of a record it passes, even one the body never reads (design.md
//! "Procedure Signatures And Edits").

const std = @import("std");
const base = @import("base");
const layout_mod = @import("layout");
const core = @import("lir_core");
const collections = @import("collections");
const BodyClone = @import("body_clone.zig");

const GuardedList = collections.GuardedList;

const LIR = core.LIR;
const LirStore = core.LirStore;
const Allocator = std.mem.Allocator;
const LirProcSpecId = LIR.LirProcSpecId;

/// Whether a caller with a code key can gain from a version of `proc` with an
/// inferred signature: the procedure is stable, no ABI fixes its signature,
/// and an argument holds ownership units for the signature to describe.
fn isSplittable(store: *const LirStore, layouts: *const layout_mod.Store, proc: *const LIR.LirProcSpec) bool {
    if (!proc.stable_signature or proc.body.get() == null or proc.abi != .roc or proc.hosted.get() != null) return false;
    const args = store.getLocalSpan(proc.args);
    for (0..args.len) |index| {
        if (layouts.layoutIsCounted(store.getLocal(GuardedList.at(args, index)).layout_idx)) return true;
    }
    return false;
}

/// Point every direct call that code with a code key makes of a stable
/// procedure at a version of the procedure with the same body and no fixed
/// signature.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) Allocator.Error!void {
    const proc_count = store.procSpecCount();
    var any = false;
    for (0..proc_count) |index| {
        if (isSplittable(store, layouts, store.getProcSpecImmediate(@fromBackingInt(@intCast(index))))) any = true;
    }
    if (!any) return;

    var scratch = BodyClone.AnalysisScratch.init(allocator);
    defer scratch.deinit();
    var versions = collections.DenseMap(LirProcSpecId, LirProcSpecId).init(allocator);
    defer versions.deinit();
    // A body cloned here has a code key as well, and its turn comes last.
    var index: usize = 0;
    while (index < store.procSpecCount()) : (index += 1) {
        const caller = store.getProcSpecImmediate(@fromBackingInt(@intCast(index)));
        if (caller.code_key == null) continue;
        const body = caller.body.get() orelse continue;
        var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, &scratch);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .assign_call) continue;
            const callee = stmt.assign_call.proc;
            const version = versions.get(callee) orelse version: {
                if (!isSplittable(store, layouts, store.getProcSpecImmediate(callee))) continue;
                const created = try BodyClone.cloneProc(store, callee, "inferred-signature");
                store.getProcSpecPtr(created).stable_signature = false;
                try versions.put(callee, created);
                break :version created;
            };
            store.getCFStmtPtr(stmt_id).assign_call.proc = version;
        }
    }
}

const TestProgram = struct {
    store: LirStore,
    layouts: layout_mod.Store,

    fn init() Allocator.Error!TestProgram {
        return .{ .store = LirStore.init(std.testing.allocator), .layouts = try layout_mod.Store.init(std.testing.allocator, base.target.TargetUsize.native) };
    }

    fn deinit(self: *TestProgram) void {
        self.layouts.deinit();
        self.store.deinit();
    }

    /// A procedure of one `arg`-layout parameter that calls `callee` with it,
    /// or returns when there is none. A procedure with a code key is one its
    /// identity names by site.
    fn proc(self: *TestProgram, arg: layout_mod.Idx, callee: ?LirProcSpecId, has_code_key: bool) Allocator.Error!LirProcSpecId {
        const param = try self.store.addLocal(.{ .layout_idx = arg });
        const result = try self.store.addLocal(.{ .layout_idx = .u64 });
        const ret = try self.store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const body = if (callee) |proc_id| try self.store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = proc_id,
            .args = try self.store.addLocalSpan(&.{param}),
            .next = ret,
        } }, .test_fixture) else try self.store.addCFStmt(.{ .assign_literal = .{
            .target = result,
            .value = .{ .i64_literal = .{ .value = 1, .layout_idx = .u64 } },
            .next = ret,
        } }, .test_fixture);
        return try self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
            .code_key = if (has_code_key) @splat(@intCast(self.store.procSpecCount() + 1)) else null,
            .args = try self.store.addLocalSpan(&.{param}),
            .frame_locals = try self.store.addLocalSpan(&.{ param, result }),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);
    }

    fn calleeOf(self: *const TestProgram, proc_id: LirProcSpecId) LirProcSpecId {
        return self.store.getCFStmt(self.store.getProcSpecImmediate(proc_id).body.get().?).assign_call.proc;
    }
};

test "code with a code key calls its own version of a stable procedure" {
    var program = try TestProgram.init();
    defer program.deinit();
    const inner = try program.proc(.str, null, true);
    const outer = try program.proc(.str, inner, true);
    for ([_]LirProcSpecId{ inner, outer }) |stable| program.store.getProcSpecPtr(stable).stable_signature = true;
    const keyed = try program.proc(.str, outer, true);
    const second_keyed = try program.proc(.str, outer, true);
    const named_by_code = try program.proc(.str, outer, false);

    try run(std.testing.allocator, &program.store, &program.layouts);

    // The caller whose identity names its code keeps the fixed signature.
    try std.testing.expectEqual(outer, program.calleeOf(named_by_code));
    try std.testing.expect(program.store.getProcSpecImmediate(outer).stable_signature);
    const version = program.calleeOf(keyed);
    try std.testing.expect(version != outer);
    try std.testing.expectEqual(version, program.calleeOf(second_keyed));
    const spec = program.store.getProcSpecImmediate(version);
    try std.testing.expect(!spec.stable_signature);
    try std.testing.expect(spec.code_key != null);
    try std.testing.expect(!std.meta.eql(spec.identity, program.store.getProcSpecImmediate(outer).identity));
    // Both versions call the version of `inner` whose signature follows its body.
    const inner_version = program.calleeOf(version);
    try std.testing.expect(inner_version != inner);
    try std.testing.expectEqual(inner_version, program.calleeOf(outer));
    try std.testing.expectEqual(@as(usize, 7), program.store.procSpecCount());
}

test "a stable procedure whose arguments hold nothing ARC counts keeps one version" {
    var program = try TestProgram.init();
    defer program.deinit();
    const stable = try program.proc(.u64, null, true);
    program.store.getProcSpecPtr(stable).stable_signature = true;
    const keyed = try program.proc(.u64, stable, true);
    // A value holding a demand hole is plain bytes to the procedure.
    const holes = try program.layouts.insertList(try program.layouts.insertLayout(layout_mod.Layout.hole()));
    const shaped = try program.proc(holes, null, true);
    program.store.getProcSpecPtr(shaped).stable_signature = true;
    const shaped_caller = try program.proc(.str, shaped, true);

    try run(std.testing.allocator, &program.store, &program.layouts);

    try std.testing.expectEqual(stable, program.calleeOf(keyed));
    try std.testing.expectEqual(shaped, program.calleeOf(shaped_caller));
    try std.testing.expectEqual(@as(usize, 4), program.store.procSpecCount());
}

//! Regression for https://github.com/roc-lang/roc/issues/13450: comparing two
//! `Crypto.SHA256.Digest` or `Crypto.BLAKE3.Digest` values must take time
//! independent of where the digests first differ. Their `is_eq` must therefore
//! reach no data-dependent control flow (no switch, loop or early exit), rather
//! than `List.is_eq`, which returns at the first differing byte.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\sha_digests_match : Crypto.SHA256.Digest, Crypto.SHA256.Digest -> Bool
    \\sha_digests_match = |a, b| a == b
    \\
    \\blake_digests_match : Crypto.BLAKE3.Digest, Crypto.BLAKE3.Digest -> Bool
    \\blake_digests_match = |a, b| a == b
    \\
    \\main! = |args| {
    \\    bytes = Str.inspect(args).to_utf8()
    \\    echo!(Str.inspect(sha_digests_match(Crypto.SHA256.hash(bytes), Crypto.SHA256.hash([]))))
    \\    echo!(Str.inspect(blake_digests_match(Crypto.BLAKE3.hash(bytes), Crypto.BLAKE3.hash([]))))
    \\    Ok({})
    \\}
;

/// Counts the data-dependent control-flow statements reachable from `start`,
/// following direct calls into their callees.
fn countBranching(
    store: *const lir.LirStore,
    start: lir.LIR.CFStmtId,
    visited_procs: *std.AutoHashMapUnmanaged(lir.LirProcSpecId, void),
) harness.LowerToLirHarnessError!usize {
    const gpa = std.testing.allocator;
    var seen: std.AutoHashMapUnmanaged(lir.LIR.CFStmtId, void) = .empty;
    defer seen.deinit(gpa);
    var work: std.ArrayList(lir.LIR.CFStmtId) = .empty;
    defer work.deinit(gpa);
    try work.append(gpa, start);

    var count: usize = 0;
    while (work.pop()) |id| {
        if ((try seen.getOrPut(gpa, id)).found_existing) continue;
        const stmt = store.getCFStmt(id);
        switch (stmt) {
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            => {
                std.debug.print("data-dependent control flow: {s}\n", .{@tagName(stmt)});
                count += 1;
            },
            .assign_call => |call| {
                if (!(try visited_procs.getOrPut(gpa, call.proc)).found_existing) {
                    const callee = store.getProcSpec(call.proc);
                    if (callee.body.get()) |body| count += try countBranching(store, body, visited_procs);
                }
            },
            .init_uninitialized,
            .assign_ref,
            .assign_literal,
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
            .expect_err,
            .dyn,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .ret,
            .crash,
            => {},
        }
        try lir.BodyClone.appendSuccessors(store, &work, id, gpa);
    }
    return count;
}

fn branchingInProc(store: *const lir.LirStore, proc_name: []const u8) harness.LowerToLirHarnessError!usize {
    for (store.getProcSpecs(), 0..) |proc, i| {
        const id: lir.LirProcSpecId = @fromBackingInt(@as(u32, @intCast(i)));
        const name = store.procDebugName(id) orelse continue;
        if (!std.mem.eql(u8, name, proc_name)) continue;

        var visited: std.AutoHashMapUnmanaged(lir.LirProcSpecId, void) = .empty;
        defer visited.deinit(std.testing.allocator);
        try visited.put(std.testing.allocator, id, {});
        return try countBranching(store, proc.body.get().?, &visited);
    }
    std.debug.print("no lowered proc named {s}\n", .{proc_name});
    return error.TestUnexpectedResult;
}

fn expectConstantTimeDigestEquality(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    try std.testing.expectEqual(@as(usize, 0), try branchingInProc(store, "sha_digests_match"));
    try std.testing.expectEqual(@as(usize, 0), try branchingInProc(store, "blake_digests_match"));
}

test "issue 13450: Digest.is_eq compares digests without data-dependent control flow" {
    try harness.expectLirInspection(app_body, expectConstantTimeDigestEquality);
}

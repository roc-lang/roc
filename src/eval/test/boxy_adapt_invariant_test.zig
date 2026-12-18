//! Tests that the Boxy runtime's `adapt` reports violated compiler invariants
//! in builds with runtime safety. A violated invariant crashes through the
//! host's `roc_crashed`, so these tests catch the crash at a setjmp boundary.

const std = @import("std");
const builtins = @import("builtins");
const boxy = @import("boxy_runtime");
const sljmp = @import("sljmp");

const testing = std.testing;
const RocOps = builtins.host_abi.RocOps;
const desc_mod = boxy.desc;
const compiled = boxy.compiled;

fn name(comptime text: []const u8) boxy.Name {
    // The id is a SHA-256 digest; computing one at compile time takes far
    // more branches than the default quota allows.
    @setEvalBranchQuota(200_000);
    return .{ .id = desc_mod.labelId(text), .len = text.len, .bytes = text.ptr };
}

/// A test host whose `roc_crashed` records the message and jumps back to the
/// boundary the test set.
const CrashHost = struct {
    test_env: builtins.utils.TestEnv,
    ops: RocOps,
    jmp_buf: sljmp.JmpBuf,
    message: std.ArrayList(u8),

    fn init(self: *CrashHost) void {
        self.test_env = .init(testing.allocator);
        self.ops = self.test_env.getOps().*;
        self.ops.roc_crashed = crashed;
        self.message = .empty;
    }

    fn deinit(self: *CrashHost) void {
        self.message.deinit(testing.allocator);
        self.test_env.deinit();
    }

    fn crashed(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const self: *CrashHost = @fieldParentPtr("ops", ops);
        self.message.appendSlice(testing.allocator, bytes[0..len]) catch @panic("out of memory recording a crash message");
        sljmp.longjmp(&self.jmp_buf, 1);
    }
};

test "adapting a box of a zero-sized payload into a box of a sized payload violates an invariant" {
    if (!std.debug.runtime_safety or !sljmp.supported) return error.SkipZigTest;
    var host: CrashHost = undefined;
    host.init();
    defer host.deinit();
    var descs: boxy.test_descs.Builder = .init(testing.allocator, .native);
    defer descs.deinit();

    const name_a = name("a");
    const name_missing = name("#Missing");
    const name_present = name("#Present");
    const optional_wide = descs.presenceSlot(&name_missing, &name_present, desc_mod.scalarDesc(.u64));
    // `Box({})` to `Box({ a ?: U64 })`: the source box holds no allocation.
    const empty = descs.record(&.{});
    const from = descs.box(empty);
    const to_payload = descs.record(&.{.{ .name = &name_a, .desc = optional_wide }});
    const to = descs.box(to_payload);
    const missing: desc_mod.AdaptPlan = .{ .kind = .missing, .count = 0, .discriminant = 0, .from = null, .to = optional_wide, .child = null, .entries = null };
    const fields = [_]desc_mod.AdaptField{
        .{ .to_offset = to_payload.fieldBySemanticIndex(0).offset, .from_offset = 0, .plan = &missing },
    };
    const record_plan: desc_mod.AdaptPlan = .{ .kind = .record, .count = fields.len, .discriminant = 0, .from = empty, .to = to_payload, .child = null, .entries = &fields };
    const plan: desc_mod.AdaptPlan = .{ .kind = .box, .count = 0, .discriminant = 0, .from = from, .to = to, .child = &record_plan, .entries = null };

    var source: usize = undefined;
    compiled.buildBox(empty, &source, @ptrCast(&source), &host.ops);
    try testing.expectEqual(@as(usize, 0), source);
    var target: usize = 0;
    if (sljmp.setjmp(&host.jmp_buf) == 0) {
        compiled.adapt(&plan, @ptrCast(&target), @ptrCast(&source), &host.ops);
        return error.TestUnexpectedResult;
    }
    try testing.expectEqualStrings("boxy runtime invariant violated: a box whose payload stores nothing was adapted into a box whose payload stores bytes", host.message.items);
    try testing.expectEqual(@as(usize, 0), target);
    try testing.expectEqual(@as(usize, 0), host.test_env.getAllocationCount());
}

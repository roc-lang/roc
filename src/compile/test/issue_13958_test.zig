//! Regression test for https://github.com/roc-lang/roc/issues/13958.
//!
//! A size build of a program that parses JSON must hold one copy of each of
//! the mutually recursive helpers that skip a JSON value, array, and object.
//! Two kinds of extra copy made those builds grow: an owning ownership variant
//! for the tail calls that pass a freshly trimmed string inside the group, and
//! a SpecConstr copy of the whole group for `json_value_kind`'s call with a
//! constant encoding, kept beside the original that other calls still need.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\Item : { id : U64, name : Str }
    \\
    \\main! = |args| {
    \\    text = Str.join_with(args, "")
    \\    parsed : Try(List(Item), _)
    \\    parsed = Json.parse(text)
    \\    count = match parsed {
    \\        Ok(items) => items.len()
    \\        Err(_) => 0
    \\    }
    \\    echo!(count.to_str())
    \\    Ok({})
    \\}
;

const skip_helpers = [_][]const u8{
    "Builtin.Encoding.Json.skip_json_value",
    "Builtin.Encoding.Json.skip_json_array",
    "Builtin.Encoding.Json.skip_json_object",
};

fn expectOneCopyOfEachSkipHelper(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    for (skip_helpers) |helper| {
        var copies: usize = 0;
        for (0..store.procSpecCount()) |index| {
            const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const name = store.procDebugName(proc_id) orelse continue;
            if (std.mem.eql(u8, name, helper)) copies += 1;
        }
        std.testing.expectEqual(@as(usize, 1), copies) catch {
            std.log.err("issue 13958: a size build holds {d} copies of {s}", .{ copies, helper });
            return error.TestUnexpectedResult;
        };
    }
}

test "issue 13958: a size build holds one copy of each JSON skip helper" {
    try harness.expectLirInspectionWithOptions(app_body, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .optimized_lir = true,
    }, expectOneCopyOfEachSkipHelper);
}

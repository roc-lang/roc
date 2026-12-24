//! A size build holds one copy of each member of a mutually recursive group.
//!
//! `skip_value`, `skip_list`, and `skip_record` skip one value of a small text
//! format by calling each other. Two separate rules keep each of them single.
//! `skip_value` tail-calls the other two with a freshly trimmed string, so
//! ownership inference makes their base versions own that argument instead of
//! adding an owning variant of the group. `main!` calls `skip_value` with the
//! constant `Strict` and also with a choice read from the program's
//! arguments, so SpecConstr keeps only the original group, because a copy for
//! `Strict` would not replace it.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\Commas : [Strict, Trailing]
    \\
    \\skip_value : Commas, Str -> Try(Str, [Invalid])
    \\skip_value = |commas, raw| {
    \\    trimmed = raw.trim_start()
    \\    if trimmed.starts_with("{") {
    \\        skip_record(commas, trimmed)
    \\    } else if trimmed.starts_with("[") {
    \\        skip_list(commas, trimmed)
    \\    } else if trimmed.starts_with("0") {
    \\        Ok(trimmed.drop_prefix("0").trim_start())
    \\    } else {
    \\        Err(Invalid)
    \\    }
    \\}
    \\
    \\skip_record : Commas, Str -> Try(Str, [Invalid])
    \\skip_record = |commas, raw| {
    \\    var $rest = raw.drop_prefix("{").trim_start()
    \\    if $rest.starts_with("}") {
    \\        return Ok($rest.drop_prefix("}").trim_start())
    \\    }
    \\    while True {
    \\        if !$rest.starts_with("k:") {
    \\            return Err(Invalid)
    \\        }
    \\        after_value = skip_value(commas, $rest.drop_prefix("k:"))?
    \\        if after_value.starts_with("}") {
    \\            return Ok(after_value.drop_prefix("}").trim_start())
    \\        }
    \\        if !after_value.starts_with(",") {
    \\            return Err(Invalid)
    \\        }
    \\        after_comma = after_value.drop_prefix(",").trim_start()
    \\        if after_comma.starts_with("}") {
    \\            return match commas {
    \\                Strict => Err(Invalid)
    \\                Trailing => Ok(after_comma.drop_prefix("}").trim_start())
    \\            }
    \\        }
    \\        $rest = after_comma
    \\    }
    \\}
    \\
    \\skip_list : Commas, Str -> Try(Str, [Invalid])
    \\skip_list = |commas, raw| {
    \\    var $rest = raw.drop_prefix("[").trim_start()
    \\    if $rest.starts_with("]") {
    \\        return Ok($rest.drop_prefix("]").trim_start())
    \\    }
    \\    while True {
    \\        after_value = skip_value(commas, $rest)?
    \\        if after_value.starts_with("]") {
    \\            return Ok(after_value.drop_prefix("]").trim_start())
    \\        }
    \\        if !after_value.starts_with(",") {
    \\            return Err(Invalid)
    \\        }
    \\        after_comma = after_value.drop_prefix(",").trim_start()
    \\        if after_comma.starts_with("]") {
    \\            return match commas {
    \\                Strict => Err(Invalid)
    \\                Trailing => Ok(after_comma.drop_prefix("]").trim_start())
    \\            }
    \\        }
    \\        $rest = after_comma
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    text = Str.join_with(args, "")
    \\    commas = if args.len() > 2 Trailing else Strict
    \\    strict = skip_value(Strict, text) ?? "invalid"
    \\    chosen = skip_value(commas, text) ?? "invalid"
    \\    echo!(strict)
    \\    echo!(chosen)
    \\    Ok({})
    \\}
;

const group = [_][]const u8{ "skip_value", "skip_list", "skip_record" };

fn expectOneCopyOfEachMember(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
    var copies: [group.len]usize = @splat(0);
    for (0..store.procSpecCount()) |index| {
        const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const name = store.procDebugName(proc_id) orelse continue;
        const member_name = if (std.mem.lastIndexOfScalar(u8, name, '.')) |dot| name[dot + 1 ..] else name;
        for (group, &copies) |member, *count| {
            if (std.mem.eql(u8, member_name, member)) count.* += 1;
        }
    }
    try std.testing.expectEqualSlices(usize, &.{ 1, 1, 1 }, &copies);
}

test "a size build holds one copy of each member of a mutually recursive group" {
    try harness.expectLirInspectionWithOptions(app_body, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .optimized_lir = true,
    }, expectOneCopyOfEachMember);
}

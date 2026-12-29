//! A size build holds one copy of each member of a mutually recursive group.
//!
//! Two separate rules keep the members single, and each has its own program
//! here. In the first, `main!` calls `skip_value` with the constant `Strict`
//! and also with a choice read from the program's arguments. SpecConstr keeps
//! only the original group, because a copy for `Strict` would not replace it.
//!
//! In the second, `ping` and `pong` only read their string, but each
//! tail-calls the other with a freshly made one, while `main!` keeps using the
//! string it passes them. Ownership inference makes their base versions own
//! that argument instead of adding an owning variant of each.

const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const constant_argument_app =
    \\Commas : [Strict, Trailing]
    \\
    \\skip_value : Commas, Str -> Try(Str, [Invalid])
    \\skip_value = |commas, raw| {
    \\    var $trimmed = raw.trim_start()
    \\    while $trimmed.starts_with("-") {
    \\        $trimmed = $trimmed.drop_prefix("-").trim_start()
    \\    }
    \\    trimmed = $trimmed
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

const fresh_argument_app =
    \\ping : Str, U64, U64 -> U64
    \\ping = |text, steps, sum| {
    \\    var $total = sum
    \\    var $left = steps
    \\    while $left > 0 {
    \\        $total = $total + text.count_utf8_bytes()
    \\        $left = $left - 1
    \\    }
    \\    if steps == 0 {
    \\        $total
    \\    } else {
    \\        pong($total.to_str(), steps - 1, $total)
    \\    }
    \\}
    \\
    \\pong : Str, U64, U64 -> U64
    \\pong = |text, steps, sum| {
    \\    var $total = sum
    \\    var $left = steps
    \\    while $left > 0 {
    \\        $total = $total + text.count_utf8_bytes()
    \\        $left = $left - 1
    \\    }
    \\    if steps == 0 {
    \\        $total
    \\    } else {
    \\        ping($total.to_str(), steps - 1, $total)
    \\    }
    \\}
    \\
    \\main! = |args| {
    \\    text = Str.join_with(args, "")
    \\    first = ping(text, args.len(), 0)
    \\    second = pong(text, 3, first)
    \\    echo!(second.to_str())
    \\    echo!(text)
    \\    Ok({})
    \\}
;

fn expectOneCopyOfEach(comptime members: []const []const u8) fn (*const lir.LirStore, *const layout.Store) harness.LowerToLirHarnessError!void {
    return struct {
        fn check(store: *const lir.LirStore, _: *const layout.Store) harness.LowerToLirHarnessError!void {
            for (members) |member| {
                var copies: usize = 0;
                for (0..store.procSpecCount()) |index| {
                    const proc_id: lir.LIR.LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
                    const name = store.procDebugName(proc_id) orelse continue;
                    if (std.mem.eql(u8, name, member)) copies += 1;
                }
                std.testing.expectEqual(@as(usize, 1), copies) catch |err| {
                    std.debug.print("a size build holds {d} copies of {s}\n", .{ copies, member });
                    return err;
                };
            }
        }
    }.check;
}

test "a size build holds one copy of a recursive group called with a constant argument" {
    try harness.expectLirInspectionWithOptions(constant_argument_app, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .optimized_lir = true,
    }, expectOneCopyOfEach(&.{ "skip_value", "skip_list", "skip_record" }));
}

test "a size build holds one copy of a recursive group that passes itself fresh values" {
    try harness.expectLirInspectionWithOptions(fresh_argument_app, .{
        .inline_mode = .wrappers,
        .spec_constr_clone_inlining = .all_calls,
        .spec_constr_call_pattern_copies = .replacing_original,
        .optimized_lir = true,
    }, expectOneCopyOfEach(&.{ "ping", "pong" }));
}

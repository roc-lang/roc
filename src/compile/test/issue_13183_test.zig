//! Regression tests for https://github.com/roc-lang/roc/issues/13183.
//!
//! Monotype specialization does each piece of work once. A body that only
//! passes a value of a closed type along costs the same however many
//! components that type has, and reusing an existing specialization looks it
//! up in the specialization table once. Both are pinned by the deterministic
//! work counters lowering reports, never by time.
const std = @import("std");
const postcheck = @import("postcheck");
const harness = @import("lower_to_lir_harness.zig");

const Diagnostics = postcheck.Monotype.Lower.Diagnostics;

fn lower(app_body: []const u8) harness.LowerToLirHarnessError!Diagnostics {
    var diagnostics: Diagnostics = .{};
    try harness.expectLowersToLirWithOptions(app_body, .{
        .monotype_only = true,
        .monotype_diagnostics_out = &diagnostics,
    });
    return diagnostics;
}

/// `functions` functions that each take and return a closed record without
/// reading it. Each of the record's `fields` fields has a closed type of its
/// own, so the type has a number of components proportional to `fields`.
fn passThroughApp(comptime fields: usize, comptime functions: usize) []const u8 {
    comptime {
        @setEvalBranchQuota(100_000);
        var src: []const u8 = "Wide : { ";
        for (0..fields) |i| {
            src = src ++ std.fmt.comptimePrint("field_{d} : {{ inner_{d} : U64 }}, ", .{ i, i });
        }
        src = src ++ "}\n\n";
        for (0..functions) |i| {
            src = src ++ std.fmt.comptimePrint("pass_{d} : Wide -> Wide\npass_{d} = |wide| wide\n\n", .{ i, i });
        }
        src = src ++ "main! = |args| {\n    v0 = { ";
        for (0..fields) |i| {
            src = src ++ std.fmt.comptimePrint("field_{d}: {{ inner_{d}: args.len() }}, ", .{ i, i });
        }
        src = src ++ "}\n";
        for (0..functions) |i| {
            src = src ++ std.fmt.comptimePrint("    v{d} = pass_{d}(v{d})\n", .{ i + 1, i, i });
        }
        return src ++ std.fmt.comptimePrint("    echo!(v{d}.field_0.inner_0.to_str())\n    Ok({{}})\n}}\n", .{functions});
    }
}

/// Checked type components that lowering instantiates structurally for four
/// more pass-through functions, and the calls to them, when the record has
/// `fields` fields.
fn componentsForFourMoreFunctions(comptime fields: usize) harness.LowerToLirHarnessError!u64 {
    const four = try lower(comptime passThroughApp(fields, 4));
    const eight = try lower(comptime passThroughApp(fields, 8));
    return eight.body.checked_node_cache_misses - four.body.checked_node_cache_misses;
}

test "issue 13183: a body passing a closed type along does not walk the type's components" {
    const narrow = try componentsForFourMoreFunctions(4);
    const wide = try componentsForFourMoreFunctions(16);
    if (wide > narrow) {
        std.debug.print(
            "four more pass-through functions instantiated {d} checked type components for a 4-field closed record and {d} for a 16-field one\n",
            .{ narrow, wide },
        );
        return error.ClosedTypeWalkedAgainPerBody;
    }
}

/// `callers` functions that each call the same specialization of `shared`.
fn sharedCalleeApp(comptime callers: usize) []const u8 {
    comptime {
        @setEvalBranchQuota(100_000);
        var src: []const u8 = "shared : U64 -> U64\nshared = |n| if n == 0 1 else n * 3\n\n";
        for (0..callers) |i| {
            src = src ++ std.fmt.comptimePrint("caller_{d} : U64 -> U64\ncaller_{d} = |n| shared(n + {d})\n\n", .{ i, i, i });
        }
        src = src ++ "main! = |args| {\n    v0 = args.len()\n";
        for (0..callers) |i| {
            src = src ++ std.fmt.comptimePrint("    v{d} = caller_{d}(v{d})\n", .{ i + 1, i, i });
        }
        return src ++ std.fmt.comptimePrint("    echo!(v{d}.to_str())\n    Ok({{}})\n}}\n", .{callers});
    }
}

test "issue 13183: reusing a specialization looks it up once" {
    const four = try lower(comptime sharedCalleeApp(4));
    const eight = try lower(comptime sharedCalleeApp(8));
    // Each further caller is a new specialization, whose lookup finds an
    // empty bucket, and reuses the one specialization of `shared`, whose
    // lookup examines that single candidate.
    const more_callers = 4;
    const candidates = eight.specialization.template_lookup_candidates - four.specialization.template_lookup_candidates;
    if (candidates > more_callers) {
        std.debug.print(
            "{d} more reuses of one specialization examined {d} lookup candidates\n",
            .{ more_callers, candidates },
        );
        return error.SpecializationLookedUpMoreThanOnce;
    }
}

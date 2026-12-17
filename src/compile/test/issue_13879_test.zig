//! Regression test for https://github.com/roc-lang/roc/issues/13879.
//!
//! A derived record parser's code grows with the record's field count at the
//! rate of a hand-written positional parser over the same format: each added
//! field costs at most twice the lowered statements a hand-written field read
//! (call the field parser, match its `Try`, keep the value) costs.
const std = @import("std");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

const format =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_u64 : Format, State -> Try({ value : U64, rest : State }, [FormatError])
    \\    parse_u64 = |_, state|
    \\        match state {
    \\            Key(_) => Ok({ value: 1, rest: state })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            Key(name) => Ok(TryField({ name, rest: Done }))
    \\            Done => Ok(Done(Done))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Key(Str), Done]
    \\
    \\
;

const main =
    \\
    \\main! = |args| {
    \\    match parse_rec(Key(Str.join_with(args, ""))) {
    \\        Ok(_) => echo!("ok")
    \\        Err(_) => echo!("err")
    \\    }
    \\    Ok({})
    \\}
;

fn recordType(comptime field_count: usize) []const u8 {
    var fields: []const u8 = "";
    for (0..field_count) |index| {
        const separator = if (index == 0) "" else ", ";
        fields = fields ++ std.fmt.comptimePrint("{s}f{d} : U64", .{ separator, index });
    }
    return "Rec : { " ++ fields ++ " }\n\n" ++
        "parse_rec : State -> Try({ value : Rec, rest : State }, [FormatError])\n";
}

fn derivedApp(comptime field_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    return format ++ recordType(field_count) ++
        "parse_rec = Rec.parser_for(Format.Default)\n" ++ main;
}

fn handWrittenApp(comptime field_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    var body: []const u8 = "parse_rec = |s0| {\n";
    var values: []const u8 = "";
    for (0..field_count) |index| {
        body = body ++ std.fmt.comptimePrint(
            "    r{d} = Format.parse_u64(Format.Default, s{d})?\n    s{d} = r{d}.rest\n",
            .{ index, index, index + 1, index },
        );
        const separator = if (index == 0) "" else ", ";
        values = values ++ std.fmt.comptimePrint("{s}f{d}: r{d}.value", .{ separator, index, index });
    }
    body = body ++ std.fmt.comptimePrint("    Ok({{ value: {{ {s} }}, rest: s{d} }})\n}}\n", .{ values, field_count });
    return format ++ recordType(field_count) ++ body ++ main;
}

var measured_statements: usize = 0;

/// Count the reachable statements of every procedure in the lowered program.
fn countStatements(lowered: *const lir.CheckedPipeline.LoweredProgram) harness.LowerToLirHarnessError!void {
    const store = &lowered.lir_result.store;
    var statements: usize = 0;
    for (store.getProcSpecs()) |proc| {
        var walk = try lir.BodyClone.ReachableStmts.init(store, proc.body.get() orelse continue);
        defer walk.deinit();
        while (try walk.next()) |_| statements += 1;
    }
    measured_statements = statements;
}

fn statementsOf(app_body: []const u8) harness.LowerToLirHarnessError!usize {
    try harness.runLoweredInspection(app_body, .{}, countStatements);
    return measured_statements;
}

test "issue 13879: a derived record parser's code grows per field like a hand-written parser's" {
    const small = 4;
    const large = 8;
    const derived_small = try statementsOf(comptime derivedApp(small));
    const derived_large = try statementsOf(comptime derivedApp(large));
    const hand_small = try statementsOf(comptime handWrittenApp(small));
    const hand_large = try statementsOf(comptime handWrittenApp(large));

    try std.testing.expect(hand_large > hand_small);
    const added_fields = large - small;
    const derived_per_field = (derived_large -| derived_small) / added_fields;
    const hand_per_field = (hand_large - hand_small) / added_fields;
    if (derived_per_field > 2 * hand_per_field) {
        std.debug.print("lowered statements per field: derived {d} ({d} to {d}), hand-written {d} ({d} to {d})\n", .{
            derived_per_field,
            derived_small,
            derived_large,
            hand_per_field,
            hand_small,
            hand_large,
        });
        return error.DerivedParserGrewFasterThanHandWritten;
    }
}

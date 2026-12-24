//! Regression test for https://github.com/roc-lang/roc/issues/13879.
//!
//! A derived record codec's code grows with the record's field count at the
//! rate of a hand-written codec over the same format: each added field costs
//! a derived parser at most twice the lowered statements a hand-written field
//! read (call the field parser, match its `Try`, keep the value) costs, and a
//! derived encoder at most twice what a hand-written field write costs.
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

const parser_main =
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
        "parse_rec = Rec.parser_for(Format.Default)\n" ++ parser_main;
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
    return format ++ recordType(field_count) ++ body ++ parser_main;
}

const encoder_format =
    \\Format := [Default].{
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, err)
    \\    encode_record_start = |state, _| Ok({ container: {}, rest: state })
    \\
    \\    encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, err)
    \\    encode_record_field = |_, state, name| Ok({ container: {}, rest: state + name.count_utf8_bytes() })
    \\
    \\    encode_record_end : {}, U64 -> Try(U64, err)
    \\    encode_record_end = |_, state| Ok(state)
    \\
    \\    encode_u64 : U64, U64 -> Try(U64, [Zero])
    \\    encode_u64 = |value, state| if value == 0 { Err(Zero) } else { Ok(state + value) }
    \\}
    \\
    \\
;

fn encoderRecordType(comptime field_count: usize) []const u8 {
    var fields: []const u8 = "";
    for (0..field_count) |index| {
        const separator = if (index == 0) "" else ", ";
        fields = fields ++ std.fmt.comptimePrint("{s}f{d} : U64", .{ separator, index });
    }
    return "Rec : { " ++ fields ++ " }\n\n" ++
        "encode_rec : Rec, U64 -> Try(U64, [Zero])\n";
}

fn encoderMain(comptime field_count: usize) []const u8 {
    var values: []const u8 = "";
    for (0..field_count) |index| {
        const separator = if (index == 0) "" else ", ";
        values = values ++ std.fmt.comptimePrint("{s}f{d}: List.len(args) + {d}", .{ separator, index, index });
    }
    return "\nmain! = |args| {\n" ++
        "    match encode_rec({ " ++ values ++ " }, 0) {\n" ++
        "        Ok(n) => echo!(n.to_str())\n" ++
        "        Err(_) => echo!(\"err\")\n" ++
        "    }\n" ++
        "    Ok({})\n" ++
        "}\n";
}

fn derivedEncoderApp(comptime field_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    var sample: []const u8 = "";
    for (0..field_count) |index| {
        const separator = if (index == 0) "" else ", ";
        sample = sample ++ std.fmt.comptimePrint("{s}f{d}: 0", .{ separator, index });
    }
    return encoder_format ++
        \\encoder_of : shape -> (shape, U64 -> Try(U64, err))
        \\    where [shape.encoder_for : Format -> (shape, U64 -> Try(U64, err))]
        \\encoder_of = |_| {
        \\    Shape : shape
        \\    Shape.encoder_for(Format.Default)
        \\}
        \\
        \\
    ++ encoderRecordType(field_count) ++
        "encode_rec = encoder_of({ " ++ sample ++ " })\n" ++ encoderMain(field_count);
}

fn handWrittenEncoderApp(comptime field_count: usize) []const u8 {
    @setEvalBranchQuota(100_000);
    var body: []const u8 = std.fmt.comptimePrint("encode_rec = |rec, s0| {{\n    p0 = Format.encode_record_start(s0, {d})?\n", .{field_count});
    for (0..field_count) |index| {
        body = body ++ std.fmt.comptimePrint(
            "    q{d} = Format.encode_record_field(p{d}.container, p{d}.rest, \"f{d}\")?\n    p{d} = {{ container: q{d}.container, rest: Format.encode_u64(rec.f{d}, q{d}.rest)? }}\n",
            .{ index, index, index, index, index + 1, index, index, index },
        );
    }
    body = body ++ std.fmt.comptimePrint("    Format.encode_record_end(p{d}.container, p{d}.rest)\n}}\n", .{ field_count, field_count });
    return encoder_format ++ encoderRecordType(field_count) ++ body ++ encoderMain(field_count);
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

const PerField = struct {
    derived: usize,
    hand_written: usize,
};

/// The lowered statements one more field adds, from 4 to 8 fields, to the
/// derived and to the hand-written app.
fn perField(comptime derived: fn (comptime usize) []const u8, comptime hand_written: fn (comptime usize) []const u8) harness.LowerToLirHarnessError!PerField {
    const small = 4;
    const large = 8;
    const derived_small = try statementsOf(comptime derived(small));
    const derived_large = try statementsOf(comptime derived(large));
    const hand_small = try statementsOf(comptime hand_written(small));
    const hand_large = try statementsOf(comptime hand_written(large));
    try std.testing.expect(hand_large > hand_small);
    const added_fields = large - small;
    return .{
        .derived = (derived_large -| derived_small) / added_fields,
        .hand_written = (hand_large - hand_small) / added_fields,
    };
}

test "issue 13879: a derived record parser's code grows per field like a hand-written parser's" {
    const cost = try perField(derivedApp, handWrittenApp);
    if (cost.derived > 2 * cost.hand_written) {
        std.debug.print("lowered statements per field: derived parser {d}, hand-written parser {d}\n", .{ cost.derived, cost.hand_written });
        return error.DerivedParserGrewFasterThanHandWritten;
    }
}

test "issue 13879: a derived record encoder's code grows per field like a hand-written encoder's" {
    const cost = try perField(derivedEncoderApp, handWrittenEncoderApp);
    if (cost.derived > 2 * cost.hand_written) {
        std.debug.print("lowered statements per field: derived encoder {d}, hand-written encoder {d}\n", .{ cost.derived, cost.hand_written });
        return error.DerivedEncoderGrewFasterThanHandWritten;
    }
}

//! A derivable-method requirement whose signature no derived method has is
//! reported, and the rejected call lowers to a checked runtime error under
//! both lowering strategies. So does a call of a derived method through its
//! type name whose argument was rejected.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "a rejected derived encoder_for signature lowers under both strategies" {
    const source =
        \\stamp : r -> Str where [r.encoder_for : Str -> {}]
        \\stamp = |_| "ok"
        \\
        \\main! = |_args| {
        \\    echo!(stamp({}))
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .boxy });
}

test "a rejected derived parser_for signature lowers under both strategies" {
    const source =
        \\make : {} -> p where [p.parser_for : {} -> p]
        \\make = |_| {
        \\    P : p
        \\    P.parser_for({})
        \\}
        \\
        \\main! = |_args| {
        \\    record : { a : U64 }
        \\    record = make({})
        \\    echo!(record.a.to_str())
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Missing Method", .specialization_strategy = .boxy });
}

test "a builtin type's derived codec method called with a rejected argument lowers under both strategies" {
    const source =
        \\main! = |_args| {
        \\    encode = U64.encoder_for(Nope.Default)
        \\    parse = List.parser_for(Nope.Default)
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Undeclared Type", .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Undeclared Type", .specialization_strategy = .boxy });
}

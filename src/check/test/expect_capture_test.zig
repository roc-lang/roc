//! A diagrammed top-level `expect` checks exactly as the expect written in
//! source does (design.md "Expect Failure Diagrams").
const TestEnv = @import("TestEnv.zig");

const config =
    \\Config := { name : Str, retries : U8 ?? 3 }
    \\
    \\describe : Config -> Str
    \\describe = |c| c.name
    \\
    \\label : Str
    \\label = "a"
    \\
;

test "a captured record literal is checked against the nominal record its position expects" {
    var env = try TestEnv.initDiagrammed("Test", config ++
        \\expect describe({ name: label }) == "a"
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "a captured record literal its position rejects is reported as the literal's own mismatch" {
    var env = try TestEnv.initDiagrammed("Test", config ++
        \\expect describe({ name: label, extra: label }) == "a"
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "a diagrammed expect whose body is not a Bool is reported as the expect's requirement" {
    var env = try TestEnv.initDiagrammed("Test",
        \\n : U8
        \\n = 3
        \\
        \\expect n
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "This `expect` statement must evaluate to a `Bool`");
}

test "a captured operand of the wrong type is reported once, where it is written" {
    var env = try TestEnv.initDiagrammed("Test",
        \\n : U8
        \\n = 3
        \\
        \\expect n + "a" == 3
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "This string literal is being used where a non-string type is needed.");
}

test "a captured number literal operation takes the type of what it is compared to" {
    var env = try TestEnv.initDiagrammed("Test",
        \\n : U8
        \\n = 3
        \\
        \\total = |a, b| a + b
        \\
        \\expect total(1, 2) == n
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "an equality its operands' type does not support is reported in a diagrammed expect" {
    var env = try TestEnv.initDiagrammed("Test",
        \\x = Ok("hello")
        \\y = Validate(|n| n > 0)
        \\result = if True { x } else { y }
        \\
        \\expect result == result
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Does Not Support Equality");
}

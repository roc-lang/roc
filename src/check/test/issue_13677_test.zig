//! Regression tests for issue 13677.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13677
//
// A top-level destructure `Ok(ids) = ...` with no annotation, whose body is a
// `Try` returned by `List.map_try`, type-checks cleanly: the bare `Ok` pattern
// matches the `Try` result, and `ids` gets the `Ok` payload's type.

test "issue 13677: unannotated top-level Ok destructure of map_try result" {
    var test_env = try TestEnv.init("Test",
        \\str = "1234,5678,9012"
        \\
        \\Ok(ids) = str.split_on(",").map_try(U64.from_str)
        \\
        \\result = ids
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "List(U64)");
}

test "issue 13677: unannotated top-level Ok destructure of a separately bound map_try result" {
    var test_env = try TestEnv.init("Test",
        \\str = "1234,5678,9012"
        \\
        \\maybe_ids = str.split_on(",").map_try(U64.from_str)
        \\
        \\Ok(ids) = maybe_ids
        \\
        \\result = ids
    );
    defer test_env.deinit();
    try test_env.assertDefType("result", "List(U64)");
}

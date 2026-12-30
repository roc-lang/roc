//! Regression for https://github.com/roc-lang/roc/issues/14889.
//! A derived `is_eq` or `to_hash` needs every component of its type to support
//! that method, including the requirements in a component method's own `where`
//! clause. `List` and `Try` have both methods only when their arguments do, so
//! a type holding a `List` of functions can be neither compared nor hashed, and
//! checking reports that just as it does for a function held directly.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const testing = std.testing;

test "issue 14889: derived is_eq rejects a function field" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : (U64 -> U64) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: |a| a }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Does Not Support Equality");
}

test "issue 14889: derived is_eq accepts a List of comparable elements" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : List(U64) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: [1] }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 14889: derived is_eq rejects a List of functions" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : List(U64 -> U64) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: [|a| a] }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Does Not Support Equality");
}

test "issue 14889: derived is_eq rejects a Try of a function" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : Try(U64 -> U64, Str) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: Ok(|a| a) }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Does Not Support Equality");
}

test "issue 14889: derived is_eq rejects a List of boxes" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : List(Box(U64)) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: [Box.box(1)] }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try testing.expectEqual(1, try env.typeProblemCount());
}

test "issue 14889: derived is_eq rejects a List of a nominal without is_eq" {
    var env = try TestEnv.init("Test",
        \\N := [Mk]
        \\
        \\W :: { f0 : List(N) }.{
        \\    is_eq : _
        \\}
        \\
        \\x : W
        \\x = { f0: [N.Mk] }
        \\
        \\main = x == x
    );
    defer env.deinit();

    try testing.expectEqual(1, try env.typeProblemCount());
}

test "issue 14889: derived to_hash rejects a List of functions" {
    var env = try TestEnv.init("Test",
        \\W :: { f0 : List(U64 -> U64) }.{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\x : W
        \\x = { f0: [|a| a] }
        \\
        \\main = |hasher| x.to_hash(hasher)
    );
    defer env.deinit();

    try env.assertOneTypeError("Missing Method");
}

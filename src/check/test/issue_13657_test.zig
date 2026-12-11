//! Regression tests for https://github.com/roc-lang/roc/issues/13657.
//!
//! A record pattern's `..rest` binder has the type of the record's remaining
//! fields, so its type is always a record row. Using the binder as a number,
//! a string or a function is a type mismatch, and checking reports it.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

fn expectTypeError(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Repro", source);
    defer env.deinit();

    try std.testing.expect(try env.typeProblemCount() >= 1);
}

test "issue 13657 - a record rest binder matched against a number literal is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f = |{ a, ..r }| match r {
        \\    307 => a
        \\    _ => 0
        \\}
    );
}

test "issue 13657 - a record rest binder used in arithmetic is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f = |{ ..r }| r + 1
    );
}

test "issue 13657 - a record rest binder compared with a string is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f = |{ ..r }| r == "x"
    );
}

test "issue 13657 - a record rest binder in a list with a string is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\g = |{ ..rest }| [rest, "x"]
    );
}

test "issue 13657 - a record rest binder matched against a number in a match arm beside a string arm is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f = |v| match v {
        \\    { ..r } => match r {
        \\        1 => 0
        \\    }
        \\    "b" => 0
        \\}
    );
}

test "issue 13657 - a record rest binder called as a function is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f = |{ ..r }| r(0)
    );
}

test "issue 13657 - an annotation's record row variable passed as a number is a type error" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f : { a : I64, ..r }, r -> I64
        \\f = |rec, _| rec.a
        \\
        \\g = |x| f(x, 5)
    );
}

test "issue 13657 - a plain annotated type variable used as a record's rest is a type error in its definition" {
    try expectTypeError(
        \\Repro :: [].{}
        \\
        \\f : a -> a
        \\f = |x| {
        \\    h = |{ ..r }| [r, x]
        \\    _ = h
        \\    x
        \\}
    );
}

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Repro", source);
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 13657 - a record rest binder is the record of the other fields" {
    try expectNoErrors(
        \\Repro :: [].{}
        \\
        \\remove_name = |person|
        \\    match person {
        \\        { name, ..rest } => Pair(name, rest)
        \\    }
        \\
        \\answer = remove_name({ name: "Sam", age: 32 })
        \\
        \\greeting = |{ name, ..rest }| Str.concat(name, rest.nickname)
    );
}

test "issue 13657 - an annotated record rest binder returns the annotation's row" {
    try expectNoErrors(
        \\Repro :: [].{}
        \\
        \\f : { a : I64, ..r } -> r
        \\f = |{ a: _, ..r }| r
        \\
        \\x = f({ a: 1, b: "x" })
    );
}

test "issue 13657 - a method on an open record dispatches to a nominal record" {
    try expectNoErrors(
        \\Repro :: [].{}
        \\
        \\Customer := { id : U64, name : Str }.{
        \\    is_eq : Customer, Customer -> Bool
        \\    is_eq = |a, b| a.id == b.id
        \\}
        \\
        \\same_account : { id : U64, ..others }, { id : U64, ..others } -> Bool where [others.is_eq : others, others -> Bool]
        \\same_account = |a, b| a.id == b.id and a == b
        \\
        \\x = same_account({ id: 1, name: "Sam" }, { id: 1, name: "Sam" })
        \\y = same_account(Customer.{ id: 1, name: "Sam" }, Customer.{ id: 1, name: "Samantha" })
    );
}

test "issue 13657 - an annotated record row stays a record row through aliases, nominals and local destructures" {
    try expectNoErrors(
        \\Repro :: [].{}
        \\
        \\Ext(r) : { a : I64, ..r }
        \\
        \\via_alias : Ext(b) -> b
        \\via_alias = |{ a: _, ..rest }| rest
        \\
        \\Wrap(r) := { a : I64, ..r }
        \\
        \\via_nominal : Wrap(b) -> I64
        \\via_nominal = |Wrap.({ a, ..rest })| {
        \\    _ = rest
        \\    a
        \\}
        \\
        \\in_body : { a : I64, ..r } -> r
        \\in_body = |rec| {
        \\    { a: _, ..rest } = rec
        \\    rest
        \\}
        \\
        \\local_fn : { a : I64, ..r } -> { a : I64, ..r }
        \\local_fn = |rec| {
        \\    g = |{ a: _, ..rest }| rest
        \\    _ = g(rec)
        \\    rec
        \\}
        \\
        \\x = via_alias({ a: 1, b: "x" })
        \\y = via_nominal(Wrap.({ a: 1, b: "x" }))
        \\z = in_body({ a: 1, b: "x" })
        \\w = local_fn({ a: 1, b: "x" })
    );
}

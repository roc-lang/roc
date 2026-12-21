//! Tests for a non-exhaustive nominal tag union meeting a plain tag union.
//!
//! A value of a nominal type whose tag list ends with `..` may become a plain
//! tag union only when that union's tag row is still open: its tags must be
//! ones the declaration lists, and its tail becomes the listed tags it lacks
//! followed by the tags the declaration does not list yet, which no match
//! closes. A union a `match` or pattern closed has exactly the tags it
//! handles, so it refuses such a value, and adding a tag to the declaration
//! never turns an accepted program into a rejected one. Each route a value can
//! take into a plain union is pinned below on its rejected and accepted sides.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

const refusal = "is declared non-exhaustive: its tag list ends with";

test "non-exhaustive rows - an unannotated match without a default refuses the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result = describe(origin)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "`_` branch");
}

test "non-exhaustive rows - an unannotated match with a default accepts the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\    _ => 3
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result : U64
        \\result = describe(origin)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - an exhaustive declaration still fits a match without a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result : U64
        \\result = describe(origin)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a match naming every listed tag refuses the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ListSort, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\    ListSort => 3
        \\}
        \\
        \\result = describe(Origin.ListSort)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - a match naming a tag the declaration lacks refuses the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    Other => 2
        \\    _ => 3
        \\}
        \\
        \\result = describe(Origin.ListMap)
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "non-exhaustive rows - a function passed to List.map refuses the type without a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\origins : List(Origin)
        \\origins = [ListMap, IterMap]
        \\
        \\result = List.map(origins, describe)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - a function passed to List.map accepts the type with a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    _ => 2
        \\}
        \\
        \\origins : List(Origin)
        \\origins = [ListMap, IterMap]
        \\
        \\result : List(U64)
        \\result = List.map(origins, describe)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a record field refuses the type without a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |r| match r.origin {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result = describe({ origin: origin })
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - a record field accepts the type with a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |r| match r.origin {
        \\    ListMap => 1
        \\    _ => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result : U64
        \\result = describe({ origin: origin })
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a tag payload refuses the type without a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |t| match t {
        \\    Ok(ListMap) => 1
        \\    Ok(IterMap) => 2
        \\    Err(_) => 3
        \\}
        \\
        \\found : Try(Origin, Str)
        \\found = Ok(ListMap)
        \\
        \\result = describe(found)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - a tag payload accepts the type with a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |t| match t {
        \\    Ok(ListMap) => 1
        \\    Ok(_) => 2
        \\    Err(_) => 3
        \\}
        \\
        \\found : Try(Origin, Str)
        \\found = Ok(ListMap)
        \\
        \\result : U64
        \\result = describe(found)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - an alias of the type refuses a match without a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\Source : Origin
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\source : Source
        \\source = ListMap
        \\
        \\result = describe(source)
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - an alias of the type accepts a match with a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\Source : Origin
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    _ => 2
        \\}
        \\
        \\source : Source
        \\source = ListMap
        \\
        \\result : U64
        \\result = describe(source)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a closed plain annotation refuses the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe : [ListMap, IterMap] -> U64
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\result = describe(Origin.ListMap)
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "non-exhaustive rows - an annotation naming the type accepts it" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe : Origin -> U64
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    _ => 2
        \\}
        \\
        \\result = describe(Origin.ListMap)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a lambda parameter pattern refuses the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, ..]
        \\
        \\describe = |ListMap| 1
        \\
        \\result = describe(Origin.ListMap)
    );
    defer env.deinit();
    try env.assertHasTypeError("Type Mismatch");
}

test "non-exhaustive rows - a returned value flows back into a match as the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\keep = |o, flag| if flag o else ListMap
        \\
        \\origin : Origin
        \\origin = IterMap
        \\
        \\result = match keep(origin, True) {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Non Exhaustive Match", "is declared non-exhaustive");
}

test "non-exhaustive rows - a returned value accepts a match with a default" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\keep = |o, flag| if flag o else ListMap
        \\
        \\origin : Origin
        \\origin = IterMap
        \\
        \\result : U64
        \\result = match keep(origin, True) {
        \\    ListMap => 1
        \\    _ => 2
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - unqualified constructions still become the type" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\first : Origin
        \\first = ListMap
        \\
        \\pick : Bool -> Origin
        \\pick = |flag| if flag ListMap else IterMap
        \\
        \\wrapped : Try(Origin, Str)
        \\wrapped = Ok(IterMap)
        \\
        \\held : { origin : Origin }
        \\held = { origin: ListMap }
        \\
        \\result = [first, pick(True)]
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertLastDefType("List(Origin)");
}

test "non-exhaustive rows - a construction naming a tag the declaration lacks is refused" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\first : Origin
        \\first = Other
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "non-exhaustive rows - a refused construction keeps the tags it was written with" {
    var env = try TestEnv.init("Test",
        \\Origin := [ListMap, IterMap, ListSort, ..]
        \\
        \\pick : Bool -> Origin
        \\pick = |flag| if flag ListMap else Other
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", "[Other]");
}

test "non-exhaustive rows - a construction whose payload a match closed becomes the type" {
    var env = try TestEnv.init("Test",
        \\Event := [Click([Left, Right]), Key(Str), ..]
        \\
        \\make : Bool -> Event
        \\make = |flag| {
        \\    button = if flag Left else Right
        \\    _count = match button {
        \\        Left => 1
        \\        Right => 2
        \\    }
        \\    event = Click(button)
        \\    event
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - a value a match closed refuses the type" {
    var env = try TestEnv.init("Test",
        \\Event := [Click([Left, Right]), Key(Str), ..]
        \\
        \\make : Bool -> Event
        \\make = |flag| {
        \\    event = if flag Click(Left) else Key("k")
        \\    _count = match event {
        \\        Click(_) => 1
        \\        Key(_) => 2
        \\    }
        \\    event
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - a value a match with a default left open becomes the type" {
    var env = try TestEnv.init("Test",
        \\Event := [Click([Left, Right]), Key(Str), ..]
        \\
        \\make : Bool -> Event
        \\make = |flag| {
        \\    event = if flag Click(Left) else Key("k")
        \\    _count = match event {
        \\        Click(_) => 1
        \\        _ => 2
        \\    }
        \\    event
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "non-exhaustive rows - an imported type refuses a match without a default" {
    var lib_env = try TestEnv.init("Lib",
        \\module [Origin]
        \\
        \\Origin := [ListMap, IterMap, ..]
    );
    defer lib_env.deinit();

    var main_env = try TestEnv.initWithImport("Main",
        \\import Lib exposing [Origin]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result = describe(origin)
    , "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

test "non-exhaustive rows - an imported type accepts a match with a default" {
    var lib_env = try TestEnv.init("Lib",
        \\module [Origin]
        \\
        \\Origin := [ListMap, IterMap, ..]
    );
    defer lib_env.deinit();

    var main_env = try TestEnv.initWithImport("Main",
        \\import Lib exposing [Origin]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    _ => 2
        \\}
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result : U64
        \\result = describe(origin)
    , "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertNoErrors();
}

test "non-exhaustive rows - an imported function's match refuses the type" {
    var lib_env = try TestEnv.init("Lib",
        \\module [Origin, describe]
        \\
        \\Origin := [ListMap, IterMap, ..]
        \\
        \\describe = |o| match o {
        \\    ListMap => 1
        \\    IterMap => 2
        \\}
    );
    defer lib_env.deinit();

    var main_env = try TestEnv.initWithImport("Main",
        \\import Lib exposing [Origin, describe]
        \\
        \\origin : Origin
        \\origin = ListMap
        \\
        \\result = describe(origin)
    , "Lib", &lib_env);
    defer main_env.deinit();
    try main_env.assertOneTypeProblemMsgContains("Type Mismatch", refusal);
}

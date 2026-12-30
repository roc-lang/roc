//! Regression tests for https://github.com/roc-lang/roc/issues/14280: a
//! `match` on a `for` loop's item waits for the pending `iter`/`next` method
//! choice that decides the item's row (design.md "Exhaustiveness Waits For
//! Pending Method Choices"), so a comparison of the item is held on that open
//! row. When the function's boundary judges the match and closes the row,
//! that comparison's requirement on the payload must be decided before the
//! function generalizes, so it becomes a requirement of the function's scheme
//! rather than an unresolved `==` reported at the payload.

const TestEnv = @import("./TestEnv.zig");

test "issue 14280: comparing a for item whose match waited for the loop's method choice" {
    var test_env = try TestEnv.init("Test",
        \\levels = |line| {
        \\    for entry in line {
        \\        match entry {
        \\            Some(x) => {
        \\                _y = x
        \\            }
        \\            None => {}
        \\        }
        \\        _b = entry == entry
        \\    }
        \\    line
        \\}
        \\
        \\later = 1
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// The issue's program: a later definition uses the function at a concrete
// type, which supplies the payload's `is_eq`.
test "issue 14280: an annotated use of a function comparing for items after a waiting match" {
    var test_env = try TestEnv.init("Test",
        \\f : List({ level : [Some(U8), None] }) -> List([Some(U8), None])
        \\f = |line| l1(line)
        \\
        \\l1 = |line| {
        \\    var $result = []
        \\    for entry in line {
        \\        $result = $result.append(
        \\            match entry.level {
        \\                None => None
        \\                Some(x) => Some(x)
        \\            },
        \\        )
        \\    }
        \\    for previous in line {
        \\        if previous.level == None {
        \\            $result = $result.append(None)
        \\        }
        \\    }
        \\    $result
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// An inner lambda's boundary judges the waiting match the same way.
test "issue 14280: comparing a for item inside an inner lambda after a waiting match" {
    var test_env = try TestEnv.init("Test",
        \\outer = |lines| {
        \\    lines.map(|line| {
        \\        for entry in line {
        \\            match entry {
        \\                Some(x) => {
        \\                    _y = x
        \\                }
        \\                None => {}
        \\            }
        \\            _b = entry == entry
        \\        }
        \\        line
        \\    })
        \\}
        \\
        \\later = 1
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// The payload's `is_eq` is a requirement of the function's scheme, so a use
// whose payload cannot be compared is rejected at that use.
test "issue 14280: a use whose for item payload cannot be compared is rejected at the use" {
    var test_env = try TestEnv.init("Test",
        \\levels = |line| {
        \\    for entry in line {
        \\        match entry {
        \\            Some(x) => {
        \\                _y = x
        \\            }
        \\            None => {}
        \\        }
        \\        _b = entry == entry
        \\    }
        \\    line
        \\}
        \\
        \\bad = levels([Some(|n| n + 1.U8)])
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Does Not Support Equality");
}

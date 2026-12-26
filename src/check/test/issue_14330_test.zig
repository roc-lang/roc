//! Regression tests for https://github.com/roc-lang/roc/issues/14330.
//!
//! Checking finishes when the body of a custom format's `encode_str` requires
//! an encoder that itself requires `encode_str`, and then reports exactly the
//! errors the program has.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

/// Allocations one check may make. Checking a program of this size takes about
/// two thousand, so a check that needs this many is not converging. Bounding
/// the work makes such a check fail instead of running forever.
const max_allocations = 20_000;

/// A module checked with at most `max_allocations` allocations. An arena backs
/// the check so that abandoning it partway through releases everything.
const BoundedCheck = struct {
    arena: std.heap.ArenaAllocator,
    bounded: std.testing.FailingAllocator,
    env: TestEnv,

    fn init(self: *BoundedCheck, source: []const u8) (TestEnv.TestEnvError || error{CheckingDidNotFinish})!void {
        self.arena = std.heap.ArenaAllocator.init(std.testing.allocator);
        errdefer self.arena.deinit();
        self.bounded = std.testing.FailingAllocator.init(self.arena.allocator(), .{ .fail_index = max_allocations });
        self.env = TestEnv.initWithAllocator(self.bounded.allocator(), "Test", source) catch |err| {
            if (self.bounded.has_induced_failure) {
                std.debug.print("checking did not finish within {d} allocations\n", .{max_allocations});
                return error.CheckingDidNotFinish;
            }
            return err;
        };
    }

    fn deinit(self: *BoundedCheck) void {
        self.env.deinit();
        self.arena.deinit();
    }
};

test "issue 14330: a recursive function encoding a record inside encode_str reports its type mismatches" {
    // The recursive call passes a record where `encoder_of` takes a `value`,
    // and the body of `encode_str` ends in a declaration rather than a `Try`.
    const source =
        \\make : a -> {}
        \\make = |_x| {
        \\    Fmt := [Default].{
        \\        rename_field : Fmt, Str -> Str
        \\        rename_field = |_, name| name
        \\
        \\        encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_field = |_, state, _| Ok({ container: {}, rest: state })
        \\
        \\        encode_record_end = |_, state| Ok(state)
        \\
        \\        encode_str : Str, s -> Try(s, [Nested])
        \\            where [s.encoder_for : Fmt -> (s, s -> Try(s, [Nested]))]
        \\        encode_str = |_value, _state| {
        \\            _empty : List(a)
        \\            _empty = []
        \\            encoder_of : value -> (value, { name : Str } -> Try({ name : Str }, [Nested]))
        \\                where [value.encoder_for : Fmt -> (value, { name : Str } -> Try({ name : Str }, [Nested]))]
        \\            encoder_of = |_sample| encoder_of({ name: "" })
        \\        }
        \\    }
        \\}
        \\
        \\main! = |_args| Ok({})
    ;

    var check: BoundedCheck = undefined;
    try check.init(source);
    defer check.deinit();

    try check.env.assertTypeErrorTitles(&.{ "Type Mismatch", "Type Mismatch" });
}

test "issue 14330: encode_str that encodes a Str with its own generic state checks cleanly" {
    const source =
        \\Fmt := [Default].{
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        S : Str
        \\        if text == "" Ok(state) else (S.encoder_for(Fmt.Default))("", state)
        \\    }
        \\}
        \\
        \\expect Fmt.encode_str("a", {}) == Ok({})
        \\
        \\main! = |_| Ok({})
    ;

    var check: BoundedCheck = undefined;
    try check.init(source);
    defer check.deinit();

    try check.env.assertNoErrors();
}

test "issue 14330: encode_str that encodes a Str with an ever larger state is rejected" {
    // Each call needs `encode_str` at a larger state type, so no finite set of
    // instantiations covers the program.
    const source =
        \\Fmt := [Default].{
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        S : Str
        \\        _ = (S.encoder_for(Fmt.Default))(text, [state])
        \\        Ok(state)
        \\    }
        \\}
        \\
        \\expect Fmt.encode_str("a", {}) == Ok({})
        \\
        \\main! = |_| Ok({})
    ;

    var check: BoundedCheck = undefined;
    try check.init(source);
    defer check.deinit();

    try std.testing.expect(try check.env.typeProblemCount() > 0);
}

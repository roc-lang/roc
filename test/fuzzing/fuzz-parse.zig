//! Note: Compiling the fuzz tests requires llvm and does not currently work in our nix shell on all systems.
//!
//! To run:
//!  1. zig build build-fuzz-parse
//!  2. zig build run-snapshot-tool -- --fuzz-corpus /tmp/corpus
//!  3. ./zig-out/AFLplusplus/bin/afl-fuzz -i /tmp/corpus -o /tmp/parse-out/ zig-out/bin/fuzz-parse
//!
//! Other afl commands also available in `./zig-out/AFLplusplus/bin`

const std = @import("std");
const build_options = @import("build_options");
const fmt = @import("fmt");

/// Hook for AFL++ to initialize the fuzz test environment.
pub export fn zig_fuzz_init() void {}

/// Hook for AFL++ to run the fuzz test.
pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// todo
pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    // We reinitialize the gpa on every loop of the fuzzer.
    // This enables the gpa to do leak checking on each iteration.
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        _ = build_options.debugGpaOk(gpa_impl.deinit());
    }
    const gpa = gpa_impl.allocator();

    const input = buf[0..@intCast(len)];

    // The formatter refuses input with tokenizer errors other than misplaced
    // carriage returns, and input with parse errors (`error.ParsingFailed`,
    // `error.ParseFailed`), rather than rewriting it from a lossy recovery
    // tree. Everything it does format must keep its meaning.
    const result = fmt.moduleFmtsStablePreservingAst(gpa, input, debug) catch |err|
        switch (err) {
            error.ParseFailed, error.ParsingFailed => {
                // No issue. Just bad input we couldn't parse, or that the
                // formatter deliberately refuses to rewrite.
                return;
            },
            error.SecondParseFailed => {
                @panic("Parsing of formatter output failed");
            },
            error.FormattingNotStable => {
                @panic("Formatting not stable");
            },
            error.CommentsNotPreserved => {
                @panic("Formatting did not preserve comments");
            },
            error.AstChanged => {
                @panic("Formatting changed the parse tree");
            },
            error.StringContentChanged => {
                @panic("Formatting changed string literal content");
            },
            error.TrailingWhitespace => {
                @panic("Formatting left trailing whitespace outside a multiline string");
            },
            error.GroupingsDeepened => {
                @panic("Formatting nested grouping parentheses more deeply than the input");
            },
            else => {
                std.debug.panic("Unexpected error: {any}", .{err});
            },
        };
    gpa.free(result);
}

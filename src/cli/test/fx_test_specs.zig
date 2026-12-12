//! Shared test specifications for fx platform tests.
//!
//! This module defines IO specs for all fx platform tests that can be run
//! using the --test mode. The shared IO-spec matrix is owned by the parallel
//! CLI platform runner.
//!
//! IO Spec Format: "0<stdin|1>stdout|2>stderr" (pipe-separated)
//! - 0<text: stdin input
//! - 1>text: expected stdout output
//! - 2>text: expected stderr output

/// Test specification with a roc file path and expected IO spec
pub const TestSpec = struct {
    /// Path to the roc file (relative to project root)
    roc_file: []const u8,
    /// IO spec for --test mode
    io_spec: []const u8,
    /// Stderr substrings expected during build-only cross-compilation.
    expected_build_stderr_contains: []const []const u8 = &.{},
    /// Optional description of what the test verifies
    description: []const u8 = "",
    /// Skip this test on Windows (usually due to dev backend limitations)
    skip_on_windows: bool = false,
    /// Skip this test unconditionally. Use sparingly and link to the tracking
    /// issue/comment that documents the underlying bug.
    skip: bool = false,
};

/// Regression coverage for #9401: boxed erased callables must use the same
/// payload ABI and RC/drop semantics when they are created by Roc, created by
/// the host, passed to the host, stored by the host, and returned to Roc.
/// Kept outside `io_spec_tests` so the explicit Zig tests can run this narrow
/// host-boundary fixture independently for interpreter and dev backends.
pub const host_boxed_fn_boundary_test = TestSpec{
    .roc_file = "test/fx/host_boxed_fn_boundary.roc",
    .io_spec = "1>primitive: 42|1>nested record: 39|1>recursive tree: 42|1>host returns boxed capture: 42|1>host consumes primitive: 42|1>host consumes nested record: 40|1>host consumes recursive tree: 43|1>host consumes boxed capture: 15|1>host roundtrip: 42|1>host declines reuse: 42|1>host consumes reuse: 42|1>host store: 42|1>drops primitive=1 nested_record=1 nested_str=1 recursive_tree=1 tree_child_boxes=4 boxed_capture=1 transition_outer=1 transition_inner=1 transition_nonnull=1",
    .description = "Regression test: Boxed erased callables across the host boundary in both directions",
};

/// Repro for https://github.com/roc-lang/roc/issues/12266: a stream whose
/// state owns a host box is released at the loop exit whether the `for!` loop
/// runs to the end or is left with `break`, for both a named and an inline
/// stream, on every backend.
pub const loop_break_release_test = TestSpec{
    .roc_file = "test/fx/loop_break_release.roc",
    .io_spec = "1>named, runs to the end: released|1>named, break at 3: released|1>inline, runs to the end: released|1>inline, break at 3: released",
    .description = "Regression test: a stream left with break is released at the loop exit (issue #12266)",
};

/// The host walks the stack from a hosted call with call frame information
/// alone, through the Roc frames that made the call, back to its own call
/// into Roc: every function the backends emit has an unwind entry.
pub const unwind_through_roc_test = TestSpec{
    .roc_file = "test/fx/unwind_through_roc.roc",
    .io_spec = "1>unwound through Roc to the host",
    .description = "Call frame information covers every Roc frame between the host's call into Roc and a hosted call",
};

/// A value one successor of a branch never reads is released where that
/// successor begins: an `if` arm, the exit of a `for` over a list, and the
/// exit of a `while` whose body held the last use.
pub const branch_entry_release_test = TestSpec{
    .roc_file = "test/fx/branch_entry_release.roc",
    .io_spec = "1>if arm: released|1>list loop: released|1>while body: released",
    .description = "Regression test: a value a branch never reads is released at the branch entry",
};

/// A value both arms of a conditional produce reaches the code after it
/// through a join parameter, and is released right after that code's last
/// read of it rather than at the next branch or the function's return.
pub const join_param_release_test = TestSpec{
    .roc_file = "test/fx/join_param_release.roc",
    .io_spec = "1>first 1: released|1>second 1: released",
    .description = "Regression test: a join parameter is released right after the join body's last read",
};

/// A field of a record is released right after its last read while the
/// record is still read afterwards, for its other field or, after inlining
/// places the read at its use, for a number.
pub const record_field_release_test = TestSpec{
    .roc_file = "test/fx/record_field_release.roc",
    .io_spec = "1>first 1: released|1>second 1: released|1>captured 1: released|1>tag 50|1>for_loop first 4: released|1>for_loop second 1: released",
    .description = "Regression test: a record's field is released right after its last read, not at the record's last read",
};

/// A returned record that stores a value both directly and inside a nested
/// record keeps the nested record's other fields.
pub const result_shares_nested_part_test = TestSpec{
    .roc_file = "test/fx/result_shares_nested_part.roc",
    .io_spec = "1>{ name: \"Sam+1+2+3\", rival: \"Sam+1+2\", tag: (\"Sam+1+2+3\", \"level 3\") }|1>{ a: { x: 1, y: 2 }, b: 100, c: { p: { x: 1, y: 2 }, q: 7 } }|1>{ a: { x: 0, y: 0 }, b: 0, c: { p: { x: 1, y: 2 }, q: 7 } }",
    .description = "Regression test: a returned record stores a value directly and inside a nested record",
};

/// A tail call that passes a constant list for an argument keeps the count of
/// the list the caller passed.
pub const constant_loop_argument_test = TestSpec{
    .roc_file = "test/fx/constant_loop_argument.roc",
    .io_spec = "1>[7, 8] [7, 8, 100] [57, 60]|1>[0] [0, 100] [57, 60]|1>long enough to be on the heap 7",
    .description = "Regression test: a tail call with a constant argument keeps the reference count of the caller's argument",
};

/// A loop whose only operation on its list is `append_le_bytes_to`: the
/// promoter guards each append with a word of slack and runs it unchecked,
/// so the bytes must match a byte-at-a-time construction across growth.
pub const le_bytes_append_loop_test = TestSpec{
    .roc_file = "test/fx/le_bytes_append_loop.roc",
    .io_spec = "1>count 1: len 300 same|1>count 2: len 600 same|1>count 3: len 900 same|1>count 4: len 1200 same|1>count 5: len 1500 same|1>count 6: len 1800 same|1>count 7: len 2100 same|1>count 8: len 2400 same",
    .description = "A promoted byte-append loop matches a byte-at-a-time construction",
};

/// Repro for https://github.com/roc-lang/roc/issues/12196: a list literal and
/// `List.with_capacity` built on cold paths in different functions.
pub const issue_12196_cold_list_builds_test = TestSpec{
    .roc_file = "test/fx/issue_12196_cold_list_builds.roc",
    .io_spec = "0<abcde|1>2 0",
    .description = "Regression test: cold-path list literal and List.with_capacity share a builtin",
};

/// Repro for https://github.com/roc-lang/roc/issues/12328: a field taken out of
/// a dying record and passed to a function's owned variant, which takes a
/// field out of its argument in turn, is released exactly once.
pub const take_binding_alias_owned_variant_test = TestSpec{
    .roc_file = "test/fx/take_binding_alias_owned_variant.roc",
    .io_spec = "0<abcdef|1>once: 197|1>looped: 603",
    .description = "Regression test: a taken field passed to an owned variant is released exactly once",
};

/// The slow arms of the LLVM backend's inline list fast paths: a byte append
/// into a unique list with and without a spare word of capacity, and a
/// reserve with and without the spare already there.
pub const inline_list_slow_arms_test = TestSpec{
    .roc_file = "test/fx/inline_list_slow_arms.roc",
    .io_spec = "0<abcde|1>219 12112725369229970337 50 17131679588414959641",
    .description = "Inline list fast paths and their builtin slow arms leave the same bytes",
};

/// Regression test for https://github.com/roc-lang/roc/issues/13026: a helper
/// whose loop precedes the only read of a known tag gives the same results
/// and effects in the same order whether the loop is inline or factored out.
pub const issue_13026_shared_prefix_test = TestSpec{
    .roc_file = "test/fx/issue_13026_shared_prefix.roc",
    .io_spec = "0<abcde|1>combined start 5|1>combined loop 28249|1>combined start 6|1>combined loop 599797|1>combined start 7|1>combined loop 7|1>factored start 5|1>factored loop 28249|1>factored start 6|1>factored loop 599797|1>factored start 7|1>factored loop 7|1>628059 628059",
    .description = "Regression test: a shared tag-independent prefix keeps results and effect order",
};

/// All fx platform tests that can be run with --test mode IO specs.
/// These tests work with cross-compilation because they only test
/// the compiled binary's IO behavior, not build-time features.
pub const io_spec_tests = [_]TestSpec{
    .{
        .roc_file = "test/fx/callable_iterator_result_host_round_trip.roc",
        .io_spec = "1>boxed function: 12 12|1>boxed unannotated function: 23 24|1>boxed function returning an adapter: 34 45|1>boxed function capturing an iterator: 12 6|1>boxed function taking an iterator: 23 7|1>boxed function consuming an iterator: 23 8|1>boxed function returning a record: 143 153|1>boxed function returning a tag: 12 7|1>boxed function returning a function: 12 12|1>boxed function returning nested iterators: 1203 0|1>boxed function returning a stream: 12 12|1>functions in a boxed record: 13 13|1>function in a boxed tag: 12 4|1>held function joins a local one: 12 9|1>held nominal function joins a local one: 12 9|1>boxed functions in a boxed list: 1204 0|1>local box: 12 52|1>unboxed function joins a local one: 12 8|1>two boxes join: 12 8|1>local box returning a chain: 39 39|1>local box returning a function: 12 12|1>local box taking an iterator: 23 34|1>local box returning a stream: 12 12|1>list of functions: 1204 0|1>list pattern of functions: 12 4|1>mapped list of functions: 1223 0|1>iterator of functions: 1203 0|1>function through a generic: 12 12|1>record of a function through a generic: 123 123|1>tuple of a function through a generic: 123 123|1>tag of a function through a generic: 12 5|1>nominal of a function through a generic: 12 12|1>function taking a function: 12 12|1>function default: 12 9|1>iterator of functions mapped to results: 1203 0|1>iterator of functions filtered: 12 0|1>iterator of functions folded: 1203 1203|1>iterator of iterators mapped: 1203 0|1>iterator of records mapped: 1203 0",
        .description = "Functions and iterator items whose types hold produced iterators cross boxes, containers, generics, adapters and the host, then run",
    },
    .{
        .roc_file = "test/fx/control_flow_iterator_join_host_round_trip.roc",
        .io_spec = "1>match held first: 34 34 9 9|1>match produced first: 34 34 9 9|1>match as loop iterable: 34 34 9 9|1>match guard: 34 6 9 9|1>match tuple: 34 9 34 9|1>match try payload: 7 7 8 8|1>try default: 7 7 9 9|1>if held first: 34 9 34 9|1>if produced first: 34 9 34 9|1>nested held inside: 34 7 8 7|1>nested produced inside: 34 8 7 34|1>three tiers: 34 89 9 89|1>statement block branch: 34 6 9 9|1>adapter over join: 23 23 8 8|1>concat of joins: 734 78 98 98|1>join in list: 34 9 9 9|1>join in record: 341 92 92 92|1>reassigned in branch: 341 92 92 92|1>early return held: 34 34 9 9|1>early return produced: 34 9 7 9|1>early return two produced: 34 89 9 89|1>early return top level: 34 9 9 9|1>stream join: 12 9 34 9|1>nominal match: 12 9 12 9|1>nominal nested: 12 7 12 7|1>nominal early return: 12 9 12 9|1>nominal list items: 1209 0 1209 0|1>nominal across functions: 12 9 12 9",
        .description = "Control-flow joins and early returns of a host-held public iterator, bare or inside a nominal, with a produced one iterate both sides",
    },
    .{
        .roc_file = "test/fx/record_literal_iterator_field_host_round_trip.roc",
        .io_spec = "1>list literal: 123|1>adapter chain: 34|1>bound record: 45|1>bound list: 67|1>through a function: 89|1>two fields: 12 tagged|1>nested: 34 2|1>tag payload: 56|1>list of records: 1204|1>stream: 78|1>custom: 123|1>long chain: 199|1>nested iterators: 1203",
        .description = "Record literals with unpinned field kinds keep their iterator fields through a hosted Box(a) round trip",
    },
    .{
        .roc_file = "test/fx/issue_12953_host_held_state.roc",
        .io_spec = "1>a label long enough to live on the heap rather than inline: 35",
        .description = "A boxed app state whose fields hold functions survives a host round trip (issue #12953)",
    },
    .{
        .roc_file = "test/fx/host_constant_boxed_iter_stream.roc",
        .io_spec = "1>[1, 2, 3]|1>[4, 5]|1>[93]|1>[93]",
        .description = "Constant boxed iterators and streams survive storage and host round trips (issue #12887)",
    },
    .{
        .roc_file = "test/fx/host_release_boxed_iter_stream.roc",
        .io_spec = "0<abcdefghijklmnopqrstuvwxyz0123456789|1>drops primitive=2 nested_record=0 nested_str=0 recursive_tree=0 tree_child_boxes=0 boxed_capture=0 transition_outer=0 transition_inner=0 transition_nonnull=0",
        .description = "Host release destroys boxed iterator and stream captures exactly once (issue #12887)",
    },
    .{
        .roc_file = "test/fx/host_boxed_iter_stream_boundary.roc",
        .io_spec = "0<abcdefghijklmnopqrstuvwxyz0123456789|1>iter 36 36|1>stream 36 36",
        .description = "Boxed iterators and streams retain captured state across a shared host round trip (issue #12887)",
    },
    .{
        .roc_file = "test/fx/boxy_boxable_field_take.roc",
        .io_spec = "0<seed|1>unique: seed tag 2|1>shared: seed kept tag 1 seed kept tag 2|1>items only: 2|1>tag only: seed taken tag|1>nested: seed inner/1 1|1>payload: 3 0|1>plain: seed plain 2",
        .description = "Generic functions move fields and tag payloads out of slots that are recursion boxes, releasing the boxes",
    },
    .{
        .roc_file = "test/fx/pattern_in_parentheses.roc",
        .io_spec = "1>parameter: 6|1>branch: 1 14|1>loop: 6|1>top level: 9",
        .description = "A single pattern in parentheses is just that pattern",
    },
    .{
        .roc_file = "test/fx/var_reassign_in_nested_block_expr.roc",
        .io_spec = "1>in_call_arg: 8|1>in_operand: 9|1>in_record: 8|1>bound_first: 8|1>constant: 8|1>branch_constant: 9|1>list_constant: 3|1>zero_call: 1|1>zero_operand: 1|1>zero_record: 0|1>statement: 8|1>loop: 5|1>list: 3|1>left|1>right|1>ordered: 23|1>early: 7",
        .description = "Nested mutable variable versions remain in scope through operands and compile-time evaluation (issue #11821)",
    },
    // Basic effectful function tests
    .{
        .roc_file = "test/fx/app.roc",
        .io_spec = "0<abc|1>Hello from stdout!|1>Line 1 to stdout|2>Line 2 to stderr|1>Line 3 to stdout|2>Error from stderr!|1>Crypto hashes ok",
        .description = "Basic effectful functions: Stdout.line!, Stderr.line!",
    },
    .{
        .roc_file = "test/fx/phantom_capability_parameter.roc",
        .io_spec = "1>41",
        .description = "Repro for issue 10770: a nominal's phantom parameter survives a call boundary",
    },
    .{
        .roc_file = "test/fx/issue_10843_nested_nominal_digest.roc",
        .io_spec = "1>0",
        .description = "Regression test: deeply nested parameterized nominals do not bypass the Monotype digest cache (issue #10843)",
    },
    .{
        .roc_file = "test/fx/subdir/app.roc",
        .io_spec = "1>Hello from stdout!|1>Line 1 to stdout|2>Line 2 to stderr|1>Line 3 to stdout|2>Error from stderr!",
        .description = "Relative paths starting with ..",
    },

    // Stdin tests
    .{
        .roc_file = "test/fx/stdin_to_stdout.roc",
        .io_spec = "0<test input|1>test input",
        .description = "Stdin to stdout passthrough",
    },
    .{
        .roc_file = "test/fx/stdin_echo.roc",
        .io_spec = "0<hello world|1>hello world",
        .description = "Stdin echo",
    },
    .{
        .roc_file = "test/fx/stdin_test.roc",
        .io_spec = "1>Before stdin|0<user input|1>After stdin",
        .description = "Stdin with output before and after",
    },
    .{
        .roc_file = "test/fx/stdin_simple.roc",
        .io_spec = "0<simple test|2>simple test",
        .description = "Stdin to stderr",
    },
    .{
        .roc_file = "test/fx/spec_constr_single_pass_blocks.roc",
        .io_spec = "0<left|1>outer|1>inner|1>after-inner|1>prefix|1>left|1>shared|1>result: 32|0<right|1>outer|1>inner|1>after-inner|1>prefix|1>right|1>shared|1>result: 80|0<stop|1>outer|1>inner|1>after-inner|1>prefix|1>early|1>result: 99",
        .description = "SpecConstr single-pass blocks retain strict effects, recursive captures, shared branch continuations, and early returns",
    },
    .{
        .roc_file = "test/fx/parallel_fusion.roc",
        .io_spec = "0<|1>0|0<a|1>0|0<abcd|1>12",
        .description = "Fused numeric iterator continuations execute empty, singleton, and repeated iterations",
    },

    // Match expression tests
    .{
        .roc_file = "test/fx/match_str_return.roc",
        .io_spec = "1>0",
        .description = "Match expressions with string returns",
    },
    .{
        .roc_file = "test/fx/match_with_wildcard.roc",
        .io_spec = "1>0",
        .description = "Wildcard patterns in match expressions",
    },

    // Opaque type tests
    .{
        .roc_file = "test/fx/opaque_with_method.roc",
        .io_spec = "1>My favourite color is Red",
        .description = "Opaque type with attached method",
    },
    .{
        .roc_file = "test/fx/test_issue9034.roc",
        .io_spec = "1>test",
        .description = "Platform-exposed opaque types in type annotations (issue #9034)",
    },

    // Language feature tests
    .{
        .roc_file = "test/fx/question_mark_operator.roc",
        .io_spec = "1>hello",
        .description = "Question mark operator for error propagation",
    },
    .{
        .roc_file = "test/fx/numeric_fold.roc",
        .io_spec = "1>Sum: 15.0",
        .description = "List.fold with numeric accumulators",
    },
    .{
        .roc_file = "test/fx/runtime_dec_to_u8_wrap.roc",
        .io_spec = "0<72623859790382856|1>[56, 1, 1]",
        .description = "Regression test: wrapping Dec-to-integer conversion in runtime code (issue #10626)",
    },
    .{
        .roc_file = "test/fx/runtime_dec_to_int_wrap_widths.roc",
        .io_spec = "0<3|1>widths: 3 3 3 3 3 3 3 3 3 3|1>trunc: 3 -3 -3|1>wide: 11553255926290448384 30000000000000000000 0",
        .description = "Every runtime Dec-to-integer width recovers the whole part and truncates toward zero; all but I128 wrap past the destination range",
    },
    .{
        .roc_file = "test/fx/runtime_conversion_exact_widths.roc",
        .io_spec = "0<3|1>int: 3 3|1>frac: 3 3.0|1>signed: -3",
        .description = "Conversions defined for every source value agree across backends",
    },
    .{
        .roc_file = "test/fx/runtime_conversion_wrap_widths.roc",
        .io_spec = "0<3|1>small: 3 3|1>negative: 65533|1>big: 44 44",
        .description = "Wrapping conversions sign-extend a negative source and reduce modulo the destination range",
    },
    .{
        .roc_file = "test/fx/runtime_conversion_try_widths.roc",
        .io_spec = "0<3|1>fits: 3 3|1>past i8: out of range 150|1>past u8: out of range|1>from f64: 4 out of range",
        .description = "Fallible conversions return an error when the value does not fit the destination",
    },
    .{
        .roc_file = "test/fx/runtime_conversion_trunc_widths.roc",
        .io_spec = "0<3|1>toward zero: 3 -3|1>narrow: 3 3",
        .description = "Float-to-integer conversions discard the fractional part toward zero",
    },
    .{
        .roc_file = "test/fx/runtime_conversion_to_str_widths.roc",
        .io_spec = "0<3|1>unsigned: 3 3 3 3 3|1>signed: -3 -3 -3 -3 -3|1>frac: 3 3 3.0",
        .description = "Every number type renders as text the same way on every backend",
    },
    .{
        .roc_file = "test/fx/runtime_i128_div_rem_mod.roc",
        .io_spec = "0<3|1>unsigned: 42857142857142857142 6 6|1>signed: 42857142857142857142 6 6|1>negative: -42857142857142857142 -6 1",
        .description = "Runtime 128-bit division, remainder and modulo agree across backends and keep the operands' full width",
    },
    .{
        .roc_file = "test/fx/runtime_i128_to_float.roc",
        .io_spec = "0<3|1>unsigned: 3e20 3e20|1>signed: -3e20 -3e20|1>highest: 3.402823669209385e38 inf",
        .description = "Runtime 128-bit integer to float conversions agree across backends and keep the operand's full width",
    },
    .{
        .roc_file = "test/fx/runtime_abs_diff.roc",
        .io_spec = "0<3|1>f64: 1.25 1.25|1>f32: 1.25 1.25|1>i128: 340282366920938463463374607431768211455 340282366920938463463374607431768211455|1>i8: 255 255",
        .description = "Runtime abs_diff keeps a float difference's fraction and an integer difference wider than the signed operand type",
    },
    .{
        .roc_file = "test/fx/runtime_float_abs_negative_zero.roc",
        .io_spec = "0<3|1>f64: 9223372036854775808 0 0|1>f32: 2147483648 0 0|1>negative: 1.5 1.5",
        .description = "Runtime float abs clears the sign of negative zero on every backend",
    },
    .{
        .roc_file = "test/fx/runtime_float_libcalls.roc",
        .io_spec = "0<3|1>rem: 1.5 1.5 -1.5|1>div_trunc: 3 3|1>floor: Ok(7) Ok(7)|1>ceiling: Ok(8) Ok(8)",
        .description = "Runtime float remainder and rounding, which compiled code calls the C math library for, agree across backends",
    },
    .{
        .roc_file = "test/fx/runtime_zst_list_ownership.roc",
        .io_spec = "0<3|1>append: 2|1>literal: 3|1>concat: 5|1>repeat: 3|1>first: ok",
        .description = "Zero-sized-element lists keep their length through reserve/append/concat and strand no allocation",
    },
    .{
        .roc_file = "test/fx/list_for_each.roc",
        .io_spec = "1>Item: apple|1>Item: banana|1>Item: cherry",
        .description = "List.for_each! with effectful callback",
    },
    .{
        .roc_file = "test/fx/list_opaque_pattern_match_bug.roc",
        .io_spec = "1>Test 1: Text elements in list|1>Div branch|1>  iterating child|1>Text branch: Hello|1>  iterating child|1>Text branch: World|1>Test 2: Label element with opaque payload in list|1>Div branch|1>  iterating child|1>Label branch|1>Done!",
        .description = "Regression test: Pattern matching opaque payload variants retrieved from lists (issue #9113)",
    },
    .{
        .roc_file = "test/fx/string_pattern_matching.roc",
        .io_spec = "1>Hello Alice!|1>Hey Bob!",
        .description = "Pattern matching on string literals",
    },
    .{
        .roc_file = "test/fx/string_pattern_captures.roc",
        .io_spec = "0<right-etc>|1>L/R|1>-a-longer-left-part-/-right-|1>miss|1>-a-much-longer-inner-left-part-|1>ZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZright-etc>",
        .description = "String patterns with captures, from small and heap sources and from a capture of an earlier match that outlives its source",
    },

    // Basic output tests
    .{
        .roc_file = "test/fx/hello_world.roc",
        .io_spec = "1>Hello, world!",
        .description = "Hello world",
    },
    .{
        .roc_file = "test/fx/function_wrapper_stdout.roc",
        .io_spec = "1>Hello from stdout!",
        .description = "Function wrapper stdout",
    },
    .{
        .roc_file = "test/fx/function_wrapper_multiline.roc",
        .io_spec = "1>Hello from stdout!|1>Line 2",
        .description = "Function wrapper multiline output",
    },
    .{
        .roc_file = "test/fx/multiline_stdout.roc",
        .io_spec = "1>Hello|1>World",
        .description = "Multiple stdout lines",
    },

    // List and string tests
    .{
        .roc_file = "test/fx/empty_list_get.roc",
        .io_spec = "1>is err",
        .description = "Empty list get returns error",
    },
    .{
        .roc_file = "test/fx/str_interp_valid.roc",
        .io_spec = "1>Hello, World!",
        .description = "String interpolation",
    },

    .{
        .roc_file = "test/fx/abi_call_shapes.roc",
        .io_spec = "1>i32_i64: 35000000003 -35000000003|1>three_i32_i64: 4000000000321|1>two_i32_triple: 54321|1>f64_f32_f64: 336.5|1>f32_f64_f32: 335.5|1>nine_f64: 285|1>triple_from: 7 14 21|1>quad_from: 1.5 3 4.5 6|1>f64 round trip: -4613937818241073152 -1.5",
        .description = "Hosted calls whose C signatures are the call shapes a native backend must place exactly (register pairs, stack spill, split records, float back-fill, hidden result pointer, four-float aggregate result)",
    },

    .{
        .roc_file = "test/fx/stack_alignment.roc",
        .io_spec = "1>1.0 True|1>2.0 True.|1>3.0 True..|1>4.0 True...|1>5.0 True 1!|1>6.0 True 2!!",
        .description = "A Dec record result comes back through a hidden result pointer at every call depth; only on arm32 does the host check that its slot is 16-aligned",
    },

    // Host-interop layout: a nominal record with an unnamed padding field and a
    // non-alphabetical declared order must reach the host with the matching C /
    // extern-struct byte layout (z@0, padding@4, a@8). The host reads the fields
    // at those offsets and returns "<z*100 + a>"; 11/22 -> "1122".
    .{
        .roc_file = "test/fx/host_interop_padding.roc",
        .io_spec = "1>1122",
        .description = "Nominal record declared-order + unnamed padding matches the host C struct layout",
    },
    // The same for generic nominals: their records are built by one body whose
    // field offsets a type table descriptor has to give, and a padding
    // type can be the nominal's own type parameter.
    .{
        .roc_file = "test/fx/host_interop_generic_padding.roc",
        .io_spec = "1>1122|1>3344|1>held across the host|1>110|1>mixed across the host|1>3|1>6677|1>77|1>8899",
        .description = "Generic nominal records with unnamed padding match the host C struct layout",
    },

    // Lookup tests
    .{
        .roc_file = "test/fx/numeric_lookup_test.roc",
        .io_spec = "1>done: 42",
        .description = "Numeric lookup",
    },
    .{
        .roc_file = "test/fx/string_lookup_test.roc",
        .io_spec = "1>hello",
        .description = "String lookup",
    },
    .{
        .roc_file = "test/fx/dict_pseudo_seed_repro.roc",
        .io_spec = "1>b",
        .description = "Regression test: compiled Dict operations call the hasher builtins",
    },
    .{
        .roc_file = "test/fx/boxy_procedure_aliases.roc",
        .io_spec = "1>direct|1>passed|1>42|1>computed!",
        .description = "Exact procedure aliases forward across modules while computed callables retain their evaluated values",
    },
    .{
        .roc_file = "test/fx/reexported_closure_constant/app.roc",
        .io_spec = "1>spec: 3 40 5|1>scaled: 24|1>via_function: 24|1>add_one: 12|1>adder: 13|1>chained spec: 10 110 12|1>chained scaled: 40|1>boxed: boxed 12|1>boxed_f: 13|1>tagged: 30|1>applied: 34|1>app scaled: 40|1>app boxed: boxed 14|1>app tagged: 50|1>app applied: 36",
        .description = "Regression test: constants re-exporting another module's constants whose stored function values hold lambdas written in those constants' bodies (bare, in a record field, in a tag payload, or a callable-binding method reached through a where-clause dictionary), read by compile-time evaluation through the defining module's object, in a module and in the app",
    },
    .{
        .roc_file = "test/fx/issue_10038_top_level_dict.roc",
        .io_spec = "0<a|1>b",
        .description = "Regression test: runtime lookup honors a comptime Dict's deterministic seed",
    },
    .{
        .roc_file = "test/fx/issue_10038_comptime_dict_transitions.roc",
        .io_spec = "0<a|1>direct:A|1>insert-old:A|1>insert-new:C|1>update-new:D|1>release:A|1>keep:A|1>reserve:A|1>clear:refilled|1>map:A!|1>remove:B|1>nested:nested|1>runtime:runtime",
        .description = "Regression test: comptime Dict lookup and runtime seed-domain transitions",
    },
    .{
        .roc_file = "test/fx/test_direct_string.roc",
        .io_spec = "1>Hello",
        .description = "Direct string output",
    },
    .{
        .roc_file = "test/fx/test_one_call.roc",
        .io_spec = "1>Hello",
        .description = "Single function call",
    },
    .{
        .roc_file = "test/fx/test_with_wrapper.roc",
        .io_spec = "1>Hello",
        .description = "Function with wrapper",
    },

    // Inspect tests
    .{
        .roc_file = "test/fx/inspect_compare_test.roc",
        .io_spec = "1>With to_inspect: Custom::Red|1>Without to_inspect: Red|1>Primitive: 42.0",
        .description = "Inspect comparison with and without to_inspect",
    },
    .{
        .roc_file = "test/fx/inspect_custom_test.roc",
        .io_spec = "1>Color::Red|1>Expected: Color::Red",
        .description = "Custom inspect implementation",
    },
    .{
        .roc_file = "test/fx/inspect_nested_test.roc",
        // Note: field order may differ from expected - record fields are rendered in their internal order
        .io_spec = "1>{ color: Color::Red, count: 42.0, name: \"test\" }|1>Expected: { color: Color::Red, count: 42, name: \"test\" }",
        .description = "Nested struct inspection",
    },
    .{
        .roc_file = "test/fx/inspect_no_method_test.roc",
        .io_spec = "1>Result: Red|1>(Default rendering)",
        .description = "Inspect without to_inspect method",
    },
    .{
        .roc_file = "test/fx/inspect_wrong_sig_test.roc",
        .io_spec = "1>Result: Red",
        .description = "Inspect ignores a to_inspect that does not return Str",
    },
    .{
        .roc_file = "test/fx/inspect_record_test.roc",
        .io_spec = "1>{ count: 42.0, name: \"test\" }",
        .description = "Record inspection",
    },
    .{
        .roc_file = "test/fx/inspect_dict_set.roc",
        .io_spec = "1>Set.from_list([1, 2, 3])|1>Dict.from_list([(\"a\", 3), (\"b\", 2)])|1>Set.from_list([])|1>Dict.from_list([])|1>{ labels: Set.from_list([\"red\", \"blue\"]), scores: Dict.from_list([(\"alice\", 10), (\"bob\", 20)]) }",
        .description = "Dict and Set inspection uses from_list syntax for direct, empty, polymorphic, and nested values",
    },
    .{
        .roc_file = "test/fx/inspect_field_only_repro.roc",
        .io_spec = "1>test",
        .description = "Repro: inspect projected string field",
    },
    .{
        .roc_file = "test/fx/inspect_field_concat_repro.roc",
        .io_spec = "1>{ name: \"test",
        .description = "Repro: concat inspected projected string field",
    },
    .{
        .roc_file = "test/fx/inspect_field_concat_chain_repro.roc",
        .io_spec = "1>{ name: \"test\", count: 42.0 }",
        .description = "Repro: chained concats with inspected projected field",
    },
    .{
        .roc_file = "test/fx/cli_map2_help_repro.roc",
        .io_spec = "1>  --a <value>  --b <value>",
        .description = "Repro: generic record map2 help projection",
    },
    .{
        .roc_file = "test/fx/cli_map2_value_repro.roc",
        .io_spec = "1>a=1, b=2",
        .description = "Repro: generic record map2 value projection",
    },
    .{
        .roc_file = "test/fx/cli_map2_static_output_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: generic record map2 discarded before static output",
    },
    .{
        .roc_file = "test/fx/direct_map2_three_drop_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped three-way direct map2 result before static output",
    },
    .{
        .roc_file = "test/fx/direct_map2_three_inner_unused_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped inner direct map2 result before static output",
    },
    .{
        .roc_file = "test/fx/direct_map2_three_named_drop_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: named inner and outer direct map2 values dropped before static output",
    },
    .{
        .roc_file = "test/fx/direct_map2_three_named_outer_drop_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: named outer direct map2 value dropped before static output",
    },
    .{
        .roc_file = "test/fx/control_flow_selected_runtime_representation_repro.roc",
        .io_spec = "1>ok",
        .description = "Regression test: #10596 local if binding between iterator call and empty iterator",
    },
    .{
        .roc_file = "test/fx/drop_concat_unused_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped concat string before static output",
    },
    .{
        .roc_file = "test/fx/drop_record_with_concat_unused_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped record containing concat string before static output",
    },
    .{
        .roc_file = "test/fx/run_record_concat_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: proc returns value field from record containing concat string",
    },
    .{
        .roc_file = "test/fx/drop_proc_returned_record_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped proc-returned record containing concat string",
    },
    .{
        .roc_file = "test/fx/project_inner_help_concat_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: projected inner help concat dropped before static output",
    },
    .{
        .roc_file = "test/fx/inspect_open_tag_test.roc",
        .io_spec = "1>Closed: TagB|1>With payload: Value(42)|1>Number: 123.0",
        .description = "Str.inspect on tag unions",
    },
    // Bug regression tests
    .{
        .roc_file = "test/fx/erased_small_first_arg.roc",
        .io_spec = "1>2",
        .description = "Regression test: LLVM erased callable ABI preserves a sub-word first argument (issue #10364)",
    },
    .{
        .roc_file = "test/fx/packed_list_two_bodies.roc",
        .io_spec = "0<three|1>165|1>168",
        .description = "Regression test: a packed compile-time list constant restored in two proc bodies must not reuse the first body's GEP instruction (issue #10697)",
    },
    .{
        .roc_file = "test/fx/unify_scratch_fresh_vars_rank_bug.roc",
        .io_spec = "1>ok",
        .description = "Regression test: unify scratch fresh_vars must be cleared between calls",
    },
    .{
        .roc_file = "test/fx/recursive_tuple_list.roc",
        .io_spec = "1>Result count: 4",
        .description = "Regression test: recursive function with List of tuples and append",
    },
    .{
        .roc_file = "test/fx/list_map_fallible.roc",
        .io_spec = "1>done",
        .description = "Regression test: List.map with fallible function (U64.from_str)",
    },
    .{
        .roc_file = "test/fx/issue_10368_list_map_reuse.roc",
        .io_spec = "0<aaaaaaaaaaaaaaaaaaaa|1>one map 0803c9e914002577bbfa01bae7cf9e32a7ef9d1c9e07d19542be4df2c190cbaf|1>two maps f0e5e7a2abe3428a08147f2fbb9eaad2261990945cbfbfcaf37149c6002e215d",
        .description = "Regression test: optimized List.map reuse preserves a shared parameter-derived input",
    },
    .{
        .roc_file = "test/fx/list_append_stdin_uaf.roc",
        .io_spec = "0<000000010000000100000001|1>000000010000000100000001",
        .description = "Regression test: List.append with effectful call on big string (24+ chars)",
    },
    .{
        .roc_file = "test/fx/list_first_method.roc",
        .io_spec = "1>ok",
        .description = "Regression test: List.first with method syntax",
    },
    .{
        .roc_file = "test/fx/list_first_function.roc",
        .io_spec = "1>ok",
        .description = "Regression test: List.first with function syntax",
    },
    .{
        .roc_file = "test/fx/zst_nested_singleton_shapes.roc",
        .io_spec = "1>zst first ok|1>zst get ok|1>zst repeat ok|1>zst pattern ok|1>non-zst distinct ok|1>non-zst first ok|1>non-zst get ok|1>non-zst pattern ok",
        .description = "Nested singleton record/tag ZSTs behave correctly in lists, equality, and pattern matches",
    },
    .{
        .roc_file = "test/fx/stdin_while_uaf.roc",
        .io_spec = "0<123456789012345678901234|1>123456789012345678901234|0<|1>",
        .description = "Regression test: Stdin.line! in while loop with 24 char input (heap-allocated string)",
    },
    .{
        .roc_file = "test/fx/stdin_while_uaf.roc",
        .io_spec = "0<short|1>short|0<|1>",
        .description = "Regression test: Stdin.line! in while loop with short input (small string optimization)",
    },
    .{
        .roc_file = "test/fx/list_method_get.roc",
        .io_spec = "1>is ok",
        .description = "Regression test: List.get with method syntax (issue #8662)",
    },
    .{
        .roc_file = "test/fx/issue8654.roc",
        .io_spec = "1>False",
        .description = "Regression test: Method lookup for nominal types in roc build executables (issue #8654)",
    },
    .{
        .roc_file = "test/fx/dbg_corrupts_recursive_tag_union.roc",
        .io_spec = "1>Child is Text: hello",
        .expected_build_stderr_contains = &.{"`dbg` in optimized build"},
        .description = "Regression test: dbg on recursive tag union preserves variant discriminant (issue #8804)",
    },
    .{
        .roc_file = "test/fx/primitive_encode.roc",
        .io_spec = "1>Bool.encode(True): true|1>U64.encode(42): 42|1>Done",
        .description = "Primitive types have encode methods for static dispatch (issue #8853)",
    },
    .{
        .roc_file = "test/fx/issue8866.roc",
        .io_spec = "1>Done: 2",
        .description = "Regression test: List.append with opaque type containing Str (issue #8866)",
    },
    .{
        .roc_file = "test/fx/issue8897.roc",
        .io_spec = "1>done",
        .description = "Regression test: Multiple expects with polymorphic function panic (issue #8897)",
    },
    .{
        .roc_file = "test/fx/issue8897_min.roc",
        .io_spec = "1>done",
        .description = "Regression test: Minimal repro for issue #8897 panic",
    },
    .{
        .roc_file = "test/fx/issue8898.roc",
        .io_spec = "1>done",
        .description = "Regression test: Polymorphic function with for loop list literal panic (issue #8898)",
    },
    .{
        .roc_file = "test/fx/issue_9113_opaque_payload_list_match.roc",
        .io_spec = "1>Test 1: Text elements in list|1>Div branch|1>  iterating child|1>Text branch: Hello|1>  iterating child|1>Text branch: World|1>|1>Test 2: Label element with opaque payload in list|1>Div branch|1>  iterating child|1>Label branch|1>Done!",
        .description = "Regression test: Opaque payload in list match works with platform modules (issue #9113)",
    },
    .{
        .roc_file = "test/fx/static_dispatch_platform_module.roc",
        .io_spec = "1>Result: start-middle-end",
        .description = "Regression test: Static dispatch on platform-exposed opaque types (issue #8928)",
    },
    .{
        .roc_file = "test/fx/static_dispatch_effect_bug.roc",
        .io_spec = "1>SUCCESS: Builder.print_value! called via static dispatch!|1>  value: test|1>  count: 0",
        .description = "Regression test: Static dispatch on effect methods (issue #8928)",
    },
    .{
        .roc_file = "test/fx/record_builder_cli_parser.roc",
        // Multi-line strings (\\) create strings with embedded newlines - use \n in spec
        .io_spec = "1>=== Record Builder ===\n|1>Test 1: Two-field record builder\n  Result: host=localhost, port=8080\n|1>Test 2: Three-field record builder\n  Result: name=world, count=1, verbose=False\n|1>Test 3: Four-field record builder\n  Result: w=10, x=20, y=30, z=40\n|1>Test 4: Combined help text\n  Help:  --input <value>  --output <value>|1>Test 5: Equivalence with direct map2|1>  Builder: a=1, b=2|1>  Direct:  a=1, b=2|1>|1>=== All tests passed! ===",
        .description = "True applicative record builder: { a: Cli.option(...), b: Cli.flag(...) }.Cli with parameterized Cli(a) type",
    },
    .{
        .roc_file = "test/fx/record_builder_test1_repro.roc",
        .io_spec = "1>host=localhost, port=8080",
        .description = "Repro: two-field applicative record builder lowers to the same result as direct map2",
    },
    .{
        .roc_file = "test/fx/record_builder_test2_drop_repro.roc",
        .io_spec = "1>done",
        .description = "Repro: dropped three-field applicative record builder result before static output",
    },
    .{
        .roc_file = "test/fx/record_builder_test2_repro.roc",
        .io_spec = "1>name=world, count=1, verbose=False",
        .description = "Repro: three-field applicative record builder preserves Bool field values",
    },
    .{
        .roc_file = "test/fx/record_builder_test3_repro.roc",
        .io_spec = "1>w=10, x=20, y=30, z=40",
        .description = "Repro: four-field applicative record builder preserves field order and values",
    },
    .{
        .roc_file = "test/fx/record_builder_test4_repro.roc",
        .io_spec = "1>Help:  --input <value>  --output <value>",
        .description = "Repro: applicative record builder help text concatenates projected field help exactly once",
    },
    .{
        .roc_file = "test/fx/record_builder_test5_repro.roc",
        .io_spec = "1>Builder: a=1, b=2|1>Direct: a=1, b=2",
        .description = "Repro: applicative record builder and direct map2 agree on the same parsed record",
    },
    .{
        .roc_file = "test/fx/record_builder_imported_map2_repro.roc",
        .io_spec = "1>direct=localhost:8080|1>builder=localhost:8080",
        .description = "Regression test: record builder suffix resolves map2 on imported type modules (issue #9581)",
    },
    .{
        .roc_file = "test/fx/issue9049.roc",
        .io_spec = "1>Direct: False|1>Via pure/run: False",
        .description = "Regression test: Bool.False inspected via opaque type extraction shows correct value (issue #9049)",
    },
    .{
        .roc_file = "test/fx/hosted_effect_opaque_with_data.roc",
        .io_spec = "1>Hello, World!",
        .description = "Regression test: Hosted effects on opaque types with data (not just [])",
    },

    // File import tests
    .{
        .roc_file = "test/fx/file_import_str.roc",
        .io_spec = "1>bytes: 370077",
        .description = "File import as Str: import large file and verify byte count",
    },
    .{
        .roc_file = "test/fx/record_field_access.roc",
        .io_spec = "1>Alice|1>30|1>100",
        .description = "Regression test: Record field access with alignment-reordered fields (layout order != monotype order)",
    },
    .{
        .roc_file = "test/fx/early_return_rc.roc",
        .io_spec = "1>empty",
        .description = "Regression test: Early return properly cleans up live refcounted symbols",
    },
    .{
        .roc_file = "test/fx/float_comparison.roc",
        .io_spec = "1>3.14 > 0.0: True|1>0.0 < 3.14: True|1>3.14 >= 3.14: True",
        .description = "Regression test: F64 comparisons use float instructions, not integer bit-pattern",
    },
    .{
        .roc_file = "test/fx/numeric_abs_runtime.roc",
        .io_spec = "1>I128 highest abs_diff lowest: 340282366920938463463374607431768211455|1>I128 lowest abs_diff highest: 340282366920938463463374607431768211455|1>I128 highest abs_diff -1: 170141183460469231731687303715884105728|1>F64 7.5 abs_diff 2.25: 5.25|1>F64 2.25 abs_diff 7.5: 5.25|1>F64 -0.5 abs_diff 2.25: 2.75|1>F64 abs of -0: 0|1>F32 7.5 abs_diff 2.25: 5.25|1>F32 abs of -0: 0",
        .description = "Regression test: float abs_diff keeps fractions, I128.abs_diff spans the whole range, and abs clears negative zero's sign",
    },
    .{
        .roc_file = "test/fx/many_args.roc",
        .io_spec = "1>36",
        .description = "Test: Function with 8 arguments exercises register spilling",
    },
    .{
        .roc_file = "test/fx/or_pattern.roc",
        .io_spec = "1>cool|1>warm|1>cool|1>warm",
        .description = "Test: OR-pattern (pat1 | pat2 => body) with tag union",
    },
    .{
        .roc_file = "test/fx/match_guard_basic.roc",
        .io_spec = "1>positive",
        .description = "Match guard: guard passes on wildcard bind",
    },
    .{
        .roc_file = "test/fx/match_guard_fallthrough.roc",
        .io_spec = "1>small",
        .description = "Match guard: guard fails, falls to next branch",
    },
    .{
        .roc_file = "test/fx/match_guard_tag.roc",
        .io_spec = "1>big some",
        .description = "Match guard: guard on tag payload (Some(n) if n > 5)",
    },
    .{
        .roc_file = "test/fx/match_guard_multiple.roc",
        .io_spec = "1>positive",
        .description = "Match guard: multiple guarded branches, only third matches",
    },
    .{
        .roc_file = "test/fx/record_destructure.roc",
        .io_spec = "1>Bob 25 99",
        .description = "Regression test: Record destructuring with alignment-reordered fields",
    },
    .{
        .roc_file = "test/fx/cross_module_recursive_nominal.roc",
        .io_spec = "1>Div (correct)",
        .description = "Cross-module recursive nominal types with pattern matching",
    },
    .{
        .roc_file = "test/fx/issue_10203/main.roc",
        .io_spec = "1>done",
        .description = "Regression test: boxed function values in cross-module recursive nominals lower to LIR",
    },
    .{
        .roc_file = "test/fx/transitive_import_nominal_equality/main.roc",
        .io_spec = "1>True",
        .description = "Regression test: transitive imports preserve nominal method owner environments for equality",
    },
    .{
        .roc_file = "test/fx/issue_11839_untransitive_derived_codec/main.roc",
        .io_spec = "1>\"On\" Ok(W)",
        .description = "Regression test: a method calling a derived codec of a nominal absent from its type keeps that nominal's owner reachable from importers",
    },
    .{
        .roc_file = "test/fx/test_no_dbg.roc",
        .io_spec = "1>Text",
        .description = "Recursive nominal type with List and pattern matching",
    },
    .{
        .roc_file = "test/fx/keep_oks.roc",
        .io_spec = "1>[1.0]",
        .description = "Regression test: Monomorphize panic when callback always returns Ok but match expects Err tag",
    },
    .{
        .roc_file = "test/fx/arc_certifier_large_tree.roc",
        .io_spec = "1><!DOCTYPE html><html class=\"en\"><head><meta class=\"ct\"><title>T</title><link class=\"ss\"></head><body><div class=\"main\"><div class=\"navbar\"><ul><li class=\"nav-link\"><a class=\"x\">X</a></li><li class=\"nav-link\"><a class=\"y\">Y</a></li></ul></div><div class=\"article\">body</div></div></body></html>",
        .description = "Regression test: large refcounted recursive tree passes ARC borrow certification",
    },

    // Leak regression tests for the address-taken element-decref callbacks in
    // the list/str builtins. The lld COFF linker once misresolved strJoinWithC's
    // &strDecref callback into .rdata, silently leaking every heap element string
    // of a consumed List(Str) under `roc build` (LLVM backend) on x64 Windows.
    // These apps build runtime heap strings (>= 24 bytes, derived from stdin) so
    // the fx host's tracking allocator reports any missed decref as a leak, which
    // the harness turns into a hard failure. Note: the listReverse/listPrepend
    // wrappers are not reachable from the current Roc surface (List.rev is pure
    // Roc; there is no List.prepend), so they have no coverage here.
    .{
        .roc_file = "test/fx/leak_join_with_heap_strs.roc",
        .io_spec = "0<xy|1>joined bytes: 98",
        .description = "Regression test: Str.join_with consuming a unique heap List(Str) frees its element strings (lld-COFF &strDecref misresolution)",
    },
    .{
        .roc_file = "test/fx/leak_list_str_ops.roc",
        .io_spec = "0<xy|1>ops done: 3 5",
        .description = "Leak coverage for refcounted-element list ops (concat/drop_at/sublist/replace/swap/append/release_excess_capacity callback paths in dev_wrappers.zig)",
    },
    .{
        .roc_file = "test/fx/leak_list_str_keep_in_place.roc",
        .io_spec = "0<xy|1>bb,dd aa,cc,ee b!,d! a?,c?,e? [] aa,bb,cc,dd,ee",
        .description = "Leak coverage for List.keep_if, keep_oks, and keep_errs compacting a unique List(Str) in place (issue #12681)",
    },
    .{
        .roc_file = "test/fx/leak_list_str_drop_nested.roc",
        .io_spec = "0<xy|1>drop done",
        .description = "Leak coverage for dropped heap List(Str) and List(List(Str)) (roc_builtins_list_decref_str / _flat_list callback paths)",
    },
    .{
        .roc_file = "test/fx/hosted_list_str_ownership.roc",
        .io_spec = "0<abcdefgh|1>hosted bytes: 120 local bytes: 120",
        .description = "Regression test for #10774: a hosted function owns a List(Str) argument whose elements the caller still holds, so the caller's retain must cover the element strings the host's release drops",
    },
    .{
        .roc_file = "test/fx/issue_12438_input_list_overfree.roc",
        .io_spec = "0<aa|1>ok: True, len: 2, first: 97",
        .description = "Regression test for #12438: a list passed through cursor records into helper calls is not decremented more often than it is owned",
    },
    .{
        .roc_file = "test/fx/issue_12945_field_names_iter_leak.roc",
        .io_spec = "1>walked 9",
        .description = "Regression test for #12945: iterating a derived record parser's field names releases or reuses each step's erased callable",
    },
    .{
        .roc_file = "test/fx/issue_13217_cbor_value_drop.roc",
        .io_spec = "0<a string long enough to own its buffer|1>a string long enough to own its buffer|1>a string long enough to own its buffer",
        .description = "Regression test for #13217: extracting a recursive value from a generic intermediate result releases its stored box",
    },
    .{
        .roc_file = "test/fx/issue_12692_handle_shape.roc",
        .io_spec = "1>method call: closed|1>qualified call: closed|1>recursive helper: closed|1>wrapper call: closed",
        .description = "Regression test for #12692: a record argument returned to its caller on a switched result outcome keeps the field its callee passed to a hosted call",
    },
    .{
        .roc_file = "test/fx/where_method_try_question_hosted_wrapper.roc",
        .io_spec = "1>twice: ok 14|1>forward: ok 7|1>broken twice: closed|1>broken forward: closed",
        .description = "Issue #11286: a where-method served by a Roc method that rebuilds a hosted error has its Try error row composed into a wider one with `?`",
    },
    .{
        .roc_file = "test/fx/issue_12746_single_field_handle.roc",
        .io_spec = "1>method call: 1|1>qualified call: 2|1>match return: 3|1>recursive helper: 4|1>scalar sibling: 5|1>tag payload: 6",
        .description = "Regression test for #12746: an argument returned to its caller on a switched result outcome keeps the handle its callee reads through an ownership-complete projection and passes to a hosted call",
    },
    .{
        .roc_file = "test/fx/issue_12746_connection_handle.roc",
        .io_spec = "1>connection: 16 1",
        .description = "Regression test for #12746: a record of a handle and scalar settings returned to its caller on a switched result outcome keeps the handle its callee passes to a hosted call alongside a method call on a sibling field",
    },
    .{
        .roc_file = "test/fx/issue_12706_shared_case_arm.roc",
        .io_spec = "1>small 2001|1>small 1001|1>small 2008|1>big 1060|1>small 2099|1>small missing101",
        .description = "Regression test for #12706: a case-of-case arm shared through a join keeps the arms of the code after a match whose result reaches that code along several paths",
    },
    .{
        .roc_file = "test/fx/issue_12707_try_split_first_map_err_not_found.roc",
        .io_spec = "1>Ok(\"0\")",
        .description = "Regression test for #12707: an unannotated function whose `?` on Str.split_first and whose map_err both produce NotFound builds and runs",
    },
    .{
        .roc_file = "test/fx/tailcc_stack_args.roc",
        .io_spec = "0<x x default 41|1>PASS",
        .description = "Regression test for #12191: an AArch64 spill reload right after a call that passes arguments on the stack reads the right slot",
    },
    .{
        .roc_file = "test/fx/tailcc_stack_args_tail_group.roc",
        .io_spec = "0<hello world, this is input with some length|1>2503225939316 1919697413816 628263128268 758148411552 197600621265 1918487711129 489016833162 35176166216 2989249644772 5417509158116 5046934489966 1080549464621",
        .description = "Regression test for #12191: calls into a tail group whose members take more arguments than fit in AArch64 registers keep the caller's values intact",
    },
};

/// Get the total number of IO spec tests
pub fn getTestCount() usize {
    return io_spec_tests.len;
}

/// Find a test spec by roc file path
pub fn findByPath(roc_file: []const u8) ?TestSpec {
    for (io_spec_tests) |spec| {
        if (std.mem.eql(u8, spec.roc_file, roc_file)) {
            return spec;
        }
    }
    return null;
}

const std = @import("std");

test "all test specs have valid paths" {
    for (io_spec_tests) |spec| {
        // Just verify the paths are non-empty and start with test/fx
        try std.testing.expect(spec.roc_file.len > 0);
        try std.testing.expect(std.mem.startsWith(u8, spec.roc_file, "test/fx"));
        try std.testing.expect(spec.io_spec.len > 0);
    }
}

test "find by path works" {
    const found = findByPath("test/fx/hello_world.roc");
    try std.testing.expect(found != null);
    try std.testing.expectEqualStrings("1>Hello, world!", found.?.io_spec);

    const not_found = findByPath("nonexistent.roc");
    try std.testing.expect(not_found == null);
}

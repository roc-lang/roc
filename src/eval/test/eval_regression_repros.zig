//! Eval regression tests originally found during eval regression work.

const TestCase = @import("parallel_runner.zig").TestCase;

/// Eval regression cases.
pub const tests = regression_cases ++
    underEachStrategy(var_reassigned_in_if_condition) ++
    underEachStrategy(var_reassigned_in_else_if_conditions) ++
    underEachStrategy(var_reassigned_in_tail_if_condition) ++
    underEachStrategy(var_reassigned_in_match_scrutinee) ++
    underEachStrategy(var_reassigned_in_match_scrutinee_read_by_guard_and_shared_arm) ++
    underEachStrategy(var_reassigned_in_tail_match_scrutinee) ++
    underEachStrategy(var_reassigned_in_match_guard) ++
    underEachStrategy(refcounted_var_reassigned_in_guard_of_alternatives) ++
    underEachStrategy(imported_top_level_nominal_record_destructure_read_from_method) ++
    underEachStrategy(field_name_used_as_function_value) ++
    underEachStrategy(field_names_intrinsics_used_as_function_values) ++
    underEachStrategy(parse_tag_union_spec_parse_used_as_function_value) ++
    underEachStrategy(polymorphic_constant_of_lambdas_read_in_format_method) ++
    underEachStrategy(polymorphic_constant_of_procedures_read_in_format_method) ++
    underEachStrategy(polymorphic_constant_calling_field_names_ops_read_in_format_method) ++
    underEachStrategy(field_names_wrappers_in_constant_list_read_in_format_method) ++
    underEachStrategy(field_names_wrappers_in_constant_record_read_in_format_method) ++
    underEachStrategy(field_names_wrapper_in_constant_box_read_in_format_method) ++
    underEachStrategy(field_names_wrappers_in_constant_rebound_locally_in_format_method) ++
    underEachStrategy(format_carries_field_names_wrapper) ++
    underEachStrategy(format_carries_boxed_field_names_wrapper) ++
    underEachStrategy(constant_format_carries_field_names_wrapper) ++
    underEachStrategy(format_carries_lambda_calling_field_names_op) ++
    underEachStrategy(format_carries_field_names_iter_wrapper) ++
    underEachStrategy(field_names_wrappers_stored_and_never_called) ++
    underEachStrategy(field_names_wrappers_in_constant_never_called) ++
    underEachStrategy(format_carries_parse_tag_union_spec_parse) ++
    underEachStrategy(parse_tag_union_spec_parse_in_constant_read_in_format_method) ++
    underEachStrategy(parse_tag_union_spec_parse_stored_and_never_called) ++
    underEachStrategy(open_row_field_names_function_value) ++
    underEachStrategy(open_row_parse_tag_union_spec_function_value) ++
    underEachStrategy(root_returning_parse_tag_union_spec_parse_list) ++
    underEachStrategy(root_returning_open_row_field_names_list) ++
    underEachStrategy(match_closed_var_widens_into_try) ++
    underEachStrategy(match_closed_var_in_branch_widens_into_try) ++
    underEachStrategy(match_closed_var_in_polymorphic_branch_widens_into_try) ++
    underEachStrategy(generic_dict_parser_forwards_key_eq_and_hash) ++
    underEachStrategy(generic_set_parser_forwards_elem_eq_and_hash) ++
    underEachStrategy(generic_codec_forwards_dictionaries_through_nested_structural_in_callable) ++
    underEachStrategy(generic_through_alias_and_aliased_subject_codec) ++
    underEachStrategy(generic_nested_structural_tuple_and_tag_key_codec) ++
    underEachStrategy(cross_module_generic_through_alias_codec);

/// `case` lowered with specialization, then without (`--specialize=no`).
/// The wasm evaluator runs a module without the Boxy runtime object that a
/// `roc build` links in, so the unspecialized variant runs on the native
/// backends.
fn underEachStrategy(comptime case: TestCase) [2]TestCase {
    var boxy = case;
    boxy.name = case.name ++ " (specialize=no)";
    boxy.specialization_strategy = .boxy;
    boxy.skip.wasm = true;
    return .{ case, boxy };
}

// A call-site intrinsic used as a function value is specialized through its
// wrapper procedure, whose body is the one a checked call generates in place.
// `.map(Encoding.FieldName.name)` in a custom format's `parse_record_field`
// is such a use.
const field_name_used_as_function_value: TestCase = .{
    .name = "Encoding.FieldName.name passed as a function value in a custom record format",
    .source_kind = .module,
    .source =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                names = List.from_iter(fields.iter()).map(Encoding.FieldName.name)
    \\                if names == ["foo_bar"] {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

// Every FieldNames intrinsic passed as a function value to a generic helper,
// whose open `_shape` row defers each wrapper body until its draft is sealed.
const field_names_intrinsics_used_as_function_values: TestCase = .{
    .name = "every FieldNames intrinsic passed as a function value through a generic helper",
    .source_kind = .module,
    .source =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                renamed = apply2(Encoding.FieldName.FieldNames.rename_fields, fields, |name| if name == "foo_bar" "foo-bar" else name)
    \\                shortest = apply1(Encoding.FieldName.FieldNames.shortest_name, renamed)
    \\                longest = apply1(Encoding.FieldName.FieldNames.longest_name, renamed)
    \\                all = List.from_iter(apply1(Encoding.FieldName.FieldNames.iter, renamed))
    \\                sized = List.from_iter(apply2(Encoding.FieldName.FieldNames.for_size, renamed, 7))
    \\                if shortest == 7 and longest == 7 and all.map(Encoding.FieldName.name) == ["foo-bar"] and sized.map(Encoding.FieldName.name) == ["foo-bar"] {
    \\                    match sized.first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\apply1 : (a -> b), a -> b
    \\apply1 = |f, a| f(a)
    \\
    \\apply2 : (a, b -> c), a, b -> c
    \\apply2 = |f, a, b| f(a, b)
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

// `ParseTagUnionSpec.parse` passed as a function value: its wrapper body
// generates the payload parsers under the codec contract its specialization
// inherits from the format method that used it.
const parse_tag_union_spec_parse_used_as_function_value: TestCase = .{
    .name = "ParseTagUnionSpec.parse passed as a function value in a custom format's parse_tag_union",
    .source_kind = .module,
    .source =
    \\apply2 = |f, a, b| f(a, b)
    \\
    \\Format := [Default].{
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [MissingRequired])
    \\    parse_str = |_, state|
    \\        match state {
    \\            FieldValue(value) => Ok({ value, rest: Done })
    \\            _ => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [MissingRequired])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [MissingRequired],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
    \\            Done => Ok(Done(state))
    \\            Tag(_) => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [MissingRequired])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [MissingRequired])
    \\    skip_record_field = |_, _| Ok(Done)
    \\
    \\    missing_field : Format, Str -> [MissingRequired]
    \\    missing_field = |_, _| MissingRequired
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name.concat("!")
    \\
    \\    parse_tag_union = |format, spec, state|
    \\        match state {
    \\            Tag(tag_name) => {
    \\                apply2(Encoding.ParseTagUnionSpec.parse,
    \\                    spec,
    \\                    {
    \\                        tag: tag_name,
    \\                        encoding: format,
    \\                        state: State.FieldValue("payload"),
    \\                        start_payloads: |payload_state, _count| Ok(payload_state),
    \\                        next_payload: |payload_state, _index, _count| Ok(payload_state),
    \\                        finish_payloads: |payload_state, _count| Ok(payload_state),
    \\                        missing: MissingRequired,
    \\                    },
    \\                )
    \\            }
    \\            _ => Err(MissingRequired)
    \\        }
    \\}
    \\
    \\State := [Tag(Str), FieldValue(Str), Done]
    \\
    \\parse : Str -> Try(a, [MissingRequired])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [MissingRequired])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Tag(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try([One({ foo : Str }), Two], [MissingRequired])
    \\main = parse("One")
    ,
    .expected = .{ .inspect_str = "Ok(One({ foo: \"payload\" }))" },
};

// Regression for T-rowjoin / elemsIterPipeline: a match-closed variable carries
// an uncommitted tag tail, so returning it into a nominal type (`Try`) must
// lift the source variable into that nominal alongside its widening copy.
const match_closed_var_widens_into_try: TestCase = .{
    .name = "match-closed var returned into Try lifts into Try",
    .source_kind = .module,
    .source =
    \\extreme_ref : Bool -> Try(U64, [Empty])
    \\extreme_ref = |flag| {
    \\    var $best = Err(Empty)
    \\    take = match $best {
    \\        Err(_) => flag
    \\        Ok(_) => False
    \\    }
    \\    if take {
    \\        $best = Ok(1)
    \\    }
    \\    $best
    \\}
    \\main = (extreme_ref(True) == Ok(1), extreme_ref(False) == Err(Empty))
    ,
    .expected = .{ .inspect_str = "(True, True)" },
};

const match_closed_var_in_branch_widens_into_try: TestCase = .{
    .name = "match-closed var returned in an if branch into Try lifts into Try",
    .source_kind = .module,
    .source =
    \\extreme_ref : Bool -> Try(U64, [Empty])
    \\extreme_ref = |flag| {
    \\    var $best = Err(Empty)
    \\    take = match $best {
    \\        Err(_) => flag
    \\        Ok(_) => False
    \\    }
    \\    if take {
    \\        $best = Ok(1)
    \\    }
    \\    if flag { $best } else { Err(Empty) }
    \\}
    \\main = (extreme_ref(True) == Ok(1), extreme_ref(False) == Err(Empty))
    ,
    .expected = .{ .inspect_str = "(True, True)" },
};

const match_closed_var_in_polymorphic_branch_widens_into_try: TestCase = .{
    .name = "match-closed var returned through polymorphic id(if ...) into Try lifts into Try",
    .source_kind = .module,
    .source =
    \\id : a -> a
    \\id = |x| x
    \\extreme_ref : Bool -> Try(U64, [Empty])
    \\extreme_ref = |flag| {
    \\    var $best = Err(Empty)
    \\    take = match $best {
    \\        Err(_) => flag
    \\        Ok(_) => False
    \\    }
    \\    if take {
    \\        $best = Ok(1)
    \\    }
    \\    id(if flag { $best } else { Err(Empty) })
    \\}
    \\main = (extreme_ref(True) == Ok(1), extreme_ref(False) == Err(Empty))
    ,
    .expected = .{ .inspect_str = "(True, True)" },
};

// A top-level nominal record destructure in an imported type module must
// materialize its required extraction roots so associated methods can read its
// binders.
const imported_top_level_nominal_record_destructure_read_from_method: TestCase = .{
    .name = "imported top-level nominal record destructuring read from associated method",
    .source_kind = .module,
    .imports = &.{.{
        .name = "T100",
        .source =
        \\v101000 : T100.T100004
        \\v101000 = { ..(T100.T100004.{ r0: False, r1: T100.A100000 }), r0: False }
        \\T100.T100004.{ r0: v101001, r1: v101002, r3: _ } = v101000
        \\T100 := [A100000, A100001(U64), A100002({}), A100003({ r0 : Bool, r3 ?: U64 })].{
        \\    T100004 := { r0 : Bool, r1 : T100, r3 ?: U64 }
        \\    f110000 : Bool -> Bool
        \\    f110000 = |_v110001| v101001
        \\}
        ,
    }},
    .source =
    \\import T100
    \\
    \\main = T100.f110000(True)
    ,
    .expected = .{ .inspect_str = "False" },
};

// An `if` condition runs before both of its sides, so the branches and the
// code after the `if` read a variable the condition reassigns at the version
// it leaves.
const var_reassigned_in_if_condition: TestCase = .{
    .name = "a var reassigned in an if condition keeps that value in the branches and after",
    .source_kind = .module,
    .source =
    \\f : I64 -> I64
    \\f = |n| {
    \\    var $x = n
    \\    y = if {
    \\        $x = $x + 1
    \\        $x == 2
    \\    } { $x } else { $x + 100 }
    \\    y * 1000 + $x
    \\}
    \\
    \\main = (f(1), f(5))
    ,
    .expected = .{ .inspect_str = "(2002, 106006)" },
};

// Each later level of an `if` chain starts from the versions every earlier
// condition left.
const var_reassigned_in_else_if_conditions: TestCase = .{
    .name = "a var reassigned in each condition of an else-if chain keeps each value",
    .source_kind = .module,
    .source =
    \\f : I64 -> I64
    \\f = |n| {
    \\    var $x = n
    \\    y = if {
    \\        $x = $x + 1
    \\        $x == 5
    \\    } { $x } else if {
    \\        $x = $x * 10
    \\        $x == 20
    \\    } { $x + 1 } else { $x + 100 }
    \\    y * 1000 + $x
    \\}
    \\
    \\main = (f(4), f(1), f(2))
    ,
    .expected = .{ .inspect_str = "(5005, 21020, 130030)" },
};

// In tail position every branch returns, and still starts from the version
// the condition leaves.
const var_reassigned_in_tail_if_condition: TestCase = .{
    .name = "a var reassigned in a tail if condition keeps that value in the branches",
    .source_kind = .module,
    .source =
    \\g : I64 -> I64
    \\g = |n| {
    \\    var $x = n
    \\    if {
    \\        $x = $x * 3
    \\        $x > 5
    \\    } { $x } else { $x + 100 }
    \\}
    \\
    \\main = (g(1), g(2))
    ,
    .expected = .{ .inspect_str = "(103, 6)" },
};

// A match scrutinee runs before every guard and branch, so they and the code
// after the match read a variable the scrutinee reassigns at the version it
// leaves.
const var_reassigned_in_match_scrutinee: TestCase = .{
    .name = "a var reassigned in a match scrutinee keeps that value in the branches and after",
    .source_kind = .module,
    .source =
    \\f : I64 -> I64
    \\f = |n| {
    \\    var $x = n
    \\    y = match {
    \\        $x = $x + 1
    \\        $x == 2
    \\    } {
    \\        True => $x
    \\        False => $x + 100
    \\    }
    \\    y * 1000 + $x
    \\}
    \\
    \\main = (f(1), f(5))
    ,
    .expected = .{ .inspect_str = "(2002, 106006)" },
};

// Alternatives sharing one body, and a guard, read the scrutinee's version
// too.
const var_reassigned_in_match_scrutinee_read_by_guard_and_shared_arm: TestCase = .{
    .name = "a var reassigned in a match scrutinee keeps that value in guards and shared arms",
    .source_kind = .module,
    .source =
    \\f : I64 -> I64
    \\f = |n| {
    \\    var $x = n
    \\    y = match {
    \\        $x = $x * 2
    \\        if $x > 4 Red else if $x > 2 Green else Blue
    \\    } {
    \\        Red | Green => $x
    \\        Blue if $x > 0 => $x + 100
    \\        Blue => 7
    \\    }
    \\    y * 1000 + $x
    \\}
    \\
    \\main = (f(1), f(3), f(0))
    ,
    .expected = .{ .inspect_str = "(102002, 6006, 7000)" },
};

const var_reassigned_in_tail_match_scrutinee: TestCase = .{
    .name = "a var reassigned in a tail match scrutinee keeps that value in the branches",
    .source_kind = .module,
    .source =
    \\g : I64 -> I64
    \\g = |n| {
    \\    var $x = n
    \\    match {
    \\        $x = $x * 3
    \\        $x > 5
    \\    } {
    \\        True => $x
    \\        False => $x + 100
    \\    }
    \\}
    \\
    \\main = (g(1), g(2))
    ,
    .expected = .{ .inspect_str = "(103, 6)" },
};

// A guard runs before its branch body, which reads a variable the guard
// reassigns at the version it leaves.
const var_reassigned_in_match_guard: TestCase = .{
    .name = "a var reassigned in a match guard keeps that value in its branch and after",
    .source_kind = .module,
    .source =
    \\f : I64 -> I64
    \\f = |n| {
    \\    var $x = n
    \\    y = match n {
    \\        k if {
    \\            $x = $x + 1
    \\            k > 0
    \\        } => $x
    \\        _ => 100
    \\    }
    \\    y * 1000 + $x
    \\}
    \\
    \\main = (f(1), f(5))
    ,
    .expected = .{ .inspect_str = "(2002, 6006)" },
};

// A guard of several alternatives sharing one body, reassigning a
// reference-counted var.
const refcounted_var_reassigned_in_guard_of_alternatives: TestCase = .{
    .name = "a refcounted var reassigned in a guard of alternatives keeps that value in their body and after",
    .source_kind = .module,
    .source =
    \\f : List(Str), Str -> Str
    \\f = |items, sep| {
    \\    var $acc = Str.concat("start", sep)
    \\    tag = match items {
    \\        [first, ..] | [_, first] if {
    \\            $acc = Str.concat($acc, first)
    \\            Str.count_utf8_bytes(first) > 2
    \\        } => Str.concat($acc, "!")
    \\        [] => "none"
    \\        _ => "other"
    \\    }
    \\    "${tag}|${$acc}"
    \\}
    \\
    \\main = (f(["hello", "x"], ":"), f([], ":"))
    ,
    .expected = .{ .inspect_str = "(\"start:hello!|start:hello\", \"none|start:\")" },
};

const regression_cases = [_]TestCase{
    .{
        // `Str.from_utf8_lossy` returns independently owned storage. The Wasm
        // lowering must not reinterpret the consumed List allocation as the
        // returned Str, because ARC releases the List independently.
        .name = "wasm Str.from_utf8_lossy result remains owned after its input is released",
        .source_kind = .module,
        .source =
        \\main : U64
        \\main = {
        \\    bytes = List.repeat(97.U8, 64)
        \\    decoded = Str.from_utf8_lossy(bytes)
        \\    copies = [decoded, decoded]
        \\    Str.count_utf8_bytes(decoded) + List.len(copies)
        \\}
        ,
        .expected = .{ .inspect_str = "66" },
    },
    .{
        // One statement consuming the same list in two argument positions.
        // Both consumes happen whenever the statement runs, so the value has
        // two live references and the write must not land in place: doing so
        // would rewrite the buffer being read from. No execution path has to
        // be explored to know that, which is what makes this shape a hole for
        // a uniqueness check that only reasons about paths between statements.
        .name = "list concatenated with itself keeps both copies intact",
        .source_kind = .module,
        .source =
        \\main : List(U64)
        \\main = {
        \\    xs = [1, 2, 3]
        \\    List.concat(xs, xs)
        \\}
        ,
        .expected = .{ .inspect_str = "[1, 2, 3, 1, 2, 3]" },
    },
    .{
        // The same shape with room to grow. Spare capacity is what makes an
        // in-place concat physically possible, so a wrong uniqueness verdict
        // corrupts the result here rather than being hidden by a reallocation.
        .name = "list with spare capacity concatenated with itself keeps both copies intact",
        .source_kind = .module,
        .source =
        \\main : List(U64)
        \\main = {
        \\    xs = List.with_capacity(16)
        \\    ys = xs.append(1).append(2).append(3)
        \\    List.concat(ys, ys)
        \\}
        ,
        .expected = .{ .inspect_str = "[1, 2, 3, 1, 2, 3]" },
    },
    .{
        .name = "regression: Dict uses a custom nominal key hash method",
        .source_kind = .module,
        .source =
        \\import KeyMod
        \\
        \\main = match (KeyMod.Key.parse("en-US"), KeyMod.Key.parse("EN-us")) {
        \\    (Ok(stored), Ok(lookup)) => Dict.single(stored, "found").get(lookup)
        \\    _ => Err(KeyNotFound)
        \\}
        ,
        .imports = &.{.{
            .name = "KeyMod",
            .source =
            \\Key :: { raw : Str }.{
            \\    make : Str -> Key
            \\    make = |raw| Key.{ raw }
            \\    parse : Str -> Try(Key, [Invalid])
            \\    parse = |raw| Ok(Key.{ raw })
            \\    is_eq : Key, Key -> Bool
            \\    is_eq = |left, right| ascii_lower(left.raw) == ascii_lower(right.raw)
            \\    to_hash : Key, Hasher -> Hasher
            \\    to_hash = |key, hasher| Str.to_hash(ascii_lower(key.raw), hasher)
            \\}
            \\
            \\ascii_lower : Str -> Str
            \\ascii_lower = |input|
            \\    Str.from_utf8_lossy(Str.to_utf8(input).map(|byte|
            \\        if byte >= 65 and byte <= 90 { byte + 32 } else { byte }))
            ,
        }},
        .expected = .{ .inspect_str = "Ok(\"found\")" },
    },
    .{
        .name = "regression B004: polymorphic function inside tuple constant is concretely sealed",
        .source_kind = .module,
        .source =
        \\t = (|x| x, 0)
        \\
        \\main = (t.0)(1.I64)
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "regression B005: signed min-int division overflow crashes",
        .source = "(-128.I8) // -1.I8",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B006: signed min-int negate overflow crashes",
        .source = "I8.negate(-128)",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B007: Dec suffix preserves exact decimal source text",
        .source = "100000.0.Dec == 100000.Dec",
        .expected = .{ .inspect_str = "True" },
    },
    .{
        .name = "regression B008: out-of-range Dec suffix literal is rejected",
        .source = "170141183460469231732.0.Dec",
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B009: inferred out-of-range Dec literal is rejected",
        .source_kind = .module,
        .source =
        \\main : Dec
        \\main = 170141183460469231732.0
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B010: Dec multiplication overflow is a Roc crash",
        .source = "170141183460469231731.0.Dec * 2.0.Dec",
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B012: F64.to_i8_try has a runtime body",
        .source = "F64.to_i8_try(42.0)",
        .expected = .{ .inspect_str = "Ok(42)" },
    },
    .{
        .name = "regression B013: F64.to_i8_wrap wraps out-of-range inputs",
        .source = "F64.to_i8_wrap(128.0)",
        .expected = .{ .inspect_str = "-128" },
    },
    .{
        .name = "regression B018: duplicate tag names in nominal declarations are rejected",
        .source_kind = .module,
        .source =
        \\Foo := [A, A]
        \\
        \\main = 1
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B019: duplicate record fields in nominal declarations are rejected",
        .source_kind = .module,
        .source =
        \\Foo := { x : U8, x : U16 }
        \\
        \\main = 1
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B021: duplicate type parameters are rejected",
        .source_kind = .module,
        .source =
        \\F(a, a) : a
        \\
        \\main : F(I64, Str)
        \\main = "x"
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B022: ellipsis expression crashes when reached",
        .source_kind = .module,
        .source =
        \\main = ...
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B024: nested closure captures enclosing lambda parameter",
        .source_kind = .module,
        .source =
        \\main = (|x| {
        \\    g = || x
        \\    g()
        \\})(1.I64)
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "regression B026: local partial record destructuring preserves row fields",
        .source_kind = .module,
        .source =
        \\main = {
        \\    r = { a: 1.I64, b: 2.I64 }
        \\    f = |{ a, .. }| a
        \\    f(r)
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "regression B028: compile-time list-pattern failure becomes Roc crash",
        .source_kind = .module,
        .source =
        \\main : I64
        \\main = (|[a]| a)([])
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B029: unannotated crash constant becomes Roc crash",
        .source_kind = .module,
        .source =
        \\main = {
        \\    crash "x"
        \\}
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B030: out-of-range I8 literal is rejected",
        .source_kind = .module,
        .source =
        \\main : I8
        \\main = 128
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B031: very large decimal fraction literal is rejected",
        .source = "999999999999999999999999999999999999999.0 == 0.0",
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B035: out-of-bounds tuple projection is rejected",
        .source_kind = .module,
        .source =
        \\main = (1, 2).2
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B036: or-pattern alternatives bind the same names",
        .source_kind = .module,
        .source =
        \\main = match Err(2) {
        \\    Ok(x) | Err(y) => x
        \\}
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B038: fractional decimal literal does not type-check as I64",
        .source_kind = .module,
        .source =
        \\main : I64
        \\main = 1.0
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B042: type error in match scrutinee is reported",
        .source_kind = .module,
        .source =
        \\f = |_| { b: match 0 - { a: 1, b: 2 } {
        \\    _ => 1
        \\} }
        \\
        \\main = f(0)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B045: custom from_numeral literal lowers through the nominal method",
        .source_kind = .module,
        .source =
        \\MyNum := [Blah].{
        \\    from_numeral : Numeral -> Try(MyNum, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Blah)
        \\}
        \\
        \\main : MyNum
        \\main = 42
        ,
        .expected = .{ .inspect_str = "Blah" },
    },
    .{
        .name = "regression B046: heterogeneous custom times dispatch lowers its argument as I64",
        .source_kind = .module,
        .source =
        \\Duration := { seconds: I64 }.{
        \\    times : Duration, I64 -> Duration
        \\    times = |d, n| { seconds: d.seconds * n }
        \\}
        \\
        \\my_duration : Duration
        \\my_duration = { seconds: 60 }
        \\
        \\result : Duration
        \\result = my_duration.times(5)
        \\
        \\main = result.seconds
        ,
        .expected = .{ .inspect_str = "300" },
    },
    .{
        .name = "regression B047: empty tag-union constant is not planned as runtime payload",
        .source_kind = .module,
        .source =
        \\x : Try(I64, [])
        \\x = Ok(42)
        \\
        \\main = x
        ,
        .expected = .{ .inspect_str = "Ok(42)" },
    },
    .{
        .name = "regression B049: unannotated numeric literal match is non-exhaustive",
        .source_kind = .module,
        .source =
        \\f = |n| match n {
        \\    30 => "thirty"
        \\}
        \\
        \\main = f(31)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B050: chained attached-method calls keep checked targets",
        .source_kind = .module,
        .source =
        \\Container(a) := [Value(a)].{
        \\    add2 = |container| container.add1().add1()
        \\
        \\    add1 = |container| container.map(|val| val + 1.I64)
        \\
        \\    map : Container(a), (a -> b) -> Container(b)
        \\    map = |Value(val), f| Value(f(val))
        \\}
        \\
        \\main = Container.Value(100.I64).add2()
        ,
        .expected = .{ .inspect_str = "Value(102)" },
    },
    .{
        .name = "regression B051: recursive attached-method call preserves nominal payload",
        .source_kind = .module,
        .source =
        \\Wrapper(a) := [Val(a)].{
        \\    apply_n = |Wrapper.Val(x), f, n| {
        \\        if n == 0.U64 {
        \\            Wrapper.Val(x)
        \\        } else {
        \\            Wrapper.Val(f(x)).apply_n(f, 0.U64)
        \\        }
        \\    }
        \\}
        \\
        \\main = Wrapper.Val(1.U64).apply_n(|x| x + 1.U64, 1.U64)
        ,
        .expected = .{ .inspect_str = "Val(2)" },
    },
    .{
        .name = "regression B052: stored returned closure preserves captured values",
        .source_kind = .module,
        .source =
        \\x : U8
        \\x = 10
        \\
        \\process = |y| |_| [x, y]
        \\
        \\main = {
        \\    f = process(1.U8)
        \\    f(0.U8)
        \\}
        ,
        .expected = .{ .inspect_str = "[10, 1]" },
    },
    .{
        .name = "regression B056: missing method inside function body is reported",
        .source_kind = .module,
        .source =
        \\f = |_| 1.nope()
        \\
        \\main = f(0)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B059: compile-time constant pattern failure becomes Roc crash",
        .source_kind = .module,
        .source =
        \\f = |0| 1
        \\
        \\main = f(1)
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "regression B060: record-rest declaration pattern preserves rest fields",
        .source_kind = .module,
        .source =
        \\main = {
        \\    { a, ..rest } = { a: 1.I64, b: 2.I64 }
        \\    rest.b
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "regression B063: extensible tag-union alias rejects non-union extension",
        .source_kind = .module,
        .source =
        \\A(x) : [Red, ..x]
        \\
        \\f : A(I64) -> I64
        \\f = |_| 1
        \\
        \\main = f(Red)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B065: huge integer Dec suffix literal is rejected",
        .source_kind = .module,
        .source =
        \\main = 99999999999999999999999999999999999999.Dec
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B068: Str.inspect handles values containing uninhabited tag unions",
        .source_kind = .module,
        .source =
        \\main = {
        \\    x : Try(I64, [])
        \\    x = Ok(1)
        \\    Str.inspect(x)
        \\}
        ,
        .expected = .{ .inspect_str = "\"Ok(1)\"" },
    },
    .{
        .name = "regression B076: F64.from_str rejects out-of-range finite inputs",
        .source = "F64.from_str(\"1e999\")",
        .expected = .{ .inspect_str = "Err(BadNumStr)" },
    },
    .{
        .name = "regression B077: signed right shift by type width preserves sign",
        .source = "I8.shr_wrap(-1, 8)",
        .expected = .{ .inspect_str = "-1" },
    },
    .{
        .name = "regression B078: guarded-only match is non-exhaustive",
        .source_kind = .module,
        .source =
        \\main = match 1.I64 {
        \\    x if x == 2.I64 => x
        \\}
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B079: nested Box.box around boxed function preserves callable shape",
        .source_kind = .module,
        .source =
        \\main = {
        \\    f = Box.box(Box.box(|x| x + 1.I64))
        \\    Box.unbox(Box.unbox(f))(1.I64)
        \\}
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "regression B080: bound immediately-invoked lambda return does not crash",
        .source_kind = .module,
        .source =
        \\main = {
        \\    _ = (|| { return {} })()
        \\    {}
        \\}
        ,
        .expected = .{ .inspect_str = "{}" },
    },
    .{
        .name = "regression B082: break inside nested lambda is rejected",
        .source_kind = .module,
        .source =
        \\main = {
        \\    var $n = 0.I64
        \\    while $n < 1 {
        \\        f = || { break }
        \\        f()
        \\        $n = $n + 1
        \\    }
        \\}
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B085: nominal plus operator uses attached method",
        .source_kind = .module,
        .source =
        \\Thing := [Thing(I64)].{
        \\    plus : Thing, Thing -> Thing
        \\    plus = |_, _| Thing(99)
        \\}
        \\
        \\main = {
        \\    a : Thing
        \\    a = Thing(1.I64)
        \\
        \\    b : Thing
        \\    b = Thing(2.I64)
        \\
        \\    (a.plus(b), a + b)
        \\}
        ,
        .expected = .{ .inspect_str = "(Thing(99), Thing(99))" },
    },
    .{
        .name = "regression B088: list rest-only pattern preserves list type",
        .source_kind = .module,
        .source =
        \\main = (|[.. as rest]| rest)([])
        ,
        .expected = .{ .inspect_str = "[]" },
    },
    .{
        .name = "regression B090: record extension alias rejects non-record extension",
        .source_kind = .module,
        .source =
        \\R(x) : { a : I64, ..x }
        \\
        \\f : R(List(I64)) -> I64
        \\f = |r| r.a
        \\
        \\main = 1
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B091: top-level constant with an unpinned item type inspects as its value",
        .source_kind = .module,
        .source =
        \\x = []
        \\
        \\main = Str.inspect(x)
        ,
        .expected = .{ .inspect_str = "\"[]\"" },
    },
    .{
        .name = "regression B092: ambiguous List.sum on empty list is rejected",
        .source = "List.sum([])",
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B095: record builder map2 must return B(c)",
        .source_kind = .module,
        .source =
        \\B(a) := { value : a }.{
        \\    map2 : B(a), B(b), (a, b -> c) -> B(a)
        \\    map2 = |ba, _bb, _f| ba
        \\
        \\    pure : a -> B(a)
        \\    pure = |x| { value: x }
        \\
        \\    run : B(a) -> a
        \\    run = |b| b.value
        \\}
        \\
        \\main = { a: B.pure(1.I64), b: B.pure(2.I64) }.B.run()
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B096: record extension aliases reject duplicate fields from extension args",
        .source_kind = .module,
        .source =
        \\Ext : { a : Str }
        \\R(x) : { a : I64, ..x }
        \\
        \\f : R(Ext) -> I64
        \\f = |r| r.a
        \\
        \\main = f({ a: 1.I64 })
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B097: tag-union extension aliases reject duplicate tags from extension args",
        .source_kind = .module,
        .source =
        \\Ext : [A]
        \\T(x) : [A, ..x]
        \\
        \\f : T(Ext) -> I64
        \\f = |t| match t {
        \\    A => 1
        \\}
        \\
        \\main = f(A)
        ,
        .expected = .{ .problem = {} },
    },
    .{
        .name = "regression B098: polymorphic record update preserves row fields",
        .source_kind = .module,
        .source =
        \\set = |r| { ..r, a: 2.I64 }
        \\
        \\main = set({ a: 1.I64, b: "x" }).b
        ,
        .expected = .{ .inspect_str = "\"x\"" },
    },
    .{
        .name = "regression B099: return inside aggregate-stored closure returns value",
        .source_kind = .module,
        .source =
        \\main = {
        \\    r = { f: |x| {
        \\        return x
        \\        x + 1
        \\    } }
        \\
        \\    (r.f)(1.I64)
        \\}
        ,
        .expected = .{ .inspect_str = "1" },
    },
    .{
        .name = "regression B100: for loop list pattern materializes before IR lowering",
        .source_kind = .module,
        .source =
        \\main = {
        \\    var $out = 0.I64
        \\    for [a, b] in [[1.I64, 2.I64]] {
        \\        $out = a + b
        \\    }
        \\    $out
        \\}
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        .name = "regression B101: monotype function template was assigned two lifted function ids",
        .source_kind = .module,
        .source =
        \\Foo(a) := [Bar(a), Baz].{
        \\    is_eq : _
        \\}
        \\
        \\combine : Foo(a), Foo(b), (a, b -> c) -> Foo(c)
        \\combine = |ma, mb, f|
        \\    match (ma, mb) {
        \\        (Bar(a), Bar(b)) => Bar(f(a, b))
        \\        _ => Baz
        \\    }
        \\
        \\main = (combine(Baz, Baz, |a, b| a + b) == Baz, combine(Bar(1), Bar(2), |a, b| a + b) == Bar(3))
        ,
        .expected = .{ .inspect_str = "(True, True)" },
    },
    .{
        .name = "regression B102: recursive Monotype record lowering keeps field span stable",
        .source_kind = .module,
        .source =
        \\Leaf : {
        \\    v01 : I64, v02 : I64, v03 : I64, v04 : I64,
        \\    v05 : I64, v06 : I64, v07 : I64, v08 : I64,
        \\    v09 : I64, v10 : I64, v11 : I64, v12 : I64,
        \\    v13 : I64, v14 : I64, v15 : I64, v16 : I64,
        \\}
        \\
        \\Outer : {
        \\    f01 : Leaf, f02 : Leaf, f03 : Leaf, f04 : Leaf,
        \\    f05 : Leaf, f06 : Leaf, f07 : Leaf, f08 : Leaf,
        \\    f09 : Leaf, f10 : Leaf, f11 : Leaf, f12 : Leaf,
        \\    f13 : Leaf, f14 : Leaf, f15 : Leaf, f16 : Leaf,
        \\    f17 : Leaf, f18 : Leaf, f19 : Leaf, f20 : Leaf,
        \\    f21 : Leaf, f22 : Leaf, f23 : Leaf, f24 : Leaf,
        \\}
        \\
        \\leaf : I64 -> Leaf
        \\leaf = |n| {
        \\    v01: n, v02: n, v03: n, v04: n,
        \\    v05: n, v06: n, v07: n, v08: n,
        \\    v09: n, v10: n, v11: n, v12: n,
        \\    v13: n, v14: n, v15: n, v16: n,
        \\}
        \\
        \\main : I64
        \\main = {
        \\    r : Outer
        \\    r = {
        \\        f01: leaf(1.I64), f02: leaf(2.I64), f03: leaf(3.I64), f04: leaf(4.I64),
        \\        f05: leaf(5.I64), f06: leaf(6.I64), f07: leaf(7.I64), f08: leaf(8.I64),
        \\        f09: leaf(9.I64), f10: leaf(10.I64), f11: leaf(11.I64), f12: leaf(12.I64),
        \\        f13: leaf(13.I64), f14: leaf(14.I64), f15: leaf(15.I64), f16: leaf(16.I64),
        \\        f17: leaf(17.I64), f18: leaf(18.I64), f19: leaf(19.I64), f20: leaf(20.I64),
        \\        f21: leaf(21.I64), f22: leaf(22.I64), f23: leaf(23.I64), f24: leaf(24.I64),
        \\    }
        \\    r.f24.v16
        \\}
        ,
        .expected = .{ .inspect_str = "24" },
    },
    .{
        .name = "regression B103: dispatched imported-module method returning a multi-field record panics in monotype lowering (#9591)",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Foo",
            .source =
            \\Foo :: { id : U64 }.{
            \\    bar : U64 -> Foo
            \\    bar = |id| { id: id }
            \\
            \\    baz : Foo, {} -> { a : I32, b : I32 }
            \\    baz = |_, {}| { a: 0, b: 0 }
            \\}
            ,
        }},
        .source =
        \\import Foo exposing [bar]
        \\
        \\main = {
        \\    out = bar(0).baz({})
        \\    out.a
        \\}
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        .name = "regression: dictionary thunk preserves a dynamic erased return descriptor",
        .source_kind = .module,
        .source =
        \\Generator(a) : U64 -> { value : a, state : U64 }
        \\
        \\list : Generator(a), U64 -> Generator(List(a))
        \\list = |generator, length| {
        \\    |state| {
        \\        var $state = state
        \\        var $result = List.with_capacity(length)
        \\
        \\        for _ in 0..<length {
        \\            { value: item, state: $state } = generator($state)
        \\            $result = $result.append(item)
        \\        }
        \\
        \\        { value: $result, state: $state }
        \\    }
        \\}
        \\
        \\main = {
        \\    generator : Generator(U64)
        \\    generator = |state| { value: state, state: state + 1 }
        \\
        \\    list(generator, 3)(0.U64).value
        \\}
        ,
        .expected = .{ .inspect_str = "[0, 1, 2]" },
    },
    .{
        .name = "regression: concrete tag field keeps its source descriptor at a dynamic boundary",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Request",
            .source =
            \\Request :: {
            \\    timeout_ms : [TimeoutMilliseconds(U64), NoTimeout],
            \\}.{
            \\    new : Request
            \\    new = { timeout_ms: NoTimeout }
            \\    with_timeout : Request, [TimeoutMilliseconds(U64), NoTimeout] -> Request
            \\    with_timeout = |req, timeout_ms| { ..req, timeout_ms }
            \\    timeout : Request -> [TimeoutMilliseconds(U64), NoTimeout]
            \\    timeout = |req| req.timeout_ms
            \\}
            ,
        }},
        .source =
        \\import Request
        \\main = {
        \\    request = Request.new.with_timeout(TimeoutMilliseconds(250))
        \\    request.timeout()
        \\}
        ,
        .expected = .{ .inspect_str = "TimeoutMilliseconds(250)" },
    },
    .{
        .name = "regression: imported from_quote conversion restores its finalized constant",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Path",
            .source =
            \\Path := [Utf8(Str)].{
            \\    from_quote : Str -> Try(Path, [BadQuotedBytes(Str)])
            \\    from_quote = |str| Ok(Utf8(str))
            \\}
            ,
        }},
        .source =
        \\import Path
        \\main : Path.Path
        \\main = "config.txt"
        ,
        .expected = .{ .inspect_str = "Utf8(\"config.txt\")" },
    },
    .{
        .name = "regression: imported polymorphic from_quote lowers its generated operand",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Make",
            .source =
            \\Make := [].{
            \\    make : {} -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
            \\    make = |_| "Roc"
            \\}
            ,
        }},
        .source =
        \\import Make
        \\Tag := [Tag(Str)].{
        \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Tag(str))
        \\}
        \\main : Tag
        \\main = Make.make({})
        ,
        .expected = .{ .inspect_str = "Tag(\"Roc\")" },
    },
    .{
        .name = "regression: imported polymorphic from_numeral lowers its generated operand",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Make",
            .source =
            \\Make := [].{
            \\    make : {} -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]
            \\    make = |_| 42
            \\}
            ,
        }},
        .source =
        \\import Make
        \\Tally := [Tally(U64)].{
        \\    from_numeral : Numeral -> Try(Tally, [InvalidNumeral(Str)])
        \\    from_numeral = |numeral| Ok(Tally(numeral.digits_before_pt().len()))
        \\}
        \\main : Tally
        \\main = Make.make({})
        ,
        .expected = .{ .inspect_str = "Tally(1)" },
    },
    .{
        .name = "regression: imported polymorphic interpolation preserves its iterator item descriptor",
        .source_kind = .module,
        .imports = &.{.{
            .name = "Make",
            .source =
            \\Make := [].{
            \\    make : Str -> a where [a.from_interpolation : List(Str) -> Try((Iter(Str) -> a), [InvalidInterpolation(Str)])]
            \\    make = |name| "hello ${name}!"
            \\}
            ,
        }},
        .source =
        \\import Make
        \\Greeting := [Greeting(Str)].{
        \\    from_interpolation : List(Str) -> Try((Iter(Str) -> Greeting), [InvalidInterpolation(Str)])
        \\    from_interpolation = |segments| Str.from_interpolation(segments).map_ok(|assemble| |values| Greeting(assemble(values)))
        \\}
        \\main : Greeting
        \\main = Make.make("Roc")
        ,
        .expected = .{ .inspect_str = "Greeting(\"hello Roc!\")" },
    },
    .{
        // #9700: a match with many fixed-length list patterns must lower to LIR
        // whose size is linear in the patterns, not exponential. Each list
        // branch shares one miss target, so this compiles quickly; before the
        // fix the shared fallback was re-materialized per element test, giving
        // ~(elements+1)^branches statements that exhausted memory at compile
        // time. A regression here reappears as an out-of-memory/timeout, not a
        // wrong value.
        .name = "issue 9700: long match of List(U8) does not blow up compilation",
        .source_kind = .module,
        .source =
        \\to_instruction : List(U8) -> Try(U8, [InvalidCodon])
        \\to_instruction = |codon| {
        \\    match codon {
        \\        ['A', 'U', 'G'] => Ok(1)
        \\        ['U', 'U', 'U'] => Ok(2)
        \\        ['U', 'U', 'C'] => Ok(3)
        \\        ['U', 'U', 'A'] => Ok(4)
        \\        ['U', 'U', 'G'] => Ok(5)
        \\        ['U', 'C', 'U'] => Ok(6)
        \\        ['U', 'C', 'C'] => Ok(7)
        \\        ['U', 'C', 'A'] => Ok(8)
        \\        ['U', 'C', 'G'] => Ok(9)
        \\        ['U', 'A', 'U'] => Ok(10)
        \\        ['U', 'A', 'C'] => Ok(11)
        \\        ['U', 'G', 'U'] => Ok(12)
        \\        ['U', 'G', 'C'] => Ok(13)
        \\        ['U', 'G', 'G'] => Ok(14)
        \\        ['U', 'A', 'A'] => Ok(15)
        \\        ['U', 'A', 'G'] => Ok(16)
        \\        ['U', 'G', 'A'] => Ok(17)
        \\        _ => Err(InvalidCodon)
        \\    }
        \\}
        \\
        \\main = to_instruction(Str.to_utf8("UUC"))
        ,
        .expected = .{ .inspect_str = "Ok(3)" },
    },
    .{
        // A local function returning a two-member lambda set is instantiated at
        // its uses, so its declaration owns an evidence scope that carries the
        // members' dispatch requirements. Checking records that instantiation
        // whatever rank the definition's pattern var settles at.
        .name = "regression: local function returning a two-member lambda set dispatches both members",
        .source =
        \\{
        \\    pick = |flag| if flag { |x| x + 1.I64 } else { |x| x * 2.I64 }
        \\    f = pick(True)
        \\    g = pick(False)
        \\    (f(10.I64), g(10.I64))
        \\}
        ,
        .expected = .{ .inspect_str = "(11, 20)" },
    },
    .{
        .name = "copied method requirements (lss): closure over two receivers whose nested call's requirement is replaced",
        .source_kind = .module,
        .source =
        \\func = |a, b| {
        \\    add_ab = |x| a + b + x
        \\    add_ab(10)
        \\}
        \\
        \\main = func(1.U64, 2)
        ,
        .expected = .{ .inspect_str = "13" },
    },
    .{
        .name = "copied method requirements (boxy): closure over two receivers whose nested call's requirement is replaced",
        .source_kind = .module,
        .source =
        \\func = |a, b| {
        \\    add_ab = |x| a + b + x
        \\    add_ab(10)
        \\}
        \\
        \\main = func(1.U64, 2)
        ,
        .expected = .{ .inspect_str = "13" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): nested definition called twice through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> U64
        \\    read = |s| s.n
        \\}
        \\
        \\poly = |s, t| {
        \\    helper = |x| s.read() + x
        \\    (helper(t), helper(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = poly(src, 2)
        ,
        .expected = .{ .inspect_str = "(7, 8)" },
    },
    .{
        .name = "copied method requirements (boxy): nested definition called twice through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> U64
        \\    read = |s| s.n
        \\}
        \\
        \\poly = |s, t| {
        \\    helper = |x| s.read() + x
        \\    (helper(t), helper(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = poly(src, 2)
        ,
        .expected = .{ .inspect_str = "(7, 8)" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): nested definition with ? called twice through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> Try(U64, [Other])
        \\    read = |s| if s.n > 5 Err(Other) else Ok(s.n)
        \\}
        \\
        \\poly = |s, t| {
        \\    helper = |x| {
        \\        m = s.read()?
        \\        Ok(m + x)
        \\    }
        \\    (helper(t), helper(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = poly(src, 2)
        ,
        .expected = .{ .inspect_str = "(Ok(7), Ok(8))" },
    },
    .{
        .name = "copied method requirements (boxy): nested definition with ? called twice through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> Try(U64, [Other])
        \\    read = |s| if s.n > 5 Err(Other) else Ok(s.n)
        \\}
        \\
        \\poly = |s, t| {
        \\    helper = |x| {
        \\        m = s.read()?
        \\        Ok(m + x)
        \\    }
        \\    (helper(t), helper(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = poly(src, 2)
        ,
        .expected = .{ .inspect_str = "(Ok(7), Ok(8))" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): escaping nested definition keeps its method requirement",
        .source_kind = .module,
        .source =
        \\W := [W].{
        \\    wrap : W, x -> List(x)
        \\    wrap = |_, x| [x, x]
        \\}
        \\
        \\a = |outer| {
        \\    helper = |v| outer.wrap(v)
        \\    _x = List.len(helper(1.U8))
        \\    helper
        \\}
        \\
        \\main = List.len(a(W.W)(3.U8))
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        .name = "copied method requirements (boxy): escaping nested definition keeps its method requirement",
        .source_kind = .module,
        .source =
        \\W := [W].{
        \\    wrap : W, x -> List(x)
        \\    wrap = |_, x| [x, x]
        \\}
        \\
        \\a = |outer| {
        \\    helper = |v| outer.wrap(v)
        \\    _x = List.len(helper(1.U8))
        \\    helper
        \\}
        \\
        \\main = List.len(a(W.W)(3.U8))
        ,
        .expected = .{ .inspect_str = "2" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): nested definitions sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    helper = |v| outer.id(v)
        \\    other = |w| helper(w)
        \\    other(helper(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "copied method requirements (boxy): nested definitions sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    helper = |v| outer.id(v)
        \\    other = |w| helper(w)
        \\    other(helper(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): helpers nested two deep sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |v| {
        \\        h2 = |w| outer.id(w)
        \\        h2(v)
        \\    }
        \\    h1(h1(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "copied method requirements (boxy): helpers nested two deep sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |v| {
        \\        h2 = |w| outer.id(w)
        \\        h2(v)
        \\    }
        \\    h1(h1(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): helpers nested three deep, each used twice, sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |v| {
        \\        h2 = |w| {
        \\            h3 = |z| outer.id(z)
        \\            h3(h3(w))
        \\        }
        \\        h2(h2(v))
        \\    }
        \\    h1(h1(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        .name = "copied method requirements (boxy): helpers nested three deep, each used twice, sharing an enclosing receiver's method",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |v| {
        \\        h2 = |w| {
        \\            h3 = |z| outer.id(z)
        \\            h3(h3(w))
        \\        }
        \\        h2(h2(v))
        \\    }
        \\    h1(h1(x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "5" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): helpers nested two deep with ? through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> Try(U64, [Other])
        \\    read = |s| if s.n > 5 Err(Other) else Ok(s.n)
        \\}
        \\
        \\a = |s, t| {
        \\    h1 = |v| {
        \\        h2 = |x| {
        \\            m = s.read()?
        \\            Ok(m + x)
        \\        }
        \\        first = h2(v)?
        \\        h2(first)
        \\    }
        \\    (h1(t), h1(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = a(src, 2)
        ,
        .expected = .{ .inspect_str = "(Ok(12), Ok(13))" },
    },
    .{
        .name = "copied method requirements (boxy): helpers nested two deep with ? through a method on the enclosing argument",
        .source_kind = .module,
        .source =
        \\Src := { n : U64 }.{
        \\    read : Src -> Try(U64, [Other])
        \\    read = |s| if s.n > 5 Err(Other) else Ok(s.n)
        \\}
        \\
        \\a = |s, t| {
        \\    h1 = |v| {
        \\        h2 = |x| {
        \\            m = s.read()?
        \\            Ok(m + x)
        \\        }
        \\        first = h2(v)?
        \\        h2(first)
        \\    }
        \\    (h1(t), h1(t + 1))
        \\}
        \\
        \\src : Src
        \\src = { n: 5 }
        \\
        \\main = a(src, 2)
        ,
        .expected = .{ .inspect_str = "(Ok(12), Ok(13))" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): nested helper with its own generic parameter beside the captured receiver",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\P := [P].{
        \\    pick : P, x -> U64
        \\    pick = |_, _| 1
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |p, v| {
        \\        h2 = |q, w| outer.id(w) + q.pick(w)
        \\        h2(P.P, h2(p, v))
        \\    }
        \\    h1(P.P, h1(P.P, x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "9" },
    },
    .{
        .name = "copied method requirements (boxy): nested helper with its own generic parameter beside the captured receiver",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\P := [P].{
        \\    pick : P, x -> U64
        \\    pick = |_, _| 1
        \\}
        \\
        \\a = |outer, x| {
        \\    h1 = |p, v| {
        \\        h2 = |q, w| outer.id(w) + q.pick(w)
        \\        h2(P.P, h2(p, v))
        \\    }
        \\    h1(P.P, h1(P.P, x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "9" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        .name = "copied method requirements (lss): nested helper adding to its captured receiver's method result, used twice",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\P := [P].{
        \\    pick : P, x -> U64
        \\    pick = |_, _| 1
        \\}
        \\
        \\a = |outer, x| {
        \\    h2 = |q, w| outer.id(w) + q.pick(w)
        \\    h2(P.P, h2(P.P, x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        .name = "copied method requirements (boxy): nested helper adding to its captured receiver's method result, used twice",
        .source_kind = .module,
        .source =
        \\I := [I].{
        \\    id : I, x -> x
        \\    id = |_, x| x
        \\}
        \\
        \\P := [P].{
        \\    pick : P, x -> U64
        \\    pick = |_, _| 1
        \\}
        \\
        \\a = |outer, x| {
        \\    h2 = |q, w| outer.id(w) + q.pick(w)
        \\    h2(P.P, h2(P.P, x))
        \\}
        \\
        \\main = a(I.I, 5.U64)
        ,
        .expected = .{ .inspect_str = "7" },
        .specialization_strategy = .boxy,
        .skip = .{ .wasm = true },
    },
    .{
        // Nothing pins the record's field kind: no annotation names the
        // record and no field is read. The field's value is a method call on
        // a list literal, whose generated iterator representation is selected
        // for the field's value cell before the record commits the field to
        // `required`.
        .name = "record literal with an unpinned field kind holds an iterator a method call on a list literal produces",
        .source_kind = .module,
        .source =
        \\count = |n| {
        \\    held = ({ items: [1.U8, 2].iter() }, n)
        \\    held.1
        \\}
        \\
        \\main : U64
        \\main = count(2)
        ,
        .expected = .{ .inspect_str = "2" },
    },
    .{
        // The same record passed through a generic function, whose request
        // keys on the record's type before the record is constructed.
        .name = "record literal with an unpinned field kind and an iterator field passes through a generic function",
        .source_kind = .module,
        .source =
        \\keep : a -> a
        \\keep = |value| value
        \\
        \\count = |n| {
        \\    held = (keep({ items: [1.U8, 2].iter().map(|item| item + 1) }), n)
        \\    held.1
        \\}
        \\
        \\main : U64
        \\main = count(3)
        ,
        .expected = .{ .inspect_str = "3" },
    },
    .{
        // Two calls of one generic function with records of one shape: the
        // second request's field kind is still undetermined when it joins the
        // first request, whose record is already constructed.
        .name = "two record literals with unpinned field kinds and iterator fields share one generic function request",
        .source_kind = .module,
        .source =
        \\keep : a -> a
        \\keep = |value| value
        \\
        \\count = |n| {
        \\    first = (keep({ items: [1.U8, 2].iter() }), n)
        \\    second = (keep({ items: [3.U8].iter() }), first.1 + 1)
        \\    second.1
        \\}
        \\
        \\main : U64
        \\main = count(4)
        ,
        .expected = .{ .inspect_str = "5" },
    },
    .{
        // Records of one shape built from different iterator producers share
        // one list element type.
        .name = "list of record literals with unpinned field kinds holds iterators from different producers",
        .source_kind = .module,
        .source =
        \\count = |n| {
        \\    held = ([{ items: [1.U8, 2].iter() }, { items: [3.U8].iter().map(|item| item + 1) }], n)
        \\    held.0.len() + held.1
        \\}
        \\
        \\main : U64
        \\main = count(5)
        ,
        .expected = .{ .inspect_str = "7" },
    },
    .{
        // Nothing produces the empty list's iterators, so the pattern binder
        // is the ordinary public `Iter`, and the loop's iterable request keeps
        // it from merging into the generated-private representation the other
        // branch produces. The match joins a public view with a private
        // selection.
        .name = "match joins a public iterator pattern binder with a produced iterator",
        .source_kind = .module,
        .source =
        \\digits = |seed| {
        \\    its : List(Iter(U8))
        \\    its = []
        \\    var $digits = seed
        \\    for item in (match its { [first, ..] => first, _ => [9.U8].iter() }) {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\main : U64
        \\main = digits(1)
        ,
        .expected = .{ .inspect_str = "19" },
    },
    .{
        // The same join with the produced iterator's branch first.
        .name = "match joins a produced iterator with a public iterator pattern binder",
        .source_kind = .module,
        .source =
        \\digits = |seed| {
        \\    its : List(Iter(U8))
        \\    its = []
        \\    var $digits = seed
        \\    for item in (match its { [] => [9.U8].iter().map(|item| item - 1), [first, ..] => first }) {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\main : U64
        \\main = digits(2)
        ,
        .expected = .{ .inspect_str = "28" },
    },
    .{
        .name = "Try default joins a public iterator payload with a produced iterator",
        .source_kind = .module,
        .source =
        \\digits = |seed| {
        \\    held : Try(Iter(U8), Str)
        \\    held = Err("none")
        \\    var $digits = seed
        \\    for item in (held ?? [7.U8, 8].iter()) {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\main : U64
        \\main = digits(3)
        ,
        .expected = .{ .inspect_str = "378" },
    },
    .{
        // The inner match selects a private representation over its public
        // branch, and the outer `if` joins that selection with another
        // producer's.
        .name = "nested join carries a public iterator branch into the outer selection",
        .source_kind = .module,
        .source =
        \\digits = |seed| {
        \\    its : List(Iter(U8))
        \\    its = []
        \\    var $digits = seed
        \\    for item in (if seed > 100 { [1.U8].iter() } else { match its { [first, ..] => first, _ => [9.U8].iter().map(|item| item - 3) } }) {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\main : U64
        \\main = digits(5)
        ,
        .expected = .{ .inspect_str = "56" },
    },
    .{
        // The early return yields a public iterator and the body's final
        // expression a generated-private one, which becomes the lambda's
        // output witness; the return names that same result.
        .name = "early return of a public iterator from a lambda whose body produces one",
        .source_kind = .module,
        .source =
        \\digits = |seed| {
        \\    its : List(Iter(U8))
        \\    its = []
        \\    pick = |held| {
        \\        for it in held {
        \\            return it
        \\        }
        \\        [9.U8].iter()
        \\    }
        \\    var $digits = seed
        \\    for item in pick(its) {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\main : U64
        \\main = digits(4)
        ,
        .expected = .{ .inspect_str = "49" },
    },
    .{
        // `Box.box` is specialized at a function whose result is a produced
        // iterator, so its parameter, a bare type variable, takes that
        // function's public interface.
        .name = "a boxed function returning a produced iterator is unboxed and called",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |n| {
        \\    make = Box.unbox(Box.box(|| [1.U8, 2].iter().map(|item| item + 1)))
        \\    digits(make()) + n
        \\}
        \\
        \\main : U64
        \\main = run(0)
        ,
        .expected = .{ .inspect_str = "23" },
    },
    .{
        // The loop's iterator is specialized at a list whose element is a
        // function with a produced iterator for a result.
        .name = "a list of functions returning produced iterators is walked and called",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |n| {
        \\    makers = [|| [1.U8, 2].iter(), || [3.U8].iter().map(|item| item + 1)]
        \\    var $total = 0.U64
        \\    for make in makers {
        \\        $total = $total * 100 + digits(make())
        \\    }
        \\    $total + n
        \\}
        \\
        \\main : U64
        \\main = run(0)
        ,
        .expected = .{ .inspect_str = "1204" },
    },
    .{
        // The identity's parameter is a bare type variable at each call, and
        // the function sits one container below it.
        .name = "functions returning iterators cross a generic procedure inside a record and a tag",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\id : a -> a
        \\id = |x| x
        \\
        \\run = |n| {
        \\    record = id({ make: || [1.U8, 2].iter(), count: 3.U64 })
        \\    tagged = id(if n > 0 { Ok(|| [5.U8, 6].iter()) } else { Err(6.U64) })
        \\    from_tag = match tagged {
        \\        Ok(make) => digits(make())
        \\        Err(code) => code
        \\    }
        \\    digits((record.make)()) * 1000 + record.count * 100 + from_tag
        \\}
        \\
        \\main : U64
        \\main = run(2)
        ,
        .expected = .{ .inspect_str = "12356" },
    },
    .{
        // The produced iterator is below a record field and below a second
        // function's result in the boxed function's type.
        .name = "a boxed function returns a record and a function that hold produced iterators",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |n| {
        \\    record = Box.unbox(Box.box(|| { it: [1.U8, 2].iter(), count: 3.U64 }))()
        \\    nested = Box.unbox(Box.box(|| || [4.U8, 5].iter()))
        \\    digits(record.it) * 1000 + record.count * 100 + digits(nested()()) + n
        \\}
        \\
        \\main : U64
        \\main = run(0)
        ,
        .expected = .{ .inspect_str = "12345" },
    },
    .{
        // Both branches are functions whose results are distinct produced
        // iterators; one of them crossed a box.
        .name = "an unboxed function returning a produced iterator joins a local one",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |n| {
        \\    held = Box.unbox(Box.box(|| [1.U8, 2].iter()))
        \\    make = if n > 1 { held } else { || [9.U8].iter().map(|item| item - 1) }
        \\    digits(make())
        \\}
        \\
        \\main : U64
        \\main = run(2) * 10 + run(1)
        ,
        .expected = .{ .inspect_str = "128" },
    },
    .{
        // The adapter's step matches the inner step result against a pattern
        // whose public `Iter(item)` holds private evidence through `item`, so
        // both sides of the relation hold some.
        .name = "an adapter over an iterator of produced iterators",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |seed| {
        \\    sums = [[1.U8, 2].iter(), [3.U8].iter()].iter().map(|it| digits(it))
        \\    var $total = seed
        \\    for sum in sums {
        \\        $total = $total * 100 + sum
        \\    }
        \\    $total
        \\}
        \\
        \\main : U64
        \\main = run(0)
        ,
        .expected = .{ .inspect_str = "1203" },
    },
    .{
        // The items are functions whose results are produced iterators.
        .name = "adapters over an iterator of functions returning produced iterators",
        .source_kind = .module,
        .source =
        \\digits : Iter(U8) -> U64
        \\digits = |items| {
        \\    var $digits = 0
        \\    for item in items {
        \\        $digits = $digits * 10 + item.to_u64()
        \\    }
        \\    $digits
        \\}
        \\
        \\run = |seed| {
        \\    made = [|| [1.U8, 2].iter(), || [3.U8].iter()].iter().map(|make| make())
        \\    kept = [|| [4.U8, 5].iter(), || [6.U8].iter()].iter().keep_if(|make| digits(make()) > 10)
        \\    var $total = seed
        \\    for it in made {
        \\        $total = $total * 100 + digits(it)
        \\    }
        \\    for make in kept {
        \\        $total = $total * 100 + digits(make())
        \\    }
        \\    $total
        \\}
        \\
        \\main : U64
        \\main = run(0)
        ,
        .expected = .{ .inspect_str = "120345" },
    },
    .{
        // Found by `fuzz-canonicalize`. The request's result is uninhabited
        // (`Try([], [B([])])`), and the body's own row is narrower than the
        // composed `?` result, so the body must not be equated with it.
        .name = "composed try result requested at an uninhabited row lowers its diverging body",
        .source_kind = .module,
        .source =
        \\t = |r| {
        \\    _ = r ? B
        \\    crash "x"
        \\}
        \\
        \\main = t(Ok({}))
        ,
        .expected = .{ .crash = {} },
    },
    .{
        .name = "composed mapped try result requested at an uninhabited row lowers its diverging body",
        .source_kind = .module,
        .source =
        \\t = |r| {
        \\    _ = r ? |e| B(e)
        \\    crash "x"
        \\}
        \\
        \\main = t(Ok({}))
        ,
        .expected = .{ .crash = {} },
    },
    .{
        // Found by `fuzz-canonicalize`. `items` reads `elem` at
        // `[Elemm, Element(p, a)]`: `a` is `items`'s own variable, which each
        // instance fixes, and `p`, the `_` payload, is decided. Each instance
        // of `items` reads `elem`'s instance at `p`'s one instantiation.
        .name = "polymorphic constant read at a decided payload variable restores its instance",
        .source_kind = .module,
        .source =
        \\elem : [Elemm, Element(_b, _a)]
        \\elem = Elemm
        \\
        \\items = match elem {
        \\    Element(_, x) => [x]
        \\    Elemm => []
        \\}
        \\
        \\count : List(U64)
        \\count = items
        \\
        \\main = count.len()
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        // The scrutinee's row is open past the patterns' tags, and that
        // tail is decided.
        .name = "polymorphic constant read at a decided row tail restores its instance",
        .source_kind = .module,
        .source =
        \\elem = Elemm
        \\
        \\items = match elem {
        \\    Element(x) => [x]
        \\    _ => []
        \\}
        \\
        \\count : List(U64)
        \\count = items
        \\
        \\main = count.len()
        ,
        .expected = .{ .inspect_str = "0" },
    },
    .{
        // `x` reads `f` without calling it and `f` reads `x`, so they are
        // one binding group. `x` is a value, so it stays weak in the group's
        // shared generalization: one number type, defaulted to `Dec`, and no
        // polymorphic constant whose instance root seals that type to `[]`.
        .name = "a value in a recursive group with a function is weak",
        .source_kind = .module,
        .source =
        \\f = |_| x
        \\
        \\x = {
        \\    _y = f
        \\    3
        \\}
        \\
        \\main = f({}) + x
        ,
        .expected = .{ .inspect_str = "6.0" },
    },
    .{
        // Found by the check-syntax fuzzer. `dbg` inspects its operand's
        // value, so an operand rejected by a type mismatch retires the `dbg`
        // (design.md "Erroneous Call Operand Retirement"). Lowering the
        // compile-time root `shown` must not inspect a value of the
        // erroneous type.
        .name = "dbg expression over a rejected operand reports a problem and crashes at runtime",
        .source_kind = .module,
        .source =
        \\shown = dbg Str.concat(1.U8, "x")
        \\
        \\main = shown
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // The statement form: a `dbg` statement over a rejected operand is
        // rejected like an expression statement over one, and evaluates the
        // operand's runtime error.
        .name = "dbg statement over a rejected operand reports a problem and crashes at runtime",
        .source_kind = .module,
        .source =
        \\shown = {
        \\    dbg Str.concat(1.U8, "x")
        \\    {}
        \\}
        \\
        \\main = shown
        ,
        .expected = .{ .problem_and_crash = {} },
    },
    .{
        // List.keep_if over a unique seamless slice proves list_owned_unique
        // check-free and takes the in-place drop_last arm with 0 copy allocs.
        .name = "List.keep_if over a unique seamless slice allocates nothing past the input list and strings",
        .source =
        \\{
        \\    var $strs = List.with_capacity(6)
        \\    for i in (0.U64).until(6) {
        \\        word = if i % 2 == 0 "drop" else "keep"
        \\        $strs = $strs.append("${word} heap string ${i.to_str()} padded out to stay on the heap")
        \\    }
        \\    swapped = $strs.drop_first(1).swap(0, 0) ?? []
        \\    kept = swapped.keep_if(|s| s.starts_with("keep"))
        \\    kept.len().to_str()
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "3", .max_allocations = 7, .optimized = true } },
    },
    .{
        // Zero-sized items (List({})) through the proven arm of keep_if,
        // keep_if_try, sort_with, and update allocate nothing.
        .name = "zero-sized items through the proven arm of keep_if, keep_if_try, sort_with, and update allocate nothing",
        .source =
        \\{
        \\    s1 = List.repeat({}, 5).drop_first(1).swap(0, 0) ?? []
        \\    k1 = s1.keep_if(|_| True)
        \\    s2 = [ {}, {}, {}, {} ]
        \\    k2 = s2.keep_if(|_| False)
        \\    s3 = List.repeat({}, 5).drop_first(1).swap(0, 0) ?? []
        \\    k3 = s3.keep_if_try(|_| Ok(True)) ?? []
        \\    s4 = List.repeat({}, 5).drop_first(1).swap(0, 0) ?? []
        \\    k4 = s4.sort_with(|_, _| Same)
        \\    s5 = List.repeat({}, 5).drop_first(1).swap(0, 0) ?? []
        \\    k5 = s5.update(1, |x| x) ?? []
        \\    (k1.len() + k2.len() + k3.len() + k4.len() + k5.len()).to_str()
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "16", .max_allocations = 0, .optimized = true } },
    },
    .{
        .name = "List.keep_if_try Ok over a unique seamless slice compacts in place without copying",
        .source =
        \\{
        \\    var $strs = List.with_capacity(6)
        \\    for i in (0.U64).until(6) {
        \\        word = if i % 2 == 0 "drop" else "keep"
        \\        $strs = $strs.append("${word} heap string ${i.to_str()} padded out to stay on the heap")
        \\    }
        \\    swapped = $strs.drop_first(1).swap(0, 0) ?? []
        \\    kept = swapped.keep_if_try(|s| Ok(s.starts_with("keep"))) ?? []
        \\    kept.len().to_str()
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "3", .max_allocations = 7, .optimized = true } },
    },
    .{
        .name = "List.keep_if_try mid-way Err over a unique seamless slice keeps backup intact",
        .source =
        \\{
        \\    var $strs = List.with_capacity(6)
        \\    for i in (0.U64).until(6) {
        \\        tag = if i == 4 "stop" else if i % 2 == 0 "drop" else "keep"
        \\        $strs = $strs.append("${tag} heap string ${i.to_str()} padded out to stay on the heap")
        \\    }
        \\    backup = List.concat($strs, [])
        \\    swapped = $strs.drop_first(1).swap(0, 0) ?? []
        \\    res = swapped.keep_if_try(|s| if s.starts_with("stop") Err("halted") else Ok(s.starts_with("keep")))
        \\    (res, backup.len())
        \\}
        ,
        .expected = .{ .inspect_str = "(Err(\"halted\"), 6)" },
    },
    .{
        .name = "List.sort_with (< 32 items) over a unique seamless slice sorts in place without copying",
        .source =
        \\{
        \\    var $items = List.with_capacity(6)
        \\    for i in (0.U64).until(6) {
        \\        key = 5 - i
        \\        $items = $items.append({ key, text: "sort item ${key.to_str()} padded out to stay on the heap" })
        \\    }
        \\    swapped = $items.drop_first(1).swap(0, 0) ?? []
        \\    sorted = swapped.sort_with(|a, b| a.key.order_relative_to(b.key))
        \\    match sorted.first() {
        \\        Ok(item) => item.text
        \\        Err(_) => "empty"
        \\    }
        \\}
        ,
        .expected = .{ .allocations_at_most = .{ .output = "sort item 0 padded out to stay on the heap", .max_allocations = 7, .optimized = true } },
    },
    .{
        .name = "List.sort_with (>= 32 items and wide items) over unique seamless slices keep backup intact",
        .source =
        \\{
        \\    var $medium = List.with_capacity(36)
        \\    for i in (0.U64).until(36) {
        \\        key = (35 - i) + 10
        \\        $medium = $medium.append({ key, text: "med ${key.to_str()} padded out to stay on the heap" })
        \\    }
        \\    backup_m = List.concat($medium, [])
        \\    sorted_m = ($medium.drop_first(1).swap(0, 0) ?? []).sort_with(|a, b| a.key.order_relative_to(b.key))
        \\    var $wide = List.with_capacity(6)
        \\    for i in (0.U64).until(6) {
        \\        key = 5 - i
        \\        $wide = $wide.append({
        \\            key,
        \\            k: "wide ${key.to_str()} padded out to stay on the heap",
        \\            a: "extra field a ${i.to_str()} padded out to stay on the heap",
        \\            b: "extra field b ${i.to_str()} padded out to stay on the heap",
        \\            c: "extra field c ${i.to_str()} padded out to stay on the heap",
        \\            d: "extra field d ${i.to_str()} padded out to stay on the heap",
        \\        })
        \\    }
        \\    backup_w = List.concat($wide, [])
        \\    sorted_w = ($wide.drop_first(1).swap(0, 0) ?? []).sort_with(|x, y| x.key.order_relative_to(y.key))
        \\    first_m = match sorted_m.first() {
        \\        Ok(item) => item.text
        \\        Err(_) => ""
        \\    }
        \\    first_w = match sorted_w.first() {
        \\        Ok(item) => item.k
        \\        Err(_) => ""
        \\    }
        \\    (first_m, backup_m.len(), first_w, backup_w.len())
        \\}
        ,
        .expected = .{ .inspect_str = "(\"med 10 padded out to stay on the heap\", 36, \"wide 0 padded out to stay on the heap\", 6)" },
    },
    .{
        .name = "List.update over a unique seamless slice updates in place without copying",
        .source =
        \\{
        \\    var $lists = List.with_capacity(4)
        \\    for i in (0.U64).until(4) {
        \\        var $inner = List.with_capacity(8)
        \\        $inner = $inner.append(i)
        \\        $lists = $lists.append($inner)
        \\    }
        \\    swapped = $lists.drop_first(1).swap(0, 0) ?? []
        \\    updated = swapped.update(1, |inner| inner.append(99)) ?? []
        \\    (updated.get(1) ?? []).len().to_str()
        \\}
        ,
        // 1 outer list + 4 inner lists = 5 allocations; update mutates both
        // the unique seamless slice and the inner list in place.
        .expected = .{ .allocations_at_most = .{ .output = "2", .max_allocations = 5, .optimized = true } },
    },
};

// A polymorphic constant holding functions over its variable `a`, read inside
// a custom format's `parse_record_field` at `a = FieldNames(_shape)`. A codec
// contract specializes the method, so the read names the instance by its
// closed type. The instance's root, `FieldNames({ foo_bar : Str })`, once
// lowered as the public view, so the read found no instance at the
// representation it holds, and the root's own evaluation lowered its lambdas
// over a value no parser builds.
const name_bounds_format_source =
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                lens = name_bounds.map(|bound| bound(fields))
    \\                if lens == [7, 7] {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
;

const polymorphic_constant_of_lambdas_read_in_format_method: TestCase = .{
    .name = "polymorphic constant of lambdas read inside a custom format's parse_record_field",
    .source_kind = .module,
    .source = "name_bounds = [|_f| 7.U64, |_f| 7.U64]\n\n" ++ name_bounds_format_source,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const polymorphic_constant_of_procedures_read_in_format_method: TestCase = .{
    .name = "polymorphic constant of top-level procedures read inside a custom format's parse_record_field",
    .source_kind = .module,
    .source = "name_bounds = [ident_len, ident_len]\n\nident_len = |_f| 7.U64\n\n" ++ name_bounds_format_source,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const polymorphic_constant_calling_field_names_ops_read_in_format_method: TestCase = .{
    .name = "polymorphic constant of lambdas calling FieldNames operations read inside a custom format's parse_record_field",
    .source_kind = .module,
    .source = "name_bounds = [|f| Encoding.FieldName.FieldNames.shortest_name(f), |f| Encoding.FieldName.FieldNames.longest_name(f)]\n\n" ++ name_bounds_format_source,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

// A FieldNames type over a closed record shape has one Monotype, the generated
// representation, wherever it is lowered (design.md "Codec Representations").
// Each case below once lowered a wrapper or lambda over the public view where
// the value was created (a constant's own evaluation, an expect body, a format
// value) while the format method calling it received the representation, so
// the two specializations disagreed. The never-called cases are over a
// decided `[]` shape, which no parser produces.
const field_names_wrappers_in_constant_list_read_in_format_method: TestCase = .{
    .name = "FieldNames wrappers in a top-level constant list called inside a custom format",
    .source_kind = .module,
    .source =
    \\bounds = [Encoding.FieldName.FieldNames.shortest_name, Encoding.FieldName.FieldNames.longest_name]
    \\
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                lens = bounds.map(|bound| bound(fields))
    \\                ok = lens == [7, 7]
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const field_names_wrappers_in_constant_record_read_in_format_method: TestCase = .{
    .name = "FieldNames wrappers in a top-level constant record called inside a custom format",
    .source_kind = .module,
    .source =
    \\bounds = { short: Encoding.FieldName.FieldNames.shortest_name, long: Encoding.FieldName.FieldNames.longest_name }
    \\
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = [(bounds.short)(fields), (bounds.long)(fields)] == [7, 7]
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const field_names_wrapper_in_constant_box_read_in_format_method: TestCase = .{
    .name = "a FieldNames wrapper in a top-level constant box called inside a custom format",
    .source_kind = .module,
    .source =
    \\bound = Box.box(Encoding.FieldName.FieldNames.shortest_name)
    \\
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = Box.unbox(bound)(fields) == 7
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const field_names_wrappers_in_constant_rebound_locally_in_format_method: TestCase = .{
    .name = "FieldNames wrappers in a top-level constant rebound locally inside a custom format",
    .source_kind = .module,
    .source =
    \\bounds = [Encoding.FieldName.FieldNames.shortest_name, Encoding.FieldName.FieldNames.longest_name]
    \\
    \\Format := [Default].{
    \\    missing_field : Format, Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [FormatError],
    \\    )
    \\    parse_record_field = |_format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                local = bounds
    \\                lens = local.map(|bound| bound(fields))
    \\                ok = lens == [7, 7]
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Format.Default)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse("point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const format_carries_field_names_wrapper: TestCase = .{
    .name = "a format value carrying a FieldNames wrapper into its parse_record_field",
    .source_kind = .module,
    .source =
    \\
    \\Format(f) := [Default(f)].{
    \\    missing_field : Format(f), Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format(f), Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format(f), State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field = |format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = match format {
    \\                    Default(bound) => bound(fields) == 7
    \\                }
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format(f), State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(f), State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Format(f), Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse(Format.Default(Encoding.FieldName.FieldNames.shortest_name), "point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const format_carries_boxed_field_names_wrapper: TestCase = .{
    .name = "a format value carrying a boxed FieldNames wrapper into its parse_record_field",
    .source_kind = .module,
    .source =
    \\
    \\Format(f) := [Default(Box(f))].{
    \\    missing_field : Format(f), Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format(f), Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format(f), State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field = |format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = match format {
    \\                    Default(bound) => Box.unbox(bound)(fields) == 7
    \\                }
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format(f), State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(f), State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Format(f), Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse(Format.Default(Box.box(Encoding.FieldName.FieldNames.shortest_name)), "point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const constant_format_carries_field_names_wrapper: TestCase = .{
    .name = "a top-level constant format carrying a FieldNames wrapper into its parse_record_field",
    .source_kind = .module,
    .source =
    \\fmt = Format.Default(Encoding.FieldName.FieldNames.shortest_name)
    \\
    \\Format(f) := [Default(f)].{
    \\    missing_field : Format(f), Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format(f), Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format(f), State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field = |format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = match format {
    \\                    Default(bound) => bound(fields) == 7
    \\                }
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format(f), State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(f), State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Format(f), Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse(fmt, "point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const format_carries_lambda_calling_field_names_op: TestCase = .{
    .name = "a format value carrying a lambda that calls a FieldNames operation",
    .source_kind = .module,
    .source =
    \\
    \\Format(f) := [Default(f)].{
    \\    missing_field : Format(f), Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format(f), Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format(f), State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field = |format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = match format {
    \\                    Default(bound) => bound(fields) == 7
    \\                }
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format(f), State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(f), State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Format(f), Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse(Format.Default(|fs| Encoding.FieldName.FieldNames.shortest_name(fs)), "point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const format_carries_field_names_iter_wrapper: TestCase = .{
    .name = "a format value carrying the FieldNames.iter wrapper into its parse_record_field",
    .source_kind = .module,
    .source =
    \\
    \\Format(f) := [Default(f)].{
    \\    missing_field : Format(f), Str -> [FormatError]
    \\    missing_field = |_, _| FormatError
    \\
    \\    rename_field : Format(f), Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Format(f), State -> Try({ value : Str, rest : State }, [FormatError])
    \\    parse_str = |_, state|
    \\        match state {
    \\            Present(value) => Ok({ value, rest: Done })
    \\            Done => Err(FormatError)
    \\        }
    \\
    \\    parse_record_start : Format(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field = |format, fields, state|
    \\        match state {
    \\            Present(_) => {
    \\                ok = match format {
    \\                    Default(bound) => List.from_iter(bound(fields)).map(Encoding.FieldName.name) == ["foo_bar"]
    \\                }
    \\                if ok {
    \\                    match List.from_iter(fields.iter()).first() {
    \\                        Ok(field) => Ok(Field({ field, rest: state }))
    \\                        Err(_) => Err(FormatError)
    \\                    }
    \\                } else {
    \\                    Err(FormatError)
    \\                }
    \\            }
    \\            Done => Ok(Done(state))
    \\        }
    \\
    \\    parse_record_after_field : Format(f), State -> Try([Continue(State), Done(State)], [FormatError])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(f), State -> Try(State, [FormatError])
    \\    skip_record_field = |_, _| Ok(Done)
    \\}
    \\
    \\State := [Present(Str), Done]
    \\
    \\parse : Format(f), Str -> Try(a, [FormatError])
    \\    where [
    \\        a.parser_for : Format(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Present(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try({ foo_bar : Str }, [FormatError])
    \\main = parse(Format.Default(Encoding.FieldName.FieldNames.iter), "point-free")
    ,
    .expected = .{ .inspect_str = "Ok({ foo_bar: \"point-free\" })" },
};

const field_names_wrappers_stored_and_never_called: TestCase = .{
    .name = "FieldNames wrappers stored in lists and never called",
    .source_kind = .module,
    .source =
    \\main = {
    \\    bounds = [Encoding.FieldName.FieldNames.shortest_name, Encoding.FieldName.FieldNames.longest_name]
    \\    iters = [Encoding.FieldName.FieldNames.iter]
    \\    sized = [Encoding.FieldName.FieldNames.for_size]
    \\    renames = [Encoding.FieldName.FieldNames.rename_fields]
    \\    handles = [Encoding.FieldName.name]
    \\    bounds.len() + iters.len() + sized.len() + renames.len() + handles.len()
    \\}
    ,
    .expected = .{ .inspect_str = "6" },
};

const field_names_wrappers_in_constant_never_called: TestCase = .{
    .name = "FieldNames wrappers held by a top-level constant and never called",
    .source_kind = .module,
    .source =
    \\bounds = [Encoding.FieldName.FieldNames.shortest_name, Encoding.FieldName.FieldNames.longest_name]
    \\
    \\main = bounds.len()
    ,
    .expected = .{ .inspect_str = "2" },
};

// A ParseTagUnionSpec over a closed tag union is the generated representation,
// which holds the payload parsers the derived parser built, so
// ParseTagUnionSpec.parse needs no codec contract (design.md "Codec
// Representations"). Each case below once lowered ParseTagUnionSpec.parse
// outside the contract that supplied its payload parsers: in an expect body,
// in a constant's own evaluation, or over a shape no parser produces.
const format_carries_parse_tag_union_spec_parse: TestCase = .{
    .name = "a format value carrying ParseTagUnionSpec.parse into its parse_tag_union",
    .source_kind = .module,
    .source =
    \\
    \\Format(s) := [Default((Encoding.ParseTagUnionSpec(s, Format(s), State, [MissingRequired]), { tag : Str, encoding : Format(s), state : State, start_payloads : State, U64 -> Try(State, [MissingRequired]), next_payload : State, U64, U64 -> Try(State, [MissingRequired]), finish_payloads : State, U64 -> Try(State, [MissingRequired]), missing : [MissingRequired] } -> Try({ value : s, rest : State }, [MissingRequired])))].{
    \\    parse_str : Format(s), State -> Try({ value : Str, rest : State }, [MissingRequired])
    \\    parse_str = |_, state|
    \\        match state {
    \\            FieldValue(value) => Ok({ value, rest: Done })
    \\            _ => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_start : Format(s), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [MissingRequired])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format(s),
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [MissingRequired],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
    \\            Done => Ok(Done(state))
    \\            Tag(_) => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_after_field : Format(s), State -> Try([Continue(State), Done(State)], [MissingRequired])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format(s), State -> Try(State, [MissingRequired])
    \\    skip_record_field = |_, _| Ok(Done)
    \\
    \\    missing_field : Format(s), Str -> [MissingRequired]
    \\    missing_field = |_, _| MissingRequired
    \\
    \\    rename_field : Format(s), Str -> Str
    \\    rename_field = |_, name| name.concat("!")
    \\
    \\    parse_tag_union : Format(a), Encoding.ParseTagUnionSpec(a, Format(a), State, [MissingRequired]), State -> Try({ value : a, rest : State }, [MissingRequired])
    \\    parse_tag_union = |format, spec, state|
    \\        match state {
    \\            Tag(tag_name) => {
    \\                match format { Default(p) => p(spec, {
    \\                        tag: tag_name,
    \\                        encoding: format,
    \\                        state: State.FieldValue("payload"),
    \\                        start_payloads: |payload_state, _count| Ok(payload_state),
    \\                        next_payload: |payload_state, _index, _count| Ok(payload_state),
    \\                        finish_payloads: |payload_state, _count| Ok(payload_state),
    \\                        missing: MissingRequired,
    \\                    }) }
    \\            }
    \\            _ => Err(MissingRequired)
    \\        }
    \\}
    \\
    \\State := [Tag(Str), FieldValue(Str), Done]
    \\
    \\parse : fmt, Str -> Try(a, [MissingRequired])
    \\    where [
    \\        a.parser_for : fmt -> (State -> Try({ value : a, rest : State }, [MissingRequired])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Tag(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try([One({ foo : Str }), Two], [MissingRequired])
    \\main = parse(Format.Default(Encoding.ParseTagUnionSpec.parse), "One")
    ,
    .expected = .{ .inspect_str = "Ok(One({ foo: \"payload\" }))" },
};

const parse_tag_union_spec_parse_in_constant_read_in_format_method: TestCase = .{
    .name = "ParseTagUnionSpec.parse in a top-level constant list called inside a custom format",
    .source_kind = .module,
    .source =
    \\ps = [Encoding.ParseTagUnionSpec.parse]
    \\
    \\Format := [Default].{
    \\    parse_str : Format, State -> Try({ value : Str, rest : State }, [MissingRequired])
    \\    parse_str = |_, state|
    \\        match state {
    \\            FieldValue(value) => Ok({ value, rest: Done })
    \\            _ => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [MissingRequired])
    \\    parse_record_start = |_, state| Ok(Uncounted(state))
    \\
    \\    parse_record_field : Format,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [MissingRequired],
    \\    )
    \\    parse_record_field = |_, _, state|
    \\        match state {
    \\            FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
    \\            Done => Ok(Done(state))
    \\            Tag(_) => Err(MissingRequired)
    \\        }
    \\
    \\    parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [MissingRequired])
    \\    parse_record_after_field = |_, state| Ok(Continue(state))
    \\
    \\    skip_record_field : Format, State -> Try(State, [MissingRequired])
    \\    skip_record_field = |_, _| Ok(Done)
    \\
    \\    missing_field : Format, Str -> [MissingRequired]
    \\    missing_field = |_, _| MissingRequired
    \\
    \\    rename_field : Format, Str -> Str
    \\    rename_field = |_, name| name.concat("!")
    \\
    \\    parse_tag_union = |format, spec, state|
    \\        match state {
    \\            Tag(tag_name) => {
    \\                match ps.first() { Ok(p) => p(spec, {
    \\                        tag: tag_name,
    \\                        encoding: format,
    \\                        state: State.FieldValue("payload"),
    \\                        start_payloads: |payload_state, _count| Ok(payload_state),
    \\                        next_payload: |payload_state, _index, _count| Ok(payload_state),
    \\                        finish_payloads: |payload_state, _count| Ok(payload_state),
    \\                        missing: MissingRequired,
    \\                    })
    \\                    Err(_) => Err(MissingRequired) }
    \\            }
    \\            _ => Err(MissingRequired)
    \\        }
    \\}
    \\
    \\State := [Tag(Str), FieldValue(Str), Done]
    \\
    \\parse : fmt, Str -> Try(a, [MissingRequired])
    \\    where [
    \\        a.parser_for : fmt -> (State -> Try({ value : a, rest : State }, [MissingRequired])),
    \\    ]
    \\parse = |format, input| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(format)
    \\    parsed = parse_shape(State.Tag(input))?
    \\    Ok(parsed.value)
    \\}
    \\
    \\main : Try([One({ foo : Str }), Two], [MissingRequired])
    \\main = parse(Format.Default, "One")
    ,
    .expected = .{ .inspect_str = "Ok(One({ foo: \"payload\" }))" },
};

const parse_tag_union_spec_parse_stored_and_never_called: TestCase = .{
    .name = "ParseTagUnionSpec.parse stored in lists and never called",
    .source_kind = .module,
    .source =
    \\parsers = [Encoding.ParseTagUnionSpec.parse]
    \\
    \\main = {
    \\    local = [Encoding.ParseTagUnionSpec.parse]
    \\    parsers.len() + local.len()
    \\}
    ,
    .expected = .{ .inspect_str = "2" },
};

// An open-row codec shape (`{ foo_bar : Str, ..r }` or `[One, ..r]`) whose row
// extension finalizes to empty at relation freeze must receive its generated
// representation before `freezeRelations`, agreeing with callees instantiated
// at the sealed empty row.
const open_row_field_names_function_value: TestCase = .{
    .name = "open-row FieldNames function value stored and rebound across closure",
    .source_kind = .module,
    .source =
    \\f : Encoding.FieldName.FieldNames({ foo_bar : Str, ..r }) -> U64
    \\f = |fields| Encoding.FieldName.FieldNames.shortest_name(fields)
    \\
    \\main = match [f].first() {
    \\    Ok(cb) => {
    \\        g = |_| cb
    \\        _ = g({})
    \\        "ok"
    \\    }
    \\    Err(_) => "err"
    \\}
    ,
    .expected = .{ .inspect_str = "\"ok\"" },
};

const open_row_parse_tag_union_spec_function_value: TestCase = .{
    .name = "open-row ParseTagUnionSpec function value stored and rebound across closure",
    .source_kind = .module,
    .source =
    \\Format := [Default]
    \\State := [S]
    \\
    \\f : Encoding.ParseTagUnionSpec([One, ..r], Format, State, [Err]), Format, State -> U64
    \\f = |_, _, _| 0
    \\
    \\main = match [f].first() {
    \\    Ok(cb) => {
    \\        g = |_| cb
    \\        _ = g({})
    \\        "ok"
    \\    }
    \\    Err(_) => "err"
    \\}
    ,
    .expected = .{ .inspect_str = "\"ok\"" },
};

// A root procedure's context-free signature (`lowerContextFreeSpecializationType`)
// can hold a codec type whose shape closes at freeze (`ParseTagUnionSpec(a, ...)`
// or `FieldNames({ foo_bar : Str, ..r })`) and must materialize pending codec
// views before `freezeRelations` to match its body.
const root_returning_parse_tag_union_spec_parse_list: TestCase = .{
    .name = "root returning list of ParseTagUnionSpec.parse",
    .source_kind = .module,
    .source =
    \\main = [Encoding.ParseTagUnionSpec.parse]
    ,
    .expected = .{ .inspect_str = "[<function>]" },
};

const root_returning_open_row_field_names_list: TestCase = .{
    .name = "root returning list of open-row FieldNames function",
    .source_kind = .module,
    .source =
    \\f : Encoding.FieldName.FieldNames({ foo_bar : Str, ..r }) -> U64
    \\f = |fields| Encoding.FieldName.FieldNames.shortest_name(fields)
    \\
    \\main = [f]
    ,
    .expected = .{ .inspect_str = "[<function>]" },
};

const generic_dict_parser_forwards_key_eq_and_hash: TestCase = .{
    .name = "generic Dict parser forwards key is_eq and to_hash constraint dictionaries",
    .source_kind = .module,
    .source =
    \\Counted := [Default].{
    \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
    \\    missing_field = |_, name| MissingRequiredField(name)
    \\
    \\    rename_field : Counted, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_str = |_, state| take_token(state)
    \\
    \\    parse_u64 : Counted, State -> Try({ value : U64, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_u64 = |_, state| {
    \\        parts = take_token(state)?
    \\        match U64.from_str(parts.value) {
    \\            Ok(value) => Ok({ value, rest: parts.rest })
    \\            Err(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_start = |_, state| take_count(state, "R")
    \\
    \\    parse_record_field : Counted,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [Bad, MissingRequiredField(Str)],
    \\    )
    \\    parse_record_field = |_, _, state| {
    \\        parts = take_token(state)?
    \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
    \\    }
    \\
    \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_after_field = |_, _| Err(Bad)
    \\
    \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    skip_record_field = |_, state| {
    \\        parts = take_token(state)?
    \\        Ok(parts.rest)
    \\    }
    \\
    \\    parse_dict_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_start = |_, state| take_count(state, "D")
    \\
    \\    parse_dict_next : Counted, State -> Try([Entry(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_next = |_, _| Err(Bad)
    \\
    \\    parse_dict_after_key : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_key = |_, state| Ok(state)
    \\
    \\    parse_dict_after_entry : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_entry = |_, _| Err(Bad)
    \\
    \\    parse_key_start : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_key_start = |_, state| Ok(state)
    \\}
    \\
    \\State := { raw : Str }
    \\
    \\take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\take_token = |state| {
    \\    trimmed = Str.trim_start(state.raw)
    \\    if Str.is_empty(trimmed) {
    \\        return Err(Bad)
    \\    }
    \\    match Str.split_first(trimmed, " ") {
    \\        Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
    \\        Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
    \\    }
    \\}
    \\
    \\take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\take_count = |state, marker| {
    \\    head = take_token(state)?
    \\    if !Str.is_eq(head.value, marker) {
    \\        return Err(Bad)
    \\    }
    \\    count = take_token(head.rest)?
    \\    match U64.from_str(count.value) {
    \\        Ok(len) => Ok(Counted({ len, rest: count.rest }))
    \\        Err(_) => Err(Bad)
    \\    }
    \\}
    \\
    \\CustomKey := { id : U64, tag : Str }.{
    \\    is_eq : CustomKey, CustomKey -> Bool
    \\    is_eq = |a, b| a.id == b.id
    \\
    \\    to_hash : CustomKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| k.id.to_hash(hasher)
    \\
    \\    parser_for : _
    \\}
    \\
    \\parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse = |raw| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Counted.Default)
    \\    parsed = parse_shape(State.{ raw })?
    \\    Ok(parsed.value)
    \\}
    \\
    \\parse_dict : Str -> Try(Dict(k, Str), [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_dict = |raw| parse(raw)
    \\
    \\main = {
    \\    custom : Try(Dict(CustomKey, Str), [Bad, MissingRequiredField(Str)])
    \\    custom = parse_dict("D 2 R 2 id 1 tag alpha first R 2 id 1 tag beta second")
    \\    rec : Try(Dict({ x : U64 }, Str), [Bad, MissingRequiredField(Str)])
    \\    rec = parse_dict("D 1 R 1 x 7 seven")
    \\    match (custom, rec) {
    \\        (Ok(c), Ok(r)) => Dict.len(c) == 1 and Dict.get(c, CustomKey.{ id: 1, tag: "gamma" }) == Ok("second") and Dict.get(r, { x: 7 }) == Ok("seven")
    \\        _ => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

const generic_set_parser_forwards_elem_eq_and_hash: TestCase = .{
    .name = "generic Set parser forwards elem is_eq and to_hash constraint dictionaries",
    .source_kind = .module,
    .source =
    \\Counted := [Default].{
    \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
    \\    missing_field = |_, name| MissingRequiredField(name)
    \\
    \\    rename_field : Counted, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_str = |_, state| take_token(state)
    \\
    \\    parse_u64 : Counted, State -> Try({ value : U64, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_u64 = |_, state| {
    \\        parts = take_token(state)?
    \\        match U64.from_str(parts.value) {
    \\            Ok(value) => Ok({ value, rest: parts.rest })
    \\            Err(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_start = |_, state| take_count(state, "R")
    \\
    \\    parse_record_field : Counted,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [Bad, MissingRequiredField(Str)],
    \\    )
    \\    parse_record_field = |_, _, state| {
    \\        parts = take_token(state)?
    \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
    \\    }
    \\
    \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_after_field = |_, _| Err(Bad)
    \\
    \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    skip_record_field = |_, state| {
    \\        parts = take_token(state)?
    \\        Ok(parts.rest)
    \\    }
    \\
    \\    parse_list_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_list_start = |_, state| take_count(state, "L")
    \\
    \\    parse_list_next : Counted, State -> Try([Item(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_list_next = |_, _| Err(Bad)
    \\
    \\    parse_list_after_item : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_list_after_item = |_, _| Err(Bad)
    \\}
    \\
    \\State := { raw : Str }
    \\
    \\take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\take_token = |state| {
    \\    trimmed = Str.trim_start(state.raw)
    \\    if Str.is_empty(trimmed) {
    \\        return Err(Bad)
    \\    }
    \\    match Str.split_first(trimmed, " ") {
    \\        Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
    \\        Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
    \\    }
    \\}
    \\
    \\take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\take_count = |state, marker| {
    \\    head = take_token(state)?
    \\    if !Str.is_eq(head.value, marker) {
    \\        return Err(Bad)
    \\    }
    \\    count = take_token(head.rest)?
    \\    match U64.from_str(count.value) {
    \\        Ok(len) => Ok(Counted({ len, rest: count.rest }))
    \\        Err(_) => Err(Bad)
    \\    }
    \\}
    \\
    \\CustomKey := { id : U64, tag : Str }.{
    \\    is_eq : CustomKey, CustomKey -> Bool
    \\    is_eq = |a, b| a.id == b.id
    \\
    \\    to_hash : CustomKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| k.id.to_hash(hasher)
    \\
    \\    parser_for : _
    \\}
    \\
    \\parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse = |raw| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Counted.Default)
    \\    parsed = parse_shape(State.{ raw })?
    \\    Ok(parsed.value)
    \\}
    \\
    \\parse_set : Str -> Try(Set(k), [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_set = |raw| parse(raw)
    \\
    \\main = {
    \\    custom : Try(Set(CustomKey), [Bad, MissingRequiredField(Str)])
    \\    custom = parse_set("L 2 R 2 id 1 tag alpha R 2 id 1 tag beta")
    \\    match custom {
    \\        Ok(s) => Set.len(s) == 1 and Set.contains(s, CustomKey.{ id: 1, tag: "gamma" })
    \\        Err(_) => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

const generic_codec_forwards_dictionaries_through_nested_structural_in_callable: TestCase = .{
    .name = "generic codec forwards dictionaries through nested structural derivation inside callable target",
    .source_kind = .module,
    .source =
    \\Counted := [Default].{
    \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
    \\    missing_field = |_, name| MissingRequiredField(name)
    \\
    \\    rename_field : Counted, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_str = |_, state| take_token(state)
    \\
    \\    parse_u64 : Counted, State -> Try({ value : U64, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_u64 = |_, state| {
    \\        parts = take_token(state)?
    \\        match U64.from_str(parts.value) {
    \\            Ok(value) => Ok({ value, rest: parts.rest })
    \\            Err(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_start = |_, state| take_count(state, "R")
    \\
    \\    parse_record_field : Counted,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [Bad, MissingRequiredField(Str)],
    \\    )
    \\    parse_record_field = |_, _, state| {
    \\        parts = take_token(state)?
    \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
    \\    }
    \\
    \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_after_field = |_, _| Err(Bad)
    \\
    \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    skip_record_field = |_, state| {
    \\        parts = take_token(state)?
    \\        Ok(parts.rest)
    \\    }
    \\
    \\    parse_dict_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_start = |_, state| take_count(state, "D")
    \\
    \\    parse_dict_next : Counted, State -> Try([Entry(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_next = |_, _| Err(Bad)
    \\
    \\    parse_dict_after_key : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_key = |_, state| Ok(state)
    \\
    \\    parse_dict_after_entry : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_entry = |_, _| Err(Bad)
    \\
    \\    parse_key_start : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_key_start = |_, state| Ok(state)
    \\}
    \\
    \\State := { raw : Str }
    \\
    \\take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\take_token = |state| {
    \\    trimmed = Str.trim_start(state.raw)
    \\    if Str.is_empty(trimmed) {
    \\        return Err(Bad)
    \\    }
    \\    match Str.split_first(trimmed, " ") {
    \\        Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
    \\        Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
    \\    }
    \\}
    \\
    \\take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\take_count = |state, marker| {
    \\    head = take_token(state)?
    \\    if !Str.is_eq(head.value, marker) {
    \\        return Err(Bad)
    \\    }
    \\    count = take_token(head.rest)?
    \\    match U64.from_str(count.value) {
    \\        Ok(len) => Ok(Counted({ len, rest: count.rest }))
    \\        Err(_) => Err(Bad)
    \\    }
    \\}
    \\
    \\CustomKey := { id : U64, tag : Str }.{
    \\    is_eq : CustomKey, CustomKey -> Bool
    \\    is_eq = |a, b| a.id == b.id
    \\
    \\    to_hash : CustomKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| k.id.to_hash(hasher)
    \\
    \\    parser_for : _
    \\}
    \\
    \\Wrap(a) := [Wrap(a)].{
    \\    parser_for : Counted -> (State -> Try({ value : Wrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\        where [
    \\            a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\        ]
    \\    parser_for = |fmt| |state| {
    \\        Shape : a
    \\        parsed = Shape.parser_for(fmt)(state)?
    \\        Ok({ value: Wrap.Wrap(parsed.value), rest: parsed.rest })
    \\    }
    \\}
    \\
    \\parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse = |raw| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Counted.Default)
    \\    parsed = parse_shape(State.{ raw })?
    \\    Ok(parsed.value)
    \\}
    \\
    \\parse_wrapped_dict : Str -> Try({ inner : Wrap(Dict(k, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_wrapped_dict = |raw| parse(raw)
    \\
    \\main = {
    \\    parsed : Try({ inner : Wrap(Dict(CustomKey, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    parsed = parse_wrapped_dict("R 1 inner D 2 R 2 id 1 tag alpha first R 2 id 1 tag beta second")
    \\    match parsed {
    \\        Ok({ inner: Wrap.Wrap(d) }) =>
    \\            Dict.len(d) == 1 and Dict.get(d, CustomKey.{ id: 1, tag: "gamma" }) == Ok("second")
    \\        Err(_) => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

const generic_through_alias_and_aliased_subject_codec: TestCase = .{
    .name = "generic codec forwards dictionaries through exact procedure alias and type-variable alias subject",
    .source_kind = .module,
    .source =
    \\Counted := [Default].{
    \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
    \\    missing_field = |_, name| MissingRequiredField(name)
    \\
    \\    rename_field : Counted, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_str = |_, state| take_token(state)
    \\
    \\    parse_u64 : Counted, State -> Try({ value : U64, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_u64 = |_, state| {
    \\        parts = take_token(state)?
    \\        match U64.from_str(parts.value) {
    \\            Ok(value) => Ok({ value, rest: parts.rest })
    \\            Err(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_start = |_, state| take_count(state, "R")
    \\
    \\    parse_record_field : Counted,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [Bad, MissingRequiredField(Str)],
    \\    )
    \\    parse_record_field = |_, _, state| {
    \\        parts = take_token(state)?
    \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
    \\    }
    \\
    \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_after_field = |_, _| Err(Bad)
    \\
    \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    skip_record_field = |_, state| {
    \\        parts = take_token(state)?
    \\        Ok(parts.rest)
    \\    }
    \\
    \\    parse_dict_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_start = |_, state| take_count(state, "D")
    \\
    \\    parse_dict_next : Counted, State -> Try([Entry(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_next = |_, _| Err(Bad)
    \\
    \\    parse_dict_after_key : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_key = |_, state| Ok(state)
    \\
    \\    parse_dict_after_entry : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_entry = |_, _| Err(Bad)
    \\
    \\    parse_key_start : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_key_start = |_, state| Ok(state)
    \\}
    \\
    \\State := { raw : Str }
    \\
    \\take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\take_token = |state| {
    \\    trimmed = Str.trim_start(state.raw)
    \\    if Str.is_empty(trimmed) {
    \\        return Err(Bad)
    \\    }
    \\    match Str.split_first(trimmed, " ") {
    \\        Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
    \\        Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
    \\    }
    \\}
    \\
    \\take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\take_count = |state, marker| {
    \\    head = take_token(state)?
    \\    if !Str.is_eq(head.value, marker) {
    \\        return Err(Bad)
    \\    }
    \\    count = take_token(head.rest)?
    \\    match U64.from_str(count.value) {
    \\        Ok(len) => Ok(Counted({ len, rest: count.rest }))
    \\        Err(_) => Err(Bad)
    \\    }
    \\}
    \\
    \\CustomKey := { id : U64, tag : Str }.{
    \\    is_eq : CustomKey, CustomKey -> Bool
    \\    is_eq = |a, b| a.id == b.id
    \\
    \\    to_hash : CustomKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| k.id.to_hash(hasher)
    \\
    \\    parser_for : _
    \\}
    \\
    \\parse_alias_impl : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_alias_impl = |fmt| |state| {
    \\    Shape : a
    \\    parsed = Shape.parser_for(fmt)(state)?
    \\    Ok({ value: AliasWrap.AliasWrap(parsed.value), rest: parsed.rest })
    \\}
    \\
    \\parse_alias_fwd : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_alias_fwd = parse_alias_impl
    \\
    \\AliasWrap(a) := [AliasWrap(a)].{
    \\    parser_for : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\        where [
    \\            a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\        ]
    \\    parser_for = parse_alias_fwd
    \\}
    \\
    \\parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse = |raw| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Counted.Default)
    \\    parsed = parse_shape(State.{ raw })?
    \\    Ok(parsed.value)
    \\}
    \\
    \\AliasKey(k) : k
    \\
    \\parse_aliased : Str -> Try({ box : AliasWrap(Dict(AliasKey(k), Str)) }, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_aliased = |raw| parse(raw)
    \\
    \\main = {
    \\    parsed : Try({ box : AliasWrap(Dict(CustomKey, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    parsed = parse_aliased("R 1 box D 2 R 2 id 1 tag alpha first R 2 id 1 tag beta second")
    \\    match parsed {
    \\        Ok({ box: AliasWrap.AliasWrap(d) }) =>
    \\            Dict.len(d) == 1 and Dict.get(d, CustomKey.{ id: 1, tag: "gamma" }) == Ok("second")
    \\        Err(_) => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

const generic_nested_structural_tuple_and_tag_key_codec: TestCase = .{
    .name = "generic codec forwards dictionaries through nested tuple and tag-union key inside callable target",
    .source_kind = .module,
    .source =
    \\Counted := [Default].{
    \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
    \\    missing_field = |_, name| MissingRequiredField(name)
    \\
    \\    rename_field : Counted, Str -> Str
    \\    rename_field = |_, name| name
    \\
    \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_str = |_, state| take_token(state)
    \\
    \\    parse_u64 : Counted, State -> Try({ value : U64, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_u64 = |_, state| {
    \\        parts = take_token(state)?
    \\        match U64.from_str(parts.value) {
    \\            Ok(value) => Ok({ value, rest: parts.rest })
    \\            Err(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_tuple_start : Counted, State, U64 -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_tuple_start = |_, state, len| {
    \\        counted = take_count(state, "T")?
    \\        match counted {
    \\            Counted({ len: declared, rest }) => if declared == len Ok(rest) else Err(Bad)
    \\            Uncounted(_) => Err(Bad)
    \\        }
    \\    }
    \\
    \\    parse_tuple_next : Counted, State, U64, U64 -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_tuple_next = |_, state, _, _| Ok(state)
    \\
    \\    parse_tuple_end : Counted, State, U64 -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_tuple_end = |_, state, _| Ok(state)
    \\
    \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_start = |_, state| take_count(state, "R")
    \\
    \\    parse_record_field : Counted,
    \\    Encoding.FieldName.FieldNames(_shape),
    \\    State -> Try(
    \\        [
    \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
    \\            TryField({ name : Str, rest : State }),
    \\            TryFieldCaseless({ name : Str, rest : State }),
    \\            Continue(State),
    \\            Done(State),
    \\        ],
    \\        [Bad, MissingRequiredField(Str)],
    \\    )
    \\    parse_record_field = |_, _, state| {
    \\        parts = take_token(state)?
    \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
    \\    }
    \\
    \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_record_after_field = |_, _| Err(Bad)
    \\
    \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    skip_record_field = |_, state| {
    \\        parts = take_token(state)?
    \\        Ok(parts.rest)
    \\    }
    \\
    \\    parse_dict_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_start = |_, state| take_count(state, "D")
    \\
    \\    parse_dict_next : Counted, State -> Try([Entry(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_next = |_, _| Err(Bad)
    \\
    \\    parse_dict_after_key : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_key = |_, state| Ok(state)
    \\
    \\    parse_dict_after_entry : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
    \\    parse_dict_after_entry = |_, _| Err(Bad)
    \\
    \\    parse_key_start : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
    \\    parse_key_start = |_, state| Ok(state)
    \\
    \\    parse_tag_union : Counted, Encoding.ParseTagUnionSpec(a, Counted, State, [Bad, MissingRequiredField(Str)]), State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])
    \\    parse_tag_union = |format, spec, state| {
    \\        parts = take_token(state)?
    \\        Encoding.ParseTagUnionSpec.parse(
    \\            spec,
    \\            {
    \\                tag: parts.value,
    \\                encoding: format,
    \\                state: parts.rest,
    \\                start_payloads: |payload_state, _count| Ok(payload_state),
    \\                next_payload: |payload_state, _index, _count| Ok(payload_state),
    \\                finish_payloads: |payload_state, _count| Ok(payload_state),
    \\                missing: Bad,
    \\            },
    \\        )
    \\    }
    \\}
    \\
    \\State := { raw : Str }
    \\
    \\take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
    \\take_token = |state| {
    \\    trimmed = Str.trim_start(state.raw)
    \\    if Str.is_empty(trimmed) {
    \\        return Err(Bad)
    \\    }
    \\    match Str.split_first(trimmed, " ") {
    \\        Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
    \\        Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
    \\    }
    \\}
    \\
    \\take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
    \\take_count = |state, marker| {
    \\    head = take_token(state)?
    \\    if !Str.is_eq(head.value, marker) {
    \\        return Err(Bad)
    \\    }
    \\    count = take_token(head.rest)?
    \\    match U64.from_str(count.value) {
    \\        Ok(len) => Ok(Counted({ len, rest: count.rest }))
    \\        Err(_) => Err(Bad)
    \\    }
    \\}
    \\
    \\TagKey := [KeyA, KeyB].{
    \\    is_eq : TagKey, TagKey -> Bool
    \\    is_eq = |a, b| match (a, b) {
    \\        (KeyA, KeyA) => True
    \\        (KeyB, KeyB) => True
    \\        _ => False
    \\    }
    \\
    \\    to_hash : TagKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| match k {
    \\        KeyA => 1.U64.to_hash(hasher)
    \\        KeyB => 2.U64.to_hash(hasher)
    \\    }
    \\
    \\    parser_for : _
    \\}
    \\
    \\Wrap(a) := [Wrap(a)].{
    \\    parser_for : Counted -> (State -> Try({ value : Wrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\        where [
    \\            a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\        ]
    \\    parser_for = |fmt| |state| {
    \\        Shape : a
    \\        parsed = Shape.parser_for(fmt)(state)?
    \\        Ok({ value: Wrap.Wrap(parsed.value), rest: parsed.rest })
    \\    }
    \\}
    \\
    \\parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse = |raw| {
    \\    Shape : a
    \\    parse_shape = Shape.parser_for(Counted.Default)
    \\    parsed = parse_shape(State.{ raw })?
    \\    Ok(parsed.value)
    \\}
    \\
    \\parse_wrapped_pair : Str -> Try({ inner : Wrap((k, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_wrapped_pair = |raw| parse(raw)
    \\
    \\parse_wrapped_tag_dict : Str -> Try({ inner : Wrap(Dict(k, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_wrapped_tag_dict = |raw| parse(raw)
    \\
    \\main = {
    \\    pair_res : Try({ inner : Wrap((U64, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    pair_res = parse_wrapped_pair("R 1 inner T 2 42 ok")
    \\    dict_res : Try({ inner : Wrap(Dict(TagKey, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    dict_res = parse_wrapped_tag_dict("R 1 inner D 2 KeyA first KeyB second")
    \\    match (pair_res, dict_res) {
    \\        (Ok({ inner: Wrap.Wrap((42, "ok")) }), Ok({ inner: Wrap.Wrap(d) })) =>
    \\            Dict.len(d) == 2 and Dict.get(d, TagKey.KeyA) == Ok("first") and Dict.get(d, TagKey.KeyB) == Ok("second")
    \\        _ => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

const cross_module_generic_through_alias_codec: TestCase = .{
    .name = "cross-module generic parser forwards dictionaries through exact procedure alias codec",
    .source_kind = .module,
    .imports = &.{
        .{
            .name = "State",
            .source =
            \\State := { raw : Str }.{
            \\    take_token : State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
            \\    take_token = |state| {
            \\        trimmed = Str.trim_start(state.raw)
            \\        if Str.is_empty(trimmed) {
            \\            return Err(Bad)
            \\        }
            \\        match Str.split_first(trimmed, " ") {
            \\            Ok({ before, after }) => Ok({ value: before, rest: State.{ raw: after } })
            \\            Err(NotFound) => Ok({ value: trimmed, rest: State.{ raw: "" } })
            \\        }
            \\    }
            \\
            \\    take_count : State, Str -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
            \\    take_count = |state, marker| {
            \\        head = State.take_token(state)?
            \\        if !Str.is_eq(head.value, marker) {
            \\            return Err(Bad)
            \\        }
            \\        count = State.take_token(head.rest)?
            \\        match U64.from_str(count.value) {
            \\            Ok(len) => Ok(Counted({ len, rest: count.rest }))
            \\            Err(_) => Err(Bad)
            \\        }
            \\    }
            \\}
            ,
        },
        .{
            .name = "Counted",
            .source =
            \\import State
            \\
            \\Counted := [Default].{
            \\    missing_field : Counted, Str -> [Bad, MissingRequiredField(Str)]
            \\    missing_field = |_, name| MissingRequiredField(name)
            \\
            \\    rename_field : Counted, Str -> Str
            \\    rename_field = |_, name| name
            \\
            \\    parse_str : Counted, State -> Try({ value : Str, rest : State }, [Bad, MissingRequiredField(Str)])
            \\    parse_str = |_, state| State.take_token(state)
            \\
            \\    parse_record_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
            \\    parse_record_start = |_, state| State.take_count(state, "R")
            \\
            \\    parse_record_field : Counted,
            \\    Encoding.FieldName.FieldNames(_shape),
            \\    State -> Try(
            \\        [
            \\            Field({ field : Encoding.FieldName(_shape), rest : State }),
            \\            TryField({ name : Str, rest : State }),
            \\            TryFieldCaseless({ name : Str, rest : State }),
            \\            Continue(State),
            \\            Done(State),
            \\        ],
            \\        [Bad, MissingRequiredField(Str)],
            \\    )
            \\    parse_record_field = |_, _, state| {
            \\        parts = State.take_token(state)?
            \\        Ok(TryField({ name: parts.value, rest: parts.rest }))
            \\    }
            \\
            \\    parse_record_after_field : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
            \\    parse_record_after_field = |_, _| Err(Bad)
            \\
            \\    skip_record_field : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
            \\    skip_record_field = |_, state| {
            \\        parts = State.take_token(state)?
            \\        Ok(parts.rest)
            \\    }
            \\
            \\    parse_dict_start : Counted, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Bad, MissingRequiredField(Str)])
            \\    parse_dict_start = |_, state| State.take_count(state, "D")
            \\
            \\    parse_dict_next : Counted, State -> Try([Entry(State), Done(State)], [Bad, MissingRequiredField(Str)])
            \\    parse_dict_next = |_, _| Err(Bad)
            \\
            \\    parse_dict_after_key : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
            \\    parse_dict_after_key = |_, state| Ok(state)
            \\
            \\    parse_dict_after_entry : Counted, State -> Try([Continue(State), Done(State)], [Bad, MissingRequiredField(Str)])
            \\    parse_dict_after_entry = |_, _| Err(Bad)
            \\
            \\    parse_key_start : Counted, State -> Try(State, [Bad, MissingRequiredField(Str)])
            \\    parse_key_start = |_, state| Ok(state)
            \\
            \\    parse_tag_union : Counted, Encoding.ParseTagUnionSpec(a, Counted, State, [Bad, MissingRequiredField(Str)]), State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])
            \\    parse_tag_union = |format, spec, state| {
            \\        parts = State.take_token(state)?
            \\        Encoding.ParseTagUnionSpec.parse(
            \\            spec,
            \\            {
            \\                tag: parts.value,
            \\                encoding: format,
            \\                state: parts.rest,
            \\                start_payloads: |payload_state, _count| Ok(payload_state),
            \\                next_payload: |payload_state, _index, _count| Ok(payload_state),
            \\                finish_payloads: |payload_state, _count| Ok(payload_state),
            \\                missing: Bad,
            \\            },
            \\        )
            \\    }
            \\}
            ,
        },
        .{
            .name = "GenericParse",
            .source =
            \\import State
            \\import Counted
            \\
            \\GenericParse := [].{
            \\    parse : Str -> Try(a, [Bad, MissingRequiredField(Str)])
            \\        where [
            \\            a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
            \\        ]
            \\    parse = |raw| {
            \\        Shape : a
            \\        parse_shape = Shape.parser_for(Counted.Default)
            \\        parsed = parse_shape(State.{ raw })?
            \\        Ok(parsed.value)
            \\    }
            \\}
            ,
        },
    },
    .source =
    \\import State
    \\import Counted
    \\import GenericParse
    \\
    \\TagKey := [KeyA, KeyB].{
    \\    is_eq : TagKey, TagKey -> Bool
    \\    is_eq = |a, b| match (a, b) {
    \\        (KeyA, KeyA) => True
    \\        (KeyB, KeyB) => True
    \\        _ => False
    \\    }
    \\
    \\    to_hash : TagKey, Hasher -> Hasher
    \\    to_hash = |k, hasher| match k {
    \\        KeyA => 1.U64.to_hash(hasher)
    \\        KeyB => 2.U64.to_hash(hasher)
    \\    }
    \\
    \\    parser_for : _
    \\}
    \\
    \\parse_alias_impl : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_alias_impl = |fmt| |state| {
    \\    Shape : a
    \\    parsed = Shape.parser_for(fmt)(state)?
    \\    Ok({ value: AliasWrap.AliasWrap(parsed.value), rest: parsed.rest })
    \\}
    \\
    \\parse_alias_fwd : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\    where [
    \\        a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_alias_fwd = parse_alias_impl
    \\
    \\AliasWrap(a) := [AliasWrap(a)].{
    \\    parser_for : Counted -> (State -> Try({ value : AliasWrap(a), rest : State }, [Bad, MissingRequiredField(Str)]))
    \\        where [
    \\            a.parser_for : Counted -> (State -> Try({ value : a, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\        ]
    \\    parser_for = parse_alias_fwd
    \\}
    \\
    \\AliasKey(k) : k
    \\
    \\parse_aliased : Str -> Try({ box : AliasWrap(Dict(AliasKey(k), Str)) }, [Bad, MissingRequiredField(Str)])
    \\    where [
    \\        k.is_eq : k, k -> Bool,
    \\        k.to_hash : k, Hasher -> Hasher,
    \\        k.parser_for : Counted -> (State -> Try({ value : k, rest : State }, [Bad, MissingRequiredField(Str)])),
    \\    ]
    \\parse_aliased = |raw| GenericParse.parse(raw)
    \\
    \\main = {
    \\    parsed : Try({ box : AliasWrap(Dict(TagKey, Str)) }, [Bad, MissingRequiredField(Str)])
    \\    parsed = parse_aliased("R 1 box D 2 KeyA first KeyB second")
    \\    match parsed {
    \\        Ok({ box: AliasWrap.AliasWrap(d) }) =>
    \\            Dict.len(d) == 2 and Dict.get(d, TagKey.KeyA) == Ok("first") and Dict.get(d, TagKey.KeyB) == Ok("second")
    \\        Err(_) => False
    \\    }
    \\}
    ,
    .expected = .{ .inspect_str = "True" },
};

//! Regression tests for specific bug fixes.

const std = @import("std");
const CIR = @import("can").CIR;
const TestEnv = @import("./TestEnv.zig");

fn expectNominalParameters(env: *const TestEnv, name: []const u8, declared: u32, context: u16) error{ TestExpectedEqual, TestUnexpectedResult }!void {
    for (env.module_env.types.nominal_decls.items()) |decl| {
        if (!std.mem.eql(u8, env.module_env.getIdent(decl.ident.ident_idx), name)) continue;
        try std.testing.expectEqual(context, decl.flags.context_len);
        try std.testing.expectEqual(declared + context, decl.formals.count);
        return;
    }
    return error.TestUnexpectedResult;
}

// https://github.com/roc-lang/roc/issues/13347
test "check - issue 13347 - platform declarations take the abstract types they reach as context" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\Direct := { model : Model }
        \\
        \\Inner : { model : Model }
        \\
        \\ThroughAlias(a) := { inner : Inner, extra : a }
        \\
        \\ThroughNominal := [Wrapped(ThroughAlias(U64))]
        \\
        \\ThroughLater := [Earlier(Later)]
        \\
        \\Later := [Later(Model), Stop]
        \\
        \\Recursive := [Leaf(Model), Node(Recursive, Recursive)]
        \\
        \\Independent(a) := [Independent(a)]
        \\
        \\entry : U64 -> U64
        \\entry = |n| n
    );
    defer env.deinit();
    try env.assertNoErrors();
    try expectNominalParameters(&env, "Direct", 0, 1);
    try expectNominalParameters(&env, "ThroughAlias", 1, 1);
    try expectNominalParameters(&env, "ThroughNominal", 0, 1);
    try expectNominalParameters(&env, "ThroughLater", 0, 1);
    try expectNominalParameters(&env, "Later", 0, 1);
    try expectNominalParameters(&env, "Recursive", 0, 1);
    try expectNominalParameters(&env, "Independent", 1, 0);
}

test "check - issue 13347 - a platform nominal's arity counts its declared parameters only" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\S := { model : Model }
        \\
        \\f : S(U64) -> U64
        \\f = |_| 0
        \\
        \\entry : U64 -> U64
        \\entry = |n| n
    );
    defer env.deinit();
    try std.testing.expectEqual(@as(usize, 1), try env.typeProblemCount());
}

test "check - issue 13347 - a platform's body-local declaration takes the abstract type beside its function's variable" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\wrapped : a -> Str
        \\wrapped = |x| {
        \\    Both := [Both(a, Model)]
        \\    OnlyModel := [OnlyModel(Model)]
        \\    _only = OnlyModel.OnlyModel(main)
        \\    Str.inspect([Both.Both(x, main)])
        \\}
        \\
        \\entry : U64 -> U64
        \\entry = |n| n
    );
    defer env.deinit();
    try env.assertNoErrors();
    try expectNominalParameters(&env, "Both", 0, 2);
    try expectNominalParameters(&env, "OnlyModel", 0, 1);
}

test "check - issue 13347 - a platform nominal over the platform abstract type prints without its context" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\S := { model : Model }
        \\
        \\entry : {} -> S
        \\entry = |{}| { model: main }
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("entry", "{} -> S");
}

test "check - issue 13347 - a platform nominal's declared parameter stays independent of its context" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\P(a) := { model : Model, extra : a }
        \\
        \\with_num : P(U64)
        \\with_num = { model: main, extra: 1 }
        \\
        \\with_str : P(Str)
        \\with_str = { model: main, extra: "s" }
        \\
        \\entry : {} -> P(Str)
        \\entry = |{}| with_str
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("with_num", "P(U64)");
    try env.assertDefType("with_str", "P(Str)");
}

test "check - issue 13347 - a platform nominal's field of the platform abstract type is not another type" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\S := { model : Model }
        \\
        \\f : S -> Str
        \\f = |s| s.model
        \\
        \\entry : U64 -> U64
        \\entry = |n| n
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

// https://github.com/roc-lang/roc/issues/13263
test "check - repro - issue 13263 - chained aliases preserve the platform abstract type" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for main : model -> U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "entry": entry }
        \\
        \\Inner : Model
        \\Outer : Inner
        \\
        \\f : Outer -> Str
        \\f = |x| x
        \\
        \\entry : U64 -> U64
        \\entry = |n| n
    );
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "check - issue 13263 - a declaration cannot generalize a platform host entrypoint" {
    var env = try TestEnv.init("Platform",
        \\platform ""
        \\    requires { [Model : model] for program : { init : {} -> Box(model) } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_init": init_for_host, "roc_release": release_for_host }
        \\
        \\init_for_host = program.init
        \\release_for_host : Box(Model) -> {}
        \\release_for_host = |_model| {}
        \\
        \\Inner : Model
        \\Outer : Inner
    );
    defer env.deinit();
    try env.assertNoErrors();
}

// https://github.com/roc-lang/roc/issues/11938
test "check - repro - issue 11938 - undeclared local annotation becomes a runtime error" {
    const src =
        \\main! = |_| {
        \\    users : ThisTypeDoesNotExist
        \\    users = ["ada", "grace"]
        \\
        \\    Ok({})
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    const diagnostics = try test_env.module_env.getDiagnostics();
    defer std.testing.allocator.free(diagnostics);
    var undeclared_types: usize = 0;
    for (diagnostics) |diagnostic| {
        if (diagnostic == .undeclared_type) {
            try std.testing.expectEqualStrings("ThisTypeDoesNotExist", test_env.module_env.getIdent(diagnostic.undeclared_type.name));
            undeclared_types += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), undeclared_types);

    var found_users = false;
    var raw_node_idx: u32 = 0;
    while (raw_node_idx < test_env.module_env.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(raw_node_idx);
        const region = test_env.module_env.store.getNodeRegion(node_idx);
        const source = src[region.start.offset..region.end.offset];
        if (!std.mem.eql(u8, source, "users : ThisTypeDoesNotExist\n    users = [\"ada\", \"grace\"]")) continue;
        const node = test_env.module_env.store.nodes.get(node_idx);
        try std.testing.expectEqual(.malformed, node.tag);
        const stmt = test_env.module_env.store.getSourceStatement(@fromBackingInt(raw_node_idx)).s_decl;
        const pattern = test_env.module_env.store.getPattern(stmt.pattern);
        try std.testing.expectEqualStrings("users", test_env.module_env.getIdent(pattern.assign.ident));
        found_users = true;
        const initializer = test_env.module_env.store.getExpr(stmt.expr);
        try std.testing.expectEqual(std.meta.Tag(CIR.Expr).e_runtime_error, std.meta.activeTag(initializer));
        try std.testing.expectEqual(node.getPayload().malformed.diagnostic, @backingInt(initializer.e_runtime_error.diagnostic));
    }
    try std.testing.expect(found_users);
}

test "check - mismatched reassignment becomes a runtime error statement" {
    const src =
        \\main! = |_| {
        \\    var $list = [1, 2, 3]
        \\    $list = List.set($list, 0, 5)
        \\    Ok({})
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");

    var repeated_diagnostic_count: usize = 0;
    var raw_node_idx: u32 = 0;
    while (raw_node_idx < test_env.module_env.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(raw_node_idx));
        const node = test_env.module_env.store.nodes.get(node_idx);
        if (node.tag != .malformed) continue;
        const diagnostic = node.getPayload().malformed.diagnostic;
        var same_diagnostic_count: usize = 0;
        var other_raw_node_idx: u32 = 0;
        while (other_raw_node_idx < test_env.module_env.store.nodes.len()) : (other_raw_node_idx += 1) {
            const other_node = test_env.module_env.store.nodes.get(@fromBackingInt(@intCast(other_raw_node_idx)));
            if (other_node.tag == .malformed and other_node.getPayload().malformed.diagnostic == diagnostic) {
                same_diagnostic_count += 1;
            }
        }
        repeated_diagnostic_count = @max(repeated_diagnostic_count, same_diagnostic_count);
    }
    try std.testing.expectEqual(@as(usize, 2), repeated_diagnostic_count);
}

test "check - repro - issue 10365 - erroneous captured lambda poisons closure owner" {
    const src =
        \\wrap : U64, a -> Box(({} => a))
        \\wrap = |_handle, value| Box.box(|{}| value)
        \\
        \\main! = || {
        \\    handle : U64
        \\    handle = 900
        \\
        \\    run! : U64 -> U64
        \\    run! = |n| {
        \\        f = Box.unbox(wrap(handle, n))
        \\        f({})
        \\    }
        \\
        \\    run!(42)
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Effectful Function Annotated As Pure");

    var raw_node_idx: u32 = 0;
    while (raw_node_idx < test_env.checker.cir.store.nodes.len()) : (raw_node_idx += 1) {
        const node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(raw_node_idx));
        const node = test_env.checker.cir.store.nodes.get(node_idx);
        if (!std.mem.startsWith(u8, @tagName(node.tag), "expr_")) continue;

        const expr_idx: CIR.Expr.Idx = @fromBackingInt(@intCast(raw_node_idx));
        const expr = test_env.checker.cir.store.getExpr(expr_idx);
        if (expr == .e_closure) {
            try std.testing.expect(test_env.checker.cir.store.getExpr(expr.e_closure.lambda_idx) == .e_lambda);
        }
    }
}

test "check - repro - issue 8764" {
    const src =
        \\main! = |_| {}
        \\         
        \\NumericRangeType : [
        \\    ExcludesEndValue, # ..<
        \\    IncludesEndValue, # ..=
        \\]
        \\
        \\TokenContents : [
        \\    NewlineToken,
        \\    OpenBracketToken, # (
        \\    CloseBracketToken, # )
        \\    OpenSquareBracketToken, # [
        \\    CloseSquareBracketToken, # ]
        \\    OpenBraceToken, # {
        \\    CloseBraceToken, # }
        \\    CommaToken, # ,
        \\    ColonToken, # :
        \\    AssignToken, # =
        \\    EqualToken, # ==
        \\    MinusToken, # -
        \\    ArrowToken, # ->
        \\    DotDotToken(NumericRangeType),
        \\    DotToken, # .
        \\    UIntDigitsToken(U64),
        \\    IntDigitsToken(I64),
        \\    FloatDigitsToken(F64),
        \\    StrDigitsToken(Str),
        \\    ForToken,
        \\    InToken,
        \\    IfToken,
        \\    ElseToken,
        \\    DoToken,
        \\    WhileToken,
        \\    MutToken,
        \\    IdentToken(Str),
        \\    CommentToken(Str),
        \\    StringToken(Str),
        \\    EndOfFileToken,
        \\]
        \\
        \\get_next_token : Try(TokenContents, Str)
        \\get_next_token = {
        \\    contents : TokenContents
        \\    contents = DotDotToken(ExcludesEndValue)
        \\    Ok(contents)
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 8785" {
    // Pattern matching on recursive opaque type element retrieved from List
    const src =
        \\main! = |_| {}
        \\
        \\Node := [
        \\    Element(Str, List(Node)),
        \\    Text(Str),
        \\]
        \\
        \\test_pattern_match = |node| {
        \\    match node {
        \\        Element(tag, _) => tag
        \\        Text(text) => text
        \\    }
        \\}
        \\
        \\result = {
        \\    element_val : Node
        \\    element_val = Element("span", [])
        \\
        \\    element_list : List(Node)
        \\    element_list = [element_val]
        \\
        \\    match List.first(element_list) {
        \\        Ok(v) => test_pattern_match(v)
        \\        Err(_) => "Error"
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 8919" {
    // Instance method syntax should not produce UNUSED VALUE error
    // when the method returns {}. Previously, the return type was not
    // resolved before the unused value check due to deferred constraints.
    // The bug only manifests when the method call is an s_expr statement
    // (not the final expression of a block).
    const src =
        \\main! = |_| {}
        \\
        \\Foo := { x: I64 }.{
        \\    show! = |_self| {}
        \\}
        \\
        \\test_method! = |_| {
        \\    f : Foo
        \\    f = { x: 42 }
        \\    f.show!()
        \\    Ok({})
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129" {
    // Type variable becomes 'rigid' and won't unify with concrete types when
    // captured in a closure created inside a function body
    const src =
        \\BugRepro(a) := { run : {} -> a }.{
        \\    wrap : a -> BugRepro(a)
        \\    wrap = |value| { run: |{}| value }
        \\
        \\    unwrap : BugRepro(a) -> a
        \\    unwrap = |b| (b.run)({})
        \\}
        \\
        \\expect BugRepro.unwrap(BugRepro.wrap("hi")) == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129 simpler" {
    // Simplified version: just wrap a value without closure
    const src =
        \\BugRepro(a) := { value : a }.{
        \\    wrap : a -> BugRepro(a)
        \\    wrap = |v| { value: v }
        \\}
        \\
        \\expect (BugRepro.wrap("hi")).value == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129 closure capture" {
    // The issue is specifically about closures capturing type variables
    // This test uses a record with a closure field without nominal types
    const src =
        \\main! = |_| {}
        \\
        \\# Simple version that tests just the closure capture
        \\wrap : a -> ({} -> a)
        \\wrap = |value| |{}| value
        \\
        \\# Call the wrapped closure
        \\result = wrap("hi")({})
        \\
        \\expect result == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129 - minimal closure capture" {
    // Minimal test case: a polymorphic function that returns a closure capturing the type variable
    const src =
        \\main! = |_| {}
        \\
        \\wrap : a -> ({} -> a)
        \\wrap = |value| |{}| value
        \\
        \\expect wrap("hi")({}) == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129 - control no closure" {
    // Control test: polymorphic function WITHOUT a closure - this should pass
    const src =
        \\main! = |_| {}
        \\
        \\identity : a -> a
        \\identity = |value| value
        \\
        \\expect identity("hi") == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9817 - delayed top-level parser recursion" {
    const src =
        \\Parser(a) : { run : {} -> a }
        \\
        \\lazy : ({} -> Parser(a)) -> Parser(a)
        \\lazy = |thunk| {
        \\    { run: |_| (thunk({}).run)({}) }
        \\}
        \\
        \\map : Parser(a) -> Parser(a)
        \\map = |parser| {
        \\    { run: |_| (parser.run)({}) }
        \\}
        \\
        \\p : Parser(I64)
        \\p = lazy(|_| q)
        \\
        \\q : Parser(I64)
        \\q = map(p)
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9693 - polymorphic helper method constraints are not defaulted at def site" {
    const src =
        \\is_valid : Str -> U64
        \\is_valid = |str| {
        \\    str.to_utf8().map_with_index(char_value).len()
        \\}
        \\
        \\char_value = |char, index| {
        \\    if char >= '0' and char <= '9' {
        \\        Ok((10.U64 - index) * (char - '0').to_u64())
        \\    } else {
        \\        Err(BadChar)
        \\    }
        \\}
        \\
        \\main! = |_args| {
        \\    dbg is_valid("1234")
        \\    Ok({})
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9129 - with explicit block" {
    // Test with explicit block - still fails
    const src =
        \\main! = |_| {}
        \\
        \\wrap : a -> ({} -> a)
        \\wrap = |value| {
        \\    |{}| value
        \\}
        \\
        \\expect wrap("hi")({}) == "hi"
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 8848" {
    // Pattern matching on recursive opaque type element retrieved from List
    const src =
        \\ValueCombinationMethod := [
        \\  Modulo,
        \\]
        \\
        \\Value := [
        \\    UInt(U64),
        \\    CombinedValue({
        \\        combination_method: ValueCombinationMethod,
        \\        value1: Value,
        \\        value2: Value,
        \\    }),
        \\]
        \\
        \\TokenContents : []
        \\
        \\TokenizerResult : (
        \\    Try(TokenContents, Str),
        \\    U64, # Index of start of token/error
        \\    U64, # New index in file
        \\)
        \\get_next_token : List(U8), U64 -> TokenizerResult
        \\get_next_token = |_file, _index| {
        \\    (Err("todo"), 0, 0)
        \\}
        \\
        \\parse_value : List(U8), TokenizerResult, List(Str) -> Try((Value, U64), Str)
        \\parse_value = |file, result, possibilities| {
        \\    (first_value, var $index) = parse_first_value(file, result, possibilities)?
        \\    (token, token_pos, $index) = get_next_token(file, $index)
        \\    (value1, token2, token2_pos) = match (first_value, token) {
        \\      (VariableReference(name), Ok(OpenBracketToken)) => {
        \\        # TODO
        \\        (t2, t2_pos, $index) = get_next_token(file, $index)
        \\        (FunctionCall({name, args: []}), t2, t2_pos)
        \\      }
        \\      _ => (first_value, token, token_pos)
        \\    }
        \\    combination_method1 : ValueCombinationMethod
        \\    combination_method1 = Modulo
        \\    (value2, $index) = parse_value(file, get_next_token(file, $index), [])
        \\    value : Value
        \\    value = match value2 {
        \\        CombinedValue({combination_method: combination_method2, value1: value2A, value2: value2B}) => {
        \\            # Combination method 1 is ran first
        \\            CombinedValue({
        \\                combination_method: combination_method2,
        \\                value1: CombinedValue({
        \\                    combination_method: combination_method1,
        \\                    value1: value1,
        \\                    value2: value2A,
        \\                }),
        \\                value2: value2B,
        \\            })
        \\        }
        \\        _ => CombinedValue({combination_method: combination_method1, value1, value2})
        \\    }
        \\    Ok((value, $index))
        \\}
        \\
        \\main! : List(Str) => Try({}, [Exit(I32)])
        \\main! = |_args| {
        \\    (value, _index) = parse_value(Str.to_utf8("15 + 4 == 19"), 0, []).map_err!(|e| {
        \\        Stderr.line!(e)
        \\        Exit(1)
        \\    })?
        \\    Stdout.line!(Str.inspect(value))
        \\    Ok({})
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    // No assertion here, this repro previously panicked, so that's the
    // regression we're guarding against
}

test "check - repro - issue 9827 - nested effectful decoder lambda with try" {
    const sqlite_src =
        \\Stmt := [Stmt]
        \\
        \\Sqlite := [Sqlite].{
        \\    str : Str -> (List(Str) -> (Stmt => Try(Str, [DbErr, ..err])))
        \\    str = |_name| |_cols| |_stmt| Ok("todo")
        \\
        \\    nullable_i64 : Str -> (List(Str) -> (Stmt => Try([NotNull(I64), Null], [DbErr, ..err])))
        \\    nullable_i64 = |_name| |_cols| |_stmt| Ok(NotNull(1))
        \\
        \\    query_many! : { path : Str, query : Str, bindings : List({}), rows : List(Str) -> (Stmt => Try(row, [DbErr, ..err])) } => Try(List(row), [DbErr, ..err])
        \\    query_many! = |_config| Ok([])
        \\}
    ;

    var sqlite_module = try TestEnv.init("Sqlite", sqlite_src);
    defer sqlite_module.deinit();

    const src =
        \\import Sqlite
        \\
        \\main! : List(Str) => Try({}, _)
        \\main! = |_args| {
        \\    _rows = Sqlite.query_many!({
        \\        path: "x.db",
        \\        query: "SELECT * FROM todos;",
        \\        bindings: [],
        \\        rows: decode,
        \\    })?
        \\    Ok({})
        \\}
        \\
        \\decode = |cols|
        \\    |stmt| {
        \\        status_str = Sqlite.str("status")(cols)(stmt)?
        \\        status = decode_status(status_str)?
        \\        edited_raw = Sqlite.nullable_i64("edited")(cols)(stmt)?
        \\        edited = decode_edited(edited_raw)
        \\        Ok({ status, edited })
        \\    }
        \\
        \\decode_status = |s|
        \\    match s {
        \\        "todo" => Ok(Todo)
        \\        _ => Err(ParseError("x"))
        \\    }
        \\
        \\decode_edited = |e|
        \\    match e {
        \\        NotNull(1) => Edited
        \\        _ => Unknown
        \\    }
    ;

    var test_env = try TestEnv.initWithImport("Test", src, "Sqlite", &sqlite_module);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - bad return branch mismatch after utf8 empty guard" {
    const src =
        \\main! = |_| {}
        \\
        \\to_uppercase : U8 -> U8
        \\to_uppercase = |ch| ch - 32
        \\
        \\capitalize_first : Str -> Str
        \\capitalize_first = |s| {
        \\    bytes = Str.to_utf8(s)
        \\    if List.is_empty(bytes) {
        \\        return ""
        \\    }
        \\
        \\    first = match List.first(bytes) {
        \\        Ok(b) => b
        \\        Err(_) => 0
        \\    }
        \\    first_is_lower = first >= 'a' and first <= 'z'
        \\    new_first = if first_is_lower to_uppercase(first) else first
        \\    match Str.from_utf8([new_first]) {
        \\        Ok(str) => str
        \\        Err(_) => s
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - bad inline if branch mismatch in utf8 byte loop" {
    const src =
        \\main! = |_| {}
        \\
        \\to_lowercase : U8 -> U8
        \\to_lowercase = |ch| ch + 32
        \\
        \\to_lower_snake_case : Str -> Str
        \\to_lower_snake_case = |s| {
        \\    bytes = Str.to_utf8(s)
        \\    var $output = []
        \\
        \\    for byte in bytes {
        \\        is_upper = byte >= 'A' and byte <= 'Z'
        \\        new_byte = if is_upper to_lowercase(byte) else byte
        \\        $output = $output.append(new_byte)
        \\    }
        \\
        \\    match Str.from_utf8($output) {
        \\        Ok(str) => str
        \\        Err(_) => s
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - using dbg in a function does not make it effectful" {
    const src =
        \\main! = |_args| {}
        \\
        \\User := [
        \\  LoggedIn(Str),
        \\  Guest
        \\].{
        \\  welcome : User -> {}
        \\  welcome = |self| match (self) {
        \\    Guest => dbg "Welcome Guest"
        \\    LoggedIn(name) => dbg Str.concat("Welcome Guest", name)
        \\  }
        \\}
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - repro - issue 9491 - distinct type param names still unify" {
    // Same as above, but the helper uses a differently-named type parameter.
    // Before the fix this surfaced as `RBTree(j)` != `RBTree(k)`, proving the
    // two sides were distinct ungeneralized rigids.
    const src =
        \\main! = |_args| {}
        \\
        \\RBTree(k) := [
        \\    Empty,
        \\    Node(RBTree(k)),
        \\].{
        \\    delete = |tree| {
        \\        delRBTree : RBTree(k) -> RBTree(k)
        \\        delRBTree = |inner| {
        \\            match inner {
        \\                RBTree.Node(Empty) => Empty
        \\                RBTree.Node(RBTree.Node(x)) => RBTree.Node(x) |> delRBTree()
        \\                Empty => Empty
        \\            }
        \\        }
        \\        delCurr : RBTree(j) -> RBTree(j)
        \\        delCurr = |t| {
        \\            match t {
        \\                RBTree.Node(inner) => inner |> delRBTree()
        \\                _ => t
        \\            }
        \\        }
        \\        tree |> delCurr()
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9491 - self-recursive local fn generalizes (no nominal)" {
    // A self-recursive local annotated function with a rigid type parameter,
    // called by a separate annotated local helper, must generalize so each call
    // site instantiates a fresh type parameter.
    const src =
        \\main! = |_args| {
        \\    loop : a -> a
        \\    loop = |z| loop(z)
        \\    caller : b -> b
        \\    caller = |w| loop(w)
        \\    _ = caller
        \\    {}
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9491 - nested self-recursive local fns generalize" {
    // The self-recursion generalization fix must work for local defs nested
    // arbitrarily deep inside other function bodies, not just one level down.
    const src =
        \\main! = |_args| {}
        \\
        \\RBTree(k) := [
        \\    Empty,
        \\    Node(RBTree(k)),
        \\].{
        \\    delete = |tree| {
        \\        outer = |o| {
        \\            delRBTree : RBTree(k) -> RBTree(k)
        \\            delRBTree = |inner| {
        \\                match inner {
        \\                    RBTree.Node(Empty) => Empty
        \\                    RBTree.Node(RBTree.Node(x)) => RBTree.Node(x) |> delRBTree()
        \\                    Empty => Empty
        \\                }
        \\            }
        \\            delCurr : RBTree(k) -> RBTree(k)
        \\            delCurr = |t| {
        \\                match t {
        \\                    RBTree.Node(i2) => i2 |> delRBTree()
        \\                    _ => t
        \\                }
        \\            }
        \\            o |> delCurr()
        \\        }
        \\        tree |> outer()
        \\    }
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - self-recursive local fn after early return in enclosing body" {
    // An early `return` in the enclosing function body records an early-return
    // constraint owned by that lambda's return frame. The local def's recursive
    // reference is tracked in its own dedicated stack, so processing return flow
    // cannot affect recursive-reference validation. Well-typed: no spurious
    // errors.
    const src =
        \\main! = |_args| {
        \\    f : U64 -> U64
        \\    f = |n| {
        \\        if n == 0 {
        \\            return 0
        \\        }
        \\        loop : a -> a
        \\        loop = |z| loop(z)
        \\        _ = loop
        \\        n
        \\    }
        \\    _ = f
        \\    {}
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - self-recursive local fn recursive use still type-checked after early return" {
    // Companion to the well-typed case above: the self-recursive local def's
    // recursive reference must STILL be validated after the early-return
    // processing, so an ill-typed recursive use is caught. Here the recursive
    // call result is forced to `Str`, contradicting the rigid `a` in
    // `loop : a -> a`. If the reference were dropped, no error would be reported.
    const src =
        \\use_str : Str -> Str
        \\use_str = |s| s
        \\
        \\main! = |_args| {
        \\    f : U64 -> U64
        \\    f = |n| {
        \\        if n == 0 {
        \\            return 0
        \\        }
        \\        loop : a -> a
        \\        loop = |z| {
        \\            r = loop(z)
        \\            _ = use_str(r)
        \\            z
        \\        }
        \\        _ = loop
        \\        n
        \\    }
        \\    _ = f
        \\    {}
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
}

test "check - repro - issue 9670 - typed local binding of parametric fn result" {
    // Faithful reduction of the issue: a parser-combinator-style function whose
    // result is assigned to a local binding with an explicit type annotation that
    // reuses the enclosing function's type parameters produces a spurious
    // `Parser(input, a)` != `Parser(input, a)` mismatch (the two sides print
    // identically). NOTE: this currently FAILS—it documents the open bug.
    //
    // Root cause is NOT the local annotation (see the minimal case below): the
    // trigger is the multi-parameter alias `Parser(input, output)` used with one
    // parameter (`input`) passed through unchanged and another (`a`) wrapped in a
    // different constructor (`List(a)`) between argument and return.
    const src =
        \\Parser(input, output) : { parse : input -> output }
        \\
        \\sep_by1 : Parser(input, a), Parser(input, sep) -> Parser(input, List(a))
        \\sep_by1 = |_parser, _separator| { parse: |_in| [] }
        \\
        \\sep_by : Parser(input, a), Parser(input, sep) -> Parser(input, List(a))
        \\sep_by = |parser, separator| {
        \\    sb1 : Parser(input, List(a))
        \\    sb1 = sep_by1(parser, separator)
        \\    sb1
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 9670 - minimal: multi-param alias, passthrough + wrapped param" {
    // Minimal trigger for issue 9670. A two-parameter type alias is applied with
    // its first parameter (`input`) passed through unchanged and its second
    // parameter (`a`) wrapped in `List` in the return. Calling such a function
    // yields a spurious `Parser(input, a)` != `Parser(input, a)` mismatch on the
    // argument. NOTE: this currently FAILS—it documents the open bug.
    //
    // Contrast (all pass today):
    //   * single-param alias wrapped in return:  `Wrap(a) -> Wrap(List(a))`
    //   * same param shape in arg and return:    `Parser(input, a) -> Parser(input, a)`
    //   * bare type var:                         `a -> List(a)`
    //   * pure builtin List chain:               `List(a) -> List(List(a))`
    const src =
        \\Parser(input, output) : { parse : input -> output }
        \\
        \\f : Parser(input, a) -> Parser(input, List(a))
        \\f = |_p| { parse: |_in| [] }
        \\
        \\g : Parser(input, a) -> Parser(input, List(a))
        \\g = |p| f(p)
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - effect dependency resolved after a pure annotation reports a mismatch" {
    const src =
        \\effect! : () => I64
        \\effect! = || 42.I64
        \\
        \\first : U64, (() => I64) -> I64
        \\first = |n, effect_arg!| {
        \\    if n == 0.U64 0.I64 else second!(n - 1.U64, effect_arg!)
        \\}
        \\second! = |n, effect_arg!| {
        \\    if n == 0.U64 effect_arg!() else first(n - 1.U64, effect_arg!)
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
}

test "check - repro - issue 9491 follow-up - top-level mutually recursive parametric fns" {
    // Mutually recursive functions over a parametric recursive nominal type must
    // type-check: each cross-call instantiates the callee, so the two members'
    // rigid type parameters don't clash into a spurious `T(k)` != `T(k)`.
    const src =
        \\RBMut(k) := [
        \\    Empty,
        \\    Node(RBMut(k)),
        \\]
        \\
        \\delA : RBMut(k) -> RBMut(k)
        \\delA = |inner| match inner {
        \\    RBMut.Node(x) => x |> delB()
        \\    Empty => Empty
        \\}
        \\
        \\delB : RBMut(k) -> RBMut(k)
        \\delB = |t| match t {
        \\    RBMut.Node(inner) => inner |> delA()
        \\    _ => t
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - B092 - ambiguous List.sum on empty list is rejected" {
    const src =
        \\main = || (List.sum([]))
    ;
    var test_env = try TestEnv.initWithExecutableRootNames("Test", src, &.{"main"});
    defer test_env.deinit();

    try std.testing.expect(test_env.checker.problems.problems.items.len > 0);
}

test "check - repro - issue 10184 - tag syntax for value-backed nominal reports an error" {
    // Repro for https://github.com/roc-lang/roc/issues/10184: using tag
    // construction syntax for a value-backed nominal must produce a diagnostic.
    const src =
        \\T := I64
        \\value = T.I64(42)
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Invalid Nominal Tag");
}

test "check - repro - issue 10346 - unsupported generated method reports a warning" {
    // Repro for https://github.com/roc-lang/roc/issues/10346.
    const src =
        \\Thing := U64.{
        \\    foo : _
        \\}
        \\
        \\main = Thing.(42).foo()
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeWarning("Unsupported Generated Method");
}

test "check - associated underscore annotation with a body is inferred normally" {
    const src =
        \\Thing := U64.{
        \\    foo : _
        \\    foo = |value| value
        \\}
        \\
        \\main = Thing.(42).foo()
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 11024 - empty record literal satisfies an all-defaulted nominal annotation" {
    // Repro for https://github.com/roc-lang/roc/issues/11024: every field of
    // `Foo` has a default, so the annotation-driven `{}` literal supplies a
    // complete record and should check as `Foo`.
    const src =
        \\main! = |_args| {}
        \\
        \\Foo := { bar : U64 ?? 0, baz : U64 ?? 0 }
        \\
        \\y : Foo
        \\y = {}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertDefType("y", "Foo");
}

test "check - issue 11271 - polymorphic calls retain every omitted-default construction" {
    const cases = [_]struct { expression: []const u8, owners: usize, fields_per_owner: usize = 2, empty: bool = true }{
        .{ .expression = "List.repeat({}, 2)", .owners = 1 },
        .{ .expression = "List.map([1, 2], |_| {})", .owners = 1 },
        .{ .expression = "id([{}, {}])", .owners = 2 },
        .{ .expression = "id([id({}), id({})])", .owners = 2 },
        .{ .expression = "id(if True [{}, {}] else [{}, {}])", .owners = 4 },
        .{ .expression = "List.map([True, False], |flag| if flag {} else {})", .owners = 2 },
        .{ .expression = "id([{ count: 1 }, { count: 2 }])", .owners = 2, .fields_per_owner = 1, .empty = false },
    };
    for (cases) |case| {
        const source = try std.fmt.allocPrint(std.testing.allocator,
            \\Config := {{ count : U8 ?? 10, other : U8 ?? 20 }}
            \\id : a -> a
            \\id = |x| x
            \\xs : List(Config)
            \\xs = {s}
        , .{case.expression});
        defer std.testing.allocator.free(source);
        var env = try TestEnv.init("Test", source);
        defer env.deinit();
        try env.assertDefType("xs", "List(Config)");
        const omissions = env.module_env.record_omitted_defaults.items();
        try std.testing.expectEqual(case.fields_per_owner * case.owners, omissions.len);
        for (omissions) |omission| {
            const expr = env.module_env.store.getExpr(omission.expr);
            try std.testing.expect(if (case.empty) expr == .e_empty_record else expr == .e_record);
            var owned_count: usize = 0;
            for (omissions) |other| {
                if (other.expr == omission.expr) owned_count += 1;
            }
            try std.testing.expectEqual(case.fields_per_owner, owned_count);
        }
    }
}

test "check - issue 11271 - polymorphic calls preserve required fields and committed width" {
    const sources = [_][]const u8{
        \\Config := { count : U8, other : U8 ?? 20 }
        \\id : a -> a
        \\id = |x| x
        \\value : Config
        \\value = id({})
        ,
        \\Config := { count : U8 ?? 10 }
        \\id : a -> a
        \\id = |x| x
        \\make : {} -> Config
        \\make = |empty| id(empty)
        ,
        \\Config := { count : U8 ?? 10 }
        \\id : a -> a
        \\id = |x| x
        \\read : Config -> U8
        \\read = |config| config.count
        \\use : {} -> U8
        \\use = |empty| read(id(empty))
        ,
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();
        try env.assertOneTypeError("Type Mismatch");
    }
}

test "check - issue 11271 - polymorphic omission preserves independent nominal arguments" {
    var env = try TestEnv.init("Test",
        \\Config(a) := { values : List(a) ?? [] }
        \\id : a -> a
        \\id = |x| x
        \\numbers : Config(U8)
        \\numbers = id({})
        \\strings : Config(Str)
        \\strings = id({})
    );
    defer env.deinit();
    try env.assertDefType("numbers", "Config(U8)");
    try env.assertDefType("strings", "Config(Str)");
    try std.testing.expectEqual(2, env.module_env.record_omitted_defaults.items().len);
}

test "check - issue 11271 - merged constructions retain recursive-default rejection" {
    var env = try TestEnv.init("Test",
        \\Config := { count : U64 ?? make(True).count }
        \\id : a -> a
        \\id = |x| x
        \\make : Bool -> Config
        \\make = |flag| id(if flag {} else {})
    );
    defer env.deinit();
    try env.assertOneTypeError("Recursive Default Value");
}

test "check - issue 11024 - nested empty literals own their omitted defaults" {
    const src =
        \\Foo := { bar : U64 ?? 3, baz : U64 ?? 7 }
        \\xs : List(Foo)
        \\xs = [{}, {}]
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertDefType("xs", "List(Foo)");

    const omissions = env.module_env.record_omitted_defaults.items();
    try std.testing.expectEqual(4, omissions.len);
    for (omissions) |omission| {
        try std.testing.expect(env.module_env.store.getExpr(omission.expr) == .e_empty_record);
        var owned_count: usize = 0;
        for (omissions) |other| {
            if (other.expr == omission.expr) owned_count += 1;
        }
        try std.testing.expectEqual(2, owned_count);
    }
}

test "check - issue 11024 - implicit defaulted nominal constructions instantiate type parameters independently" {
    const src =
        \\Cfg(a) := { values : List(a) ?? [] }
        \\numbers : Cfg(U8)
        \\numbers = {}
        \\strings : Cfg(Str)
        \\strings = {}
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertDefType("numbers", "Cfg(U8)");
    try env.assertDefType("strings", "Cfg(Str)");
}

test "check - issue 11024 - empty nominal construction rejects required fields" {
    const src =
        \\Foo := { bar : U64 ?? 0, baz : U64 }
        \\y : Foo
        \\y = {}
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "check - issue 11024 - committed empty argument cannot acquire defaults" {
    const src =
        \\Foo := { bar : U64 ?? 0 }
        \\read : Foo -> U64
        \\read = |foo| foo.bar
        \\use : {} -> U64
        \\use = |empty| read(empty)
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertOneTypeError("Type Mismatch");
}

test "check - issue 11024 - existing empty value is not a defaulted nominal backing" {
    const src =
        \\Foo := { bar : U64 ?? 0 }
        \\make : {} -> Foo
        \\make = |empty| Foo.(empty)
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertOneTypeError("Invalid Nominal Type");
}

test "check - issue 11024 - inferred empty construction rejects a recursive default" {
    const src =
        \\Foo := { bar : U64 ?? make({}).bar }
        \\make : {} -> Foo
        \\make = |_| {}
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertOneTypeError("Recursive Default Value");
}

test "check - issue 11024 - supplied implicit field breaks the default dependency cycle" {
    const src =
        \\Foo := { bar : U64 ?? make({}).bar }
        \\make : {} -> Foo
        \\make = |_| { bar: 5 }
        \\y : Foo
        \\y = {}
    ;
    var env = try TestEnv.init("Test", src);
    defer env.deinit();
    try env.assertDefType("y", "Foo");
}

test "check - issue 11024 - imported transparent defaults lift" {
    var cfg = try TestEnv.init("Cfg",
        \\Cfg := { bar : U64 ?? 7 }
    );
    defer cfg.deinit();
    try cfg.assertNoErrors();

    var good = try TestEnv.initWithImport("Good",
        \\import Cfg
        \\y : Cfg.Cfg
        \\y = {}
    , "Cfg", &cfg);
    defer good.deinit();
    try good.assertDefType("y", "Cfg");
}

test "check - issue 11024 - imported opaque empty records reject lifting in both orders" {
    var secret = try TestEnv.init("Secret", "Secret :: {}\n");
    defer secret.deinit();
    try secret.assertNoErrors();

    var bad = try TestEnv.initWithImport("Bad",
        \\import Secret
        \\y : Secret.Secret
        \\y = {}
    , "Secret", &secret);
    defer bad.deinit();
    try bad.assertCanErrors(&.{});
    try bad.assertOneTypeError("Type Mismatch");

    var inverse = try TestEnv.initWithImport("Inverse",
        \\import Secret
        \\empty : Secret.Secret -> {}
        \\empty = |value| value
    , "Secret", &secret);
    defer inverse.deinit();
    try inverse.assertCanErrors(&.{});
    try inverse.assertOneTypeError("Type Mismatch");
}

test "check - repro - issue 10490 - standard library errors compose through open unions" {
    // Repro for https://github.com/roc-lang/roc/issues/10490: standard library
    // errors should compose through `?` without callers mapping their tags.
    const src =
        \\parse_name_and_year = |str| {
        \\    { before: name, after: birth_year_str } = str.split_first(" was born in ")?
        \\    birth_year = U16.from_str(birth_year_str)?
        \\    Ok({ name, birth_year })
        \\}
        \\
        \\_ = parse_name_and_year("Alice was born in 1990")
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "check - repro - issue 11398 - annotated lambda return mismatch points at the block's final expression" {
    // Repro for https://github.com/roc-lang/roc/issues/11398: when a lambda's
    // body block returns a value that does not satisfy the annotated return
    // type, the Type Mismatch must be located at the block's final expression
    // (the returned `{}`), not at the enclosing block.
    const src =
        \\Entry : { checked : U64 }
        \\
        \\make_entry : U64 -> Entry
        \\make_entry = |_n| {
        \\    {}
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");

    const problem = test_env.checker.problems.problems.items[0];
    const region = problem.type_mismatch.actual_region;
    try std.testing.expectEqualStrings("{}", test_env.module_env.getSource(region));
}

fn expectOneMismatchAt(src: []const u8, expected_region_text: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");

    const problem = test_env.checker.problems.problems.items[0];
    const region = problem.type_mismatch.actual_region;
    try std.testing.expectEqualStrings(expected_region_text, test_env.module_env.getSource(region));
}

test "check - issue 11398 - annotated return mismatch in a nested block points at the innermost final expression" {
    try expectOneMismatchAt(
        \\Entry : { checked : U64 }
        \\
        \\make_entry : U64 -> Entry
        \\make_entry = |n| {
        \\    m = n + 1
        \\    {
        \\        _k = m
        \\        {}
        \\    }
        \\}
    , "{}");
}

test "check - issue 11398 - if branch block mismatch points at the branch's final expression" {
    try expectOneMismatchAt(
        \\Entry : { checked : U64 }
        \\
        \\make_entry : Bool -> Entry
        \\make_entry = |b| if b {
        \\    {}
        \\} else {
        \\    { checked: 1 }
        \\}
    , "{}");
}

test "check - issue 11398 - match branch block mismatch points at the branch's final expression" {
    try expectOneMismatchAt(
        \\Entry : { checked : U64 }
        \\
        \\make_entry : Bool -> Entry
        \\make_entry = |b| match b {
        \\    True => {
        \\        {}
        \\    }
        \\    False => { checked: 1 }
        \\}
    , "{}");
}

test "check - issue 11398 - returned block mismatch points at the block's final expression" {
    try expectOneMismatchAt(
        \\Entry : { checked : U64 }
        \\
        \\make_entry : Bool -> Entry
        \\make_entry = |b| {
        \\    if b {
        \\        return {
        \\            {}
        \\        }
        \\    }
        \\    { checked: 1 }
        \\}
    , "{}");
}

fn expectOneMismatchKeepsDefType(src: []const u8, def_name: []const u8, expected_type: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");

    const def_type = try test_env.allocDefType(std.testing.allocator, def_name);
    defer std.testing.allocator.free(def_type);
    try std.testing.expectEqualStrings(expected_type, def_type);
}

test "check - mismatched if branch keeps the annotated function type" {
    // A branch that fails the annotated return type becomes a runtime error on
    // its own; the function keeps its annotated type rather than turning into
    // an error type that poisons the whole definition.
    try expectOneMismatchKeepsDefType(
        \\pick : Bool -> { checked : U64 }
        \\pick = |b| if b {
        \\    {}
        \\} else {
        \\    { checked: 2 }
        \\}
    , "pick", "Bool -> { checked: U64 }");
}

test "check - mismatched match branch keeps the annotated function type" {
    try expectOneMismatchKeepsDefType(
        \\pick : Bool -> { checked : U64 }
        \\pick = |b| match b {
        \\    True => {}
        \\    False => { checked: 2 }
        \\}
    , "pick", "Bool -> { checked: U64 }");
}

test "check - mismatched branch returning a parameter keeps the parameter's annotated type" {
    // The rejected branch body shares its type with the parameter, and through
    // it with the annotation's argument; neither may take the return type.
    try expectOneMismatchKeepsDefType(
        \\pick : Bool, {} -> { checked : U64 }
        \\pick = |b, unit| if b {
        \\    unit
        \\} else {
        \\    { checked: 2 }
        \\}
    , "pick", "Bool, {} -> { checked: U64 }");
}

test "check - branch whose type contains an already-reported error adds no type mismatch" {
    // `nope` is reported as not in scope; the branch body `Ok(nope)` then
    // carries that error inside its type, which must suppress a second report
    // rather than count as a mismatch against the annotated return type.
    const src =
        \\pick : Bool -> Try(U64, Str)
        \\pick = |b| if b {
        \\    Ok(nope)
        \\} else {
        \\    Ok(1)
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneCanError("Name Not In Scope");
    try std.testing.expectEqual(@as(usize, 0), test_env.checker.problems.problems.items.len);
}

// Regression for https://github.com/roc-lang/roc/issues/11940.
// A pure annotation must reject effects reached through an inferred method helper.
test "check - repro - issue 11940 - pure annotation rejects effectful for_each helper" {
    const src =
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\
        \\print_all! = |lines| lines.for_each!(|line| echo!(line))
        \\
        \\summarize : List(Str) -> U64
        \\summarize = |lines| {
        \\    print_all!(lines)
        \\    lines.len()
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertOneTypeError("Effectful Function Annotated As Pure");
}

test "check - issue 11940 - effectful annotation accepts for_each helper" {
    const src =
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\
        \\print_all! = |lines| lines.for_each!(|line| echo!(line))
        \\
        \\summarize! : List(Str) => U64
        \\summarize! = |lines| {
        \\    print_all!(lines)
        \\    lines.len()
        \\}
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - a literal-free boundary settles its own instantiated relations before a later definition's literals" {
    // `rec` has no literals, so its boundary skips literal defaulting. Its
    // instantiated `Set.insert` relations must still settle at that boundary;
    // left queued, `run`'s literal defaulting would resolve them and judge the
    // variables they instantiate as `run`'s own unpinnable receivers.
    const src =
        \\rec : Set({ a : x, b : List(x) }), x -> U64
        \\    where [x.is_eq : x, x -> Bool, x.to_hash : x, Hasher -> Hasher]
        \\rec = |s, x| s.insert({ a: x, b: [x] }).len()
        \\
        \\run : {} -> U64
        \\run = |_| Set.empty().insert("a").len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - issue 11940 - deferred method helper has independent pure and effectful uses" {
    const src =
        \\Pure := {}.{
        \\    run! : Pure -> U64
        \\    run! = |_| 7
        \\}
        \\Effectful := {}.{
        \\    run! : Effectful => U64
        \\    run! = |_| 7
        \\}
        \\apply = |value| value.run!()
        \\
        \\pure_result : Pure -> U64
        \\pure_result = |value| apply(value)
        \\effectful_result! : Effectful => U64
        \\effectful_result! = |value| apply(value)
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - issue 11940 - imported deferred method helper rejects a pure annotation" {
    var helper = try TestEnv.init("Helper",
        \\Helper :: [].{
        \\    apply = |value| value.run!()
        \\}
    );
    defer helper.deinit();
    try helper.assertNoErrors();

    var test_env = try TestEnv.initWithImport("Test",
        \\import Helper
        \\Effectful := {}.{
        \\    run! : Effectful => U64
        \\    run! = |_| 7
        \\}
        \\result : Effectful -> U64
        \\result = |value| Helper.apply(value)
    , "Helper", &helper);
    defer test_env.deinit();
    try test_env.assertCanErrors(&.{});
    try test_env.assertOneTypeError("Effectful Function Annotated As Pure");
}

test "check - issue 11940 - creating an effectful callback leaves its enclosing function pure" {
    const src =
        \\echo! : Str => {}
        \\echo! = |_| {}
        \\print_all! = |lines| lines.for_each!(|line| echo!(line))
        \\
        \\make_callback : List(Str) -> (() => {})
        \\make_callback = |lines| || print_all!(lines)
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "codec row equality - derived parser error row satisfies equality" {
    const source =
        \\main = || {
        \\    v : Try({ a : Str, b : Str }, [InvalidJson(Str)])
        \\    v = Json.parse("{\"a\":\"x\"}")
        \\    v == Err(InvalidJson("Missing field: b"))
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "codec row equality - derived encoder settles a hashed dictionary key row" {
    const source =
        \\main = || Json.to_str(Dict.from_list([(Red, 1.U64)]))
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "codec row equality - expect parser error row satisfies equality" {
    const source =
        \\expect {
        \\    v : Try({ a : Str, b : Str }, [InvalidJson(Str)])
        \\    v = Json.parse("{\"a\":\"x\"}")
        \\    v == Err(InvalidJson("Missing field: b"))
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "codec row equality - independent expect parser and function error rows" {
    const source =
        \\CodecParts :: [].{}
        \\expect {
        \\  v : Try({ a : Str, b : Str }, [InvalidJson(Str)])
        \\  v = Json.parse("{\"a\":\"x\"}")
        \\  v == Err(InvalidJson("Missing field: b"))
        \\}
        \\
        \\run : (Str -> Try(U64, [Bad, ..errs])), Str -> Try(U64, [Bad, ..errs])
        \\run = |f, s| {
        \\  n = f(s)?
        \\  Ok(n + 1)
        \\}
        \\
        \\expect {
        \\  g : Str -> Try(U64, [Bad, Other(Str)])
        \\  g = |s| Err(Other(s))
        \\  r : Try(U64, [Bad, Other(Str)])
        \\  r = run(g, "x")
        \\  r == Err(Other("x"))
        \\}
        \\
    ;
    var test_env = try TestEnv.init("CodecParts", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - repro - issue 12521 - set of an annotated tag union built by a called function" {
    // https://github.com/roc-lang/roc/issues/12521
    // `make`'s annotation fixes its result as `Set([X, Y])`, so the call
    // `make(0)` has a concrete element type and its `to_hash` and `is_eq`
    // requirements resolve to that tag union's methods.
    const src =
        \\make : U64 -> Set([X, Y])
        \\make = |_n| Set.empty().insert(X)
        \\
        \\count : U64
        \\count = make(0).len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - issue 12521 - an annotated open row's hashed tail is closed at an unpinned call" {
    // The annotation names the row's tail and declares its `to_hash` and
    // `is_eq` requirements. A call that adds no tags leaves the tail to its row
    // default, the empty row, which satisfies both.
    const src =
        \\make : U64 -> Set([X, Y, ..others])
        \\    where [others.to_hash : others, Hasher -> Hasher, others.is_eq : others, others -> Bool]
        \\make = |_n| Set.empty().insert(X)
        \\
        \\count : U64
        \\count = make(0).len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - issue 12521 - an inferred open row's hashed tail is closed at an unpinned call" {
    const src =
        \\make = |_n| Set.empty().insert(X)
        \\
        \\count : U64
        \\count = make(0).len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - issue 12521 - a hashed payload in an unpinned call's open row stays undetermined" {
    // The row's tail closes by its row default, but the payload's element type
    // has no default, so its `to_hash` has no owner.
    const src =
        \\make = |_n| Set.empty().insert(Wrap([]))
        \\
        \\count : U64
        \\count = make(0).len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Missing Method");
}

test "check - issue 12521 - a hashed row tail that is also a value type is closed at an unpinned call" {
    // `others` ends the first set's row and is the second set's element type.
    // Its row default closes every occurrence to the empty row.
    const src =
        \\make : U64 -> (Set([X, ..others]), Set(others))
        \\    where [others.to_hash : others, Hasher -> Hasher, others.is_eq : others, others -> Bool]
        \\make = |_n| (Set.empty().insert(X), Set.empty())
        \\
        \\count : U64
        \\count = make(0).1.len()
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

// https://github.com/roc-lang/roc/issues/13244
test "check - repro - issue 13244 - a match replaced by a runtime error still reports its missing patterns" {
    const src =
        \\f = {
        \\    var $s = match B {
        \\        C(_) => 0
        \\    }
        \\    $s = S($s)
        \\    0
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertHasTypeError("Non Exhaustive Match");
    try test_env.assertHasTypeError("Anonymous Recursion");
}

test "check - repro - issue 13244 - unmatchable pattern report reads a match replaced by a runtime error" {
    const src =
        \\f = {
        \\    x : Try(U64, [])
        \\    x = Ok(1)
        \\    var $s = match x {
        \\        Ok(_) => 0
        \\        Err(_) => 1
        \\    }
        \\    $s = S($s)
        \\    0
        \\}
    ;

    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();

    try test_env.assertHasTypeError("Unmatchable Pattern");
    try test_env.assertHasTypeError("Anonymous Recursion");
}

// https://github.com/roc-lang/roc/issues/13236
test "check - repro - issue 13236 - a parameter sharing an unmatchable tag's payload keeps its own type" {
    const src =
        \\f = |n| match Oops {
        \\    Oops => n
        \\    Zero(p) => p
        \\}
        \\
        \\x : U64
        \\x = f(1.U64)
        \\
        \\y : Str
        \\y = f("a")
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Unconditional Condition", "Unmatchable Pattern" });
    try test_env.assertDefTypeOptions("f", "a -> a", .{ .allow_type_errors = true });
}

test "check - repro - issue 13236 - a local function sharing an unmatchable tag's payload keeps its own type" {
    const src =
        \\x : U64
        \\x = {
        \\    f = |n| match Oops {
        \\        Oops => n
        \\        Zero(p) => p
        \\    }
        \\    f(1.U64)
        \\}
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try test_env.typeProblemCount());
    try test_env.assertHasTypeError("Unmatchable Pattern");
}

/// Every way to write a function whose body builds only `Ok`: unannotated, or
/// with an error row that is a hole or a named variable, ignored or not.
const issue_13237_signatures = [_][]const u8{
    "",
    "f : U64 -> Try(U64, _)\n",
    "f : U64 -> Try(U64, _e)\n",
    "f : U64 -> Try(U64, e)\n",
};
const issue_13237_bodies = [_][]const u8{
    "f = |n| if n == 0 Ok(0.U64) else Ok(n)\n",
    "f = |n| Ok(n)\n",
};

fn expectEveryOkOnlyFunctionAccepts(comptime uses: []const u8) TestEnv.TestEnvError!void {
    inline for (issue_13237_signatures) |signature| {
        inline for (issue_13237_bodies) |body| {
            var test_env = try TestEnv.init("Test", signature ++ body ++ "\n" ++ uses);
            defer test_env.deinit();
            test_env.assertNoErrors() catch |err| {
                std.debug.print("rejected:\n{s}{s}\n{s}\n", .{ signature, body, uses });
                return err;
            };
        }
    }
}

// https://github.com/roc-lang/roc/issues/13237
test "check - repro - issue 13237 - an all-Ok function's result is used at a wider error row" {
    try expectEveryOkOnlyFunctionAccepts(
        \\x : Try(U64, [B])
        \\x = f(1.U64)
    );
}

test "check - repro - issue 13237 - an all-Ok function's result is forwarded into a wider error row" {
    try expectEveryOkOnlyFunctionAccepts(
        \\h : U64 -> Try(U64, [B])
        \\h = |n| f(n)
    );
}

test "check - repro - issue 13237 - an all-Ok function's result is unwrapped with ? inside a wider error row" {
    try expectEveryOkOnlyFunctionAccepts(
        \\h : U64 -> Try(U64, [B])
        \\h = |n| {
        \\    v = f(n)?
        \\    if v == 7 Err(B) else Ok(v)
        \\}
    );
}

test "check - repro - issue 13237 - an all-Ok function's result is a local value with a wider error row" {
    try expectEveryOkOnlyFunctionAccepts(
        \\h : U64 -> Bool
        \\h = |n| {
        \\    x : Try(U64, [B])
        \\    x = f(n)
        \\    x == Ok(1.U64)
        \\}
    );
}

test "check - repro - issue 13237 - an all-Ok function's result joins a branch that builds an Err" {
    try expectEveryOkOnlyFunctionAccepts(
        \\h : U64 -> Bool
        \\h = |n| {
        \\    x = if n == 3 Err(B) else f(n)
        \\    x == Ok(1.U64)
        \\}
    );
}

test "check - repro - issue 13237 - an Ok-only match on an all-Ok function's result is exhaustive" {
    try expectEveryOkOnlyFunctionAccepts(
        \\g : U64 -> U64
        \\g = |n| match f(n) {
        \\    Ok(v) => v
        \\}
    );
}

test "check - repro - issue 13237 - an Ok-only match on a local holding an all-Ok function's result is exhaustive" {
    try expectEveryOkOnlyFunctionAccepts(
        \\g : U64 -> U64
        \\g = |n| {
        \\    r = f(n)
        \\    match r {
        \\        Ok(v) => v
        \\    }
        \\}
    );
}

test "check - repro - issue 13237 - each use of an all-Ok function decides its own error row" {
    try expectEveryOkOnlyFunctionAccepts(
        \\x : Try(U64, [B])
        \\x = f(1.U64)
        \\
        \\y : Try(U64, [C(Str)])
        \\y = f(2.U64)
        \\
        \\g : U64 -> U64
        \\g = |n| match f(n) {
        \\    Ok(v) => v
        \\}
    );
}

test "check - repro - issue 13237 - an all-Ok function keeps its error row generalized" {
    inline for (issue_13237_bodies) |body| {
        var test_env = try TestEnv.init("Test", "f : U64 -> Try(U64, _)\n" ++ body);
        defer test_env.deinit();
        try test_env.assertDefType("f", "U64 -> Try(U64, _a)");
    }
}

test "check - repro - issue 13237 - an empty error row in the annotation stays empty" {
    const signature = "f : U64 -> Try(U64, [])\nf = |n| if n == 0 Ok(0.U64) else Ok(n)\n\n";
    {
        var test_env = try TestEnv.init("Test", signature ++
            \\x : Try(U64, [B])
            \\x = f(1.U64)
        );
        defer test_env.deinit();
        try test_env.assertOneTypeError("Type Mismatch");
    }
    {
        var test_env = try TestEnv.init("Test", signature ++
            \\g : U64 -> U64
            \\g = |n| match f(n) {
            \\    Ok(v) => v
            \\}
        );
        defer test_env.deinit();
        try test_env.assertNoErrors();
    }
}

test "check - repro - issue 13237 - an early Err return keeps the error row" {
    const signature =
        \\f : U64 -> Try(U64, _)
        \\f = |n| {
        \\    if n == 9 {
        \\        return Err(Nine)
        \\    }
        \\    if n == 0 Ok(0.U64) else Ok(n)
        \\}
        \\
        \\
    ;
    {
        var test_env = try TestEnv.init("Test", signature ++
            \\x : Try(U64, [Nine, B])
            \\x = f(1.U64)
        );
        defer test_env.deinit();
        try test_env.assertNoErrors();
    }
    {
        var test_env = try TestEnv.init("Test", signature ++
            \\g : U64 -> U64
            \\g = |n| match f(n) {
            \\    Ok(v) => v
            \\}
        );
        defer test_env.deinit();
        try test_env.assertOneTypeError("Non Exhaustive Match");
    }
}

test "check - repro - issue 13237 - an Ok-only match on a parameter needs an Err branch" {
    inline for ([_][]const u8{ "err", "_err", "_" }) |error_row| {
        var test_env = try TestEnv.init("Test", "g : Try(I64, " ++ error_row ++ ") -> I64\n" ++
            \\g = |t| match t {
            \\    Ok(v) => v
            \\}
        );
        defer test_env.deinit();
        try test_env.assertOneTypeError("Non Exhaustive Match");
    }
}

test "check - repro - issue 13237 - an Ok-only destructure of a parameter needs an Err branch" {
    var test_env = try TestEnv.init("Test",
        \\g : Try(I64, err) -> I64
        \\g = |t| {
        \\    Ok(v) = t
        \\    v
        \\}
    );
    defer test_env.deinit();
    try test_env.assertOneTypeError("Non Exhaustive Destructure");
}

test "check - repro - issue 13237 - an Err branch on an all-Ok function's result leaves the error row undecided" {
    var test_env = try TestEnv.init("Test",
        \\f : U64 -> Try(U64, e)
        \\f = |n| Ok(n)
        \\
        \\g : U64 -> U64
        \\g = |n| match f(n) {
        \\    Ok(v) => v
        \\    Err(_) => 0
        \\}
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "check - repro - issue 13237 - a constant's undecided error payload is quantified" {
    // The payload variable carries no requirement, so the constant quantifies
    // it (design.md "Polymorphic Constants"); the `expect` closes its own
    // copy.
    var test_env = try TestEnv.init("Test",
        \\x : Try(I64, _)
        \\x = Ok(42)
        \\
        \\expect x == Ok(42)
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("x", "Try(I64, _a)");
}

test "check - repro - issue 13237 - a use deciding a constant's payload decides only its own copy" {
    var test_env = try TestEnv.init("Test",
        \\x : Try(I64, _)
        \\x = Ok(42)
        \\
        \\y : Try(I64, [B])
        \\y = x
    );
    defer test_env.deinit();
    try test_env.assertNoErrors();
    try test_env.assertDefType("x", "Try(I64, _a)");
}

test "check - repro - issue 13237 - a named and an ignored payload variable behave the same" {
    inline for ([_][]const u8{ "payload", "_payload" }) |name| {
        var test_env = try TestEnv.init("Test", "g : [Something, Other(" ++ name ++ ")] -> I64\n" ++
            \\g = |x| match x {
            \\    Something => 1
            \\}
        );
        defer test_env.deinit();
        try test_env.assertOneTypeError("Non Exhaustive Match");
    }
}

test "check - repro - issue 13372 - a construction typed through an alias owns its omitted defaults" {
    const cases = [_]struct { source: []const u8, omissions: usize }{
        // The default `{}` is checked at `Environment`, an alias of `Boot`.
        .{ .omissions = 2, .source =
        \\Boot := { url : Str ?? "/" }
        \\Environment : Boot
        \\Spec := { environment : Environment ?? {} }
        \\spec : Spec
        \\spec = Spec.{}
        },
        // An annotation naming the alias.
        .{ .omissions = 1, .source =
        \\Boot := { url : Str ?? "/" }
        \\Environment : Boot
        \\value : Environment
        \\value = {}
        },
        // A chain of aliases, with a supplied field beside the omitted one.
        .{ .omissions = 1, .source =
        \\Boot := { url : Str ?? "/", port : U16 ?? 80 }
        \\Environment : Boot
        \\Outer : Environment
        \\value : Outer
        \\value = { port: 8080 }
        },
        // A parameterized alias.
        .{ .omissions = 1, .source =
        \\Boot(a) := { items : List(a) ?? [] }
        \\Environment(a) : Boot(a)
        \\value : Environment(U8)
        \\value = {}
        },
    };
    for (cases) |case| {
        var env = try TestEnv.init("Test", case.source);
        defer env.deinit();
        try env.assertNoErrors();
        const omissions = env.module_env.record_omitted_defaults.items();
        try std.testing.expectEqual(case.omissions, omissions.len);
        for (omissions) |omission| {
            const expr = env.module_env.store.getExpr(omission.expr);
            try std.testing.expect(expr == .e_empty_record or expr == .e_record);
        }
    }
}

test "check - repro - a call of a rigid-typed parameter is rejected without an effect dependency" {
    // Found by `fuzz-canonicalize`. The rejected call shape leaves the rigid
    // `a` unpoisoned, so the call must not depend on it as a callee's effect.
    var env = try TestEnv.init("Test",
        \\apply : a, b -> b
        \\apply = |x, y| x(y)
    );
    defer env.deinit();
    try env.assertOneTypeError("Not A Function");
}

test "check - repro - a type variable first written in an undeclared type's arguments is introduced again" {
    // The undeclared `Q` leaves its arguments out of the annotation, so the
    // `a` written in them introduces nothing; the later `a` is the method's
    // own variable, not one the body-local type takes from its context.
    var env = try TestEnv.init("Test",
        \\f = |{}| {
        \\    T := {}.{
        \\        m : Q(a) -> a
        \\        m = |_| 1
        \\    }
        \\    1
        \\}
    );
    defer env.deinit();

    const diagnostics = try env.module_env.getDiagnostics();
    defer std.testing.allocator.free(diagnostics);
    var undeclared_types: usize = 0;
    for (diagnostics) |diagnostic| {
        if (diagnostic == .undeclared_type) {
            try std.testing.expectEqualStrings("Q", env.module_env.getIdent(diagnostic.undeclared_type.name));
            undeclared_types += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), undeclared_types);
}

test "check - repro - a type variable first written in a duplicate tag's payload is introduced again" {
    // The duplicate `A` is dropped before its payload is canonicalized, so the
    // `b` written in it introduces nothing; the later `b` is the method's own
    // variable, not one the body-local type takes from its context.
    const sources = [_][]const u8{
        \\f = |{}| {
        \\    T := {}.{
        \\        m : [A(a), A(b)] -> b
        \\        m = |_| 1
        \\    }
        \\    1
        \\}
        ,
        \\f = |{}| {
        \\    T := {}.{
        \\        m : [A(a), A(List(b))] -> List(b)
        \\        m = |_| []
        \\    }
        \\    1
        \\}
    };
    for (sources) |source| {
        var env = try TestEnv.init("Test", source);
        defer env.deinit();

        const diagnostics = try env.module_env.getDiagnostics();
        defer std.testing.allocator.free(diagnostics);
        var duplicate_tags: usize = 0;
        for (diagnostics) |diagnostic| {
            if (diagnostic == .duplicate_tag) {
                try std.testing.expectEqualStrings("A", env.module_env.getIdent(diagnostic.duplicate_tag.tag_name));
                duplicate_tags += 1;
            }
        }
        try std.testing.expectEqual(@as(usize, 1), duplicate_tags);
    }
}

test "check - repro - a top-level type variable first written in a dropped annotation part stays rigid" {
    // Each dropped part (an undeclared type's arguments, a duplicate tag's
    // payload) introduces nothing, so the later `b` is the annotation's own
    // rigid variable rather than a lookup of an introduction no annotation has.
    const cases = [_]struct { source: []const u8, expected: []const u8 }{
        .{
            .source =
            \\m : Q(b) -> List(b)
            \\m = |_| []
            ,
            .expected = "Error -> List(b)",
        },
        .{
            .source =
            \\m : [A(a), A(b)] -> List(b)
            \\m = |_| []
            ,
            .expected = "[A(a)] -> List(b)",
        },
    };
    for (cases) |case| {
        var env = try TestEnv.init("Test", case.source);
        defer env.deinit();
        try env.assertDefTypeOptions("m", case.expected, .{ .allow_type_errors = false, .allow_can_errors = true });
    }
}

test "check - repro - rejecting an effectful top-level value leaves shared concrete types intact" {
    var env = try TestEnv.init("T100",
        \\T100 := [A].{
        \\    f! : { r0 : U64 } => Bool
        \\    f! = |{ r0: _ }| False
        \\}
        \\
        \\xs : List(Bool)
        \\xs = []
        \\
        \\bad = T100.f!({ r0: 0.U64 })
    );
    defer env.deinit();

    try env.assertTypeErrorTitles(&.{"Effectful Top Level Value"});
    try env.assertDefTypeOptions("xs", "List(Bool)", .{ .allow_type_errors = true });
}

// https://github.com/roc-lang/roc/issues/13466
// An unmatchable branch's payload variable that is shared with an outer local
// or with the `match` result keeps that shared type; only the unmatchable
// pattern warning is reported.
test "check - repro - issue 13466 - a local sharing an unmatchable tag's payload keeps its own type" {
    const src =
        \\lst : List(I64) -> U64
        \\lst = |l| List.len(l)
        \\
        \\expect {
        \\    e = []
        \\    _r = match Link {
        \\        Link => e
        \\        Add(k) => [k]
        \\    }
        \\    lst(e) == 0
        \\}
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try test_env.typeProblemCount());
    try test_env.assertHasTypeError("Unmatchable Pattern");
}

test "check - repro - issue 13466 - a match result sharing an unmatchable tag's payload keeps its own type" {
    const src =
        \\checked : I64 -> I64
        \\checked = |n| n
        \\
        \\expect checked(match Link {
        \\    Link => crash "x"
        \\    Add(k) => k
        \\}) == 1
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try test_env.typeProblemCount());
    try test_env.assertHasTypeError("Unmatchable Pattern");
}

test "check - repro - issue 13466 - an unannotated function's result sharing an unmatchable tag's payload keeps its own type" {
    const src =
        \\lst : List(I64) -> U64
        \\lst = |l| List.len(l)
        \\
        \\h = |_x| match Link {
        \\    Link => []
        \\    Add(k) => [k]
        \\}
        \\
        \\expect lst(h(1.I64)) == 0
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try test_env.typeProblemCount());
    try test_env.assertHasTypeError("Unmatchable Pattern");
}

test "check - repro - issue 13466 - a local related to an unmatchable tag's payload inside its branch keeps its own type" {
    const src =
        \\lst : List(I64) -> U64
        \\lst = |l| List.len(l)
        \\
        \\expect {
        \\    e = []
        \\    _r = match Link {
        \\        Link => 0
        \\        Add(k) => List.len(List.append(e, k))
        \\    }
        \\    lst(e) == 0
        \\}
    ;
    var test_env = try TestEnv.init("Test", src);
    defer test_env.deinit();
    try std.testing.expectEqual(@as(usize, 0), try test_env.typeProblemCount());
    try test_env.assertHasTypeError("Unmatchable Pattern");
}

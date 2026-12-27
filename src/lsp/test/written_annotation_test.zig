//! What the annotation an inlay hint inserts says.
//!
//! Each case pins the exact text, and checks that the program still has no
//! errors with it. A part of a type is written `_` exactly where the
//! annotation cannot say it, or would say more than inference decided.

const std = @import("std");
const lsp = @import("lsp");
const SyntaxChecker = lsp.syntax.SyntaxChecker;
const integration_spec = @import("integration_spec.zig");
const test_env = @import("integration_env.zig");

/// Written-annotation integration specs exported to the LSP harness.
pub const specs = [_]integration_spec.Spec{
    .{ .name = "written annotations: uncommitted rows", .run = uncommittedRows },
    .{ .name = "written annotations: effects", .run = effects },
    .{ .name = "written annotations: type variables", .run = typeVariables },
    .{ .name = "written annotations: names in this document", .run = documentNames },
    .{ .name = "written annotations: imported names", .run = importedNames },
};

const Case = struct {
    /// The text that opens the line whose binding is annotated.
    line: []const u8,
    /// The inserted annotation without its name, or null for no edit.
    annotation: ?[]const u8,
};

const File = struct { path: []const u8, source: []const u8 };

const main_source =
    \\
    \\main! : List(Str) => Try({}, _)
    \\main! = |_| Ok({})
    \\
;

fn uncommittedRows() integration_spec.SpecError!void {
    try expectAnnotations(&.{},
        \\step = |n| if n > 10.U8 Err(Big) else Ok(n)
        \\
        \\both = |n| {
        \\    m = step(n)?
        \\    if m == 3 { Err(Three) } else { Ok(m) }
        \\}
        \\
        \\is_zero = |n| if n == 0.U8 True else False
        \\
        \\Point := { x : U8, y : U8 }
        \\
        \\origin = |_| { x: 0.U8, y: 0.U8 }
        \\
        \\moved : Point -> U8
        \\moved = |p| p.x
        \\
        \\color : U8 -> [Red, Green]
        \\color = |n| if n == 0 Red else Green
        \\
        \\pick = |n| color(n)
        \\
        \\expect both(4) == Ok(4)
        \\expect if is_zero(0) True else False
        \\expect moved(origin({})) == 0
        \\expect pick(0) == Red
        \\
    ++ main_source, &.{
        .{ .line = "step = ", .annotation = "U8 -> _" },
        .{ .line = "is_zero = ", .annotation = "U8 -> _" },
        .{ .line = "origin = ", .annotation = "_arg -> _" },
        .{ .line = "pick = ", .annotation = "U8 -> [Green, Red]" },
    });
}

fn effects() integration_spec.SpecError!void {
    try expectAnnotations(&.{},
        \\join = |left, right| Str.concat(left, right)
        \\
        \\apply = |f, x| f(x)
        \\
        \\adder = |x| |y| U8.plus(x, y)
        \\
        \\quiet = |x| x.to_str()
        \\
        \\loud! = |x| x.speak!()
        \\
        \\count_down = |n| if n == 0.U8 0.U8 else count_down(n - 1)
        \\
        \\expect join("a", "b") == "ab"
        \\expect apply(|n| n + 1, 1.U8) == 2
        \\expect adder(1)(2) == 3
        \\expect quiet(1.U8) == "1"
        \\expect count_down(2) == 0
        \\
    ++ main_source, &.{
        .{ .line = "join = ", .annotation = "Str, Str -> Str" },
        // A callback decides whether the function that calls it is effectful.
        .{ .line = "apply = ", .annotation = null },
        .{ .line = "adder = ", .annotation = "U8 -> (U8 -> U8)" },
        .{ .line = "quiet = ", .annotation = "a -> b where [a.to_str : a -> b]" },
        .{ .line = "loud! = ", .annotation = null },
        .{ .line = "count_down = ", .annotation = "U8 -> U8" },
    });
}

fn typeVariables() integration_spec.SpecError!void {
    try expectAnnotations(&.{},
        \\uniq = |list| Set.from_list(list).len()
        \\
        \\swap = |x, y| (y, x)
        \\
        \\show : a -> Str where [a.to_str : a -> Str]
        \\show = |x| {
        \\    both = [x, x]
        \\    match List.first(both) {
        \\        Ok(y) => y.to_str()
        \\        Err(_) => ""
        \\    }
        \\}
        \\
        \\same : _a -> _a
        \\same = |x| {
        \\    again = x
        \\    again
        \\}
        \\
        \\wrap = |x| {
        \\    list = [x]
        \\    only = x
        \\    if list.len() == 1 [only] else list
        \\}
        \\
        \\expect uniq([1.U8, 1]) == 1
        \\expect swap(1.U8, 2.U8) == (2, 1)
        \\expect show(1.U8) == "1"
        \\expect same(1.U8) == 1
        \\expect wrap(1.U8) == [1]
        \\
    ++ main_source, &.{
        .{ .line = "uniq = ", .annotation = "List(item) -> U64 where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]" },
        .{ .line = "swap = ", .annotation = "b, c -> (c, b)" },
        .{ .line = "    both = ", .annotation = "List(a)" },
        .{ .line = "    again = ", .annotation = "_a" },
        .{ .line = "wrap = ", .annotation = "item -> List(item)" },
        // `wrap` has no annotation to introduce a name for its variable.
        .{ .line = "    list = ", .annotation = "List(_)" },
        .{ .line = "    only = ", .annotation = null },
    });
}

fn documentNames() integration_spec.SpecError!void {
    try expectAnnotations(&.{},
        \\Outer := [Outer].{
        \\    Inner := [Inner]
        \\}
        \\
        \\inner = |_| Outer.Inner.Inner
        \\
        \\Name : Str
        \\
        \\greet : Name -> Name
        \\greet = |name| name
        \\
        \\hello = |_| greet("hello")
        \\
        \\third = |_| 1.Dec / 3
        \\
        \\parse_any = |text| Json.parse(text)
        \\
        \\local = |_| {
        \\    Counter := [Counter(U8)]
        \\    counter = Counter.Counter(1)
        \\    counter
        \\}
        \\
        \\shadowed = |_| {
        \\    Dec : F64
        \\    part = 1.Dec / 3
        \\    small : Dec
        \\    small = 1
        \\    if small > 0 part else part
        \\}
        \\
    ++ main_source, &.{
        .{ .line = "inner = ", .annotation = "_arg -> Outer.Inner" },
        .{ .line = "hello = ", .annotation = "_arg -> Name" },
        .{ .line = "third = ", .annotation = "_arg -> Dec" },
        // The method's own type mentions types internal to the builtins.
        .{ .line = "parse_any = ", .annotation = "Str -> Try(a, [InvalidJson(Str)]) where [a.parser_for : _ -> (_ -> Try({ rest: _, value: a }, [InvalidJson(Str)]))]" },
        // The type is declared inside the function it would be named outside.
        .{ .line = "local = ", .annotation = "_arg -> _" },
        .{ .line = "    counter = ", .annotation = "Counter" },
    });
}

fn importedNames() integration_spec.SpecError!void {
    try expectAnnotations(&.{
        .{ .path = "Shape.roc", .source =
        \\Shape := [Circle(U8)].{
        \\    Corner := [Corner]
        \\
        \\    circle : U8 -> Shape
        \\    circle = |r| Circle(r)
        \\
        \\    corner : Shape -> Corner
        \\    corner = |_| Corner
        \\}
        \\
        },
        .{ .path = "Plain.roc", .source =
        \\Plain := [Plain].{
        \\    Part := [Part]
        \\
        \\    part : Plain -> Part
        \\    part = |_| Part
        \\}
        \\
        },
    },
        \\import Shape as Form
        \\import Plain exposing [Part]
        \\
        \\make = |r| Form.circle(r)
        \\
        \\corner = |shape| Form.corner(shape)
        \\
        \\part = |plain| Plain.part(plain)
        \\
    ++ main_source, &.{
        .{ .line = "make = ", .annotation = "U8 -> Form" },
        .{ .line = "corner = ", .annotation = "Form -> Form.Corner" },
        .{ .line = "part = ", .annotation = "Plain -> Part" },
    });
}

/// Check every case, reporting each that fails rather than only the first.
fn expectAnnotations(files: []const File, source: []const u8, cases: []const Case) integration_spec.SpecError!void {
    const allocator = test_env.allocator;
    var fixture: Fixture = undefined;
    try fixture.init(files, source);
    defer fixture.deinit();
    if (try fixture.errorCount(source) != 0) return error.TestUnexpectedResult;

    const hints = try fixture.checker.getInlayHints(fixture.uri, source, 0, std.math.maxInt(u32)) orelse return error.MissingResult;
    defer hints.deinit(allocator);

    var failures: usize = 0;
    for (cases) |case| {
        const offset = lineStarting(source, case.line) orelse return error.TestUnexpectedResult;
        const line: u32 = @intCast(std.mem.countScalar(u8, source[0..offset], '\n'));
        const hint = for (hints.hints) |hint| {
            if (hint.line == line and hint.character == case.line.len - " = ".len) break hint;
        } else {
            std.debug.print("no inlay hint for '{s}'\n", .{case.line});
            return error.TestUnexpectedResult;
        };

        const expected: ?[]u8 = if (case.annotation) |annotation|
            try std.fmt.allocPrint(allocator, "{s} : {s}\n", .{ case.line[0 .. case.line.len - " = ".len], annotation })
        else
            null;
        defer if (expected) |text| allocator.free(text);
        const actual: ?[]const u8 = if (hint.edit) |edit| edit.new_text else null;

        if (expected == null and actual == null) continue;
        if (expected == null or actual == null or !std.mem.eql(u8, expected.?, actual.?)) {
            std.debug.print("expected {?s}, got {?s}\n", .{ expected, actual });
            failures += 1;
        }
        const inserted = actual orelse continue;
        const annotated = try std.mem.concat(allocator, u8, &.{ source[0..offset], inserted, source[offset..] });
        defer allocator.free(annotated);
        if (try fixture.errorCount(annotated) != 0) {
            std.debug.print("errors after inserting {s}", .{inserted});
            failures += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 0), failures);
}

fn lineStarting(source: []const u8, prefix: []const u8) ?usize {
    var offset: usize = 0;
    while (offset < source.len) {
        if (std.mem.startsWith(u8, source[offset..], prefix)) return offset;
        offset = (std.mem.findScalarPos(u8, source, offset, '\n') orelse return null) + 1;
    }
    return null;
}

/// One program in its own temporary directory, with a checker to query it.
const Fixture = struct {
    tmp: test_env.TmpDir,
    dir_path: [:0]u8,
    uri: []u8,
    checker: SyntaxChecker,

    fn init(fixture: *Fixture, files: []const File, source: []const u8) integration_spec.SpecError!void {
        const allocator = test_env.allocator;
        fixture.tmp = test_env.tmpDir(.{});
        errdefer fixture.tmp.cleanup();
        for (files) |file| try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = file.path, .data = file.source });
        try fixture.tmp.dir.writeFile(test_env.io, .{ .sub_path = "main.roc", .data = source });
        fixture.dir_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, ".", allocator);
        errdefer allocator.free(fixture.dir_path);
        const file_path = try fixture.tmp.dir.realPathFileAlloc(test_env.io, "main.roc", allocator);
        defer allocator.free(file_path);
        fixture.uri = try lsp.uri.pathToUri(allocator, file_path);
        fixture.checker = SyntaxChecker.init(allocator, test_env.io, .{}, null);
        test_env.configureChecker(&fixture.checker, fixture.dir_path);
    }

    fn deinit(fixture: *Fixture) void {
        const allocator = test_env.allocator;
        fixture.checker.deinit();
        allocator.free(fixture.uri);
        allocator.free(fixture.dir_path);
        fixture.tmp.cleanup();
    }

    /// Check `text` as the open document's contents, printing its errors.
    fn errorCount(fixture: *Fixture, text: []const u8) integration_spec.SpecError!usize {
        const allocator = test_env.allocator;
        const publish_sets = try fixture.checker.check(fixture.uri, text, fixture.dir_path, null);
        defer {
            for (publish_sets) |*publish| publish.deinit(allocator);
            allocator.free(publish_sets);
        }

        const error_severity: u32 = 1;
        var errors: usize = 0;
        for (publish_sets) |publish| {
            for (publish.diagnostics) |diagnostic| {
                if (diagnostic.severity != error_severity) continue;
                std.debug.print("{s}\n", .{diagnostic.message});
                errors += 1;
            }
        }
        return errors;
    }
};

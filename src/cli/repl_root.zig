//! What a `roc repl` session takes from its root module (design.md
//! "Isolated Effects", "Root Modules").
//!
//! A root module that declares packages or a platform makes the session's
//! programs apps of their own: the root module itself when it is an app, and
//! otherwise an app written here that depends on what the root module does
//! (a package) or on the root module (a platform). Any other root module only
//! has definitions to bring into scope.
const std = @import("std");
const base = @import("base");
const parse = @import("parse");

const Allocator = std.mem.Allocator;
const AST = parse.AST;

/// What a session does with its root module.
pub const Root = union(enum) {
    /// Inputs for the session to take before the user's, in a session whose
    /// programs the session evaluates itself.
    inputs: []u8,
    /// The text every program of the session begins with: an app, and what
    /// its platform requires of it.
    program: []u8,
    /// Why the file cannot be a session's root module, as a sentence that
    /// follows the file's name.
    rejected: []u8,

    pub fn deinit(self: Root, gpa: Allocator) void {
        switch (self) {
            .inputs, .program, .rejected => |text| gpa.free(text),
        }
    }
};

/// What a platform's root gets in place of each function its platform
/// requires: the REPL never runs an entrypoint, so one that can only crash
/// satisfies the requirement.
const stub_crash = "crash \"The REPL has no app, so nothing calls what the platform requires.\"";

/// Decide what a session takes from the root module with this source text.
/// `file_name` is the file's own name, without its directory.
pub fn load(gpa: Allocator, source: []const u8, file_name: []const u8) Allocator.Error!Root {
    var env = try base.CommonEnv.init(gpa, source);
    defer env.deinit(gpa);
    const ast = try parse.file(gpa, &env);
    defer ast.deinit();
    if (ast.hasErrors()) {
        return .{ .rejected = try std.fmt.allocPrint(gpa, "has syntax errors. Run `roc check {s}` to see them.", .{file_name}) };
    }

    const file = ast.store.getFile();
    switch (ast.store.getHeader(file.header)) {
        .app => return .{ .program = try gpa.dupe(u8, source) },
        .package => |header| {
            const packages = regionText(ast, source, ast.store.getCollection(header.packages).region);
            return .{ .program = try std.fmt.allocPrint(gpa, "app [main!] {s}\n\nmain! = |_args| Ok({{}})\n", .{packages}) };
        },
        .platform => |header| return platformProgram(gpa, ast, header.requires_entries, file_name),
        .module, .hosted => return .{ .inputs = try importInput(gpa, file_name) },
        .type_module, .default_app => {
            const stem = std.fs.path.stem(file_name);
            for (ast.store.statementSlice(file.statements)) |statement_idx| {
                switch (ast.store.getStatement(statement_idx)) {
                    .type_decl => |decl| {
                        // A malformed type header declares no type, and the
                        // file parsed without errors, so none is malformed.
                        const type_header = ast.store.getTypeHeader(decl.header) catch continue;
                        // A type module is named for the type it declares.
                        if (std.mem.eql(u8, ast.resolve(type_header.name), stem)) return .{ .inputs = try importInput(gpa, file_name) };
                    },
                    else => {},
                }
            }
            return .{ .inputs = try gpa.dupe(u8, source) };
        },
        .malformed => return .{ .rejected = try std.fmt.allocPrint(gpa, "has a malformed header. Run `roc check {s}` to see why.", .{file_name}) },
    }
}

fn importInput(gpa: Allocator, file_name: []const u8) Allocator.Error![]u8 {
    return std.fmt.allocPrint(gpa, "import {s}\n", .{std.fs.path.stem(file_name)});
}

fn regionText(ast: *AST, source: []const u8, region: AST.TokenizedRegion) []const u8 {
    const bytes = ast.tokenizedRegionToRegion(region);
    return source[bytes.start.offset..bytes.end.offset];
}

/// The app a platform's root module gets: one that names the platform `pf`
/// and gives it a function for each one it requires.
fn platformProgram(gpa: Allocator, ast: *AST, requires: AST.RequiresEntry.Span, file_name: []const u8) Allocator.Error!Root {
    var provides: std.ArrayList(u8) = .empty;
    defer provides.deinit(gpa);
    var stubs: std.ArrayList(u8) = .empty;
    defer stubs.deinit(gpa);

    for (ast.store.requiresEntrySlice(requires), 0..) |entry_idx, index| {
        const entry = ast.store.getRequiresEntry(entry_idx);
        const name = ast.resolve(entry.entrypoint_name);
        if (entry.type_aliases.span.len != 0) {
            return .{ .rejected = try std.fmt.allocPrint(gpa, "is a platform that requires types from its app, which the REPL cannot supply. Give `roc repl` an app that uses the platform instead.", .{}) };
        }
        const arity = functionArity(ast, entry.type_anno) orelse {
            return .{ .rejected = try std.fmt.allocPrint(gpa, "is a platform that requires `{s}`, which is not a function, from its app, and the REPL cannot supply it. Give `roc repl` an app that uses the platform instead.", .{name}) };
        };
        if (index != 0) try provides.appendSlice(gpa, ", ");
        try provides.appendSlice(gpa, name);
        try stubs.appendSlice(gpa, name);
        try stubs.appendSlice(gpa, " = |");
        for (0..arity) |arg| try stubs.appendSlice(gpa, if (arg == 0) "_" else ", _");
        try stubs.appendSlice(gpa, "| " ++ stub_crash ++ "\n");
    }

    return .{ .program = try std.fmt.allocPrint(gpa, "app [{s}] {{ pf: platform \"./{s}\" }}\n\n{s}", .{ provides.items, file_name, stubs.items }) };
}

/// How many arguments the function type `anno` takes, or null when it is not
/// a function type.
fn functionArity(ast: *AST, anno: AST.TypeAnno.Idx) ?usize {
    return switch (ast.store.getTypeAnno(anno)) {
        .@"fn" => |function| function.args.span.len,
        .parens => |parens| functionArity(ast, parens.anno),
        else => null,
    };
}

test "an app is its own program" {
    const source = "app [main!] { pf: platform \"./platform/main.roc\" }\n\nmain! = |_args| Ok({})\n";
    const root = try load(std.testing.allocator, source, "app.roc");
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(source, root.program);
}

test "a package gets an app with the package's dependencies" {
    const root = try load(std.testing.allocator, "package [Elem] { other: \"../other/main.roc\" }\n", "main.roc");
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("app [main!] { other: \"../other/main.roc\" }\n\nmain! = |_args| Ok({})\n", root.program);
}

test "a platform gets an app that supplies each function it requires" {
    const source =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I32), ..]), tick : U64, Str -> U64 }
        \\    exposes [Stdout]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\
        \\main_for_host! : List(Str) => I32
        \\main_for_host! = |_| 0
        \\
    ;
    const root = try load(std.testing.allocator, source, "main.roc");
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(
        "app [main!, tick] { pf: platform \"./main.roc\" }\n\n" ++
            "main! = |_| " ++ stub_crash ++ "\n" ++
            "tick = |_, _| " ++ stub_crash ++ "\n",
        root.program,
    );
}

test "a platform that requires a value that is not a function is rejected" {
    const source =
        \\platform ""
        \\    requires {} { limit : U64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host }
        \\
        \\main_for_host : U64
        \\main_for_host = limit
        \\
    ;
    const root = try load(std.testing.allocator, source, "main.roc");
    defer root.deinit(std.testing.allocator);
    try std.testing.expect(std.mem.find(u8, root.rejected, "`limit`") != null);
}

test "a type module is imported and a headerless file is entered" {
    const type_module = try load(std.testing.allocator, "Color := [Red, Green].{}\n", "Color.roc");
    defer type_module.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("import Color\n", type_module.inputs);

    const source = "x = 5\n\nmain! = |_args| Ok({})\n";
    const headerless = try load(std.testing.allocator, source, "script.roc");
    defer headerless.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(source, headerless.inputs);
}

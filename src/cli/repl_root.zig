//! What a `roc repl` session takes from its root module (design.md
//! "`roc repl` Sessions", "The Root Module").
//!
//! A root module that declares packages or a platform makes the session's
//! programs apps of their own: the root module itself when it is an app, and
//! otherwise an app written here that depends on what the root module does
//! (a package) or on the root module (a platform). Any other root module only
//! has definitions to bring into scope.
const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const compile = @import("compile");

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

/// Reads a file named by a path relative to the root module's directory.
pub const Reader = struct {
    context: *anyopaque,
    /// The file's text, owned by the caller, or null when it cannot be read.
    read: *const fn (context: *anyopaque, gpa: Allocator, relative_path: []const u8) Allocator.Error!?[]u8,
};

/// Decide what a session takes from the root module with this source text.
/// `file_name` is the file's own name, without its directory.
pub fn load(gpa: Allocator, source: []const u8, file_name: []const u8, reader: Reader) Allocator.Error!Root {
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
            if (header.platform_idx == null) {
                return .{ .program = try std.fmt.allocPrint(gpa, "app [main!] {s}\n\nmain! = |_args| Ok({{}})\n", .{packages}) };
            }
            return packagePlatformProgram(gpa, ast, .{ .package = header }, packages, file_name, reader);
        },
        .platform => |header| {
            var app = switch (try requiredFunctions(gpa, ast, header.requires_entries, "is a platform that")) {
                .rejected => |why| return .{ .rejected = why },
                .app => |app| app,
            };
            defer app.deinit(gpa);

            const packages = regionText(ast, source, ast.store.getCollection(header.packages).region);
            // The platform's own packages, without the braces around them.
            const entries = std.mem.trim(u8, packages[1 .. packages.len - 1], " \t\r\n,");
            var alias: std.ArrayList(u8) = .empty;
            defer alias.deinit(gpa);
            try alias.appendSlice(gpa, platform_alias);
            const fields = ast.store.recordFieldSlice(.{ .span = ast.store.getCollection(header.packages).span });
            while (aliasTaken(ast, fields, alias.items)) try alias.append(gpa, '_');
            return .{ .program = try std.fmt.allocPrint(gpa, "app [{s}] {{ {s}: platform \"./{s}\"{s}{s} }}\n\n{s}", .{
                app.provides.items,                 alias.items, file_name,
                if (entries.len == 0) "" else ", ", entries,     app.stubs.items,
            }) };
        },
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

/// The name a platform root's app gives the platform, unless one of the
/// platform's own packages has it.
const platform_alias = "pf";

fn aliasTaken(ast: *AST, fields: []const AST.RecordField.Idx, alias: []const u8) bool {
    for (fields) |field_idx| {
        if (std.mem.eql(u8, ast.resolve(ast.store.getRecordField(field_idx).name), alias)) return true;
    }
    return false;
}

/// The app a package that names a platform gets: one with the package's
/// dependencies, the platform among them, that gives the platform a function
/// for each one it requires. Only the platform's own header says what it
/// requires, so it has to be a file this can read.
fn packagePlatformProgram(
    gpa: Allocator,
    ast: *AST,
    header: AST.Header,
    packages: []const u8,
    file_name: []const u8,
    reader: Reader,
) Allocator.Error!Root {
    var scanned = try compile.package_resolution.scanParsedHeader(gpa, file_name, ast, header);
    defer scanned.deinit(gpa);
    for (scanned.deps) |dep| {
        if (!dep.is_platform) continue;
        if (dep.compiler_owned_platform != null or std.mem.find(u8, dep.spec, "://") != null) {
            return .{ .rejected = try gpa.dupe(u8, "is a package whose platform is not a file on this machine, so the REPL cannot read what the platform requires. Give `roc repl` an app that uses the package instead.") };
        }
        const platform_source = try reader.read(reader.context, gpa, dep.spec) orelse {
            return .{ .rejected = try std.fmt.allocPrint(gpa, "names the platform {s}, which could not be read.", .{dep.spec}) };
        };
        defer gpa.free(platform_source);

        var platform_env = try base.CommonEnv.init(gpa, platform_source);
        defer platform_env.deinit(gpa);
        const platform_ast = try parse.file(gpa, &platform_env);
        defer platform_ast.deinit();
        const requires = switch (platform_ast.store.getHeader(platform_ast.store.getFile().header)) {
            .platform => |platform| if (platform_ast.hasErrors()) null else platform.requires_entries,
            .app, .package, .module, .hosted, .type_module, .default_app, .malformed => null,
        } orelse {
            return .{ .rejected = try std.fmt.allocPrint(gpa, "names the platform {s}, which has problems. Run `roc check` on it to see them.", .{dep.spec}) };
        };
        var app = switch (try requiredFunctions(gpa, platform_ast, requires, "is a package whose platform")) {
            .rejected => |why| return .{ .rejected = why },
            .app => |app| app,
        };
        defer app.deinit(gpa);
        return .{ .program = try std.fmt.allocPrint(gpa, "app [{s}] {s}\n\n{s}", .{ app.provides.items, packages, app.stubs.items }) };
    }
    base.invariant("a header with a platform entry scans to a platform dependency", .{});
}

/// What an app must have to satisfy a platform it only stands in for.
const RequiredFunctions = union(enum) {
    app: App,
    /// Why no such app can be written, as a sentence that follows the root
    /// file's name.
    rejected: []u8,

    const App = struct {
        /// The app header's `provides` names, comma-separated.
        provides: std.ArrayList(u8),
        /// One definition for each of those names.
        stubs: std.ArrayList(u8),

        fn deinit(self: *App, gpa: Allocator) void {
            self.provides.deinit(gpa);
            self.stubs.deinit(gpa);
        }
    };
};

/// A function for each one the platform with these requirements requires.
/// `subject` begins the sentence that says why there is none.
fn requiredFunctions(gpa: Allocator, ast: *AST, requires: AST.RequiresEntry.Span, subject: []const u8) Allocator.Error!RequiredFunctions {
    var app: RequiredFunctions.App = .{ .provides = .empty, .stubs = .empty };
    errdefer app.deinit(gpa);

    for (ast.store.requiresEntrySlice(requires), 0..) |entry_idx, index| {
        const entry = ast.store.getRequiresEntry(entry_idx);
        const name = ast.resolve(entry.entrypoint_name);
        if (entry.type_aliases.span.len != 0) {
            app.deinit(gpa);
            return .{ .rejected = try std.fmt.allocPrint(gpa, "{s} requires types from its app, which the REPL cannot supply. Give `roc repl` an app that uses the platform instead.", .{subject}) };
        }
        const arity = functionArity(ast, entry.type_anno) orelse {
            app.deinit(gpa);
            return .{ .rejected = try std.fmt.allocPrint(gpa, "{s} requires `{s}`, which is not a function, from its app, and the REPL cannot supply it. Give `roc repl` an app that uses the platform instead.", .{ subject, name }) };
        };
        if (index != 0) try app.provides.appendSlice(gpa, ", ");
        try app.provides.appendSlice(gpa, name);
        try app.stubs.appendSlice(gpa, name);
        try app.stubs.appendSlice(gpa, " = |");
        for (0..arity) |arg| try app.stubs.appendSlice(gpa, if (arg == 0) "_" else ", _");
        try app.stubs.appendSlice(gpa, "| " ++ stub_crash ++ "\n");
    }
    return .{ .app = app };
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

const NoFiles = struct {
    fn read(_: *anyopaque, _: Allocator, _: []const u8) Allocator.Error!?[]u8 {
        return null;
    }
    var context: u8 = 0;
    const reader: Reader = .{ .context = &context, .read = read };
};

/// Reads every path as one platform's text.
const OnePlatform = struct {
    source: []const u8,

    fn read(context: *anyopaque, gpa: Allocator, _: []const u8) Allocator.Error!?[]u8 {
        const self: *OnePlatform = @ptrCast(@alignCast(context));
        return try gpa.dupe(u8, self.source);
    }
};

test "an app is its own program" {
    const source = "app [main!] { pf: platform \"./platform/main.roc\" }\n\nmain! = |_args| Ok({})\n";
    const root = try load(std.testing.allocator, source, "app.roc", NoFiles.reader);
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(source, root.program);
}

test "a package gets an app with the package's dependencies" {
    const root = try load(std.testing.allocator, "package [Elem] { other: \"../other/main.roc\" }\n", "main.roc", NoFiles.reader);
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
    const root = try load(std.testing.allocator, source, "main.roc", NoFiles.reader);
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
    const root = try load(std.testing.allocator, source, "main.roc", NoFiles.reader);
    defer root.deinit(std.testing.allocator);
    try std.testing.expect(std.mem.find(u8, root.rejected, "`limit`") != null);
}

test "a platform's own packages are its app's too" {
    const source =
        \\platform ""
        \\    requires {} { main! : List(Str) => I32 }
        \\    exposes []
        \\    packages { json: "../json/main.roc", pf: "../other/main.roc" }
        \\    provides { "roc_main": main_for_host! }
        \\
        \\main_for_host! : List(Str) => I32
        \\main_for_host! = |args| main!(args)
        \\
    ;
    const root = try load(std.testing.allocator, source, "main.roc", NoFiles.reader);
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(
        "app [main!] { pf_: platform \"./main.roc\", json: \"../json/main.roc\", pf: \"../other/main.roc\" }\n\n" ++
            "main! = |_| " ++ stub_crash ++ "\n",
        root.program,
    );
}

test "a package that names a platform gets an app for that platform" {
    var platform: OnePlatform = .{ .source =
        \\platform ""
        \\    requires {} { run! : Str => {} }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\
        \\main_for_host! : Str => {}
        \\main_for_host! = |arg| run!(arg)
        \\
    };
    const reader: Reader = .{ .context = &platform, .read = OnePlatform.read };
    const source = "package [Elem] { pf: platform \"../platform/main.roc\", other: \"../other/main.roc\" }\n";
    const root = try load(std.testing.allocator, source, "main.roc", reader);
    defer root.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(
        "app [run!] { pf: platform \"../platform/main.roc\", other: \"../other/main.roc\" }\n\n" ++
            "run! = |_| " ++ stub_crash ++ "\n",
        root.program,
    );

    const unreadable = try load(std.testing.allocator, source, "main.roc", NoFiles.reader);
    defer unreadable.deinit(std.testing.allocator);
    try std.testing.expect(std.mem.find(u8, unreadable.rejected, "could not be read") != null);
}

test "a type module is imported and a headerless file is entered" {
    const type_module = try load(std.testing.allocator, "Color := [Red, Green].{}\n", "Color.roc", NoFiles.reader);
    defer type_module.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings("import Color\n", type_module.inputs);

    const source = "x = 5\n\nmain! = |_args| Ok({})\n";
    const headerless = try load(std.testing.allocator, source, "script.roc", NoFiles.reader);
    defer headerless.deinit(std.testing.allocator);
    try std.testing.expectEqualStrings(source, headerless.inputs);
}

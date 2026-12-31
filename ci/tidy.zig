//! Code tidiness checks for the Roc codebase.
//!
//! This file is adapted from TigerBeetle's tidy.zig with modifications for Roc.
//! Original source: https://github.com/tigerbeetle/tigerbeetle/blob/main/src/tidy.zig
//!
//! Copyright TigerBeetle, Inc.
//! Licensed under the Apache License, Version 2.0
//! See: https://www.apache.org/licenses/LICENSE-2.0
//!
//! Checks for various non-functional properties of the code itself.

const std = @import("std");
const Allocator = std.mem.Allocator;
const assert = std.debug.assert;
const fs = std.fs;
const mem = std.mem;
const Ast = std.zig.Ast;

const MiB = 1024 * 1024;
const max_text_file_size = 4 * MiB;

/// Binary file extensions that should be skipped entirely (not read into the buffer).
/// These are compiled artifacts, images, and other non-text files.
const binary_extensions: []const []const u8 = &.{
    ".ico",  ".png",   ".webp", ".jpg",  ".jpeg",  ".gif", ".bin",
    ".o",    ".obj",   ".bc",   ".a",    ".lib",   ".dll", ".so",
    ".so.6", ".dylib", ".wasm", ".rlib", ".rmeta", ".zst",
};

const TermColor = struct {
    pub const red = "\x1b[0;31m";
    pub const green = "\x1b[0;32m";
    pub const reset = "\x1b[0m";
};

pub fn main(init: std.process.Init) !void {
    // This tool stays standalone (no build_options wiring), so unlike the
    // first-party DebugAllocators behind -Ddebug-gpa-traces it keeps std's
    // default allocation-site traces; it allocates too little to matter.
    var gpa_impl = std.heap.DebugAllocator(.{}){};
    defer _ = gpa_impl.deinit();
    const gpa = gpa_impl.allocator();
    const io = init.io;

    var arg_it = try std.process.Args.Iterator.initAllocator(init.minimal.args, gpa);
    defer arg_it.deinit();
    var arg_list = std.ArrayList([]const u8).empty;
    defer arg_list.deinit(gpa);
    while (arg_it.next()) |a| try arg_list.append(gpa, a);

    const mode = parseMode(arg_list.items);
    switch (mode) {
        .tidy => try runTidy(gpa, io),
        .git_lints => try runGitLints(gpa, io),
    }
}

const Mode = enum {
    tidy,
    git_lints,
};

fn parseMode(args: []const []const u8) Mode {
    if (args.len == 1) return .tidy;
    if (args.len == 2 and std.mem.eql(u8, args[1], "--git-lints")) return .git_lints;

    std.debug.print(
        \\usage:
        \\  zig run ci/tidy.zig
        \\  zig run ci/tidy.zig -- --git-lints
        \\
    , .{});
    std.process.exit(2);
}

fn runTidy(gpa: Allocator, io: std.Io) !void {
    var errors: Errors = .{};

    var counter: IdentifierCounter = try .init(gpa);
    defer counter.deinit(gpa);

    // NB: all checks are intentionally implemented in a streaming fashion,
    // such that we only need to read the files once.
    const file_buffer = try gpa.alloc(u8, max_text_file_size);
    defer gpa.free(file_buffer);

    const paths = try listFilePaths(gpa, io);
    defer {
        for (paths) |path| {
            gpa.free(path);
        }
        gpa.free(paths);
    }

    var zon_buffer: [64 * 1024]u8 = undefined;
    const zon_text = try std.Io.Dir.cwd().readFile(io, zig_version_source, &zon_buffer);
    const zig_version = minimumZigVersion(zon_text) orelse
        std.debug.panic("{s} does not state a minimum_zig_version", .{zig_version_source});

    var target_roots: std.ArrayList(TargetRoot) = .empty;
    defer {
        for (target_roots.items) |root| gpa.free(root.path);
        target_roots.deinit(gpa);
    }

    for (paths) |file_path| {
        const bytes_read = (std.Io.Dir.cwd().readFile(io, file_path, file_buffer) catch |err| {
            std.debug.print("Error reading {s}: {}\n", .{ file_path, err });
            continue;
        }).len;

        // Skip binary files without a recognized extension (e.g. gitignored
        // compiled executables left in the working tree). A NUL byte in the
        // first chunk is a strong indicator of binary content.
        const sniff_len = @min(bytes_read, 1024);
        if (std.mem.indexOfScalar(u8, file_buffer[0..sniff_len], 0) != null) continue;

        if (bytes_read >= file_buffer.len - 1) {
            std.debug.panic(
                \\File exceeds {d} MiB buffer limit: {s}
                \\
                \\If this is a binary file, add its extension to `binary_extensions` in ci/tidy.zig
                \\to exclude it from tidy checks.
            , .{ max_text_file_size / MiB, file_path });
        }
        file_buffer[bytes_read] = 0;

        const source_file = SourceFile{ .path = file_path, .text = file_buffer[0..bytes_read :0] };
        try tidyFile(gpa, &counter, source_file, &errors);
        tidyZigVersionPins(source_file, zig_version, &errors);
        tidyActionPins(source_file, &errors);
        if (std.mem.eql(u8, file_path, glossary_path)) {
            tidyGlossaryLinks(io, source_file, &errors);
        }
        if (std.mem.eql(u8, file_path, "build.zig")) {
            try collectTargetRoots(gpa, source_file, &target_roots, &errors);
        }
    }

    for (target_roots.items) |root| {
        const text = std.Io.Dir.cwd().readFile(io, root.path, file_buffer) catch |err| {
            std.debug.print("Error reading {s}: {}\n", .{ root.path, err });
            errors.addRootWithoutPageSizeMax(root);
            continue;
        };
        if (!setsPageSizeMax(text)) errors.addRootWithoutPageSizeMax(root);
    }

    checkNoCommittedScratchFiles(paths, &errors);

    if (errors.count > 0) {
        std.debug.print("\n{s}[FAIL]{s} Found {d} tidy violations\n", .{ TermColor.red, TermColor.reset, errors.count });
        std.process.exit(1);
    }

    std.debug.print("{s}[OK]{s} All tidy checks passed!\n", .{ TermColor.green, TermColor.reset });
}

/// `plan.md` and `*.mdtodo` files are working scratch—planning notes and
/// aspirational snapshots kept on a branch. They are allowed to exist on the
/// filesystem, but must never be checked in. Fail the build only if one is
/// git-tracked; an untracked scratch file in the working tree is fine. The
/// pathspecs match across directories, so this is not limited to tidy's normal
/// file set.
fn checkNoCommittedScratchFiles(paths: []const []const u8, errors: *Errors) void {
    for (paths) |line| {
        if (!std.mem.endsWith(u8, line, ".mdtodo") and !std.mem.eql(u8, std.fs.path.basename(line), "plan.md")) continue;
        errors.emit(
            "{s}: error: working/planning scratch files (plan.md, *.mdtodo) must not be checked in; keep it on the filesystem but remove it from version control\n",
            .{line},
        );
    }
}

/// The line every executable root build.zig builds for the target must hold,
/// so a 32-bit Arm build asks the kernel its page size (see
/// `shim_io.page_size_max`). Host tools are exempt: they run where they are
/// built.
const page_size_max_setting = "page_size_max = shim_io.page_size_max";

/// The root file of an executable build.zig builds for the target.
const TargetRoot = struct {
    /// Owned by the list that holds it.
    path: []u8,
    /// The build.zig line that calls `b.addExecutable` for it.
    line: usize,
};

/// Appends the root of every `b.addExecutable` in build.zig whose root module
/// has a `root_source_file` and is not built for the host. An executable whose
/// root this cannot read is reported, so the check never skips one silently.
fn collectTargetRoots(gpa: Allocator, file: SourceFile, roots: *std.ArrayList(TargetRoot), errors: *Errors) Allocator.Error!void {
    const call = "b.addExecutable(";
    var scanner: CodeScanner = .{ .text = file.text };
    while (scanner.next()) |offset| {
        if (!std.mem.startsWith(u8, file.text[offset..], call)) continue;
        const open = offset + call.len - 1;
        const close = matchingClose(file.text, open) orelse {
            errors.addUnreadableRoot(file, offset);
            continue;
        };
        const module = executableRootModule(file.text, file.text[open + 1 .. close]) orelse {
            errors.addUnreadableRoot(file, offset);
            continue;
        };
        const root_source = topLevelField(module, ".root_source_file") orelse continue;
        const target = topLevelField(module, ".target") orelse continue;
        if (isHostTarget(target)) continue;
        const path = bPathLiteral(root_source) orelse {
            errors.addUnreadableRoot(file, offset);
            continue;
        };
        try roots.append(gpa, .{ .path = try gpa.dupe(u8, path), .line = file.lineNumber(offset) });
    }
}

/// The struct literal of an executable's root module: inline as
/// `b.createModule(.{ ... })`, or a `const` of that form named by
/// `.root_module`.
fn executableRootModule(text: []const u8, options: []const u8) ?[]const u8 {
    const create = "b.createModule(";
    const value = topLevelField(options, ".root_module") orelse return null;
    const call = if (std.mem.startsWith(u8, value, create)) value else blk: {
        for (value) |byte| {
            if (!std.ascii.isAlphanumeric(byte) and byte != '_') return null;
        }
        var declaration_buffer: [128]u8 = undefined;
        const declaration = std.fmt.bufPrint(&declaration_buffer, "const {s} = {s}", .{ value, create }) catch return null;
        const declaration_offset = findCode(text, declaration) orelse return null;
        break :blk text[declaration_offset + declaration.len - create.len ..];
    };
    const open = create.len - 1;
    const close = matchingClose(call, open) orelse return null;
    return std.mem.trim(u8, call[open + 1 .. close], " \t\r\n");
}

/// A target expression build.zig uses for code that runs where it is built.
fn isHostTarget(target: []const u8) bool {
    if (std.mem.startsWith(u8, target, "hostToolTarget(")) return true;
    // A query that names no CPU architecture and no OS is the host.
    const query = "b.resolveTargetQuery(";
    if (!std.mem.startsWith(u8, target, query)) return false;
    const close = matchingClose(target, query.len - 1) orelse return false;
    const fields = target[query.len..close];
    return topLevelField(fields, ".cpu_arch") == null and topLevelField(fields, ".os_tag") == null;
}

/// The path in `b.path("...")`.
fn bPathLiteral(value: []const u8) ?[]const u8 {
    const prefix = "b.path(\"";
    const suffix = "\")";
    if (!std.mem.startsWith(u8, value, prefix) or !std.mem.endsWith(u8, value, suffix)) return null;
    return value[prefix.len .. value.len - suffix.len];
}

/// Whether a line of code, not a comment, in `text` sets `page_size_max`.
fn setsPageSizeMax(text: []const u8) bool {
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |line| {
        if (std.mem.startsWith(u8, std.mem.trimStart(u8, line, " \t"), "//")) continue;
        if (std.mem.find(u8, line, page_size_max_setting) != null) return true;
    }
    return false;
}

/// The value of field `name` (such as ".target") in the struct literal
/// `.{ ... }` that `init` holds, not counting fields of nested literals.
fn topLevelField(init: []const u8, name: []const u8) ?[]const u8 {
    var scanner: CodeScanner = .{ .text = init };
    var depth: usize = 0;
    var value_start: ?usize = null;
    while (scanner.next()) |index| {
        switch (init[index]) {
            '(', '[', '{' => depth += 1,
            ')', ']', '}' => {
                if (depth == 0) return null;
                depth -= 1;
                if (depth == 0) if (value_start) |start| return std.mem.trim(u8, init[start..index], " \t\r\n");
            },
            ',' => if (depth == 1) if (value_start) |start| return std.mem.trim(u8, init[start..index], " \t\r\n"),
            '.' => if (depth == 1 and value_start == null and std.mem.startsWith(u8, init[index..], name)) {
                const after = std.mem.trimStart(u8, init[index + name.len ..], " \t\r\n");
                if (after.len > 1 and after[0] == '=' and after[1] != '=') {
                    value_start = init.len - after.len + 1;
                    scanner.pos = value_start.?;
                }
            },
            else => {},
        }
    }
    return null;
}

/// The index of the bracket that closes the one at `open`.
fn matchingClose(text: []const u8, open: usize) ?usize {
    var scanner: CodeScanner = .{ .text = text, .pos = open };
    var depth: usize = 0;
    while (scanner.next()) |index| {
        switch (text[index]) {
            '(', '[', '{' => depth += 1,
            ')', ']', '}' => {
                if (depth == 0) return null;
                depth -= 1;
                if (depth == 0) return index;
            },
            else => {},
        }
    }
    return null;
}

/// The first offset of `needle` in `text` outside comments and literals.
fn findCode(text: []const u8, needle: []const u8) ?usize {
    var scanner: CodeScanner = .{ .text = text };
    while (scanner.next()) |index| {
        if (std.mem.startsWith(u8, text[index..], needle)) return index;
    }
    return null;
}

/// Walks the bytes of Zig source that are code: it skips comments,
/// multiline string lines and string and character literals.
const CodeScanner = struct {
    text: []const u8,
    pos: usize = 0,

    fn next(scanner: *CodeScanner) ?usize {
        const text = scanner.text;
        while (scanner.pos < text.len) {
            const index = scanner.pos;
            const byte = text[index];
            if ((byte == '/' or byte == '\\') and index + 1 < text.len and text[index + 1] == byte) {
                scanner.pos = std.mem.findScalarPos(u8, text, index, '\n') orelse text.len;
                continue;
            }
            if (byte == '"' or byte == '\'') {
                var end = index + 1;
                while (end < text.len and text[end] != byte) end += if (text[end] == '\\') 2 else 1;
                scanner.pos = end + 1;
                continue;
            }
            scanner.pos = index + 1;
            return index;
        }
        return null;
    }
};

test "target executable roots are read from build.zig" {
    const gpa = std.testing.allocator;
    const text =
        \\const tool = b.addExecutable(.{ .name = "tool", .root_module = b.createModule(.{
        \\    .root_source_file = b.path("ci/tool.zig"), // b.addExecutable(
        \\    .target = hostToolTarget(b, .debug),
        \\}) });
        \\const baseline = b.addExecutable(.{ .root_module = b.createModule(.{
        \\    .root_source_file = b.path("ci/baseline.zig"),
        \\    .target = b.resolveTargetQuery(.{ .cpu_model = .baseline }),
        \\}) });
        \\const named_root = b.createModule(.{
        \\    .imports = &.{.{ .name = "x", .module = b.createModule(.{ .target = hostToolTarget(b, .debug) }) }},
        \\    .target = target,
        \\    .root_source_file = b.path("ci/named.zig"),
        \\});
        \\const named = b.addExecutable(.{ .name = "named", .root_module = named_root });
        \\const wasm = b.addExecutable(.{ .root_module = b.createModule(.{
        \\    .root_source_file = b.path("ci/wasm.zig"),
        \\    .target = b.resolveTargetQuery(.{ .cpu_arch = .wasm32, .os_tag = .freestanding }),
        \\}) });
        \\const c_only = b.addExecutable(.{ .root_module = b.createModule(.{ .target = target }) });
        \\
    ;
    var roots: std.ArrayList(TargetRoot) = .empty;
    defer {
        for (roots.items) |root| gpa.free(root.path);
        roots.deinit(gpa);
    }
    var errors: Errors = .{};
    try collectTargetRoots(gpa, .{ .path = "build.zig", .text = text }, &roots, &errors);
    try std.testing.expectEqual(0, errors.count);
    try std.testing.expectEqual(2, roots.items.len);
    try std.testing.expectEqualStrings("ci/named.zig", roots.items[0].path);
    try std.testing.expectEqualStrings("ci/wasm.zig", roots.items[1].path);
}

test "only a line of code sets page_size_max" {
    try std.testing.expect(setsPageSizeMax("    .page_size_max = shim_io.page_size_max,\n"));
    try std.testing.expect(setsPageSizeMax("    options.page_size_max = shim_io.page_size_max;\n"));
    try std.testing.expect(!setsPageSizeMax("    // .page_size_max = shim_io.page_size_max,\n"));
    try std.testing.expect(!setsPageSizeMax("pub const std_options: std.Options = .{};\n"));
}

/// The file whose `minimum_zig_version` is the one Zig version pin the
/// toolchain itself enforces.
const zig_version_source = "build.zig.zon";

fn minimumZigVersion(zon_text: []const u8) ?[]const u8 {
    _, const rest = cut(zon_text, ".minimum_zig_version = \"") orelse return null;
    const version, _ = cut(rest, "\"") orelse return null;
    return version;
}

/// A Zig version some file pins, and where in the file.
const ZigPin = struct { offset: usize, version: []const u8 };

/// The `version:` input of each `setup-zig` step in a GitHub workflow. A step
/// with no such input yields an empty version.
const SetupZigPins = struct {
    text: []const u8,
    pos: usize = 0,

    fn next(pins: *SetupZigPins) ?ZigPin {
        var step_offset: ?usize = null;
        while (pins.pos < pins.text.len) {
            const line_start = pins.pos;
            const line_end = std.mem.findScalarPos(u8, pins.text, line_start, '\n') orelse pins.text.len;
            const line = std.mem.trim(u8, pins.text[line_start..line_end], " \t\r");
            if (step_offset) |offset| {
                // The next step begins before this one named a version.
                if (std.mem.startsWith(u8, line, "- ")) return .{ .offset = offset, .version = "" };
                pins.pos = @min(line_end + 1, pins.text.len);
                if (std.mem.startsWith(u8, line, "version:")) {
                    return .{ .offset = line_start, .version = std.mem.trim(u8, line["version:".len..], " \t\"'") };
                }
            } else {
                pins.pos = @min(line_end + 1, pins.text.len);
                const is_comment = std.mem.startsWith(u8, line, "#");
                if (!is_comment and std.mem.find(u8, line, "uses:") != null and std.mem.find(u8, line, "/setup-zig@") != null) {
                    step_offset = line_start;
                }
            }
        }
        return if (step_offset) |offset| .{ .offset = offset, .version = "" } else null;
    }
};

/// The `<major>_<minor>` of the `pkgs.zig_<major>_<minor>` package a Nix flake selects.
fn flakeZigPin(text: []const u8) ?ZigPin {
    // A flake may instead build Zig from a local `zig-<major>.<minor>.nix` derivation.
    for ([_][]const u8{ "pkgs.zig_", "./zig-" }) |prefix| {
        const start = (std.mem.find(u8, text, prefix) orelse continue) + prefix.len;
        var end = start;
        while (end < text.len and (std.ascii.isDigit(text[end]) or text[end] == '_' or text[end] == '.')) end += 1;
        return .{ .offset = start, .version = std.mem.trimEnd(u8, text[start..end], ".") };
    }
    return null;
}

/// Whether nixpkgs' `<major>_<minor>` spelling names the major and minor of `version`.
fn isMajorMinorOf(pin: []const u8, version: []const u8) bool {
    var parts = std.mem.splitScalar(u8, version, '.');
    const major = parts.next() orelse return false;
    const minor = parts.next() orelse return false;
    const pin_major, const pin_minor = cut(pin, "_") orelse cut(pin, ".") orelse return false;
    return std.mem.eql(u8, pin_major, major) and std.mem.eql(u8, pin_minor, minor);
}

/// Every place besides `build.zig.zon` that pins a Zig toolchain names the
/// version the zon requires: the `version:` input of each `setup-zig` workflow
/// step, and the package `src/flake.nix` selects. A version bump that misses
/// one fails here instead of running that CI job or dev shell on another Zig.
fn tidyZigVersionPins(file: SourceFile, required: []const u8, errors: *Errors) void {
    if (std.mem.startsWith(u8, file.path, ".github/workflows/")) {
        var pins = SetupZigPins{ .text = file.text };
        while (pins.next()) |pin| {
            if (std.mem.eql(u8, pin.version, required)) continue;
            errors.emit(
                "{s}:{d}: error: this setup-zig step installs Zig `{s}`, but {s} requires {s}\n",
                .{ file.path, file.lineNumber(pin.offset), pin.version, zig_version_source, required },
            );
        }
    } else if (std.mem.eql(u8, file.path, "src/flake.nix")) {
        const pin = flakeZigPin(file.text) orelse {
            errors.emit("{s}: error: no `pkgs.zig_<major>_<minor>` package to compare with the Zig version {s} requires\n", .{ file.path, zig_version_source });
            return;
        };
        if (isMajorMinorOf(pin.version, required)) return;
        errors.emit(
            "{s}:{d}: error: the dev shell uses `pkgs.zig_{s}`, but {s} requires Zig {s}\n",
            .{ file.path, file.lineNumber(pin.offset), pin.version, zig_version_source, required },
        );
    }
}

test "setup-zig version pins are read from each workflow step" {
    var pins = SetupZigPins{ .text =
        \\jobs:
        \\  build:
        \\    steps:
        \\      - uses: actions/checkout@abc # ratchet:actions/checkout@v6
        \\      - uses: xyzzylabs/setup-zig@09d8 # ratchet:xyzzylabs/setup-zig@v1.0.2
        \\        with:
        \\          version: 0.16.0
        \\          use-cache: false
        \\      # - uses: xyzzylabs/setup-zig@old
        \\      - name: Zig
        \\        uses: xyzzylabs/setup-zig@09d8
        \\      - uses: xyzzylabs/setup-zig@09d8
        \\        with:
        \\          version: "0.15.2"
        \\
    };
    try std.testing.expectEqualStrings("0.16.0", pins.next().?.version);
    try std.testing.expectEqualStrings("", pins.next().?.version);
    try std.testing.expectEqualStrings("0.15.2", pins.next().?.version);
    try std.testing.expectEqual(@as(?ZigPin, null), pins.next());
}

test "a flake's Zig package is compared by major and minor version" {
    try std.testing.expectEqualStrings("0.16.0", minimumZigVersion("    .minimum_zig_version = \"0.16.0\",\n").?);
    try std.testing.expectEqualStrings("0_16", flakeZigPin("        zig = pkgs.zig_0_16;\n").?.version);
    try std.testing.expect(isMajorMinorOf("0_16", "0.16.0"));
    try std.testing.expect(isMajorMinorOf("0_16", "0.16.3"));
    try std.testing.expect(!isMajorMinorOf("0_15", "0.16.0"));
    try std.testing.expect(!isMajorMinorOf("0_1", "0.16.0"));
    try std.testing.expect(!isMajorMinorOf("", "0.16.0"));
}

/// The value of the `uses:` key on this YAML line, without quotes or a trailing
/// comment, or null if the line has no such key. The key may follow a `- ` item
/// marker or sit inside a `{ ... }` mapping.
fn usesRef(line: []const u8) ?[]const u8 {
    const key = "uses:";
    const key_start = std.mem.find(u8, line, key) orelse return null;
    const before = line[0..key_start];
    if (std.mem.findScalar(u8, before, '#') != null) return null;
    if (before.len > 0 and std.mem.findScalar(u8, " \t{,", before[before.len - 1]) == null) return null;
    const value = std.mem.trimStart(u8, line[key_start + key.len ..], " \t");
    const value_end = std.mem.findAny(u8, value, " \t\r,}") orelse value.len;
    return std.mem.trim(u8, value[0..value_end], "\"'");
}

/// Whether a `uses:` ref always runs the same code: either it names a path in
/// this repository, or it names a full 40-digit commit SHA.
fn isImmutableActionRef(ref: []const u8) bool {
    if (std.mem.startsWith(u8, ref, "./")) return true;
    _, const revision = cut(ref, "@") orelse return false;
    if (revision.len != 40) return false;
    for (revision) |c| {
        if (!std.ascii.isHex(c)) return false;
    }
    return true;
}

/// Every external action used by a workflow or composite action is pinned to a
/// full commit SHA. A tag or branch can be moved to a different commit, which CI
/// would then run.
fn tidyActionPins(file: SourceFile, errors: *Errors) void {
    if (!std.mem.startsWith(u8, file.path, ".github/")) return;
    if (!file.hasExtension(".yml") and !file.hasExtension(".yaml")) return;

    var line_start: usize = 0;
    while (line_start < file.text.len) {
        const line_end = std.mem.findScalarPos(u8, file.text, line_start, '\n') orelse file.text.len;
        if (usesRef(file.text[line_start..line_end])) |ref| {
            if (!isImmutableActionRef(ref)) {
                errors.emit(
                    "{s}:{d}: error: action `{s}` is not pinned to a full commit SHA; " ++
                        "use `<action>@<sha> # ratchet:<action>@<tag>`\n",
                    .{ file.path, file.lineNumber(line_start), ref },
                );
            }
        }
        line_start = line_end + 1;
    }
}

test "only local paths and full commit SHAs are immutable action refs" {
    const sha = "de0fac2e4500dabe0009e67214ff5f5447ce83dd";
    try std.testing.expectEqualStrings("actions/checkout@" ++ sha, usesRef("      - uses: actions/checkout@" ++ sha ++ "  # ratchet:actions/checkout@v6.0.2").?);
    try std.testing.expectEqualStrings("actions/cache@v6.1.0", usesRef("        uses: \"actions/cache@v6.1.0\"\r").?);
    try std.testing.expectEqualStrings("actions/cache@v6.1.0", usesRef("      - {name: Cache, uses: actions/cache@v6.1.0}").?);
    try std.testing.expectEqualStrings("", usesRef("        uses:").?);
    try std.testing.expectEqual(@as(?[]const u8, null), usesRef("      # uses: actions/cache@v6.1.0"));
    try std.testing.expectEqual(@as(?[]const u8, null), usesRef("          reuses: actions/cache@v6.1.0"));

    try std.testing.expect(isImmutableActionRef("actions/checkout@" ++ sha));
    try std.testing.expect(isImmutableActionRef("./.github/actions/flaky-retry"));
    try std.testing.expect(isImmutableActionRef("./.github/workflows/ci_zig.yml"));
    try std.testing.expect(!isImmutableActionRef("actions/cache/restore@v6.1.0"));
    try std.testing.expect(!isImmutableActionRef("gaurav-nelson/github-action-markdown-link-check@v1"));
    try std.testing.expect(!isImmutableActionRef("actions/checkout@de0fac2"));
    try std.testing.expect(!isImmutableActionRef("actions/checkout"));
}

const glossary_path = "Glossary.md";

/// Glossary.md points readers at the code that implements each term, e.g.
/// `[Parser](src/parse/Parser.zig)`. Those repository links must name a path
/// that exists, so the glossary cannot silently rot as code moves or is
/// deleted. External (`http...`) and in-page (`#...`) links are not checked.
fn tidyGlossaryLinks(io: std.Io, file: SourceFile, errors: *Errors) void {
    var links = MarkdownLinkTargets{ .text = file.text };
    while (links.next()) |link| {
        if (!isRepositoryLink(link.target)) continue;
        const path = linkTargetPath(link.target);
        std.Io.Dir.cwd().access(io, path, .{}) catch {
            errors.emit(
                "{s}:{d}: error: link target '{s}' does not exist. If you recently moved or deleted " ++
                    "this path, update or remove the link in {s}.\n",
                .{ file.path, file.lineNumber(link.offset), path, glossary_path },
            );
        };
    }
}

/// Iterates the targets of inline Markdown links: the text between each `](`
/// and the next `)`.
const MarkdownLinkTargets = struct {
    text: []const u8,
    index: usize = 0,

    const Link = struct {
        target: []const u8,
        offset: usize,
    };

    fn next(links: *MarkdownLinkTargets) ?Link {
        const opener = "](";
        const start = (std.mem.findPos(u8, links.text, links.index, opener) orelse return null) + opener.len;
        const end = std.mem.findScalarPos(u8, links.text, start, ')') orelse links.text.len;
        links.index = end;
        return .{ .target = links.text[start..end], .offset = start };
    }
};

/// The file or directory a repository link points at: the target without its
/// `#heading` fragment. Fragments are not checked.
fn linkTargetPath(target: []const u8) []const u8 {
    const fragment_start = std.mem.findScalar(u8, target, '#') orelse target.len;
    return target[0..fragment_start];
}

fn isRepositoryLink(target: []const u8) bool {
    return !std.mem.startsWith(u8, target, "http") and !std.mem.startsWith(u8, target, "#");
}

test "markdown link targets are extracted in order" {
    const text =
        \\foo [bar](src/baz.md)...
        \\hey asjkl [zod](boz.md) asmd
        \\[bam](src/check/Check.zig)
    ;
    var links = MarkdownLinkTargets{ .text = text };
    try std.testing.expectEqualStrings("src/baz.md", links.next().?.target);
    try std.testing.expectEqualStrings("boz.md", links.next().?.target);
    const last = links.next().?;
    try std.testing.expectEqualStrings("src/check/Check.zig", last.target);
    try std.testing.expectEqual(@as(usize, 3), (SourceFile{ .path = "x", .text = text }).lineNumber(last.offset));
    try std.testing.expect(links.next() == null);
}

test "only repository links are checked" {
    try std.testing.expect(isRepositoryLink("src/parse/Parser.zig"));
    try std.testing.expect(isRepositoryLink("src/base"));
    try std.testing.expect(!isRepositoryLink("https://en.wikipedia.org/wiki/Garbage_collection_(computer_science)"));
    try std.testing.expect(!isRepositoryLink("#tokenization"));
}

test "link fragments are not part of the checked path" {
    try std.testing.expectEqualStrings("src/foo.md", linkTargetPath("src/foo.md#section"));
    try std.testing.expectEqualStrings("src/parse/Parser.zig", linkTargetPath("src/parse/Parser.zig"));
}

fn runGitLints(gpa: Allocator, io: std.Io) !void {
    var errors: Errors = .{};

    var dead_files_detector = DeadFilesDetector.init(gpa);
    defer dead_files_detector.deinit(gpa);

    const file_buffer = try gpa.alloc(u8, max_text_file_size);
    defer gpa.free(file_buffer);

    const paths = try listFilePaths(gpa, io);
    defer {
        for (paths) |path| {
            gpa.free(path);
        }
        gpa.free(paths);
    }

    for (paths) |file_path| {
        if (!std.mem.endsWith(u8, file_path, ".zig")) continue;

        const bytes_read = (std.Io.Dir.cwd().readFile(io, file_path, file_buffer) catch |err| {
            std.debug.print("Error reading {s}: {}\n", .{ file_path, err });
            continue;
        }).len;
        if (bytes_read >= file_buffer.len - 1) {
            std.debug.panic(
                \\File exceeds {d} MiB buffer limit: {s}
                \\
                \\If this is a binary file, add its extension to `binary_extensions` in ci/tidy.zig
                \\to exclude it from tidy checks.
            , .{ max_text_file_size / MiB, file_path });
        }
        file_buffer[bytes_read] = 0;

        const source_file = SourceFile{ .path = file_path, .text = file_buffer[0..bytes_read :0] };
        if (source_file.hasExtension(".zig")) {
            try dead_files_detector.visit(gpa, source_file);
        }
    }

    dead_files_detector.finish(&errors);

    if (errors.count > 0) {
        std.debug.print("\n{s}[FAIL]{s} Found {d} Git lint violations\n", .{ TermColor.red, TermColor.reset, errors.count });
        std.process.exit(1);
    }

    std.debug.print("{s}[OK]{s} All Git lints passed!\n", .{ TermColor.green, TermColor.reset });
}

const Errors = struct {
    count: u32 = 0,

    pub fn addControlCharacter(
        errors: *Errors,
        file: SourceFile,
        offset: usize,
        character: u8,
    ) void {
        errors.emit(
            "{s}:{d}: error: control character code={}\n",
            .{ file.path, file.lineNumber(offset), character },
        );
    }

    pub fn addBanned(
        errors: *Errors,
        file: SourceFile,
        offset: usize,
        banned_item: []const u8,
        replacement: []const u8,
    ) void {
        errors.emit(
            "{s}:{d}: error: {s} is banned, use {s}\n",
            .{ file.path, file.lineNumber(offset), banned_item, replacement },
        );
    }

    pub fn addBannedReminder(
        errors: *Errors,
        file: SourceFile,
        offset: usize,
        banned_item: []const u8,
    ) void {
        errors.emit(
            "{s}:{d}: error: leftover {s}, remove before merge\n",
            .{ file.path, file.lineNumber(offset), banned_item },
        );
    }

    pub fn addSpacedEmDash(errors: *Errors, file: SourceFile, offset: usize) void {
        errors.emit(
            "{s}:{d}: error: em dash with adjacent whitespace; an em dash binds tightly to the words on both sides\n",
            .{ file.path, file.lineNumber(offset) },
        );
    }

    pub fn addAmbiguousPrecedence(errors: *Errors, file: SourceFile, line_index: usize) void {
        const line_number = line_index + 1;
        errors.emit(
            "{s}:{d}: error: ambiguous operator precedence, add parentheses\n",
            .{ file.path, line_number },
        );
    }

    pub fn addDeadDeclaration(errors: *Errors, file: SourceFile, declaration: []const u8) void {
        errors.emit("{s}: error: '{s}' is dead code\n", .{ file.path, declaration });
    }

    pub fn addInferredErrorUnion(errors: *Errors, file: SourceFile, line_index: usize) void {
        const line_number = line_index + 1;
        errors.emit(
            "{s}:{d}: error: inferred error set '!T' return type; write the error set explicitly (e.g. 'Allocator.Error!T')\n",
            .{ file.path, line_number },
        );
    }

    pub fn addInvalidMarkdownTitle(errors: *Errors, file: SourceFile) void {
        errors.emit(
            "{s}: error: document should have exactly one top-level '# Title'\n",
            .{file.path},
        );
    }

    pub fn addGitDependency(errors: *Errors, file: SourceFile, offset: usize) void {
        errors.emit(
            "{s}:{d}: error: 'git+https://' dependency URLs are banned; use a GitHub archive " ++
                "tarball instead, e.g. 'https://github.com/OWNER/REPO/archive/<commit>.tar.gz'. " ++
                "'git+https' makes Zig fetch over the git smart-HTTP protocol, whose ref-discovery " ++
                "handshake intermittently fails in CI with 'HttpConnectionClosing'; a plain tarball " ++
                "URL is a reliable HTTP GET and, because Zig hashes the unpacked tree, produces the " ++
                "exact same package hash.\n",
            .{ file.path, file.lineNumber(offset) },
        );
    }

    pub fn addFileUntracked(errors: *Errors, file: []const u8) void {
        errors.emit(
            "{s}: error: imported file untracked by git\n",
            .{file},
        );
    }

    pub fn addFileDead(errors: *Errors, file: []const u8) void {
        errors.emit(
            "{s}: error: src/ file never imported in src/ or test/\n",
            .{file},
        );
    }

    pub fn addItemTerminology(errors: *Errors, file: SourceFile, offset: usize, word: []const u8) void {
        errors.emit(
            "{s}:{d}: error: '{s}' is banned here; the things in a collection are " ++
                "consistently called items, so use 'item' (or 'items') in both prose and identifiers.\n",
            .{ file.path, file.lineNumber(offset), word },
        );
    }

    pub fn addDisallowedBuiltinType(errors: *Errors, file: SourceFile, offset: usize, name: []const u8) void {
        errors.emit(
            "{s}:{d}: error: '{s}' is exposed as a top-level Builtin type. The only types allowed " ++
                "directly under Builtin are: Str, Hasher, Iter, Stream, List, Bool, Box, Try, Dict, Set, Num, Encoding, Crypto. " ++
                "Make '{s}' private by moving it below the exposed Builtin block (to the module's top level), " ++
                "unless a user-facing method needs it and would break without it—in which case nest it under a " ++
                "logical Builtin type instead (e.g. DictBucket under Dict, ParseTagUnionSpec under Encoding).\n",
            .{ file.path, file.lineNumber(offset), name, name },
        );
    }

    pub fn addRootWithoutPageSizeMax(errors: *Errors, root: TargetRoot) void {
        errors.emit(
            "build.zig:{d}: error: this executable is built for the target, so its root {s} must set " ++
                "`" ++ page_size_max_setting ++ "` in its std_options (see `shim_io.page_size_max`)\n",
            .{ root.line, root.path },
        );
    }

    pub fn addUnreadableRoot(errors: *Errors, file: SourceFile, offset: usize) void {
        errors.emit(
            "{s}:{d}: error: cannot read this executable's root module; give it `.root_module = b.createModule(.{{ ... }})` " ++
                "or a `const` of that form, with `.root_source_file = b.path(\"...\")`\n",
            .{ file.path, file.lineNumber(offset) },
        );
    }

    fn emit(errors: *Errors, comptime fmt: []const u8, args: anytype) void {
        comptime assert(fmt[fmt.len - 1] == '\n');
        errors.count += 1;
        std.debug.print(fmt, args);
    }
};

const SourceFile = struct {
    path: []const u8,
    text: [:0]const u8,

    fn hasExtension(file: SourceFile, extension: []const u8) bool {
        assert(extension.len > 0);
        assert(extension[0] == '.');
        return std.mem.endsWith(u8, file.path, extension);
    }

    // O(1), but only invoked on the cold path (when there are errors).
    fn lineNumber(file: SourceFile, offset: usize) usize {
        assert(offset <= file.text.len);
        // +1: Line _index_ is zero-based, line _number_ is one-based.
        return std.mem.count(u8, file.text[0..offset], "\n") + 1;
    }
};

fn tidyFile(
    gpa: Allocator,
    counter: *IdentifierCounter,
    file: SourceFile,
    errors: *Errors,
) Allocator.Error!void {
    tidyControlCharacters(file, errors);
    tidyEmDashSpacing(file, errors);
    if (file.hasExtension(".zig")) {
        tidyBanned(file, errors);
        tidyBannedAnyerror(file, errors);
        tidyBannedStdIo(file, errors);
        tidyBannedBuiltinStdFormat(file, errors);
        tidyBannedIndexOf(file, errors);
        tidyBannedCoreCtxCreation(file, errors);

        var tree = try std.zig.Ast.parse(gpa, file.text, .{ .mode = .zig });
        defer tree.deinit(gpa);

        tidyDeadDeclarations(file, &tree, counter, errors);
        tidyAst(file, &tree, errors);
        tidyInferredErrorUnion(file, &tree, errors);
    }
    if (file.hasExtension(".md")) {
        tidyMarkdownTitle(file, errors);
    }
    if (file.hasExtension(".zon")) {
        tidyBannedGitDependency(file, errors);
    }
    tidyBuiltinExposedTypes(file, errors);
    tidyItemTerminology(file, errors);
}

/// The only types allowed to be exposed directly under `Builtin` (i.e. declared at
/// one level of indentation inside the `Builtin :: [].{ ... }` block). Every other
/// type must either be private (declared below the exposed block, at the module's
/// top level) or nested under one of these.
const allowed_builtin_types = [_][]const u8{
    "Str", "Hasher", "Iter", "Stream", "List", "Bool", "Box", "Try", "Dict", "Set", "Num", "Encoding", "Crypto",
};

fn isAllowedBuiltinType(name: []const u8) bool {
    for (allowed_builtin_types) |allowed| {
        if (std.mem.eql(u8, name, allowed)) return true;
    }
    return false;
}

/// Enforce that `Builtin.roc` exposes only the sanctioned set of top-level types.
/// A top-level type declaration is one at exactly one tab of indentation inside the
/// `Builtin :: [].{ ... }` block. Anything else is assumed to be a mistake: the rule
/// is that such a type should be private (moved below the exposed block, to the
/// module's top level) unless it is needed for a user-facing method that would break
/// without it, in which case it should be nested under a logical Builtin type.
fn tidyBuiltinExposedTypes(file: SourceFile, errors: *Errors) void {
    if (!std.mem.endsWith(u8, file.path, "src/build/roc/Builtin.roc")) return;

    var in_block = false;
    var line_start: usize = 0;
    while (line_start <= file.text.len) {
        const line_end = std.mem.findScalarPos(u8, file.text, line_start, '\n') orelse file.text.len;
        const line = file.text[line_start..line_end];

        if (!in_block) {
            if (std.mem.startsWith(u8, line, "Builtin :: [].{")) in_block = true;
        } else if (line.len > 0 and line[0] == '}') {
            // A column-0 closing brace ends the exposed block; private declarations follow.
            break;
        } else if (line.len >= 2 and line[0] == '\t' and line[1] != '\t' and std.ascii.isUpper(line[1])) {
            // Candidate top-level type declaration at one tab of indentation.
            const rest = line[1..];
            if (std.mem.indexOfScalar(u8, rest, ':')) |colon| {
                // Header is everything before the `::` / `:=` / `:` operator; strip any
                // `(type, params)` suffix to get the bare type name.
                var header = std.mem.trimEnd(u8, rest[0..colon], " ");
                if (std.mem.indexOfScalar(u8, header, '(')) |paren| {
                    header = header[0..paren];
                }
                if (header.len > 0 and !isAllowedBuiltinType(header)) {
                    errors.addDisallowedBuiltinType(file, line_start, header);
                }
            }
        }

        if (line_end == file.text.len) break;
        line_start = line_end + 1;
    }
}

/// Ban "element"/"elem" in the files that define the language's own vocabulary.
/// The things inside a collection are called items—`Iter(item)`, `encode_item`,
/// `from_iter`—and a second word for the same concept makes the API and the design
/// doc read as though the language had two of them. This covers prose and identifiers
/// alike, including compound identifiers such as `write_elements` and
/// `parse_list_after_element`, since a banned word buried in a name is exactly how the
/// inconsistency crept in before.
///
/// Matching is word-aware rather than a plain substring search: a hit must be
/// delimited by non-alphanumeric bytes on both sides, so a longer word that merely
/// contains the letters (there are none today, but `telemetry` is the shape to worry
/// about) stays legal. `_` is a DELIMITER rather than a word byte, which is what
/// makes compound identifiers work: `write_elements` is caught because its `elements`
/// segment sits between an underscore and the end of the name. Treating `_` as part
/// of the word instead would silently miss every compound name—the exact case this
/// check exists to catch.
///
/// Consequence worth knowing: these files cannot quote a Zig or C-ABI identifier that
/// itself contains the banned word, such as the `elements_refcounted` field of a
/// RocList. Describe it in item terms instead (design.md says "refcounted-items header
/// shape"), or the check will reject the file.
fn tidyItemTerminology(file: SourceFile, errors: *Errors) void {
    if (!isItemTerminologyFile(file.path)) return;

    for (banned_item_words) |word| {
        var offset: usize = 0;
        while (std.mem.findPos(u8, file.text, offset, word)) |index| {
            offset = index + word.len;
            if (isStandaloneWordAt(file.text, index, word)) {
                errors.addItemTerminology(file, index, word);
            }
        }
    }
}

/// The files whose vocabulary defines how the language talks about collections: the
/// builtins users read as the standard library, and the design doc contributors read
/// as the reference. Both are checked with repository-relative suffixes so the check
/// works no matter where the repo is checked out.
const item_terminology_files: []const []const u8 = &.{ "src/build/roc/Builtin.roc", "design.md" };

fn isItemTerminologyFile(path: []const u8) bool {
    for (item_terminology_files) |candidate| {
        if (std.mem.endsWith(u8, path, candidate)) return true;
    }
    return false;
}

/// Longer words first so a hit is attributed to the whole word. The boundary test
/// already prevents a shorter word from matching inside a longer one, so the order
/// only affects which word the message names.
const banned_item_words: []const []const u8 = &.{ "Elements", "elements", "Element", "element", "Elem", "elem" };

/// Whether `word`, found at `index` in `text`, stands alone rather than being part
/// of a longer word.
fn isStandaloneWordAt(text: []const u8, index: usize, word: []const u8) bool {
    const before_ok = index == 0 or !isWordByte(text[index - 1]);
    const after_index = index + word.len;
    const after_ok = after_index >= text.len or !isWordByte(text[after_index]);
    return before_ok and after_ok;
}

/// Whether this byte continues a word for the boundary test in
/// `tidyBuiltinItemTerminology`. Deliberately excludes `_` so that each
/// underscore-separated segment of a compound identifier is tested on its own.
fn isWordByte(c: u8) bool {
    return std.ascii.isAlphanumeric(c);
}

test "item terminology is enforced in the vocabulary-defining files" {
    try std.testing.expect(isItemTerminologyFile("src/build/roc/Builtin.roc"));
    try std.testing.expect(isItemTerminologyFile("/abs/checkout/src/build/roc/Builtin.roc"));
    try std.testing.expect(isItemTerminologyFile("design.md"));
    try std.testing.expect(isItemTerminologyFile("/abs/checkout/design.md"));

    // Every other file keeps using whatever word fits it—`elem_ty` in the Zig
    // internals and user-defined HTML `Element` tags in test fixtures are fine.
    try std.testing.expect(!isItemTerminologyFile("src/postcheck/monotype/lower.zig"));
    try std.testing.expect(!isItemTerminologyFile("test/fx/platform/Element.roc"));
    try std.testing.expect(!isItemTerminologyFile("README.md"));
}

test "banned item words are matched per underscore-separated segment" {
    // The case this check exists for: a banned word buried in a compound identifier.
    // Treating `_` as part of the word would silently miss every one of these.
    try std.testing.expect(isStandaloneWordAt("write_elements", 6, "elements"));
    try std.testing.expect(isStandaloneWordAt("new_elem", 4, "elem"));
    try std.testing.expect(isStandaloneWordAt("parse_list_after_element", 17, "element"));
    try std.testing.expect(isStandaloneWordAt("element_state", 0, "element"));

    // Standalone in prose, at both the start and the end of the text.
    try std.testing.expect(isStandaloneWordAt("the elements of a list", 4, "elements"));
    try std.testing.expect(isStandaloneWordAt("elem", 0, "elem"));

    // A longer word that merely contains the letters stays legal.
    try std.testing.expect(!isStandaloneWordAt("telemetry", 2, "elem"));
    try std.testing.expect(!isStandaloneWordAt("supplemental", 5, "element"));

    // A shorter banned word never fires inside a longer banned word, so each
    // occurrence is reported once, under its longest matching spelling.
    try std.testing.expect(!isStandaloneWordAt("elements", 0, "element"));
    try std.testing.expect(!isStandaloneWordAt("elements", 0, "elem"));
}

/// Ban `git+https://` dependency URLs in build.zig.zon. They make Zig fetch over
/// the git smart-HTTP protocol, whose ref-discovery handshake intermittently
/// fails in CI with `HttpConnectionClosing`. GitHub archive tarball URLs hit a
/// reliable plain HTTP GET and resolve to the same package hash.
fn tidyBannedGitDependency(file: SourceFile, errors: *Errors) void {
    const banned = "git+https://";

    var line_start: usize = 0;
    while (line_start <= file.text.len) {
        const line_end = std.mem.findScalarPos(u8, file.text, line_start, '\n') orelse file.text.len;
        const line = file.text[line_start..line_end];
        const trimmed = std.mem.trim(u8, line, " \t");
        if (!std.mem.startsWith(u8, trimmed, "//")) {
            if (std.mem.find(u8, line, banned)) |index| {
                errors.addGitDependency(file, line_start + index);
            }
        }
        if (line_end == file.text.len) break;
        line_start = line_end + 1;
    }
}

/// Runtime builtins are merged into compiled Roc programs as bitcode. Keep them
/// free of Zig's formatting and I/O layers so helper symbols cannot leak into
/// user programs through LLVM bitcode merging and inlining.
fn tidyBannedBuiltinStdFormat(file: SourceFile, errors: *Errors) void {
    if (!std.mem.startsWith(u8, file.path, "src/builtins/")) return;

    const banned_patterns: []const struct { []const u8, []const u8 } = &.{
        .{ "std.fmt.", "builtin-local parsing/formatting helpers" },
        .{ "std.Io.", "RocOps or shim_io outside runtime builtins" },
    };

    var line_start: usize = 0;
    while (line_start <= file.text.len) {
        const line_end = std.mem.findScalarPos(u8, file.text, line_start, '\n') orelse file.text.len;
        const line = file.text[line_start..line_end];
        const trimmed = std.mem.trim(u8, line, " \t");
        if (!std.mem.startsWith(u8, trimmed, "//")) {
            for (banned_patterns) |ban_item| {
                const banned, const replacement = ban_item;
                if (std.mem.find(u8, line, banned)) |index| {
                    errors.addBanned(file, line_start + index, banned, replacement);
                }
            }
        }
        if (line_end == file.text.len) break;
        line_start = line_end + 1;
    }
}

/// An em dash binds tightly to the words on both of its sides; writing one
/// with a space or tab next to it is banned in every text file. The needle
/// is spelled with an escape so this file never flags itself.
fn tidyEmDashSpacing(file: SourceFile, errors: *Errors) void {
    const em_dash = "\u{2014}";
    var search_from: usize = 0;
    while (mem.find(u8, file.text[search_from..], em_dash)) |relative| {
        const index = search_from + relative;
        search_from = index + em_dash.len;
        const space_before = index > 0 and (file.text[index - 1] == ' ' or file.text[index - 1] == '\t');
        const after = index + em_dash.len;
        const space_after = after < file.text.len and (file.text[after] == ' ' or file.text[after] == '\t');
        if (space_before or space_after) {
            errors.addSpacedEmDash(file, index);
        }
    }
}

fn tidyControlCharacters(file: SourceFile, errors: *Errors) void {
    // Check for carriage returns (CRLF line endings).
    // Tabs are intentionally allowed everywhere.
    // Windows batch files are allowed to have CRLF.
    if (file.hasExtension(".bat")) return;

    var remaining = file.text;
    while (mem.findScalar(u8, remaining, '\r')) |index| {
        const offset = index + (file.text.len - remaining.len);
        errors.addControlCharacter(file, offset, '\r');
        remaining = remaining[index + 1 ..];
    }
}

/// Core compiler modules must use Roc's Ctx abstraction (@import("ctx").CoreCtx)
/// instead of accessing OS I/O directly, to keep compiler-core decoupled from the
/// Zig stdlib I/O layer. Using `std.Io` as a bare type for parameters/fields is fine
/// since those values originate from CoreCtx.
fn tidyBannedStdIo(file: SourceFile, errors: *Errors) void {
    const core_modules: []const []const u8 = &.{
        "src/collections/",
        "src/base/",
        "src/builtins/",
        "src/types/",
        "src/reporting/",
        "src/parse/",
        "src/canonicalize/",
        "src/check/",
        "src/mir/",
        "src/lir/",
        "src/layout/",
        "src/backend/",
        "src/target/",
        "src/eval/",
        "src/compile/",
        "src/fmt/",
        "src/repl/",
        "src/sljmp/",
    };

    var is_core = false;
    for (core_modules) |prefix| {
        if (std.mem.startsWith(u8, file.path, prefix)) {
            is_core = true;
            break;
        }
    }
    if (!is_core) return;

    // Ban specific OS entry points that bypass the CoreCtx abstraction.
    // Using std.Io sub-types (Timestamp, File, Dir) as types for values received
    // from CoreCtx is fine—only ban the calls that reach into the OS directly.
    const banned_io_patterns: []const struct { []const u8, []const u8 } = &.{
        .{ "std.Io.Dir.cwd(", "CoreCtx filesystem methods (readFile, writeFile, etc.)" },
        .{ "std.Io.File.stdout(", "CoreCtx.writeStdout() or CliCtx I/O" },
        .{ "std.Io.File.stderr(", "CoreCtx.writeStderr() or CliCtx I/O" },
        .{ "std.Io.File.stdin(", "CoreCtx.readStdin()" },
        .{ "std.Io.Threaded.global_single_threaded", "accept std.Io as a parameter from CoreCtx" },
    };

    for (banned_io_patterns) |ban_item| {
        const banned, const replacement = ban_item;
        var remaining: []const u8 = file.text;
        while (std.mem.find(u8, remaining, banned)) |index| {
            const offset = @intFromPtr(remaining.ptr) - @intFromPtr(file.text.ptr) + index;
            errors.addBanned(file, offset, banned, replacement);
            remaining = remaining[index + banned.len ..];
        }
    }
}

/// Zig 0.16 renamed `std.mem.indexOf*` / `lastIndexOf*` to `std.mem.find*`.
/// The old names still exist as deprecated aliases, so the compiler accepts them,
/// but new code must use the modern spellings to keep the rename sweep from drifting.
fn tidyBannedIndexOf(file: SourceFile, errors: *Errors) void {
    // Don't ban ourselves (this file documents the banned strings).
    if (std.mem.endsWith(u8, file.path, "ci/tidy.zig")) return;

    const banned_index_patterns: []const struct { []const u8, []const u8 } = &.{
        // Longest patterns first so substrings don't shadow them. The bare
        // `lastIndexOf` must stay last in this group, otherwise it would shadow
        // its `...None`/`...Linear` suffixes and emit the wrong replacement.
        .{ "std.mem.lastIndexOfScalar", "std.mem.findScalarLast" },
        .{ "std.mem.lastIndexOfAny", "std.mem.findLastAny" },
        .{ "std.mem.lastIndexOfNone", "std.mem.findLastNone" },
        .{ "std.mem.lastIndexOfLinear", "std.mem.findLastLinear" },
        .{ "std.mem.lastIndexOf", "std.mem.findLast" },
        .{ "std.mem.indexOfScalarPos", "std.mem.findScalarPos" },
        .{ "std.mem.indexOfScalar", "std.mem.findScalar" },
        .{ "std.mem.indexOfAny", "std.mem.findAny" },
        .{ "std.mem.indexOfPos", "std.mem.findPos" },
        .{ "std.mem.indexOfNone", "std.mem.findNone" },
        .{ "std.mem.indexOf", "std.mem.find" },
    };

    // Track offsets reported by longer patterns so we don't double-report
    // a shorter pattern that appears as a prefix (e.g. `indexOf` inside `indexOfScalar`).
    var reported_buf: [128]usize = undefined;
    var reported_count: usize = 0;

    for (banned_index_patterns) |ban_item| {
        const banned, const replacement = ban_item;
        var remaining: []const u8 = file.text;
        while (std.mem.find(u8, remaining, banned)) |index| {
            const offset = @intFromPtr(remaining.ptr) - @intFromPtr(file.text.ptr) + index;

            var already_reported = false;
            for (reported_buf[0..reported_count]) |prior| {
                if (prior == offset) {
                    already_reported = true;
                    break;
                }
            }
            if (!already_reported) {
                if (reported_count < reported_buf.len) {
                    reported_buf[reported_count] = offset;
                    reported_count += 1;
                }
                errors.addBanned(file, offset, banned, replacement);
            }
            remaining = remaining[index + banned.len ..];
        }
    }
}

/// CoreCtx creation (`.default(`, `.os(`) should only happen at entrypoints.
/// All other code should accept a CoreCtx as a parameter.
fn tidyBannedCoreCtxCreation(file: SourceFile, errors: *Errors) void {
    const entrypoints: []const []const u8 = &.{
        "src/cli/main.zig",
        "src/cli/CliCtx.zig",
        "src/build/builtin_compiler/main.zig",
        "src/build/builtin_unit.zig",
        "src/snapshot_tool/main.zig",
        "src/playground_wasm/main.zig",
        "src/repl_wasm/main.zig",
        "src/compile/compile_build.zig",
        "src/compile/coordinator.zig",
        "src/echo_platform/echo_native.zig",
        "src/lsp/syntax.zig",
        "src/ctx/CoreCtx.zig",
        "test/downstream-compiler/main.zig",
        "test/fuzzing/ground_sharing_differential.zig",
    };

    // Don't ban ourselves (this file contains the banned strings as literals)
    if (std.mem.endsWith(u8, file.path, "ci/tidy.zig")) return;

    // Allow all test files
    if (std.mem.find(u8, file.path, "/test/") != null) return;
    if (std.mem.endsWith(u8, file.path, "_test.zig")) return;

    // Allow entrypoint files
    for (entrypoints) |ep| {
        if (std.mem.endsWith(u8, file.path, ep)) return;
    }

    // Only scan production code—skip inline test blocks at the bottom of files.
    const scan_text = if (std.mem.find(u8, file.text, "\ntest \"")) |test_start|
        file.text[0..test_start]
    else
        file.text;

    const banned_patterns: []const []const u8 = &.{ "CoreCtx.default(", "CoreCtx.os(" };
    for (banned_patterns) |banned| {
        var remaining: []const u8 = scan_text;
        while (std.mem.find(u8, remaining, banned)) |index| {
            const offset = @intFromPtr(remaining.ptr) - @intFromPtr(file.text.ptr) + index;
            errors.addBanned(file, offset, banned, "accept CoreCtx as a parameter instead");
            remaining = remaining[index + banned.len ..];
        }
    }
}

fn tidyBanned(file: SourceFile, errors: *Errors) void {
    // Don't ban ourselves!
    if (std.mem.endsWith(u8, file.path, "ci/tidy.zig")) return;

    const ban_list: []const struct { []const u8, []const u8 } = &.{
        // Language footguns:
        .{ "== error.", "switch to avoid silent anyerror upcast" },
        .{ "!= error.", "switch to avoid silent anyerror upcast" },

        // Style:
        .{ "usingnamespace", "explicit imports" },

        // A tool compiled for the detected CPU is a cache miss on every CI
        // runner with a different one; see `hostToolTarget` in build.zig.
        .{ ".target = b.graph.host", "hostToolTarget" },
    };

    for (ban_list) |ban_item| {
        const banned, const replacement = ban_item;
        if (std.mem.find(u8, file.text, banned)) |offset| {
            errors.addBanned(file, offset, banned, replacement);
        }
    }

    // Reminders:
    // Do use FIXME comments proactively while iterating on the code when you want to make sure
    // something is revisited before getting into the main branch.
    inline for (.{"FIXME"}) |banned| {
        if (std.mem.find(u8, file.text, banned)) |offset| {
            errors.addBannedReminder(file, offset, banned);
        }
    }
}

/// `anyerror` hides the actual errors a function can return. Keep source code
/// explicit by spelling out the concrete error set or a named union of concrete
/// error sets.
fn tidyBannedAnyerror(file: SourceFile, errors: *Errors) void {
    if (!std.mem.startsWith(u8, file.path, "src/")) return;

    const banned = "anyerror";
    var remaining: []const u8 = file.text;
    while (std.mem.find(u8, remaining, banned)) |index| {
        const offset = @intFromPtr(remaining.ptr) - @intFromPtr(file.text.ptr) + index;
        errors.addBanned(file, offset, banned, "an explicit error set");
        remaining = remaining[index + banned.len ..];
    }
}

const IdentifierCounter = struct {
    const file_identifier_count_max = 100_000;

    map: std.StringHashMapUnmanaged(struct { count: u32, offset: u32 }) = .{},

    pub fn init(gpa: Allocator) !IdentifierCounter {
        var counter: IdentifierCounter = .{};
        try counter.map.ensureTotalCapacity(gpa, file_identifier_count_max + 1);
        return counter;
    }

    pub fn deinit(counter: *IdentifierCounter, gpa: Allocator) void {
        counter.map.deinit(gpa);
        counter.* = undefined;
    }

    pub fn empty(counter: *const IdentifierCounter) bool {
        return counter.map.count() == 0;
    }

    pub fn clear(counter: *IdentifierCounter) void {
        counter.map.clearRetainingCapacity();
    }

    pub fn record(
        counter: *IdentifierCounter,
        tree: *const Ast,
        token_text: []const u8,
        token_offset: u32,
    ) void {
        const gop = counter.map.getOrPutAssumeCapacity(token_text);
        if (counter.map.count() > file_identifier_count_max) @panic("file too large");

        if (gop.found_existing) {
            // Count occurrences on a single line as one, as a special case for imports:
            // const foo = std.foo;
            const between_tokens_text = tree.source[gop.value_ptr.offset..token_offset];
            const same_line_occurrence = mem.findScalar(u8, between_tokens_text, '\n') == null;
            if (same_line_occurrence) return;
        }

        if (!gop.found_existing) gop.value_ptr.* = .{ .count = 0, .offset = 0 };
        gop.value_ptr.count += 1;
        gop.value_ptr.offset = token_offset;
    }

    pub fn get(counter: *const IdentifierCounter, token_text: []const u8) u32 {
        return counter.map.get(token_text).?.count;
    }
};

/// Detects unused constants and functions.
///
/// This is a one-side heuristic: there might be false negatives, but no false positives.
///
/// Current algorithm:
/// - Two passes.
/// - Pass 1: count how many times each identifier is mentioned in the file.
/// - Pass 2: warn about any unique identifier which is a non-public declaration.
///
/// At the moment, this is implemented using only the lexer, without looking at the AST, as that
/// seemed simpler.
fn tidyDeadDeclarations(
    file: SourceFile,
    tree: *const Ast,
    counter: *IdentifierCounter,
    errors: *Errors,
) void {
    assert(counter.empty());
    defer counter.clear();

    var identifier_start: ?Ast.ByteOffset = 0;
    const Phase = enum { fill, check };
    inline for ([_]Phase{ .fill, .check }) |phase| {
        next_token: for (
            tree.tokens.items(.tag),
            tree.tokens.items(.start),
            0..,
        ) |tag, start, index_usize| {
            const index: Ast.TokenIndex = @intCast(index_usize);
            const identifier_start_previous = identifier_start;
            identifier_start = if (tag == .identifier) start else null;

            const start_previous = identifier_start_previous orelse continue :next_token;
            const token_text = std.mem.trim(
                u8,
                tree.source[start_previous..start],
                &std.ascii.whitespace,
            );

            switch (phase) {
                .fill => counter.record(tree, token_text, start),
                .check => {
                    const usages = counter.get(token_text);
                    assert(usages >= 1);
                    if (usages == 1) {
                        if (tidyDeadDeclarationsIsPrivateDeclaration(tree, index - 1)) {
                            errors.addDeadDeclaration(file, token_text);
                        }
                    }
                },
            }
        }
    }
}

// Checks if the given identifier token refers to non-public declaration.
fn tidyDeadDeclarationsIsPrivateDeclaration(
    tree: *const Ast,
    token_index: Ast.TokenIndex,
) bool {
    assert(tree.tokens.items(.tag)[token_index] == .identifier);
    var declaration_keyword: ?std.zig.Token.Tag = null;
    var saw_extern = false;
    for (0..4) |context_offset| {
        const context_tag = if (token_index - context_offset < 1)
            .eof
        else
            tree.tokens.items(.tag)[token_index - context_offset - 1];

        if (declaration_keyword == null) {
            if (context_tag != .keyword_fn and context_tag != .keyword_const) return false;
            declaration_keyword = context_tag;
        } else {
            if (context_tag == .keyword_inline or context_tag == .keyword_noinline or context_tag == .string_literal) continue;
            if (context_tag == .keyword_extern) {
                saw_extern = true;
                continue;
            }
            // Public declaration can be used in a different file.
            if (context_tag == .keyword_pub or context_tag == .keyword_export) return false;
            // []const u8 or *const u8, not a declaration.
            if (context_tag == .r_bracket or context_tag == .asterisk) return false;
            // Extern fn declarations are FFI bindings called by external code.
            if (saw_extern and declaration_keyword == .keyword_fn) return false;
            return true;
        }
    } else unreachable;
}

fn tidyAst(
    file: SourceFile,
    tree: *const Ast,
    errors: *Errors,
) void {
    // Skip build files - they often have longer functions
    if (std.mem.eql(u8, file.path, "build.zig")) return;
    if (std.mem.endsWith(u8, file.path, "/build.zig")) return;

    const tags = tree.nodes.items(.tag);

    for (tags, 0..) |tag, node_usize| {
        const node: u32 = @intCast(node_usize);
        if (isBinOp(tag)) { // Forbid mixing bitops and arithmetics without parentheses.
            // In Zig 0.15, binary operations use node_and_node data layout
            const data = tree.nodeData(@fromBackingInt(@intCast(node)));
            const children = data.node_and_node;
            inline for (children) |child| {
                const child_tag = tags[@backingInt(child)];
                if ((isBinOpBitwise(tag) and isBinOpArithmetic(child_tag)) or
                    (isBinOpArithmetic(tag) and isBinOpBitwise(child_tag)))
                {
                    const token_opening = tree.nodeMainToken(@fromBackingInt(@intCast(node)));
                    const line_opening = tree.tokenLocation(0, token_opening).line;
                    errors.addAmbiguousPrecedence(file, line_opening);
                }
            }
        }
    }
}

/// Forbid inferred error set return types (`fn foo() !T`). Every fallible
/// compiler function must spell out its error set explicitly (e.g.
/// `Allocator.Error!T`), so the error cases are visible at the signature.
///
/// Build scripts and CI/dev tooling (`build.zig`, `src/build/`, `ci/`) are
/// exempt: they legitimately surface many non-OOM errors (file IO, process
/// spawn) and are not compilation stages.
///
/// Detection is operand-order robust: a function's return type node is examined,
/// and if the token immediately preceding it is `!`, the return type is a bare
/// inferred error union. An explicit `E!T` instead parses as an `error_union`
/// node whose first token is `E` (not `!`), so it is never flagged.
fn tidyInferredErrorUnion(file: SourceFile, tree: *const Ast, errors: *Errors) void {
    if (std.mem.eql(u8, file.path, "build.zig")) return;
    if (std.mem.endsWith(u8, file.path, "/build.zig")) return;
    if (std.mem.startsWith(u8, file.path, "src/build/")) return;
    if (std.mem.startsWith(u8, file.path, "ci/")) return;

    const token_tags = tree.tokens.items(.tag);
    const node_tags = tree.nodes.items(.tag);

    var buffer: [1]Ast.Node.Index = undefined;
    for (node_tags, 0..) |tag, node_usize| {
        // Each function is reached exactly once via its prototype node; a
        // `fn_decl` always wraps one of these, so we don't match `fn_decl`
        // here (that would double-count).
        if (tag != .fn_proto and tag != .fn_proto_multi and tag != .fn_proto_one and tag != .fn_proto_simple) continue;

        const node: Ast.Node.Index = @fromBackingInt(@intCast(node_usize));
        const fn_proto = tree.fullFnProto(&buffer, node) orelse continue;
        const return_type = fn_proto.ast.return_type.unwrap() orelse continue;

        const first_token = tree.firstToken(return_type);
        if (first_token == 0) continue;
        if (token_tags[first_token - 1] == .bang) {
            const line = tree.tokenLocation(0, first_token - 1).line;
            errors.addInferredErrorUnion(file, line);
        }
    }
}

fn isBinOp(tag: Ast.Node.Tag) bool {
    return isBinOpBitwise(tag) or isBinOpArithmetic(tag);
}

fn isBinOpBitwise(tag: Ast.Node.Tag) bool {
    return tag == .shl or tag == .shl_sat or tag == .shr or tag == .bit_xor or tag == .bit_or or tag == .bit_and;
}

fn isBinOpArithmetic(tag: Ast.Node.Tag) bool {
    return tag == .add or tag == .add_sat or tag == .add_wrap or
        tag == .sub or tag == .sub_sat or tag == .sub_wrap or
        tag == .mul or tag == .mul_sat or tag == .mul_wrap or
        tag == .div or tag == .mod;
}

/// Checks that each markdown document has exactly one h1.
///
/// There are two schools of thought regarding largest (`# War and Peace`)
/// headings in markdown. One school says that they are _section_ titles, so
/// you could have multiple #'s in the document. But another option is to
/// say that a single # signifies document _title_, and there should be only
/// one in a document.
///
/// We use markdown to create HTML, so # turns into h1. MDN recommends that
/// there's only a single h1 in a page:
///
/// <https://developer.mozilla.org/en-US/docs/Web/HTML/Element/Heading_Elements#avoid_using_multiple_h1_elements_on_one_page>
///
/// For this reason, we follow the second convention.
fn tidyMarkdownTitle(file: SourceFile, errors: *Errors) void {
    // Skip directories with different conventions
    const skip_paths: []const []const u8 = &.{
        "test/snapshots/", // Snapshot files are generated
        "design/", // Design docs may have different structure
        "www/", // Website content
    };
    for (skip_paths) |skip_path| {
        if (std.mem.find(u8, file.path, skip_path) != null) return;
    }

    var fenced_block = false; // Avoid interpreting `# ` shell comments as titles.
    var heading_count: u32 = 0;
    var line_count: u32 = 0;
    var it = std.mem.splitScalar(u8, file.text, '\n');
    while (it.next()) |line| {
        line_count += 1;
        if (mem.startsWith(u8, line, "```")) fenced_block = !fenced_block;
        if (!fenced_block and mem.startsWith(u8, line, "# ")) heading_count += 1;
    }
    // Handle unclosed fenced blocks gracefully
    switch (heading_count) {
        // No need for a title for a short note.
        0 => if (line_count > 2) errors.addInvalidMarkdownTitle(file),
        1 => {},
        else => errors.addInvalidMarkdownTitle(file),
    }
}

// Zig's lazy compilation model makes it too easy to forget to include a file into the build --- if
// nothing imports a file, compiler just doesn't see it and can't flag it as unused.
//
// DeadFilesDetector implements textual detection of unused files by scanning for
// import statements and build-registered Zig roots. This gives false negatives
// for unreachable cycles of files, as well as for identically-named files, but
// it should be good enough in practice.
const DeadFilesDetector = struct {
    const FileName = [64]u8;
    const FileState = struct {
        import_count: u32,
        definition_count: u32,
        is_src: bool,
    };
    const FileMap = std.array_hash_map.Auto(FileName, FileState);

    files: FileMap,

    fn init(_: Allocator) DeadFilesDetector {
        return .{ .files = FileMap.empty };
    }

    fn deinit(detector: *DeadFilesDetector, gpa: Allocator) void {
        detector.files.deinit(gpa);
    }

    fn visit(detector: *DeadFilesDetector, gpa: Allocator, file: SourceFile) Allocator.Error!void {
        assert(file.hasExtension(".zig"));

        const is_test_file = std.mem.startsWith(u8, file.path, "test/");

        // Track src/ and test/ definitions so imported test helpers are
        // recognized as tracked files. Only src/ files are later checked for
        // dead-file status.
        const is_src_file = std.mem.startsWith(u8, file.path, "src/");
        if (is_src_file or is_test_file) {
            const state = try detector.fileState(gpa, file.path);
            state.definition_count += 1;
            state.is_src = is_src_file;
        }

        // Only scan src/, test/, and build files for imports
        const should_scan = is_src_file or
            is_test_file or
            std.mem.eql(u8, file.path, "build.zig") or
            std.mem.startsWith(u8, file.path, "ci/");
        if (!should_scan) return;

        try detector.recordQuotedZigPaths(gpa, file.path, file.text, "@import(\"", false);
        try detector.recordQuotedZigPaths(gpa, file.path, file.text, "b.path(\"", true);
        // The build scripts also name source roots as plain repository paths:
        // the module table's `.root = "src/..."` entries and the paths
        // build.zig passes to its helpers.
        if (std.mem.eql(u8, file.path, "build.zig") or std.mem.eql(u8, file.path, "src/build/modules.zig")) {
            try detector.recordRepoPathLiterals(gpa, file.path, file.text);
        }
    }

    /// Record each string literal in `text` that is a repository path to a
    /// Zig file under src/ or test/.
    fn recordRepoPathLiterals(detector: *DeadFilesDetector, gpa: Allocator, file_path: []const u8, text: []const u8) Allocator.Error!void {
        var rest: []const u8 = text;
        for (0..16384) |_| {
            const open = std.mem.indexOfScalar(u8, rest, '"') orelse return;
            rest = rest[open + 1 ..];
            const close = std.mem.indexOfScalar(u8, rest, '"') orelse return;
            const literal = rest[0..close];
            rest = rest[close + 1 ..];
            if (!std.mem.endsWith(u8, literal, ".zig")) continue;
            if (!std.mem.startsWith(u8, literal, "src/") and !std.mem.startsWith(u8, literal, "test/")) continue;
            // A format string such as "src/fuzz-{s}.zig" names no single file.
            const is_path = for (literal) |byte| {
                if (!std.ascii.isAlphanumeric(byte) and byte != '_' and byte != '-' and byte != '.' and byte != '/') break false;
            } else true;
            if (!is_path) continue;
            (try detector.fileState(gpa, literal)).import_count += 1;
        } else {
            std.debug.panic("file with too many string literals: {s}", .{file_path});
        }
    }

    fn finish(detector: *DeadFilesDetector, errors: *Errors) void {
        defer detector.files.clearRetainingCapacity();

        for (detector.files.keys(), detector.files.values()) |name, state| {
            if (state.definition_count == 0) {
                errors.addFileUntracked(std.mem.trimEnd(u8, &name, "\x00"));
            }
            if (state.is_src and state.import_count == 0 and !isEntryPoint(name)) {
                errors.addFileDead(std.mem.trimEnd(u8, &name, "\x00"));
            }
        }
    }

    fn fileState(detector: *DeadFilesDetector, gpa: Allocator, path: []const u8) !*FileState {
        const gop = try detector.files.getOrPut(gpa, pathToName(path));
        if (!gop.found_existing) gop.value_ptr.* = .{ .import_count = 0, .definition_count = 0, .is_src = false };
        return gop.value_ptr;
    }

    fn recordQuotedZigPaths(
        detector: *DeadFilesDetector,
        gpa: Allocator,
        file_path: []const u8,
        text: []const u8,
        marker: []const u8,
        require_repo_path: bool,
    ) Allocator.Error!void {
        var rest: []const u8 = text;
        for (0..4096) |_| {
            const result = cut(rest, marker) orelse break;
            rest = result[1];
            const result2 = cut(rest, "\")") orelse break;
            const path = result2[0];
            rest = result2[1];
            if (!std.mem.endsWith(u8, path, ".zig")) continue;
            if (std.mem.eql(u8, path, "roc_platform_abi.zig")) {
                // Glue runtime hosts import this generated ABI file from an
                // isolated work directory after `roc glue` writes it.
                continue;
            }
            if (!require_repo_path and
                std.mem.eql(u8, file_path, "src/machine_code_shim/compiler_rt.zig") and
                std.mem.startsWith(u8, path, "compiler_rt/"))
            {
                // The private runtime root is copied beside the toolchain's
                // compiler-rt sources by build.zig. Those imports belong to
                // the installed Zig toolchain, not this repository.
                continue;
            }
            if (require_repo_path and
                !std.mem.startsWith(u8, path, "src/") and
                !std.mem.startsWith(u8, path, "test/"))
            {
                continue;
            }
            (try detector.fileState(gpa, path)).import_count += 1;
        } else {
            std.debug.panic("file with too many quoted Zig paths: {s}", .{file_path});
        }
    }

    fn pathToName(path: []const u8) FileName {
        assert(std.mem.endsWith(u8, path, ".zig"));
        const basename = std.fs.path.basename(path);
        var file_name: FileName = @splat(0);
        assert(basename.len <= file_name.len);
        @memcpy(file_name[0..basename.len], basename);
        return file_name;
    }

    fn isEntryPoint(file: FileName) bool {
        // Entry points in src/ that are invoked directly (not via @import)
        const entry_points: []const []const u8 = &.{
            "main.zig", // CLI, playground_wasm, interpreter_shim, etc.
            "static_lib.zig", // Builtins static library
            "shim_io.zig", // Minimal std.Io impl for shims, and the shared page_size_max; imported as named module via build.zig
            "tracy.zig", // Profiler module (added via b.addModule)
            "tracy_stub.zig", // No-op tracy stub for standalone static library builds (added via b.addModule)
            "watch.zig", // File watcher entry point
            "fx_platform_test.zig", // FX platform tests
            "glue_test.zig", // Glue generation tests
            "host.zig", // Glue platform host
            "roc_subcommands.zig", // CLI subcommand tests
            "echo_tests.zig", // Echo platform (headerless app) tests
            "test_runner.zig", // Test runner executable
            "llvm_evaluator.zig", // LLVM evaluator executable
            "darwin_compat.zig", // Compiled to .o by build.zig for macOS linking
            "echo.zig", // Echo platform WASM entry point
            "echo_native.zig", // Echo platform native debug binary (zig build run-echo)
            "parallel_cli_runner.zig", // Parallel CLI test runner executable
            "test_harness.zig", // Shared test harness (added via b.addModule)
            "test_env_pkg.zig", // Typed CIR package root used via build root_source_file
            "module_env_serialization_test_root.zig", // Serialization suite root used via build root_source_file
            "mono_emit_test_root.zig", // Mono emit suite root used via build root_source_file
            "builtin_doc_tests.zig", // Builtin.roc doc code-block tests (added via b.path in build.zig)
        };
        for (entry_points) |entry_point| {
            if (std.mem.startsWith(u8, &file, entry_point)) return true;
        }
        return false;
    }
};

test "dead files detector distinguishes private toolchain imports from repository files" {
    const gpa = std.testing.allocator;
    var detector = DeadFilesDetector.init(gpa);
    defer detector.deinit(gpa);

    try detector.visit(gpa, .{
        .path = "src/machine_code_shim/compiler_rt.zig",
        .text = "const int = @import(\"compiler_rt/int.zig\");\n" ++
            "const helper = @import(\"helper.zig\");\n",
    });
    try std.testing.expect(!detector.files.contains(DeadFilesDetector.pathToName("int.zig")));
    const helper = detector.files.get(DeadFilesDetector.pathToName("helper.zig")).?;
    try std.testing.expectEqual(@as(u32, 1), helper.import_count);
    try std.testing.expectEqual(@as(u32, 0), helper.definition_count);

    try detector.visit(gpa, .{
        .path = "src/other.zig",
        .text = "const int = @import(\"compiler_rt/int.zig\");\n",
    });
    const int = detector.files.get(DeadFilesDetector.pathToName("int.zig")).?;
    try std.testing.expectEqual(@as(u32, 1), int.import_count);
    try std.testing.expectEqual(@as(u32, 0), int.definition_count);
}

test "dead declarations count pub noinline functions as public" {
    const gpa = std.testing.allocator;
    const cases = [_]struct { source: [:0]const u8, private: bool }{
        .{ .source = "pub noinline fn f() void {}\n", .private = false },
        .{ .source = "noinline fn f() void {}\n", .private = true },
        .{ .source = "pub inline fn f() void {}\n", .private = false },
    };
    for (cases) |case| {
        var tree = try Ast.parse(gpa, case.source, .{ .mode = .zig });
        defer tree.deinit(gpa);
        const name = for (tree.tokens.items(.tag), 0..) |tag, index| {
            if (tag == .identifier) break @as(Ast.TokenIndex, @intCast(index));
        } else unreachable;
        try std.testing.expectEqual(case.private, tidyDeadDeclarationsIsPrivateDeclaration(&tree, name));
    }
}

/// Lists all files in the repository.
///
/// Prefers `git ls-files` (matching CI, which runs in a git checkout). Falls
/// back to `jj file list` so the check also runs in a non-colocated jj
/// workspace, where there is no `.git` for git to use.
fn listFilePaths(allocator: Allocator, io: std.Io) ![][]const u8 {
    var result: std.ArrayList([]const u8) = .empty;
    errdefer {
        for (result.items) |path| {
            allocator.free(path);
        }
        result.deinit(allocator);
    }

    // git ls-files -z: null-separated, exact CI behavior.
    if (try runForStdout(allocator, io, &.{ "git", "ls-files", "-z" })) |stdout| {
        defer allocator.free(stdout);
        try appendListedPaths(allocator, &result, stdout, 0);
        return result.toOwnedSlice(allocator);
    }

    // Fall back to jj for a non-colocated jj workspace: newline-separated.
    if (try runForStdout(allocator, io, &.{ "jj", "file", "list" })) |stdout| {
        defer allocator.free(stdout);
        try appendListedPaths(allocator, &result, stdout, '\n');
        return result.toOwnedSlice(allocator);
    }

    return error.GitFailed;
}

/// Runs `argv`, returning its stdout on success (caller owns it) or null if the
/// command is missing or exits non-zero. Only allocation failures propagate.
fn runForStdout(allocator: Allocator, io: std.Io, argv: []const []const u8) !?[]u8 {
    const run_result = std.process.run(allocator, io, .{ .argv = argv }) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.Timeout,
        error.ConcurrencyUnavailable,
        error.Canceled,
        error.InputOutput,
        error.SystemResources,
        error.IsDir,
        error.ConnectionResetByPeer,
        error.NotOpenForReading,
        error.SocketUnconnected,
        error.WouldBlock,
        error.AccessDenied,
        error.LockViolation,
        error.Unexpected,
        error.FileTooBig,
        error.NoSpaceLeft,
        error.DeviceBusy,
        error.PermissionDenied,
        error.NoDevice,
        error.FileBusy,
        error.ProcessFdQuotaExceeded,
        error.SystemFdQuotaExceeded,
        error.PathAlreadyExists,
        error.SymLinkLoop,
        error.FileNotFound,
        error.NotDir,
        error.ReadOnlyFileSystem,
        error.NetworkNotFound,
        error.NameTooLong,
        error.BadPathName,
        error.PipeBusy,
        error.AntivirusInterference,
        error.FileLocksUnsupported,
        error.OperationUnsupported,
        error.FileSystem,
        error.UnrecognizedVolume,
        error.InvalidWtf8,
        error.InvalidExe,
        error.InvalidBatchScriptArg,
        error.ResourceLimitReached,
        error.InvalidUserId,
        error.InvalidProcessGroupId,
        error.InvalidName,
        error.ProcessAlreadyExec,
        error.StreamTooLong,
        => return null, // command not found / failed to spawn
    };
    defer allocator.free(run_result.stderr);
    if (run_result.term != .exited or run_result.term.exited != 0) {
        allocator.free(run_result.stdout);
        return null;
    }
    return run_result.stdout;
}

/// Splits `output` on `separator` and appends each non-skipped path to `result`.
fn appendListedPaths(allocator: Allocator, result: *std.ArrayList([]const u8), output: []const u8, separator: u8) !void {
    var lines = std.mem.splitScalar(u8, output, separator);
    while (lines.next()) |line| {
        if (line.len == 0) continue;
        if (shouldSkipListedFile(line)) continue;
        try result.append(allocator, try allocator.dupe(u8, line));
    }
}

fn shouldSkipTopLevelDir(path: []const u8) bool {
    const skip_dirs: []const []const u8 = &.{
        ".git",
        ".tmp",
        ".venv",
        ".zig-cache",
        "kcov-output",
        "target",
        "vendor",
        "zig-out",
    };
    for (skip_dirs) |dir| {
        if (isPathInTopLevelDir(path, dir)) return true;
    }
    return false;
}

fn shouldSkipListedFile(path: []const u8) bool {
    if (std.mem.eql(u8, path, ".git")) return true;
    if (std.mem.eql(u8, path, "profile.json")) return true;
    if (shouldSkipTopLevelDir(path)) return true;
    if (hasPathComponent(path, "zig-out")) return true;

    // Skip binary files entirely - they shouldn't be read into the buffer.
    for (binary_extensions) |ext| {
        if (std.mem.endsWith(u8, path, ext)) return true;
    }
    return false;
}

fn isPathInTopLevelDir(path: []const u8, dir: []const u8) bool {
    if (std.mem.eql(u8, path, dir)) return true;
    return std.mem.startsWith(u8, path, dir) and
        path.len > dir.len and
        path[dir.len] == '/';
}

fn hasPathComponent(path: []const u8, component: []const u8) bool {
    var parts = std.mem.splitScalar(u8, path, '/');
    while (parts.next()) |part| {
        if (std.mem.eql(u8, part, component)) return true;
    }
    return false;
}

/// Splits a string at the first occurrence of a delimiter.
/// Returns null if delimiter is not found.
fn cut(str: []const u8, delimiter: []const u8) ?struct { []const u8, []const u8 } {
    const index = std.mem.find(u8, str, delimiter) orelse return null;
    return .{ str[0..index], str[index + delimiter.len ..] };
}

// test/echo/all_syntax_test.roc is the language's all-syntax example, so it
// must not contain TODO notes; unimplemented syntax is tracked in issues.
test "all-syntax example contains no TODO notes" {
    const path = "test/echo/all_syntax_test.roc";
    const text = try std.Io.Dir.cwd().readFileAlloc(std.testing.io, path, std.testing.allocator, .limited(1024 * 1024));
    defer std.testing.allocator.free(text);

    var line_number: usize = 0;
    var lines = std.mem.splitScalar(u8, text, '\n');
    while (lines.next()) |line| {
        line_number += 1;
        if (std.mem.find(u8, line, "TODO") != null) {
            std.debug.print("{s}:{d}: {s}\n", .{ path, line_number, line });
            return error.TodoInAllSyntaxExample;
        }
    }
}

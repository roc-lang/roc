//! Check that docs/supported-systems.md states the requirements the compiler and
//! its targets are really built with.
//!
//! The operating system minimums, CPU requirements and target names on that page
//! come from `src/target/mod.zig` and from the versions Zig builds for. This
//! renders each of them the way the page words it, and fails when the page says
//! something else or leaves out a target.
const std = @import("std");
const builtin = @import("builtin");
const roc_target = @import("roc_target");

const Allocator = std.mem.Allocator;
const FeatureSet = std.Target.Cpu.Feature.Set;
const RocTarget = roc_target.RocTarget;

const page_path = "docs/supported-systems.md";

const compiler_section = "## Running the Compiler";
const programs_section = "## Running Programs Built with Roc";
const cpu_section = "### CPU Levels";
const build_section = "## Building the Compiler";

/// Check the page in the current directory's repository.
pub fn main(init: std.process.Init) !void {
    var arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var buffer: [4096]u8 = undefined;
    var output = std.Io.File.stderr().writer(init.io, &buffer);

    const page = try std.Io.Dir.cwd().readFileAlloc(init.io, page_path, gpa, .unlimited);
    const problems = try check(gpa, &output.interface, page);
    if (problems != 0) try output.interface.print(
        "\nUpdate {s} in the same change as the requirement it describes.\n",
        .{page_path},
    );
    try output.interface.flush();
    if (problems != 0) std.process.exit(1);
}

/// One row of a Markdown table on the page.
const Row = struct {
    section: []const u8,
    line: usize,
    cells: []const []const u8,
};

const Checker = struct {
    gpa: Allocator,
    out: *std.Io.Writer,
    page: []const u8,
    rows: []const Row,
    problems: usize = 0,

    fn report(self: *Checker, comptime format: []const u8, args: anytype) !void {
        self.problems += 1;
        try self.out.print("{s}" ++ format ++ "\n", .{page_path} ++ args);
    }

    /// Require a cell to say `expected`, optionally followed by punctuation and
    /// an explanation, such as examples of the CPUs a requirement includes.
    fn expectCell(self: *Checker, section: []const u8, key: []const u8, column: usize, expected: []const u8) !void {
        for (self.rows) |row| {
            if (!std.mem.eql(u8, row.section, section) or !std.mem.eql(u8, row.cells[0], key)) continue;
            if (column < row.cells.len and statesRequirement(row.cells[column], expected)) return;
            const actual = if (column < row.cells.len) row.cells[column] else "";
            return self.report(":{d}: the requirement for {s} is \"{s}\", but this row says \"{s}\"", .{ row.line, key, expected, actual });
        }
        return self.report(": \"{s}\" has no row for {s}, whose requirement is \"{s}\"", .{ section, key, expected });
    }

    /// Require a section's prose to contain `expected`, however it is wrapped.
    fn expectText(self: *Checker, section: []const u8, expected: []const u8) !void {
        var body: std.ArrayList(u8) = .empty;
        defer body.deinit(self.gpa);
        var current: []const u8 = "";
        var lines = std.mem.splitScalar(u8, self.page, '\n');
        while (lines.next()) |line| {
            if (std.mem.startsWith(u8, line, "#")) current = line;
            if (!std.mem.eql(u8, current, section)) continue;
            try body.appendSlice(self.gpa, line);
            try body.append(self.gpa, ' ');
        }
        if (std.mem.find(u8, body.items, expected) == null) {
            try self.report(": \"{s}\" does not say \"{s}\"", .{ section, expected });
        }
    }

    /// The row of the programs table that lists `target`, which must be unique.
    fn expectListedOnce(self: *Checker, target: RocTarget) !void {
        const name = try std.fmt.allocPrint(self.gpa, "`{s}`", .{@tagName(target)});
        defer self.gpa.free(name);
        var count: usize = 0;
        for (self.rows) |row| {
            if (!std.mem.eql(u8, row.section, programs_section)) continue;
            count += std.mem.count(u8, row.cells[0], name);
        }
        if (count != 1) try self.report(": \"{s}\" lists the {s} target {d} times instead of once", .{ programs_section, @tagName(target), count });
    }
};

fn statesRequirement(cell: []const u8, expected: []const u8) bool {
    if (!std.mem.startsWith(u8, cell, expected)) return false;
    if (cell.len == expected.len) return true;
    return switch (cell[expected.len]) {
        ':', ',' => true,
        ' ' => std.mem.startsWith(u8, cell[expected.len..], " or later"),
        else => false,
    };
}

/// Write every way `page` disagrees with the code to `out`, and count them.
fn check(gpa: Allocator, out: *std.Io.Writer, page: []const u8) !usize {
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    const allocator = arena.allocator();

    var checker: Checker = .{
        .gpa = allocator,
        .out = out,
        .page = page,
        .rows = try parseRows(allocator, page),
    };

    const compiler_macos = try macosText(allocator, roc_target.compiler_host.macos_min);
    const program_macos = try macosText(allocator, roc_target.macos_deployment.semantic_version);
    try checker.expectText("# Supported Systems", try std.fmt.allocPrint(
        allocator,
        "the compiler needs {s}, but the programs it builds run on {s}",
        .{ compiler_macos, program_macos },
    ));

    // The compiler is built for Zig's default range of Linux and Windows
    // versions, and for the macOS version `build.zig` takes from `compiler_host`.
    const compiler_hosts = [_]struct { name: []const u8, arch: std.Target.Cpu.Arch, os: std.Target.Os.Tag }{
        .{ .name = "Linux x86-64", .arch = .x86_64, .os = .linux },
        .{ .name = "Linux arm64", .arch = .aarch64, .os = .linux },
        .{ .name = "macOS on Apple Silicon", .arch = .aarch64, .os = .macos },
        .{ .name = "macOS on Intel", .arch = .x86_64, .os = .macos },
        .{ .name = "Windows x86-64", .arch = .x86_64, .os = .windows },
    };
    for (compiler_hosts) |host| {
        const version = switch (roc_target.classifyOs(host.os)) {
            .macos => compiler_macos,
            .linux => try linuxText(allocator, host.arch),
            .windows => windowsText(host.arch),
            .freebsd, .openbsd, .netbsd, .other => return error.UnnamedCompilerHost,
        };
        try checker.expectCell(compiler_section, host.name, 1, version);
        if (host.os == .macos) continue;
        const features = roc_target.compiler_host.requiredCpuFeatures(host.arch);
        try checker.expectCell(compiler_section, host.name, 2, try cpuText(allocator, host.arch, features));
    }

    for (std.enums.values(RocTarget)) |target| {
        // A `v1` target runs on the systems its twin's row gives.
        if (target.cpuLevel() == .default) try checker.expectListedOnce(target);
        // `roc` rejects every build for 32-bit Arm, so it has no CPU level.
        if (roc_target.classifyCpuArch(target.toCpuArch()) == .arm) continue;
        const cpu = if (target == .arm64mac)
            "any Apple Silicon Mac"
        else
            try cpuText(allocator, target.toCpuArch(), target.requiredRuntimeCpuFeatures());
        try checker.expectCell(cpu_section, cpuRowName(target), 1, cpu);
    }
    try checker.expectCell(programs_section, "`x64mac`, `arm64mac`", 1, program_macos);
    const program_windows = windowsText(.x86_64);
    try checker.expectCell(programs_section, "`x64win`, `arm64win`", 1, program_windows);
    try checker.expectCell(programs_section, "`x64mingw`, `arm64mingw`", 1, program_windows);

    try checker.expectText(build_section, "You need Zig " ++ builtin.zig_version_string ++ ",");

    return checker.problems;
}

fn parseRows(allocator: Allocator, page: []const u8) ![]const Row {
    var rows: std.ArrayList(Row) = .empty;
    var section: []const u8 = "";
    var number: usize = 0;
    var lines = std.mem.splitScalar(u8, page, '\n');
    while (lines.next()) |line| {
        number += 1;
        if (std.mem.startsWith(u8, line, "#")) section = line;
        if (!std.mem.startsWith(u8, line, "|")) continue;
        var cells: std.ArrayList([]const u8) = .empty;
        var parts = std.mem.splitScalar(u8, std.mem.trim(u8, line, "| "), '|');
        while (parts.next()) |part| try cells.append(allocator, std.mem.trim(u8, part, " "));
        try rows.append(allocator, .{ .section = section, .line = number, .cells = cells.items });
    }
    return rows.items;
}

/// The row of the CPU levels table that covers `target`.
fn cpuRowName(target: RocTarget) []const u8 {
    if (target == .arm64mac) return "`arm64mac`";
    return switch (roc_target.classifyCpuArch(target.toCpuArch())) {
        .x86_64 => if (target.cpuLevel() == .v1) "`x64v1*`" else "`x64*`",
        .aarch64, .aarch64_be => if (target.cpuLevel() == .v1) "`arm64v1*`" else "`arm64*`",
        .wasm32 => if (target.cpuLevel() == .v1) "`wasm32v1`" else "`wasm32`",
        .arm, .other => unreachable, // check skips 32-bit Arm, and no Roc target has any other architecture
    };
}

fn macosText(allocator: Allocator, version: std.SemanticVersion) ![]const u8 {
    if (version.minor == 0) return std.fmt.allocPrint(allocator, "macOS {d}", .{version.major});
    return std.fmt.allocPrint(allocator, "macOS {d}.{d}", .{ version.major, version.minor });
}

fn linuxText(allocator: Allocator, arch: std.Target.Cpu.Arch) ![]const u8 {
    const min = std.Target.Os.Tag.linux.defaultVersionRange(arch, .musl).version_range.linux.range.min;
    return std.fmt.allocPrint(allocator, "kernel {d}.{d}", .{ min.major, min.minor });
}

fn windowsText(arch: std.Target.Cpu.Arch) []const u8 {
    const min = std.Target.Os.Tag.windows.defaultVersionRange(arch, .gnu).version_range.windows.min;
    return if (min == .win10) "Windows 10" else @tagName(min);
}

/// How the page names each CPU feature a requirement can include. Features that
/// others imply are left out, and a requirement with no name here is an error.
const FeatureName = struct { bit: std.Target.Cpu.Feature.Set.Index, name: []const u8 };

const x86_names = [_]FeatureName{
    .{ .bit = @backingInt(std.Target.x86.Feature.aes), .name = "AES-NI" },
    .{ .bit = @backingInt(std.Target.x86.Feature.pclmul), .name = "PCLMULQDQ" },
};
const aarch64_names = [_]FeatureName{
    .{ .bit = @backingInt(std.Target.aarch64.Feature.aes), .name = "AES" },
    .{ .bit = @backingInt(std.Target.aarch64.Feature.sha2), .name = "SHA-256" },
    .{ .bit = @backingInt(std.Target.aarch64.Feature.dotprod), .name = "DotProd" },
};
const wasm_names = [_]FeatureName{
    .{ .bit = @backingInt(std.Target.wasm.Feature.simd128), .name = "128-bit SIMD" },
};

/// The instructions the x86-64-v3 psABI level adds to the baseline.
const x86_64_v3_isa = [_]std.Target.x86.Feature{
    .cx16, .sahf, .sse4_2, .popcnt, .avx2, .bmi, .bmi2, .f16c, .fma, .lzcnt, .movbe, .xsave,
};

/// Word a requirement of `features` above `arch`'s baseline the way the page does.
fn cpuText(allocator: Allocator, arch: std.Target.Cpu.Arch, features: FeatureSet) ![]const u8 {
    const class = roc_target.classifyCpuArch(arch);
    if (features.isEmpty()) return switch (class) {
        .x86_64 => "any x86-64 CPU",
        .aarch64 => "any Armv8.0-A CPU",
        .wasm32 => "any WebAssembly 1.0 engine",
        .aarch64_be, .arm, .other => error.UnnamedArchitecture,
    };

    var names: std.ArrayList([]const u8) = .empty;
    var unnamed = features;
    unnamed.populateDependencies(arch.allFeaturesList());

    if (class == .x86_64) {
        var v3 = FeatureSet.empty;
        for (x86_64_v3_isa) |feature| v3.addFeature(@backingInt(feature));
        v3.populateDependencies(arch.allFeaturesList());
        if (unnamed.isSuperSetOf(v3)) {
            try names.append(allocator, "x86-64-v3");
            unnamed.removeFeatureSet(v3);
        }
    }

    const feature_names: []const FeatureName = switch (class) {
        .x86_64 => &x86_names,
        .aarch64 => &aarch64_names,
        .wasm32 => &wasm_names,
        .aarch64_be, .arm, .other => return error.UnnamedArchitecture,
    };
    for (feature_names) |named| {
        if (!unnamed.isEnabled(named.bit)) continue;
        try names.append(allocator, named.name);
        var covered = FeatureSet.empty;
        covered.addFeature(named.bit);
        covered.populateDependencies(arch.allFeaturesList());
        // The named features imply overlapping sets, so each removes only what
        // no later name depends on, which is everything but the names.
        for (feature_names) |other| {
            if (other.bit != named.bit) covered.removeFeature(other.bit);
        }
        unnamed.removeFeatureSet(covered);
    }
    if (!unnamed.isEmpty()) return error.UnnamedCpuFeature;

    const list = try joinNames(allocator, names.items);
    return switch (class) {
        .x86_64 => list,
        .aarch64 => std.fmt.allocPrint(allocator, "Armv8.0-A with {s}", .{list}),
        .wasm32 => std.fmt.allocPrint(allocator, "an engine with {s}", .{list}),
        .aarch64_be, .arm, .other => error.UnnamedArchitecture,
    };
}

fn joinNames(allocator: Allocator, names: []const []const u8) ![]const u8 {
    var joined: std.ArrayList(u8) = .empty;
    for (names, 0..) |name, i| {
        if (i > 0) try joined.appendSlice(allocator, if (names.len > 2) ", " else " ");
        if (i > 0 and i == names.len - 1) try joined.appendSlice(allocator, "and ");
        try joined.appendSlice(allocator, name);
    }
    return joined.items;
}

test "CPU requirements are worded from the features each target is built with" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const expected = [_]struct { RocTarget, []const u8 }{
        .{ .x64musl, "x86-64-v3, AES-NI, and PCLMULQDQ" },
        .{ .x64v1musl, "any x86-64 CPU" },
        .{ .arm64musl, "Armv8.0-A with AES, SHA-256, and DotProd" },
        .{ .arm64v1musl, "any Armv8.0-A CPU" },
        .{ .wasm32, "an engine with 128-bit SIMD" },
        .{ .wasm32v1, "any WebAssembly 1.0 engine" },
    };
    for (expected) |entry| {
        const target, const text = entry;
        try std.testing.expectEqualStrings(text, try cpuText(arena.allocator(), target.toCpuArch(), target.requiredRuntimeCpuFeatures()));
    }
}

test "a CPU requirement the page has no words for is an error" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    var features = RocTarget.arm64musl.requiredRuntimeCpuFeatures();
    features.addFeature(@backingInt(std.Target.aarch64.Feature.sve2));
    try std.testing.expectError(error.UnnamedCpuFeature, cpuText(arena.allocator(), .aarch64, features));

    // Part of the x86-64-v3 level does not earn the level's name.
    var partial = FeatureSet.empty;
    partial.addFeature(@backingInt(std.Target.x86.Feature.avx2));
    try std.testing.expectError(error.UnnamedCpuFeature, cpuText(arena.allocator(), .x86_64, partial));
}

test "a cell states a requirement only when it says all of it" {
    try std.testing.expect(statesRequirement("macOS 11 or later", "macOS 11"));
    try std.testing.expect(statesRequirement("any Armv8.0-A CPU, including the Raspberry Pi 4", "any Armv8.0-A CPU"));
    try std.testing.expect(!statesRequirement("macOS 11.3 or later", "macOS 11"));
    try std.testing.expect(!statesRequirement("macOS 115", "macOS 11"));
    try std.testing.expect(!statesRequirement("Armv8.0-A with SHA-256 and AES", "Armv8.0-A with SHA-256"));
}

test "a stale requirement is reported on its line and a missing one on its section" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    var output = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer output.deinit();
    const page =
        \\## Running the Compiler
        \\
        \\| System | Minimum version |
        \\| --- | --- |
        \\| Linux | kernel 4.4 |
        \\
    ;
    var checker: Checker = .{
        .gpa = arena.allocator(),
        .out = &output.writer,
        .page = page,
        .rows = try parseRows(arena.allocator(), page),
    };
    try checker.expectCell(compiler_section, "Linux", 1, "kernel 5.10");
    try checker.expectCell(compiler_section, "Windows", 1, "Windows 10");
    try checker.expectListedOnce(.x64musl);
    try std.testing.expectEqual(@as(usize, 3), checker.problems);
    try std.testing.expectEqualStrings(
        \\docs/supported-systems.md:5: the requirement for Linux is "kernel 5.10", but this row says "kernel 4.4"
        \\docs/supported-systems.md: "## Running the Compiler" has no row for Windows, whose requirement is "Windows 10"
        \\docs/supported-systems.md: "## Running Programs Built with Roc" lists the x64musl target 0 times instead of once
        \\
    , output.written());
}

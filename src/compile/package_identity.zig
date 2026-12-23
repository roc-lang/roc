//! Package identity construction for shared caches and cross-artifact nominal identity.
//!
//! Package identity is derived from the package's own provenance: a resolved URL,
//! a canonical local root path, or one of the compiler-synthesized roots whose
//! filesystem path is intentionally ephemeral. A local path that cannot be
//! resolved on disk (missing file, editor-overlay-only file) falls back to its
//! lexically normalized form so identity derivation never fails a build; later
//! stages own the file-not-found diagnostics.

const std = @import("std");
const base = @import("base");
const CoreCtx = @import("ctx").CoreCtx;
const package_resolution = @import("package_resolution.zig");
const compiler_platforms = @import("compiler_platforms.zig");

const Allocator = std.mem.Allocator;

/// Identity for compiler-synthesized default-app roots, whose staged temp-dir
/// paths are ephemeral and must not reach cache keys or nominal identity.
pub const synthetic_app_identity = "app";

/// Identity for compiler-synthesized default platforms (see
/// `synthetic_app_identity` for why a path identity would be wrong).
pub const synthetic_platform_identity = "pf";

/// Identity derivation allocates; unresolvable local paths fall back to their
/// logical form instead of erroring, so allocation failure is the only error.
pub const PackageIdentityError = Allocator.Error;

/// Where a package came from, which is the sole input to its identity.
pub const PackageProvenance = union(enum) {
    /// A resolved package URL.
    url: []const u8,
    /// A local package root path, canonicalized (symlinks resolved via
    /// realpath) before use. When realpath cannot resolve the path—the
    /// file does not exist on disk yet, as with a typo'd package path that
    /// gets its file-not-found diagnostic later, or an editor buffer that
    /// has never been saved—the identity is the lexically normalized path
    /// (`.` and `..` segments folded, no filesystem access).
    local_path: []const u8,
    /// Compiler-synthesized default-app root.
    synthetic_app,
    /// Compiler-synthesized default platform.
    synthetic_platform,
    /// Compiler-owned platform source embedded in this compiler build.
    compiler_owned_platform: compiler_platforms.CompilerOwnedPlatform,
};

/// Derive the stable identity string for one package. URL packages key by the
/// resolved URL verbatim; local packages key by canonical root path (falling
/// back to the lexically normalized path when the file has no on-disk
/// resolution); compiler-synthesized roots use the explicit synthetic
/// identities. The caller owns the returned string.
pub fn packageIdentityFor(
    allocator: Allocator,
    filesystem: CoreCtx,
    provenance: PackageProvenance,
) PackageIdentityError![]u8 {
    return switch (provenance) {
        .url => |url| try allocator.dupe(u8, url),
        .local_path => |path| try canonicalOrLogicalPath(filesystem, path, allocator),
        .synthetic_app => try allocator.dupe(u8, synthetic_app_identity),
        .synthetic_platform => try allocator.dupe(u8, synthetic_platform_identity),
        .compiler_owned_platform => |platform| try allocator.dupe(u8, compiler_platforms.identity(platform)),
    };
}

fn canonicalOrLogicalPath(
    filesystem: CoreCtx,
    path: []const u8,
    allocator: Allocator,
) Allocator.Error![]u8 {
    const canonical = filesystem.canonicalize(path, allocator) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        // A path with no on-disk resolution still needs a deterministic
        // identity, and a missing file must not fail the build at identity
        // time: registration proceeds so parsing renders the proper
        // file-not-found diagnostic, and editor overlays serve files that
        // exist only in memory. The lexically normalized path is that
        // identity.
        error.FileNotFound, error.AccessDenied, error.IoError => return std.fs.path.resolve(allocator, &.{path}),
    };
    return @constCast(canonical);
}

/// Which packages in a resolved graph are compiler-synthesized, and therefore
/// take the synthetic identities instead of provenance-derived ones. Only the
/// staging code that synthesizes a root or default platform sets these.
pub const PackageKeyOptions = struct {
    /// Use the synthetic app identity for the resolved root package.
    synthetic_root: bool = false,
    /// Use the synthetic platform identity for resolved platform packages.
    synthetic_platform: bool = false,
};

/// Identity strings for every package in a resolved graph, indexed by the
/// resolver's package index (`package_resolution.Resolved.packages` order).
pub const PackageKeys = struct {
    allocator: Allocator,
    identities: []const []const u8,

    /// Identity of `resolved.packages[index]`.
    pub fn identity(self: PackageKeys, index: usize) []const u8 {
        return self.identities[index];
    }

    pub fn deinit(self: *PackageKeys) void {
        for (self.identities) |identity_value| {
            self.allocator.free(@constCast(identity_value));
        }
        self.allocator.free(self.identities);
        self.* = undefined;
    }
};

/// Build the identity mapping for a resolved package graph. This is the single
/// producer of package keys: every pipeline (BuildEnv, coordinator wiring in
/// the CLI, glue, LSP) consumes this mapping rather than deriving names.
pub fn buildPackageKeys(
    allocator: Allocator,
    filesystem: CoreCtx,
    resolved: *const package_resolution.Resolved,
    options: PackageKeyOptions,
) PackageIdentityError!PackageKeys {
    const identities = try allocator.alloc([]const u8, resolved.packages.len);
    errdefer allocator.free(identities);

    var initialized: usize = 0;
    errdefer {
        for (identities[0..initialized]) |identity_value| {
            allocator.free(@constCast(identity_value));
        }
    }

    for (resolved.packages, 0..) |package, i| {
        const provenance: PackageProvenance = if (package.compiler_owned_platform) |platform|
            .{ .compiler_owned_platform = platform }
        else if (i == package_resolution.Resolved.root_index and options.synthetic_root)
            .synthetic_app
        else if (options.synthetic_platform and package.kind == .platform)
            .synthetic_platform
        else if (package.url) |url|
            .{ .url = url.url }
        else
            .{ .local_path = package.root_file };

        identities[i] = try packageIdentityFor(allocator, filesystem, provenance);
        initialized += 1;
    }

    return .{
        .allocator = allocator,
        .identities = identities,
    };
}

/// What a user's file says that the staged copy the CLI compiles does not.
pub const StagedRoot = struct {
    /// The MD5 of the user's file, exactly as read.
    source_md5: base.source_utils.Md5,
    /// The header's dependencies whose paths staging rewrote.
    dependencies: []const Dependency,

    pub const Dependency = struct {
        alias: []const u8,
        /// The path as the user wrote it.
        spec: []const u8,
    };
};

/// Where debug information says a package's files are.
pub const SourceDirectory = struct {
    kind: Kind,
    /// The path that goes before the package's own: from the root file's
    /// directory, or below a name that is no directory (`base.source_root`).
    path: []const u8,

    pub const Kind = enum {
        root_package,
        /// Reached from the root package by relative paths.
        relative,
        named_root,
    };

    pub fn dupe(self: SourceDirectory, gpa: Allocator) Allocator.Error!SourceDirectory {
        return .{ .kind = self.kind, .path = try gpa.dupe(u8, self.path) };
    }
};

/// Where debug information says each package's files are, indexed like
/// `resolved.packages` (design.md "Source Files In Debug Information"). Null
/// for a package that only an absolute path or a `--replace-dep` reaches: what
/// is known of its place is a path of this machine. A path that leaves the
/// named root it starts in would name a file beside the user's, so its package
/// has no place either, and nor does one named through a link that resolution
/// followed: what it names by `../` is beside where the link leads. `staged_dependencies` are the root's paths that staging
/// rewrote. Allocated in `arena`.
///
/// This reads the sources' own spellings of their dependencies and never a
/// resolved path, so the directories are the same wherever the program is.
pub fn sourceDirectories(
    arena: Allocator,
    resolved: *const package_resolution.Resolved,
    options: PackageKeyOptions,
    staged_dependencies: []const StagedRoot.Dependency,
) Allocator.Error![]const ?SourceDirectory {
    const packages = resolved.packages;
    const directories = try arena.alloc(?SourceDirectory, packages.len);
    @memset(directories, null);
    const reached = try arena.alloc(bool, packages.len);
    @memset(reached, false);
    // The named root each package is under, null for one around the user's.
    const named_roots = try arena.alloc(?[]const u8, packages.len);
    @memset(named_roots, null);
    var queue: std.ArrayList(u32) = .empty;

    // A package that names its own place does not depend on who reaches it.
    for (packages, directories, named_roots, reached, 0..) |package, *directory, *named_root, *is_reached, index| {
        if (index == package_resolution.Resolved.root_index) {
            directory.* = .{ .kind = .root_package, .path = "." };
        } else if (package.compiler_owned_platform) |platform| {
            directory.* = .{ .kind = .named_root, .path = switch (platform) {
                .glue => base.source_root.platform ++ "/glue",
            } };
        } else if (options.synthetic_platform and package.kind == .platform) {
            directory.* = .{ .kind = .named_root, .path = base.source_root.platform ++ "/default" };
        } else if (package.url) |url| {
            directory.* = .{ .kind = .named_root, .path = try std.fmt.allocPrint(arena, base.source_root.packages ++ "/{s}", .{url.hash}) };
        } else continue;
        if (directory.*.?.kind == .named_root) named_root.* = directory.*.?.path;
        is_reached.* = true;
        try queue.append(arena, @intCast(index));
    }
    // Breadth first, so a package several headers name gets the spelling
    // nearest the root.
    var next: usize = 0;
    while (next < queue.items.len) : (next += 1) {
        const package = queue.items[next];
        const from = directories[package].?.path;
        for (packages[package].deps) |dep| {
            if (reached[dep.target] or dep.replaced_by != null or dep.through_link) continue;
            const spec = spec: {
                if (package == package_resolution.Resolved.root_index) for (staged_dependencies) |staged| {
                    if (std.mem.eql(u8, staged.alias, dep.alias)) break :spec staged.spec;
                };
                break :spec dep.declared_spec;
            };
            if (std.fs.path.isAbsolute(spec)) continue;
            const spelled = try std.fmt.allocPrint(arena, "{s}/{s}", .{ from, std.fs.path.dirname(spec) orelse "." });
            for (spelled) |*byte| if (std.fs.path.isSep(byte.*)) {
                byte.* = '/';
            };
            const directory = try std.fs.path.resolvePosix(arena, &.{spelled});
            if (named_roots[package]) |named_root| {
                if (!std.mem.startsWith(u8, directory, named_root)) continue;
                if (directory.len != named_root.len and directory[named_root.len] != '/') continue;
            }
            directories[dep.target] = .{ .kind = if (named_roots[package] == null) .relative else .named_root, .path = directory };
            named_roots[dep.target] = named_roots[package];
            reached[dep.target] = true;
            try queue.append(arena, dep.target);
        }
    }
    return directories;
}

test "sourceDirectories follows declared spellings and names no path of this machine" {
    const Package = package_resolution.Resolved.Package;
    const Dep = package_resolution.Resolved.Dep;
    var arena_state = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const make = struct {
        fn package(kind: package_resolution.HeaderKind, deps: []Dep) Package {
            return .{ .kind = kind, .identity = "", .root_file = "/machine/file.roc", .root_dir = "/machine", .root_source_hash = null, .url = null, .deps = deps };
        }
    };
    var root_deps = [_]Dep{
        .{ .alias = "pf", .target = 1, .is_platform = true, .declared_spec = "../platform/main.roc" },
        .{ .alias = "dl", .target = 2, .is_platform = false, .declared_spec = "https://example.com/pkg/1.0.0/HASH.tar.zst" },
        .{ .alias = "abs", .target = 3, .is_platform = false, .declared_spec = "/opt/pkg/main.roc" },
        .{ .alias = "linked", .target = 9, .is_platform = false, .declared_spec = "./linked/main.roc", .through_link = true },
        .{ .alias = "swapped", .target = 4, .is_platform = false, .declared_spec = "./old/main.roc", .replaced_by = "/home/me/new/main.roc" },
    };
    var platform_deps = [_]Dep{.{ .alias = "util", .target = 5, .is_platform = false, .declared_spec = "../util/main.roc" }};
    var url_deps = [_]Dep{
        .{ .alias = "inner", .target = 6, .is_platform = false, .declared_spec = "./inner/main.roc" },
        // Out of the package, to the user's own directory and to one whose
        // name continues the package's.
        .{ .alias = "beside", .target = 7, .is_platform = false, .declared_spec = "../../main.roc" },
        .{ .alias = "longer", .target = 8, .is_platform = false, .declared_spec = "../HASHED/main.roc" },
    };
    var linked_deps = [_]Dep{.{ .alias = "beside", .target = 10, .is_platform = false, .declared_spec = "../beside/main.roc" }};
    var no_deps = [_]Dep{};
    var packages = [_]Package{
        make.package(.app, &root_deps),
        make.package(.platform, &platform_deps),
        make.package(.package, &url_deps),
        make.package(.package, &no_deps),
        make.package(.package, &no_deps),
        make.package(.package, &no_deps),
        make.package(.package, &no_deps),
        make.package(.package, &no_deps),
        make.package(.package, &no_deps),
        make.package(.package, &linked_deps),
        make.package(.package, &no_deps),
    };
    const url = "https://example.com/pkg/1.0.0/HASH.tar.zst";
    packages[2].url = .{ .url = url, .url_id = undefined, .version = undefined, .hash = "HASH" };
    const resolved: package_resolution.Resolved = .{ .arena = undefined, .packages = &packages, .selected_platform_index = 1 };

    const expected = [_]?SourceDirectory{
        .{ .kind = .root_package, .path = "." },
        .{ .kind = .relative, .path = "../platform" },
        .{ .kind = .named_root, .path = "<roc-packages>/HASH" },
        null,
        null,
        .{ .kind = .relative, .path = "../util" },
        .{ .kind = .named_root, .path = "<roc-packages>/HASH/inner" },
        null,
        null,
        null,
        null,
    };
    for (expected, try sourceDirectories(arena, &resolved, .{}, &.{})) |want, got| {
        try std.testing.expectEqualDeep(want, got);
    }
    const synthetic = try sourceDirectories(arena, &resolved, .{ .synthetic_root = true, .synthetic_platform = true }, &.{.{ .alias = "abs", .spec = "./pkg/main.roc" }});
    try std.testing.expectEqualStrings("<roc-platform>/default", synthetic[1].?.path);
    try std.testing.expectEqualStrings("pkg", synthetic[3].?.path);
}

test "packageIdentityFor uses URL identity verbatim" {
    const allocator = std.testing.allocator;
    const filesystem = CoreCtx.testing(allocator, allocator);

    const identity = try packageIdentityFor(allocator, filesystem, .{ .url = "https://example.com/pkg/1.2.3/abcd" });
    defer allocator.free(identity);

    try std.testing.expectEqualStrings("https://example.com/pkg/1.2.3/abcd", identity);
}

test "packageIdentityFor canonicalizes local paths" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDir(std.testing.io, "pkg", .default_dir);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "pkg/main.roc", .data = "" });

    const tmp_root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_root);
    const direct = try std.fs.path.join(allocator, &.{ tmp_root, "pkg", "main.roc" });
    defer allocator.free(direct);
    const differently_spelled = try std.fs.path.join(allocator, &.{ tmp_root, "pkg", "..", "pkg", ".", "main.roc" });
    defer allocator.free(differently_spelled);

    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    const direct_identity = try packageIdentityFor(allocator, filesystem, .{ .local_path = direct });
    defer allocator.free(direct_identity);
    const spelled_identity = try packageIdentityFor(allocator, filesystem, .{ .local_path = differently_spelled });
    defer allocator.free(spelled_identity);

    try std.testing.expectEqualStrings(direct_identity, spelled_identity);
}

test "packageIdentityFor falls back to the logical path when none exists on disk" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_root);
    const missing_spelled = try std.fs.path.join(allocator, &.{ tmp_root, "missing", ".", "dir", "..", "main.roc" });
    defer allocator.free(missing_spelled);
    const missing_logical = try std.fs.path.join(allocator, &.{ tmp_root, "missing", "main.roc" });
    defer allocator.free(missing_logical);

    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    const identity = try packageIdentityFor(allocator, filesystem, .{ .local_path = missing_spelled });
    defer allocator.free(identity);

    try std.testing.expectEqualStrings(missing_logical, identity);
}

test "packageIdentityFor canonicalizes symlinked local paths" {
    if (comptime @import("builtin").os.tag == .windows) return error.SkipZigTest;

    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDir(std.testing.io, "real", .default_dir);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "real/main.roc", .data = "" });
    tmp.dir.symLink(std.testing.io, "real", "link", .{ .is_directory = true }) catch return error.SkipZigTest;

    const tmp_root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_root);
    const real_path = try std.fs.path.join(allocator, &.{ tmp_root, "real", "main.roc" });
    defer allocator.free(real_path);
    const link_path = try std.fs.path.join(allocator, &.{ tmp_root, "link", "main.roc" });
    defer allocator.free(link_path);

    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    const real_identity = try packageIdentityFor(allocator, filesystem, .{ .local_path = real_path });
    defer allocator.free(real_identity);
    const link_identity = try packageIdentityFor(allocator, filesystem, .{ .local_path = link_path });
    defer allocator.free(link_identity);

    try std.testing.expectEqualStrings(real_identity, link_identity);
}

test "packageIdentityFor uses synthetic identities for synthesized roots" {
    const allocator = std.testing.allocator;
    const filesystem = CoreCtx.testing(allocator, allocator);

    const app_identity = try packageIdentityFor(allocator, filesystem, .synthetic_app);
    defer allocator.free(app_identity);
    const platform_identity = try packageIdentityFor(allocator, filesystem, .synthetic_platform);
    defer allocator.free(platform_identity);

    try std.testing.expectEqualStrings(synthetic_app_identity, app_identity);
    try std.testing.expectEqualStrings(synthetic_platform_identity, platform_identity);
}

test "buildPackageKeys applies synthetic root and platform only to compiler-synthesized packages" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDir(std.testing.io, "app", .default_dir);
    try tmp.dir.createDir(std.testing.io, "platform", .default_dir);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app/main.roc", .data = "app [] {}\n" });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform/main.roc", .data = "platform [] {}\n" });

    const tmp_root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_root);
    const app_path = try std.fs.path.join(allocator, &.{ tmp_root, "app", "main.roc" });
    defer allocator.free(app_path);
    const platform_path = try std.fs.path.join(allocator, &.{ tmp_root, "platform", "main.roc" });
    defer allocator.free(platform_path);
    const app_dir = try std.fs.path.join(allocator, &.{ tmp_root, "app" });
    defer allocator.free(app_dir);
    const platform_dir = try std.fs.path.join(allocator, &.{ tmp_root, "platform" });
    defer allocator.free(platform_dir);

    var deps = [_]package_resolution.Resolved.Dep{.{
        .alias = "pf",
        .target = 1,
        .is_platform = true,
    }};
    var empty_deps = [_]package_resolution.Resolved.Dep{};
    var packages = [_]package_resolution.Resolved.Package{
        .{
            .kind = .app,
            .identity = app_path,
            .root_file = app_path,
            .root_dir = app_dir,
            .root_source_hash = @as([32]u8, @splat(0)),
            .url = null,
            .deps = &deps,
        },
        .{
            .kind = .platform,
            .identity = platform_path,
            .root_file = platform_path,
            .root_dir = platform_dir,
            .root_source_hash = @as([32]u8, @splat(1)),
            .url = null,
            .deps = &empty_deps,
        },
    };
    var resolved = package_resolution.Resolved{
        .arena = undefined,
        .packages = &packages,
        .selected_platform_index = 1,
    };

    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    var real_keys = try buildPackageKeys(allocator, filesystem, &resolved, .{});
    defer real_keys.deinit();
    try std.testing.expect(!std.mem.eql(u8, real_keys.identity(0), synthetic_app_identity));
    try std.testing.expect(!std.mem.eql(u8, real_keys.identity(1), synthetic_platform_identity));

    var synthetic_keys = try buildPackageKeys(allocator, filesystem, &resolved, .{
        .synthetic_root = true,
        .synthetic_platform = true,
    });
    defer synthetic_keys.deinit();
    try std.testing.expectEqualStrings(synthetic_app_identity, synthetic_keys.identity(0));
    try std.testing.expectEqualStrings(synthetic_platform_identity, synthetic_keys.identity(1));
}

test "buildPackageKeys produces byte-equal mappings for check and run path spellings" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    try tmp.dir.createDir(std.testing.io, "app", .default_dir);
    try tmp.dir.createDir(std.testing.io, "platform", .default_dir);
    try tmp.dir.createDir(std.testing.io, "pkg", .default_dir);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app/main.roc", .data = "app [] {}\n" });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform/main.roc", .data = "platform [] {}\n" });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "pkg/main.roc", .data = "package [] {}\n" });

    const tmp_root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(tmp_root);

    const app_check_path = try std.fs.path.join(allocator, &.{ tmp_root, "app", "main.roc" });
    defer allocator.free(app_check_path);
    const app_run_path = try std.fs.path.join(allocator, &.{ tmp_root, "app", "..", "app", "main.roc" });
    defer allocator.free(app_run_path);
    const platform_check_path = try std.fs.path.join(allocator, &.{ tmp_root, "platform", "main.roc" });
    defer allocator.free(platform_check_path);
    const platform_run_path = try std.fs.path.join(allocator, &.{ tmp_root, "platform", ".", "main.roc" });
    defer allocator.free(platform_run_path);
    const pkg_check_path = try std.fs.path.join(allocator, &.{ tmp_root, "pkg", "main.roc" });
    defer allocator.free(pkg_check_path);
    const pkg_run_path = try std.fs.path.join(allocator, &.{ tmp_root, "pkg", "..", "pkg", "main.roc" });
    defer allocator.free(pkg_run_path);

    const app_dir = try std.fs.path.join(allocator, &.{ tmp_root, "app" });
    defer allocator.free(app_dir);
    const platform_dir = try std.fs.path.join(allocator, &.{ tmp_root, "platform" });
    defer allocator.free(platform_dir);
    const pkg_dir = try std.fs.path.join(allocator, &.{ tmp_root, "pkg" });
    defer allocator.free(pkg_dir);

    var root_deps = [_]package_resolution.Resolved.Dep{
        .{ .alias = "pf", .target = 1, .is_platform = true },
        .{ .alias = "util", .target = 2, .is_platform = false },
    };
    var empty_deps = [_]package_resolution.Resolved.Dep{};
    var check_packages = [_]package_resolution.Resolved.Package{
        .{
            .kind = .app,
            .identity = app_check_path,
            .root_file = app_check_path,
            .root_dir = app_dir,
            .root_source_hash = @as([32]u8, @splat(0)),
            .url = null,
            .deps = &root_deps,
        },
        .{
            .kind = .platform,
            .identity = platform_check_path,
            .root_file = platform_check_path,
            .root_dir = platform_dir,
            .root_source_hash = @as([32]u8, @splat(1)),
            .url = null,
            .deps = &empty_deps,
        },
        .{
            .kind = .package,
            .identity = pkg_check_path,
            .root_file = pkg_check_path,
            .root_dir = pkg_dir,
            .root_source_hash = @as([32]u8, @splat(2)),
            .url = null,
            .deps = &empty_deps,
        },
    };
    var run_packages = check_packages;
    run_packages[0].identity = app_run_path;
    run_packages[0].root_file = app_run_path;
    run_packages[1].identity = platform_run_path;
    run_packages[1].root_file = platform_run_path;
    run_packages[2].identity = pkg_run_path;
    run_packages[2].root_file = pkg_run_path;

    var check_resolved = package_resolution.Resolved{ .arena = undefined, .packages = &check_packages, .selected_platform_index = 1 };
    var run_resolved = package_resolution.Resolved{ .arena = undefined, .packages = &run_packages, .selected_platform_index = 1 };

    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    var check_keys = try buildPackageKeys(allocator, filesystem, &check_resolved, .{});
    defer check_keys.deinit();
    var run_keys = try buildPackageKeys(allocator, filesystem, &run_resolved, .{});
    defer run_keys.deinit();

    try std.testing.expectEqual(check_keys.identities.len, run_keys.identities.len);
    for (check_keys.identities, run_keys.identities) |check_identity, run_identity| {
        try std.testing.expectEqualStrings(check_identity, run_identity);
    }

    var synthetic_check_keys = try buildPackageKeys(allocator, filesystem, &check_resolved, .{
        .synthetic_root = true,
        .synthetic_platform = true,
    });
    defer synthetic_check_keys.deinit();
    var synthetic_run_keys = try buildPackageKeys(allocator, filesystem, &run_resolved, .{
        .synthetic_root = true,
        .synthetic_platform = true,
    });
    defer synthetic_run_keys.deinit();

    try std.testing.expectEqual(synthetic_check_keys.identities.len, synthetic_run_keys.identities.len);
    for (synthetic_check_keys.identities, synthetic_run_keys.identities) |check_identity, run_identity| {
        try std.testing.expectEqualStrings(check_identity, run_identity);
    }
}

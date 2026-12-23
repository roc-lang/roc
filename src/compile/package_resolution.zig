//! Global package version resolution.
//!
//! Packages downloaded from URLs are identified by their url id (the URL path
//! between the scheme and the version segment) plus their major version;
//! different major versions of the same url id are entirely separate packages
//! for solving purposes. Within one (url id, major) group, the whole build
//! uses the single highest minor.patch version that the final dependency
//! graph mentions. "Final" means the fixed point of: follow only chosen
//! winners' dependency edges, choosing each group's maximum mentioned
//! version. Versions mentioned only by packages that lost solving are
//! retracted, as though they had never been mentioned (matching what a
//! lockfile would record). Versionless URLs do not participate in solving;
//! each one is its own package keyed by its full URL.
//!
//! Apps pin exactly: if the final graph mentions a higher version of a group
//! than the app's own header declares for that group, that is an error (with
//! the full dependency chain reported) rather than a silent upgrade.
//!
//! Resolution is driven in rounds: walk the graph from the root following the
//! current choices, download whatever the walk needed but the knowledge base
//! lacks (in parallel), and repeat until the choices are stable. Downloads of
//! versions that end up retracted are expected and harmless. Because
//! retraction makes the fixed-point equation non-monotone, a (pathological)
//! graph can have no stable solution; the solver detects the resulting
//! oscillation and reports it as an error instead of looping.
//!
//! Each extracted bundle gets a sidecar file next to its extraction directory
//! in the cache recording its kind, declared dependencies, and content size.
//! Bundles are content-addressed and immutable, so sidecars never need
//! invalidation, and warm-cache resolution touches no network and parses no
//! Roc headers. Sidecars record only immutable facts about a bundle - never
//! resolution outcomes, which are global and recomputed every build.
//!
//! The cache is shared with every other process on the machine, so bundles are
//! extracted into a private staging directory and moved into their final
//! hash-named directory with a rename. A directory named after a hash means
//! the package under it is complete, never that some other process started
//! downloading it. Staging directories orphaned by a killed process are
//! swept once they are a day old.
//!
//! As a defense against decompression bombs, each package bundle's expanded
//! size is limited (platforms use the larger platform limit), and the
//! combined content size attributable to any one of the root's direct
//! dependencies is limited. Both limits count
//! already-cached packages, so deleting the cache never changes whether a
//! dependency graph is accepted.

const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const CoreCtx = @import("ctx").CoreCtx;
const threading = @import("threading.zig");
const compiler_platforms = @import("compiler_platforms.zig");
const module_discovery = @import("module_discovery.zig");
const reporting = @import("reporting");

const Allocator = std.mem.Allocator;
const Version = base.url.Version;
const line_record = base.line_record;
pub const CompilerOwnedPlatform = compiler_platforms.CompilerOwnedPlatform;

const is_freestanding = threading.is_freestanding;

/// Maximum number of downloads in flight at once.
const MAX_CONCURRENT_DOWNLOADS: usize = 8;

/// Limits applied during resolution.
pub const Config = struct {
    /// Maximum decompressed size for any single package bundle, in bytes.
    /// Null means unlimited. Platform bundles use the platform limit below.
    max_package_expanded_bytes: ?u64 = default_max_package_expanded_bytes,
    /// Maximum combined content size attributable to any single non-platform
    /// direct dependency of the root, in bytes. Null means unlimited.
    max_transitive_expanded_bytes: ?u64 = default_max_transitive_expanded_bytes,
    /// Maximum combined content size attributable to a direct platform
    /// dependency of the root, in bytes. Also caps each platform bundle during
    /// extraction. Null explicitly disables both platform limits.
    max_platform_transitive_expanded_bytes: ?u64 = default_max_platform_transitive_expanded_bytes,
    /// Invocation-scoped `--replace-dep OLD NEW` requests, exactly as given
    /// on the command line. The resolver validates and canonicalizes them.
    replace_deps: ReplaceDeps = .{},

    pub const default_max_package_expanded_bytes: u64 = 10 * 1024 * 1024;
    pub const default_max_transitive_expanded_bytes: u64 = 100 * 1024 * 1024;
    pub const default_max_platform_transitive_expanded_bytes: u64 = base.max_bundle_expanded_bytes;
};

/// One `--replace-dep OLD NEW` request, as written on the command line.
pub const ReplaceDepArg = struct {
    old: []const u8,
    new: []const u8,
};

/// A bounded, by-value list of replacement requests, so a `Config` can be
/// copied freely without owning an allocation.
pub const ReplaceDeps = struct {
    items: [max]ReplaceDepArg = undefined,
    len: usize = 0,

    pub const max: usize = 32;

    pub fn append(self: *ReplaceDeps, arg: ReplaceDepArg) error{TooManyReplacements}!void {
        if (self.len == max) return error.TooManyReplacements;
        self.items[self.len] = arg;
        self.len += 1;
    }

    pub fn slice(self: *const ReplaceDeps) []const ReplaceDepArg {
        return self.items[0..self.len];
    }
};

/// How a `--replace-dep` argument names a source.
pub const ReplaceDepSource = enum {
    /// A complete package URL.
    url,
    /// An explicit relative or absolute path to a root `.roc` file.
    local_path,
    /// The reserved `roc` compiler dependency, which is never replaceable.
    compiler,
    /// Anything else, such as a dependency alias or a directory.
    invalid,
};

/// Classify a `--replace-dep` argument from its text alone. Aliases are never
/// accepted: a local source must be spelled as an explicit path to a root
/// `.roc` file, so `json` and `json/` are both invalid.
pub fn classifyReplaceDepSource(arg: []const u8) ReplaceDepSource {
    if (std.mem.eql(u8, arg, "roc")) return .compiler;
    if (specIsUrlLike(arg)) return .url;
    if (!std.mem.endsWith(u8, arg, ".roc")) return .invalid;
    if (std.fs.path.isAbsolute(arg)) return .local_path;
    if (std.mem.startsWith(u8, arg, "./") or std.mem.startsWith(u8, arg, "../")) return .local_path;
    if (std.mem.startsWith(u8, arg, ".\\") or std.mem.startsWith(u8, arg, "..\\")) return .local_path;
    return .invalid;
}

/// The kind of module header a package's root file has.
pub const HeaderKind = enum {
    app,
    package,
    platform,
    /// A plain module/hosted/type_module header: valid as a file, but carries
    /// no package dependencies.
    module,
};

/// One dependency declared in a package's header.
pub const ScannedDep = struct {
    alias: []const u8,
    spec: []const u8,
    /// Source field in the normalized declaring header; zero for synthetic inputs.
    region: base.Region = base.Region.zero(),
    /// True for a platform-marked dependency in an app or package header.
    is_platform: bool,
    /// Present only for compiler-owned platform references such as `platform glue`.
    compiler_owned_platform: ?CompilerOwnedPlatform = null,
};

/// What a package's root module exposes, derived from its source alone: the
/// exposed modules, or the fact that an exposed name is bound by an import
/// leaving the package root, which makes the package unusable.
pub const Exposes = union(enum) {
    modules: []const module_discovery.PublicModule,
    escapes_package_root,

    fn copy(self: Exposes, allocator: Allocator) Allocator.Error!Exposes {
        return switch (self) {
            .escapes_package_root => .escapes_package_root,
            .modules => |modules| blk: {
                const copied = try allocator.alloc(module_discovery.PublicModule, modules.len);
                for (copied, modules) |*dest, source| {
                    dest.* = .{
                        .name = try allocator.dupe(u8, source.name),
                        .target = try allocator.dupe(u8, source.target),
                        .nested_type = if (source.nested_type) |nested| try allocator.dupe(u8, nested) else null,
                    };
                }
                break :blk .{ .modules = copied };
            },
        };
    }

    fn deinit(self: Exposes, allocator: Allocator) void {
        switch (self) {
            .escapes_package_root => {},
            .modules => |modules| {
                for (modules) |module| {
                    allocator.free(module.name);
                    allocator.free(module.target);
                    if (module.nested_type) |nested| allocator.free(nested);
                }
                allocator.free(modules);
            },
        }
    }
};

/// Everything resolution needs to know about one package's contents.
pub const FetchedPackage = struct {
    kind: HeaderKind,
    /// Absolute path of the package's root .roc file.
    root_file: []const u8,
    /// Absolute path of the directory containing the root file.
    root_dir: []const u8,
    /// The `base.SourceDigest` of a URL package's normalized root source
    /// bytes: the root file's watch-mode state, recorded in the package's
    /// sidecar so a cached package supplies it without being read. Null for
    /// every other package. A header scan reads a root file only for its
    /// header and does not hash it; the module's one source digest is taken
    /// when the build reads the file to compile it.
    root_source_hash: ?[32]u8,
    /// Combined size of the bundle's extracted files in bytes (0 for local
    /// packages, which are not downloaded and not size-limited).
    content_bytes: u64,
    /// Present iff this package came from embedded compiler-owned sources.
    compiler_owned_platform: ?CompilerOwnedPlatform = null,
    deps: []const ScannedDep,
    /// What the root exposes, so the build learns a dependency's public
    /// modules without reading its root file again. Present iff `kind` is
    /// `.package` and the root file was scanned by `scanHeaderSource`;
    /// `scanParsedHeader` leaves it to its caller, which holds the parse.
    exposes: ?Exposes = null,

    pub fn deinit(self: *FetchedPackage, allocator: Allocator) void {
        if (self.exposes) |exposes| exposes.deinit(allocator);
        for (self.deps) |dep| {
            allocator.free(dep.alias);
            allocator.free(dep.spec);
        }
        allocator.free(self.deps);
        allocator.free(self.root_file);
        allocator.free(self.root_dir);
    }
};

/// Errors a fetcher can produce for a single package.
pub const FetchError = error{
    DownloadFailed,
    ExpandedSizeLimitExceeded,
    FileNotFound,
    HeaderParseFailed,
    OutOfMemory,
    Unsupported,
};

/// Provides package contents to the resolver: downloading and scanning URL
/// bundles, and reading and scanning local package files. Injectable so the
/// solver can be tested without any filesystem or network.
pub const Fetcher = struct {
    ctx: ?*anyopaque,
    /// Diagnostic-only source loading. Synthetic fetchers may omit source text.
    readSourceFn: ?*const fn (ctx: ?*anyopaque, allocator: Allocator, path: []const u8) Allocator.Error!?[]u8 = null,
    /// Fetch the bundle for `url` (whose trailing hash segment is `hash`),
    /// allocating all returned strings with `allocator`. Must be safe to call
    /// from multiple threads at once. `max_expanded_bytes` is the per-bundle
    /// decompression limit to enforce (null for explicitly unlimited bundles).
    ///
    /// Every function that scans a header appends a located report for each
    /// header problem to its `rejection_reports` before returning
    /// `error.HeaderParseFailed`; see `scanHeaderSource`.
    fetchUrlFn: *const fn (ctx: ?*anyopaque, allocator: Allocator, url: []const u8, hash: []const u8, max_expanded_bytes: ?u64, rejection_reports: *HeaderReports) FetchError!FetchedPackage,
    /// Load and scan the local package rooted at `root_file_abs`.
    loadLocalFn: *const fn (ctx: ?*anyopaque, allocator: Allocator, root_file_abs: []const u8, rejection_reports: *HeaderReports) FetchError!FetchedPackage,
    /// Materialize and scan a compiler-owned platform.
    loadCompilerOwnedPlatformFn: *const fn (ctx: ?*anyopaque, allocator: Allocator, platform: CompilerOwnedPlatform, rejection_reports: *HeaderReports) FetchError!FetchedPackage,
    /// Resolve a local root-file path (relative paths are relative to the
    /// invocation's working directory) to its canonical absolute path,
    /// following symlinks. Only consulted when dependency replacements are
    /// requested. Null means paths are only resolved lexically.
    canonicalizeFn: ?*const fn (ctx: ?*anyopaque, allocator: Allocator, path: []const u8) CanonicalizeError![]const u8 = null,
};

/// Errors canonicalizing a local root-file path.
pub const CanonicalizeError = error{ OutOfMemory, CannotCanonicalize };

/// Located reports for the problems that made a package header unusable,
/// owned by whoever holds the list. Each report carries its own allocator.
pub const HeaderReports = std.array_list.Managed(reporting.Report);

/// One rendered resolution problem. Messages are owned by the resolver and
/// live until the resolver is deinitialized.
pub const Diagnostic = struct {
    title: []const u8,
    message: []const u8,
    /// The complete report to show for a problem that has a source
    /// location, such as a header problem that kept a package from loading.
    /// When present, `title` and `message` only summarize it. Owned by the
    /// resolver until a caller takes it with `takeLocated`.
    located: ?reporting.Report = null,

    /// Take ownership of this diagnostic's located report.
    pub fn takeLocated(self: *Diagnostic) ?reporting.Report {
        const located = self.located;
        self.located = null;
        return located;
    }
};

/// The result of successful resolution: every package in the final graph,
/// with each package's shorthand aliases resolved to package indices.
/// Owns all of its strings via an internal arena.
pub const Resolved = struct {
    arena: *base.SingleThreadArena,
    /// Index 0 is always the root package.
    packages: []Package,
    /// The one platform selected by the complete dependency graph, or null
    /// when the graph has no platform dependency.
    selected_platform_index: ?u32,

    pub const root_index: u32 = 0;

    pub const UrlInfo = struct {
        /// The full URL of the version this package resolved to.
        url: []const u8,
        url_id: base.url.UrlId,
        version: Version,
        hash: []const u8,
    };

    pub const Dep = struct {
        alias: []const u8,
        target: u32,
        /// True for a platform-marked dependency.
        is_platform: bool,
        /// The version this package's header declared for the dependency,
        /// when it differs from what solving could pick. Compare with the
        /// target package's resolved version to detect bumps.
        declared_version: ?Version = null,
        /// The source exactly as the declaring header spells it. Relative
        /// paths are relative to the declaring package.
        declared_spec: []const u8 = "",
        /// Present iff a `--replace-dep` flag redirected this declaration:
        /// the replacement source (a complete URL or a canonical absolute
        /// root-file path). Downstream stages read replacement decisions
        /// from here rather than reconstructing them from aliases or paths.
        replaced_by: ?[]const u8 = null,
        /// The declared path goes through a symbolic link, and resolution
        /// followed it: the target, and what the target's own paths are
        /// relative to, are where the link leads. Resolution only follows
        /// links when there are replacements to match.
        through_link: bool = false,
    };

    pub const Package = struct {
        kind: HeaderKind,
        /// Unique display identity: the full resolved URL for URL packages,
        /// or the absolute root file path for local packages.
        identity: []const u8,
        root_file: []const u8,
        root_dir: []const u8,
        /// Present iff this package came from a URL; see
        /// `FetchedPackage.root_source_hash`.
        root_source_hash: ?[32]u8,
        /// Present iff this package came from a URL.
        url: ?UrlInfo,
        /// Present iff this package came from embedded compiler-owned sources.
        compiler_owned_platform: ?CompilerOwnedPlatform = null,
        deps: []Dep,
        /// See `FetchedPackage.exposes`. Null for the root.
        exposes: ?Exposes = null,
    };

    pub fn deinit(self: *Resolved) void {
        const child = self.arena.child_allocator;
        self.arena.deinit();
        child.destroy(self.arena);
    }
};

/// A note explaining that a package was compiled against a dependency
/// version it did not declare (because version solving picked a higher
/// minor.patch elsewhere in the graph).
pub const VersionBumpNote = struct {
    /// Identity of the package whose declared dependency was bumped.
    package_identity: []const u8,
    message: []const u8,
};

/// Collect a note for every package in the final graph that was compiled
/// against a dependency version it did not declare. In a well-behaved
/// ecosystem these bumps are compatible, so the notes are only worth showing
/// when a package fails to compile, attached to the error itself. Notes are
/// keyed by `identities[package_index]` (the caller's package-key mapping, in
/// `Resolved.packages` order) so they match coordinator package names. All
/// strings are allocated with `allocator`.
pub fn versionBumpNotes(
    resolved: *const Resolved,
    identities: []const []const u8,
    allocator: Allocator,
) Allocator.Error![]VersionBumpNote {
    var notes = std.ArrayListUnmanaged(VersionBumpNote).empty;
    for (resolved.packages, 0..) |package, package_index| {
        for (package.deps) |dep| {
            const declared = dep.declared_version orelse continue;
            const target = resolved.packages[dep.target];
            const resolved_url = target.url orelse continue;
            if (declared.eql(resolved_url.version)) continue;
            try notes.append(allocator, .{
                .package_identity = try allocator.dupe(u8, identities[package_index]),
                .message = try std.fmt.allocPrint(
                    allocator,
                    "the package this error is in declares its dependency {s} as version {d}.{d}.{d}, " ++
                        "but version solving resolved {s} to {s} because something else in the " ++
                        "dependency graph mentions that higher version. " ++
                        "Minor version bumps are supposed to be backwards-compatible, but that is " ++
                        "a guideline and not an enforced invariant, and this particular minor " ++
                        "version bump may not have been backwards-compatible in practice.",
                    .{
                        dep.alias,
                        declared.major,
                        declared.minor,
                        declared.patch,
                        dep.alias,
                        resolved_url.url,
                    },
                ),
            });
        }
    }
    return notes.toOwnedSlice(allocator);
}

/// Sidecar metadata recorded next to each extracted bundle in the cache, in
/// the file `<hash>.deps`.
///
/// The file is line-oriented text, every line ending in `\n`:
///
/// ```
/// roc-package-deps <format>
/// kind <app|package|platform|module>
/// expanded_bytes <u64>
/// content_bytes <u64>
/// root_source_hash <64 lowercase hex digits>
/// deps <count>
/// dep <0|1> <-|compiler-owned platform name> <start> <end> <len>:<alias bytes> <len>:<spec bytes>
/// exposes <count|escapes_package_root>
/// exposed <len>:<name bytes> <len>:<target bytes> <-|<len>:<nested type bytes>>
/// ```
///
/// with exactly `count` `dep` lines. The `dep` fields are `is_platform`,
/// `compiler_owned_platform` (`-` for none), source byte offsets, `alias` and
/// `spec`. A `package` sidecar follows them with its `Exposes`: an `exposes`
/// line and, unless the package escapes its root, exactly `count` `exposed`
/// lines naming each exposed module, its target and its nested type (`-` for
/// none). Sidecars of other kinds end after the last `dep` line, and none has
/// anything after its last line. Numbers are decimal with no sign and no
/// leading zeros. Length-prefixed bytes are written raw after their byte
/// length, so they may contain any bytes, spaces and newlines included.
///
/// `format` guards against changes to this layout and to the header rules
/// that decide what a scan records (or rejects). A file with any other
/// format, or one that does not match this grammar exactly, is regenerated
/// from the extracted bundle, never trusted.
pub const Sidecar = struct {
    kind: HeaderKind,
    /// Decompressed size of the bundle's tar stream, recorded at extraction
    /// time. The per-package size limit is enforced against this on warm
    /// cache reads too, so having a package cached never changes whether it
    /// is accepted.
    expanded_bytes: u64,
    /// Combined size of the extracted files, which drives the transitive
    /// tally. Derivable from the extracted bundle alone, so cache deletion
    /// can never change the tally.
    content_bytes: u64,
    /// The `base.SourceDigest` of the normalized root source bytes consumed
    /// while scanning this bundle.
    root_source_hash: [32]u8,
    deps: []const ScannedDep,
    /// Present iff `kind` is `.package`; see `FetchedPackage.exposes`.
    exposes: ?Exposes,

    pub const current_format: u32 = 8;
    /// Appended to the package directory's path to name its sidecar.
    pub const file_suffix = ".deps";
    /// Suffix of sidecars in the JSON format, which nothing reads; the
    /// stale-entry sweep deletes them.
    pub const json_file_suffix = ".deps.json";

    const magic = "roc-package-deps ";
    /// The shortest possible `dep` line, which bounds how many a file of a
    /// given size can hold.
    const min_dep_line_len = "dep 0 - 0 0 0: 0:\n".len;
    /// The shortest possible `exposed` line.
    const min_exposed_line_len = "exposed 0: 0: -\n".len;

    pub fn encode(self: Sidecar, allocator: Allocator) Allocator.Error![]u8 {
        var buffer: std.Io.Writer.Allocating = .init(allocator);
        defer buffer.deinit();
        self.writeTo(&buffer.writer) catch return error.OutOfMemory;
        return try buffer.toOwnedSlice();
    }

    fn writeTo(self: Sidecar, writer: *std.Io.Writer) std.Io.Writer.Error!void {
        try writer.print(magic ++ "{d}\n", .{current_format});
        try writer.print("kind {s}\n", .{@tagName(self.kind)});
        try writer.print("expanded_bytes {d}\n", .{self.expanded_bytes});
        try writer.print("content_bytes {d}\n", .{self.content_bytes});
        try writer.print("root_source_hash {s}\n", .{std.fmt.bytesToHex(self.root_source_hash, .lower)});
        try writer.print("deps {d}\n", .{self.deps.len});
        for (self.deps) |dep| {
            const owned: []const u8 = if (dep.compiler_owned_platform) |platform| @tagName(platform) else "-";
            try writer.print("dep {d} {s} {d} {d} ", .{ @intFromBool(dep.is_platform), owned, dep.region.start.offset, dep.region.end.offset });
            try line_record.writeLengthPrefixed(writer, dep.alias);
            try writer.writeByte(' ');
            try line_record.writeLengthPrefixed(writer, dep.spec);
            try writer.writeByte('\n');
        }
        if (self.exposes) |exposes| switch (exposes) {
            .escapes_package_root => try writer.writeAll("exposes escapes_package_root\n"),
            .modules => |modules| {
                try writer.print("exposes {d}\n", .{modules.len});
                for (modules) |module| {
                    try writer.writeAll("exposed ");
                    try line_record.writeLengthPrefixed(writer, module.name);
                    try writer.writeByte(' ');
                    try line_record.writeLengthPrefixed(writer, module.target);
                    try writer.writeByte(' ');
                    if (module.nested_type) |nested| {
                        try line_record.writeLengthPrefixed(writer, nested);
                    } else {
                        try writer.writeByte('-');
                    }
                    try writer.writeByte('\n');
                }
            },
        };
    }

    /// Parse sidecar bytes, or return null when they are not a sidecar of
    /// the current format. The result's strings borrow from `bytes`; only its
    /// `deps` array and exposed module array are allocated, from
    /// `allocator`. Free them with `freeArrays`.
    pub fn decode(allocator: Allocator, bytes: []const u8) Allocator.Error!?Sidecar {
        var reader = line_record.Reader{ .bytes = bytes };
        if (!reader.literal(magic)) return null;
        const format = reader.decimal(u32, '\n') orelse return null;
        if (format != current_format) return null;

        if (!reader.literal("kind ")) return null;
        const kind = std.meta.stringToEnum(HeaderKind, reader.until('\n') orelse return null) orelse return null;
        if (!reader.literal("expanded_bytes ")) return null;
        const expanded_bytes = reader.decimal(u64, '\n') orelse return null;
        if (!reader.literal("content_bytes ")) return null;
        const content_bytes = reader.decimal(u64, '\n') orelse return null;
        if (!reader.literal("root_source_hash ")) return null;
        const root_source_hash = parseLowerHex32(reader.until('\n') orelse return null) orelse return null;
        if (!reader.literal("deps ")) return null;
        const dep_count = reader.decimal(usize, '\n') orelse return null;
        if (dep_count > reader.remaining() / min_dep_line_len) return null;

        const deps = try allocator.alloc(ScannedDep, dep_count);
        var decoded = Sidecar{
            .kind = kind,
            .expanded_bytes = expanded_bytes,
            .content_bytes = content_bytes,
            .root_source_hash = root_source_hash,
            .deps = deps,
            .exposes = null,
        };
        if (!readDeps(&reader, deps)) {
            decoded.freeArrays(allocator);
            return null;
        }
        if (kind == .package) {
            errdefer allocator.free(deps);
            decoded.exposes = try readExposes(allocator, &reader) orelse {
                decoded.freeArrays(allocator);
                return null;
            };
        }
        if (reader.remaining() != 0) {
            decoded.freeArrays(allocator);
            return null;
        }
        return decoded;
    }

    /// Free the arrays `decode` allocated.
    pub fn freeArrays(self: Sidecar, allocator: Allocator) void {
        allocator.free(self.deps);
        if (self.exposes) |exposes| switch (exposes) {
            .escapes_package_root => {},
            .modules => |modules| allocator.free(modules),
        };
    }

    fn readExposes(allocator: Allocator, reader: *line_record.Reader) Allocator.Error!?Exposes {
        if (!reader.literal("exposes ")) return null;
        if (reader.literal("escapes_package_root\n")) return .escapes_package_root;
        const count = reader.decimal(usize, '\n') orelse return null;
        if (count > reader.remaining() / min_exposed_line_len) return null;
        const modules = try allocator.alloc(module_discovery.PublicModule, count);
        for (modules) |*module| {
            const parsed: ?module_discovery.PublicModule = blk: {
                if (!reader.literal("exposed ")) break :blk null;
                const name = reader.lengthPrefixed(' ') orelse break :blk null;
                const target = reader.lengthPrefixed(' ') orelse break :blk null;
                const nested_type: ?[]const u8 = if (reader.literal("-\n")) null else reader.lengthPrefixed('\n') orelse break :blk null;
                break :blk .{ .name = name, .target = target, .nested_type = nested_type };
            };
            module.* = parsed orelse {
                allocator.free(modules);
                return null;
            };
        }
        return .{ .modules = modules };
    }

    fn readDeps(reader: *line_record.Reader, deps: []ScannedDep) bool {
        for (deps) |*dep| {
            if (!reader.literal("dep ")) return false;
            const is_platform = switch (reader.byte() orelse return false) {
                '0' => false,
                '1' => true,
                else => return false,
            };
            if (!reader.literal(" ")) return false;
            const owned_text = reader.until(' ') orelse return false;
            const compiler_owned_platform: ?CompilerOwnedPlatform = if (std.mem.eql(u8, owned_text, "-"))
                null
            else
                std.meta.stringToEnum(CompilerOwnedPlatform, owned_text) orelse return false;
            const start = reader.decimal(u32, ' ') orelse return false;
            const end = reader.decimal(u32, ' ') orelse return false;
            if (end < start) return false;
            const alias = reader.lengthPrefixed(' ') orelse return false;
            const spec = reader.lengthPrefixed('\n') orelse return false;
            dep.* = .{
                .alias = alias,
                .spec = spec,
                .region = .{ .start = .{ .offset = start }, .end = .{ .offset = end } },
                .is_platform = is_platform,
                .compiler_owned_platform = compiler_owned_platform,
            };
        }
        return true;
    }

    fn parseLowerHex32(text: []const u8) ?[32]u8 {
        if (text.len != 64) return null;
        var out: [32]u8 = undefined;
        for (&out, 0..) |*b, i| {
            const high = lowerHexDigit(text[2 * i]) orelse return null;
            const low = lowerHexDigit(text[2 * i + 1]) orelse return null;
            b.* = (high << 4) | low;
        }
        return out;
    }

    fn lowerHexDigit(c: u8) ?u8 {
        return switch (c) {
            '0'...'9' => c - '0',
            'a'...'f' => c - 'a' + 10,
            else => null,
        };
    }
};

/// One validated `--replace-dep` request.
const Replacement = struct {
    /// `OLD` and `NEW` as written on the command line, for diagnostics.
    old_arg: []const u8,
    new_arg: []const u8,
    /// The exact source this replaces: a complete URL, or a canonical
    /// absolute root-file path.
    old_key: []const u8,
    /// The exact source to load instead, in the same form.
    new_spec: []const u8,
};

/// The source a declaration actually loads, after replacement.
const EffectiveSource = union(enum) {
    /// The source to load: the declaration itself, or the replacement's
    /// `new_spec` when a flag redirected it.
    source: struct {
        spec: []const u8,
        replacement: ?usize,
        /// `Resolved.Dep.through_link`
        through_link: bool = false,
    },
    /// A local declaration whose root file has no canonical path, so it has
    /// no identity to match against replacements. Holds the lexical absolute
    /// path for the diagnostic.
    unresolvable_local: []const u8,
};

const GroupChoice = struct {
    version: Version,
    url: []const u8,
    hash: []const u8,
};

const UrlTarget = struct {
    group: []const u8,
    version: Version,
    url: []const u8,
    hash: []const u8,
};

const Edge = struct {
    /// Group key of the declaring package, or null for the root.
    parent: ?[]const u8,
    alias: []const u8,
    spec: []const u8,
    declaring_file: []const u8 = "",
    region: base.Region = base.Region.zero(),
    is_platform: bool,
    target: Target,
    /// Index into `Resolver.replacements` when a flag redirected this edge.
    /// `spec` stays the declared source; `target` is the effective one.
    replacement: ?usize = null,
    /// `Resolved.Dep.through_link`
    through_link: bool = false,

    const Target = union(enum) {
        url: UrlTarget,
        /// Group key ("l@" ++ absolute root file path).
        local: []const u8,
        compiler_owned: CompilerOwnedPlatform,
        invalid: InvalidSpec,
    };

    const InvalidSpec = enum {
        unparsable_url,
        insecure_url,
        reserved_version,
        ambiguous_version,
        unresolvable_local,
        absolute_path,
    };
};

const ParentLink = struct {
    parent: ?[]const u8,
    alias: []const u8,
    spec: []const u8,
};

const Missing = struct {
    group: []const u8,
    url: []const u8,
    hash: []const u8,
    /// True if any edge requiring this download is a platform dependency,
    /// which selects the larger platform limit for the bundle.
    is_platform: bool,
};

const WalkResult = struct {
    candidates: std.StringHashMapUnmanaged(GroupChoice),
    edges: std.ArrayListUnmanaged(Edge),
    parents: std.StringHashMapUnmanaged(ParentLink),
    missing_urls: std.ArrayListUnmanaged(Missing),
    missing_locals: std.ArrayListUnmanaged([]const u8),
    missing_compiler_owned: std.ArrayListUnmanaged(CompilerOwnedPlatform),
    /// Group keys in the order they were first followed (BFS order).
    followed: std.ArrayListUnmanaged([]const u8),
};

/// Resolves a root package's full dependency graph. One-shot: create, call
/// `resolve` once, read diagnostics if it failed, then deinit.
pub const Resolver = struct {
    gpa: Allocator,
    arena_state: base.SingleThreadArena,
    fetcher: Fetcher,
    config: Config,

    /// Content hash (or full URL for hashless specs) -> fetched bundle.
    url_nodes: std.StringHashMapUnmanaged(FetchedPackage),
    /// Absolute root file path -> scanned local package.
    local_nodes: std.StringHashMapUnmanaged(FetchedPackage),
    /// Compiler-owned platform -> materialized and scanned embedded package.
    compiler_owned_nodes: std.AutoHashMapUnmanaged(CompilerOwnedPlatform, FetchedPackage),

    /// "group\x00major.minor.patch" -> hash, across every round (including
    /// retracted edges), to detect the same version being served with two
    /// different content hashes.
    seen_version_hashes: std.StringHashMapUnmanaged([]const u8),
    /// Group key -> every hash any edge has ever pointed it at, across every
    /// round. Drives the transitive size tally, which deliberately counts
    /// retracted intermediates: it is a safety mechanism, and counting
    /// everything that resolution caused to enter the graph is what
    /// guarantees the round loop terminates.
    seen_group_hashes: std.StringHashMapUnmanaged(std.ArrayListUnmanaged([]const u8)),
    /// Group key -> local node path, for traversing local packages in the
    /// transitive tally.
    seen_group_locals: std.StringHashMapUnmanaged([]const u8),

    diagnostics: std.ArrayListUnmanaged(Diagnostic),

    /// Validated `--replace-dep` requests, and an index over their exact
    /// `OLD` source keys. Both are empty unless the config asks for any.
    replacements: []Replacement = &.{},
    replacement_index: std.StringHashMapUnmanaged(usize) = .{},

    /// The bundle URL the root itself came from, when the build was launched
    /// from a URL or installed source rather than an ordinary local path. The
    /// URL is the root's identity; the extracted path is a storage detail.
    /// Borrowed; must outlive the resolver and have already parsed
    /// successfully via `base.url.parseUrlPath`.
    root_url: ?[]const u8 = null,

    pub fn init(gpa: Allocator, fetcher: Fetcher, config: Config) Resolver {
        return .{
            .gpa = gpa,
            .arena_state = base.SingleThreadArena.init(gpa),
            .fetcher = fetcher,
            .config = config,
            .url_nodes = .{},
            .local_nodes = .{},
            .compiler_owned_nodes = .{},
            .seen_version_hashes = .{},
            .seen_group_hashes = .{},
            .seen_group_locals = .{},
            .diagnostics = .empty,
        };
    }

    pub fn deinit(self: *Resolver) void {
        for (self.diagnostics.items) |*diagnostic| {
            if (diagnostic.takeLocated()) |located| {
                var report = located;
                report.deinit();
            }
        }
        self.arena_state.deinit();
    }

    /// Declare the bundle URL the root came from; see `root_url`.
    pub fn setRootUrl(self: *Resolver, url: []const u8) void {
        self.root_url = url;
    }

    fn arena(self: *Resolver) Allocator {
        return self.arena_state.allocator();
    }

    fn addDiagnostic(self: *Resolver, title: []const u8, comptime fmt: []const u8, args: anytype) Allocator.Error!void {
        const message = try std.fmt.allocPrint(self.arena(), fmt, args);
        try self.diagnostics.append(self.arena(), .{ .title = title, .message = message });
    }

    /// One piece of a diagnostic's text: prose, or a file path, which the
    /// report spells the way every report does (relative to the working
    /// directory).
    const MessagePart = union(enum) {
        text: []const u8,
        path: []const u8,
    };

    /// Record a problem whose text names file paths, with a report that
    /// shows each path as reports do.
    fn addPathDiagnostic(self: *Resolver, title: []const u8, parts: []const MessagePart) Allocator.Error!void {
        var message = std.ArrayList(u8).empty;
        var report = try reporting.Report.init(self.gpa, title, "", .runtime_error, .build);
        errdefer report.deinit();
        for (parts) |part| switch (part) {
            .text => |text| {
                try message.appendSlice(self.arena(), text);
                try report.headline.addReflowingText(text);
            },
            .path => |path| {
                try message.appendSlice(self.arena(), path);
                try report.headline.addAnnotated(path, .path);
            },
        };
        try self.diagnostics.append(self.arena(), .{ .title = title, .message = message.items, .located = report });
    }

    /// Record a problem that begins by naming the declaration's owner, then
    /// continues with `fmt`.
    fn addOwnerDiagnostic(self: *Resolver, title: []const u8, owner: Owner, comptime fmt: []const u8, args: anytype) Allocator.Error!void {
        var parts = std.ArrayList(MessagePart).empty;
        try appendOwnerParts(self.arena(), &parts, owner);
        try parts.append(self.arena(), .{ .text = try std.fmt.allocPrint(self.arena(), fmt, args) });
        return self.addPathDiagnostic(title, parts.items);
    }

    /// Record each header problem in `rejection_reports` (taking the reports
    /// out of it) as a diagnostic of its own, noting that the problem keeps
    /// the package named by `intro` and `source` from loading.
    fn addHeaderRejection(self: *Resolver, intro: []const u8, source: []const u8, rejection_reports: *HeaderReports) Allocator.Error!void {
        const message = try std.fmt.allocPrint(self.arena(), "This problem is in the header of {s}\n\n    {s}\n\nso that package can't be loaded.", .{ intro, source });
        try self.diagnostics.ensureUnusedCapacity(self.arena(), rejection_reports.items.len);
        for (rejection_reports.items) |*report| {
            const owned_intro = try report.addOwnedString(intro);
            const owned_source = try report.addOwnedString(source);
            try report.document.addReflowingText("This problem is in the header of ");
            try report.document.addReflowingText(owned_intro);
            try report.document.addLineBreaks(2);
            try report.document.addIndent(1);
            try report.document.addAnnotated(owned_source, .path);
            try report.document.addLineBreaks(2);
            try report.document.addReflowingText("so that package can't be loaded.");
        }
        for (rejection_reports.items) |report| {
            self.diagnostics.appendAssumeCapacity(.{ .title = report.title, .message = message, .located = report });
        }
        rejection_reports.clearRetainingCapacity();
    }

    /// Resolve the graph rooted at `root_file_abs`. On error.ResolutionFailed,
    /// `diagnostics` holds at least one problem to report.
    pub fn resolve(self: *Resolver, root_file_abs: []const u8) error{ OutOfMemory, ResolutionFailed }!Resolved {
        const root_path = try self.arena().dupe(u8, root_file_abs);
        var rejection_reports = HeaderReports.init(self.gpa);
        defer deinitHeaderReports(&rejection_reports);
        const root_node = self.fetcher.loadLocalFn(self.fetcher.ctx, self.arena(), root_path, &rejection_reports) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.HeaderParseFailed => {
                try self.addHeaderRejection("the package at", root_path, &rejection_reports);
                return error.ResolutionFailed;
            },
            error.DownloadFailed,
            error.ExpandedSizeLimitExceeded,
            error.FileNotFound,
            error.Unsupported,
            => {
                try self.addPathDiagnostic("Invalid Package Header", &.{ .{ .text = "Could not load the header of " }, .{ .path = root_path }, .{ .text = try std.fmt.allocPrint(self.arena(), ": {s}.", .{@errorName(err)}) } });
                return error.ResolutionFailed;
            },
        };
        return self.resolveLoadedRoot(root_path, root_node);
    }

    /// Resolve using a root header the caller already scanned. The package is
    /// copied into the resolver's arena so the returned graph owns everything
    /// it needs independently of the caller.
    pub fn resolveScannedRoot(self: *Resolver, scanned_root: FetchedPackage) error{ OutOfMemory, ResolutionFailed }!Resolved {
        const root_node = try copyFetchedPackage(self.arena(), scanned_root);
        return self.resolveLoadedRoot(root_node.root_file, root_node);
    }

    fn resolveLoadedRoot(
        self: *Resolver,
        root_path: []const u8,
        root_node: FetchedPackage,
    ) error{ OutOfMemory, ResolutionFailed }!Resolved {
        try self.prepareReplacements();
        if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

        try self.local_nodes.put(self.arena(), root_path, root_node);

        var chosen: std.StringHashMapUnmanaged(GroupChoice) = .{};
        var states_seen: std.StringHashMapUnmanaged(void) = .{};

        while (true) {
            var walk_result = try self.walk(root_node, &chosen);

            if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

            if (walk_result.missing_urls.items.len > 0 or
                walk_result.missing_locals.items.len > 0 or
                walk_result.missing_compiler_owned.items.len > 0)
            {
                try self.fetchMissing(
                    walk_result.missing_urls.items,
                    walk_result.missing_locals.items,
                    walk_result.missing_compiler_owned.items,
                );
                if (self.diagnostics.items.len > 0) return error.ResolutionFailed;
                try self.checkTransitiveLimits(root_node);
                if (self.diagnostics.items.len > 0) return error.ResolutionFailed;
                continue;
            }

            if (chosenEquals(&chosen, &walk_result.candidates)) {
                return try self.finish(root_path, root_node, &walk_result);
            }

            const state_key = try self.serializeChoices(&walk_result.candidates);
            if (states_seen.contains(state_key)) {
                try self.reportNonConvergence(&walk_result.candidates, &chosen);
                return error.ResolutionFailed;
            }
            try states_seen.put(self.arena(), state_key, {});
            chosen = walk_result.candidates;
        }
    }

    fn reportNonConvergence(
        self: *Resolver,
        a: *const std.StringHashMapUnmanaged(GroupChoice),
        b: *const std.StringHashMapUnmanaged(GroupChoice),
    ) Allocator.Error!void {
        var details = std.ArrayListUnmanaged(u8).empty;
        var it = a.iterator();
        while (it.next()) |entry| {
            const prev = b.get(entry.key_ptr.*) orelse {
                try details.appendSlice(self.arena(), entry.value_ptr.url);
                try details.appendSlice(self.arena(), "\n");
                continue;
            };
            if (!prev.version.eql(entry.value_ptr.version)) {
                try details.appendSlice(self.arena(), entry.value_ptr.url);
                try details.appendSlice(self.arena(), "\n");
            }
        }
        try self.addDiagnostic(
            "Dependency Versions Do Not Converge",
            "This dependency graph has no stable version resolution: lower versions of some packages " ++
                "pull in dependencies that demand higher versions of those same packages, and vice versa, " ++
                "so version solving oscillates forever.\n\n" ++
                "The packages whose versions oscillate include:\n{s}\n" ++
                "You can fix this by depending directly on a specific version of one of these packages " ++
                "in your own header, which pins it.",
            .{details.items},
        );
    }

    fn serializeChoices(self: *Resolver, choices: *const std.StringHashMapUnmanaged(GroupChoice)) Allocator.Error![]const u8 {
        var keys = std.ArrayListUnmanaged([]const u8).empty;
        var it = choices.iterator();
        while (it.next()) |entry| {
            try keys.append(self.arena(), entry.key_ptr.*);
        }
        std.mem.sort([]const u8, keys.items, {}, stringLessThan);

        var out = std.ArrayListUnmanaged(u8).empty;
        for (keys.items) |key| {
            const choice = choices.get(key).?;
            try out.print(self.arena(), "{s}\x00{d}.{d}.{d}\x00{s}\x01", .{
                key, choice.version.major, choice.version.minor, choice.version.patch, choice.hash,
            });
        }
        return out.items;
    }

    fn walk(
        self: *Resolver,
        root_node: FetchedPackage,
        chosen: *const std.StringHashMapUnmanaged(GroupChoice),
    ) Allocator.Error!WalkResult {
        var result = WalkResult{
            .candidates = .{},
            .edges = .empty,
            .parents = .{},
            .missing_urls = .empty,
            .missing_locals = .empty,
            .missing_compiler_owned = .empty,
            .followed = .empty,
        };

        const QueueItem = struct {
            group: ?[]const u8,
            node: FetchedPackage,
        };

        var visited: std.StringHashMapUnmanaged(void) = .{};
        var missing_url_groups: std.StringHashMapUnmanaged(usize) = .{};
        var missing_local_seen: std.StringHashMapUnmanaged(void) = .{};
        var missing_compiler_owned_seen: std.AutoHashMapUnmanaged(CompilerOwnedPlatform, void) = .{};
        var queue = std.ArrayListUnmanaged(QueueItem).empty;
        try queue.append(self.arena(), .{ .group = null, .node = root_node });

        var queue_index: usize = 0;
        while (queue_index < queue.items.len) : (queue_index += 1) {
            const item = queue.items[queue_index];

            for (item.node.deps) |dep| {
                const edges_start = result.edges.items.len;
                defer for (result.edges.items[edges_start..]) |*edge| {
                    edge.declaring_file = item.node.root_file;
                    edge.region = dep.region;
                };
                if (dep.compiler_owned_platform) |platform| {
                    const group = compiler_platforms.groupKey(platform);

                    try result.edges.append(self.arena(), .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                        .is_platform = dep.is_platform,
                        .target = .{ .compiler_owned = platform },
                    });

                    if (!result.candidates.contains(group)) {
                        try result.candidates.put(self.arena(), group, .{
                            .version = Version.none,
                            .url = compiler_platforms.identity(platform),
                            .hash = compiler_platforms.identity(platform),
                        });
                    }

                    if (visited.contains(group)) continue;
                    try visited.put(self.arena(), group, {});
                    try result.parents.put(self.arena(), group, .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                    });

                    if (self.compiler_owned_nodes.get(platform)) |node| {
                        try result.followed.append(self.arena(), group);
                        try queue.append(self.arena(), .{ .group = group, .node = node });
                    } else {
                        const missing_gop = try missing_compiler_owned_seen.getOrPut(self.arena(), platform);
                        if (!missing_gop.found_existing) {
                            try result.missing_compiler_owned.append(self.arena(), platform);
                        }
                    }
                    continue;
                }

                // A header must name its platform by a relative path or a URL.
                // Absolute local paths tie the dependency graph to one
                // machine's directory layout. The rule applies to the header's
                // declared spelling, so a `--replace-dep` source (which is
                // canonicalized to an absolute path) is not subject to it.
                if (dep.is_platform and std.fs.path.isAbsolute(dep.spec)) {
                    try result.edges.append(self.arena(), .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                        .is_platform = dep.is_platform,
                        .target = .{ .invalid = .absolute_path },
                    });
                    continue;
                }

                const effective = switch (try self.effectiveSource(item.node, dep.spec)) {
                    .source => |source| source,
                    .unresolvable_local => |lexical| {
                        try result.edges.append(self.arena(), .{
                            .parent = item.group,
                            .alias = dep.alias,
                            .spec = lexical,
                            .is_platform = dep.is_platform,
                            .target = .{ .invalid = .unresolvable_local },
                        });
                        continue;
                    },
                };
                const spec = effective.spec;

                if (specIsUrlLike(spec)) {
                    if (!base.url.isSafeUrl(spec)) {
                        try result.edges.append(self.arena(), .{
                            .parent = item.group,
                            .alias = dep.alias,
                            .spec = dep.spec,
                            .is_platform = dep.is_platform,
                            .target = .{ .invalid = .insecure_url },
                        });
                        continue;
                    }
                    const parsed = base.url.parseUrlPath(spec) catch |err| {
                        try result.edges.append(self.arena(), .{
                            .parent = item.group,
                            .alias = dep.alias,
                            .spec = dep.spec,
                            .is_platform = dep.is_platform,
                            .target = .{
                                .invalid = switch (err) {
                                    error.InvalidVersion => .reserved_version,
                                    error.AmbiguousVersion => .ambiguous_version,
                                    error.InvalidUrl,
                                    error.NoHashInUrl,
                                    => .unparsable_url,
                                },
                            },
                        });
                        continue;
                    };

                    const group = try self.urlGroupKey(parsed, spec);

                    const target = UrlTarget{
                        .group = group,
                        .version = parsed.version,
                        .url = spec,
                        .hash = parsed.hash,
                    };

                    try result.edges.append(self.arena(), .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                        .is_platform = dep.is_platform,
                        .target = .{ .url = target },
                        .replacement = effective.replacement,
                    });

                    try self.recordSeenUrlEdge(group, parsed.version, spec, parsed.hash);
                    if (self.diagnostics.items.len > 0) continue;

                    // Update this group's candidate to the max version seen.
                    const gop = try result.candidates.getOrPut(self.arena(), group);
                    if (!gop.found_existing) {
                        gop.value_ptr.* = .{ .version = parsed.version, .url = spec, .hash = parsed.hash };
                    } else if (parsed.version.isPresent() and
                        gop.value_ptr.version.orderWithinMajor(parsed.version) == .lt)
                    {
                        gop.value_ptr.* = .{ .version = parsed.version, .url = spec, .hash = parsed.hash };
                    }

                    // Follow only the currently-chosen version of this group.
                    const follow = chosen.get(group) orelse continue;
                    if (visited.contains(group)) continue;
                    try visited.put(self.arena(), group, {});
                    try result.parents.put(self.arena(), group, .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                    });

                    if (self.url_nodes.get(follow.hash)) |node| {
                        try result.followed.append(self.arena(), group);
                        try queue.append(self.arena(), .{ .group = group, .node = node });
                    } else {
                        const missing_gop = try missing_url_groups.getOrPut(self.arena(), follow.hash);
                        if (!missing_gop.found_existing) {
                            missing_gop.value_ptr.* = result.missing_urls.items.len;
                            try result.missing_urls.append(self.arena(), .{
                                .group = group,
                                .url = follow.url,
                                .hash = follow.hash,
                                .is_platform = dep.is_platform,
                            });
                        } else if (dep.is_platform) {
                            result.missing_urls.items[missing_gop.value_ptr.*].is_platform = true;
                        }
                    }
                } else {
                    const abs = try self.resolveLocalPath(item.node.root_dir, spec);
                    const group = try std.fmt.allocPrint(self.arena(), "l@{s}", .{abs});

                    try result.edges.append(self.arena(), .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                        .is_platform = dep.is_platform,
                        .target = .{ .local = group },
                        .replacement = effective.replacement,
                        .through_link = effective.through_link,
                    });

                    try self.seen_group_locals.put(self.arena(), group, abs);

                    if (!result.candidates.contains(group)) {
                        try result.candidates.put(self.arena(), group, .{
                            .version = Version.none,
                            .url = abs,
                            .hash = abs,
                        });
                    }

                    if (visited.contains(group)) continue;
                    try visited.put(self.arena(), group, {});
                    try result.parents.put(self.arena(), group, .{
                        .parent = item.group,
                        .alias = dep.alias,
                        .spec = dep.spec,
                    });

                    if (self.local_nodes.get(abs)) |node| {
                        try result.followed.append(self.arena(), group);
                        try queue.append(self.arena(), .{ .group = group, .node = node });
                    } else if (!missing_local_seen.contains(abs)) {
                        try missing_local_seen.put(self.arena(), abs, {});
                        try result.missing_locals.append(self.arena(), abs);
                    }
                }
            }
        }

        return result;
    }

    /// Local groups are auto-followed even when absent from `chosen`, because
    /// they have no versions to solve. URL groups become followable one round
    /// after first discovery (once they have a chosen version). Record an edge
    /// in the persistent cross-round maps used for hash-conflict detection
    /// and the transitive size tally.
    fn recordSeenUrlEdge(self: *Resolver, group: []const u8, version: Version, url: []const u8, hash: []const u8) Allocator.Error!void {
        const version_key = try std.fmt.allocPrint(self.arena(), "{s}\x00{d}.{d}.{d}", .{
            group, version.major, version.minor, version.patch,
        });
        const gop = try self.seen_version_hashes.getOrPut(self.arena(), version_key);
        if (!gop.found_existing) {
            gop.value_ptr.* = hash;
        } else if (!std.mem.eql(u8, gop.value_ptr.*, hash)) {
            try self.addDiagnostic(
                "Conflicting Package Contents",
                "The same package version is being served with two different content hashes:\n\n" ++
                    "    {s}\n\n" ++
                    "appears with hash {s} and also with hash {s}.\n\n" ++
                    "This is very suspicious! A given version of a package should never change. " ++
                    "The host serving this package may not be trustworthy.",
                .{ url, gop.value_ptr.*, hash },
            );
            return;
        }

        const hashes_gop = try self.seen_group_hashes.getOrPut(self.arena(), group);
        if (!hashes_gop.found_existing) {
            hashes_gop.value_ptr.* = .empty;
        }
        for (hashes_gop.value_ptr.items) |existing| {
            if (std.mem.eql(u8, existing, hash)) return;
        }
        try hashes_gop.value_ptr.append(self.arena(), hash);
    }

    /// Validate the requested replacements and index them by exact `OLD`
    /// source. Every problem is reported; none of them depend on flag order.
    fn prepareReplacements(self: *Resolver) Allocator.Error!void {
        const requested = self.config.replace_deps.slice();
        if (requested.len == 0) return;

        var list = std.ArrayListUnmanaged(Replacement).empty;
        for (requested) |arg| {
            const old_key = (try self.replacementSource("OLD", arg.old)) orelse continue;
            const new_spec = (try self.replacementSource("NEW", arg.new)) orelse continue;

            const gop = try self.replacement_index.getOrPut(self.arena(), old_key);
            if (gop.found_existing) {
                try self.addDiagnostic(
                    "Duplicate Dependency Replacement",
                    "More than one --replace-dep flag replaces this source:\n\n    {s}\n\n" ++
                        "Each source can be replaced only once per invocation.",
                    .{old_key},
                );
                continue;
            }
            gop.value_ptr.* = list.items.len;
            try list.append(self.arena(), .{
                .old_arg = arg.old,
                .new_arg = arg.new,
                .old_key = old_key,
                .new_spec = new_spec,
            });
        }
        self.replacements = list.items;

        // A destination that is itself replaced would make the requested
        // destination inexact, so chains and cycles are rejected outright.
        for (self.replacements) |replacement| {
            if (std.mem.eql(u8, replacement.old_key, replacement.new_spec)) {
                try self.addDiagnostic(
                    "Dependency Replacement Cycle",
                    "This --replace-dep flag replaces a source with itself:\n\n    {s}\n\nA replacement must name a different source.",
                    .{replacement.old_key},
                );
                continue;
            }
            const next_index = self.replacement_index.get(replacement.new_spec) orelse continue;
            const next = self.replacements[next_index];
            try self.addDiagnostic(
                "Dependency Replacement Chain",
                "These --replace-dep flags form a chain:\n\n    {s}\n    is replaced by {s}\n    which is replaced by {s}\n\n" ++
                    "A replacement is exact, so its destination cannot itself be replaced. " ++
                    "Replace each original source with its final destination instead.",
                .{ replacement.old_key, replacement.new_spec, next.new_spec },
            );
        }
    }

    /// Validate one `--replace-dep` argument and return its exact source
    /// form, or null after reporting why it is unusable.
    fn replacementSource(self: *Resolver, comptime position: []const u8, arg: []const u8) Allocator.Error!?[]const u8 {
        switch (classifyReplaceDepSource(arg)) {
            .compiler => {
                try self.addDiagnostic(
                    "Compiler Cannot Be Replaced",
                    "--replace-dep was given `roc` as its " ++ position ++ " source, but the `roc` compiler dependency is not a package. " ++
                        "Select a compiler by running that compiler's executable.",
                    .{},
                );
                return null;
            },
            .invalid => {
                try self.addDiagnostic(
                    "Invalid Dependency Replacement",
                    "--replace-dep was given this " ++ position ++ " source:\n\n    {s}\n\n" ++
                        "Both arguments must be a complete package URL or an explicit path to a root .roc file, " ++
                        "such as ./json/main.roc. Dependency aliases and directories are not accepted.",
                    .{arg},
                );
                return null;
            },
            .url => {
                const valid = base.url.isSafeUrl(arg) and if (base.url.parseUrlPath(arg)) |_| true else |_| false;
                if (!valid) {
                    try self.addDiagnostic(
                        "Invalid Dependency Replacement",
                        "--replace-dep was given this " ++ position ++ " source, which is not a complete, valid package URL:\n\n    {s}\n\n" ++
                            "A package URL must use https and end with its content hash.",
                        .{arg},
                    );
                    return null;
                }
                return try self.arena().dupe(u8, arg);
            },
            .local_path => {
                return self.canonicalizeLocal(arg) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.CannotCanonicalize => {
                        try self.addDiagnostic(
                            "Invalid Dependency Replacement",
                            "--replace-dep was given this " ++ position ++ " path, which could not be resolved to an existing file:\n\n    {s}\n\nCheck that the path is spelled correctly, relative to the current directory.",
                            .{arg},
                        );
                        return null;
                    },
                };
            },
        }
    }

    fn canonicalizeLocal(self: *Resolver, path: []const u8) CanonicalizeError![]const u8 {
        if (self.fetcher.canonicalizeFn) |canonicalize| {
            return canonicalize(self.fetcher.ctx, self.arena(), path);
        }
        return std.fs.path.resolve(self.arena(), &.{path});
    }

    /// Apply replacements to one declared source. Matching happens on the
    /// declaration alone, before version selection and before anything is
    /// fetched. Without replacements this is the identity.
    fn effectiveSource(self: *Resolver, parent: FetchedPackage, declared: []const u8) Allocator.Error!EffectiveSource {
        if (self.replacements.len == 0) return .{ .source = .{ .spec = declared, .replacement = null } };

        if (specIsUrlLike(declared)) {
            const index = self.replacement_index.get(declared) orelse return .{ .source = .{ .spec = declared, .replacement = null } };
            return .{ .source = .{ .spec = self.replacements[index].new_spec, .replacement = index } };
        }

        // Local sources compare by canonical root-file path, so every spelling
        // of one file is one source and shares one package instance. A path
        // with no canonical form has no identity to match, so it is reported
        // as such rather than compared by its spelling.
        const lexical = try self.resolveLocalPath(parent.root_dir, declared);
        const canonical = self.canonicalizeLocal(lexical) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.CannotCanonicalize => return .{ .unresolvable_local = lexical },
        };
        const index = self.replacement_index.get(canonical) orelse return .{ .source = .{
            .spec = canonical,
            .replacement = null,
            .through_link = try self.followsLink(parent, declared, canonical),
        } };
        return .{ .source = .{ .spec = self.replacements[index].new_spec, .replacement = index } };
    }

    /// Whether `declared`, a path in the header of `parent`, has a link below
    /// the directory it starts in: from the canonical form of that directory
    /// its spelling does not lead to `canonical`. A link above both, such as
    /// one to the whole project, is no such link.
    fn followsLink(self: *Resolver, parent: FetchedPackage, declared: []const u8, canonical: []const u8) Allocator.Error!bool {
        const parent_file = self.canonicalizeLocal(parent.root_file) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.CannotCanonicalize => return true,
        };
        const spelled = try self.resolveLocalPath(std.fs.path.dirname(parent_file) orelse "", declared);
        // Both in the host's separators.
        return !std.mem.eql(u8, spelled, try std.fs.path.resolve(self.arena(), &.{canonical}));
    }

    /// Replacements are exact and every flag must take effect. Checked over
    /// the final graph only, so declarations inside discarded originals
    /// neither count as uses nor constrain anything.
    fn checkReplacements(self: *Resolver, walk_result: *const WalkResult) Allocator.Error!void {
        if (self.replacements.len == 0) return;

        const used = try self.arena().alloc(bool, self.replacements.len);
        @memset(used, false);
        var reported: std.StringHashMapUnmanaged(void) = .{};

        for (walk_result.edges.items) |edge| {
            const index = edge.replacement orelse continue;
            used[index] = true;
            if (edge.target != .url) continue;
            const target = edge.target.url;
            const choice = walk_result.candidates.get(target.group).?;
            if (std.mem.eql(u8, choice.url, target.url)) continue;
            if ((try reported.getOrPut(self.arena(), target.url)).found_existing) continue;
            try self.addDiagnostic(
                "Dependency Replacement Conflict",
                "--replace-dep selected exactly this package:\n\n    {s}\n\n" ++
                    "but version solving needs a different release of it:\n\n    {s}\n\n" ++
                    "A replacement is exact, so it is never swapped for another release. " ++
                    "Add a --replace-dep flag for the other declaration as well, or remove the dependency that needs it.",
                .{ target.url, choice.url },
            );
        }

        for (self.replacements, used) |replacement, was_used| {
            if (was_used) continue;
            try self.addDiagnostic(
                "Unused Dependency Replacement",
                "--replace-dep was asked to replace this source, but nothing in the resolved dependency graph declares it:\n\n    {s}\n\n" ++
                    "Sources match exactly, including version and hash. Run `roc deps` to see the declared sources.",
                .{replacement.old_key},
            );
        }
    }

    fn resolveLocalPath(self: *Resolver, parent_dir: []const u8, spec: []const u8) Allocator.Error![]const u8 {
        return std.fs.path.resolve(self.arena(), &.{ parent_dir, spec });
    }

    fn fetchMissing(
        self: *Resolver,
        missing_urls: []const Missing,
        missing_locals: []const []const u8,
        missing_compiler_owned: []const CompilerOwnedPlatform,
    ) Allocator.Error!void {
        var rejection_reports = HeaderReports.init(self.gpa);
        defer deinitHeaderReports(&rejection_reports);

        for (missing_locals) |abs| {
            const node = self.fetcher.loadLocalFn(self.fetcher.ctx, self.arena(), abs, &rejection_reports) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.HeaderParseFailed => {
                    try self.addHeaderRejection("the package at", abs, &rejection_reports);
                    continue;
                },
                error.DownloadFailed,
                error.ExpandedSizeLimitExceeded,
                error.FileNotFound,
                error.Unsupported,
                => {
                    try self.addPathDiagnostic("Invalid Package Dependency", &.{ .{ .text = "Could not load the package at " }, .{ .path = abs }, .{ .text = try std.fmt.allocPrint(self.arena(), ": {s}.", .{@errorName(err)}) } });
                    continue;
                },
            };
            try self.local_nodes.put(self.arena(), abs, node);
        }

        for (missing_compiler_owned) |platform| {
            const fetched = self.fetcher.loadCompilerOwnedPlatformFn(self.fetcher.ctx, self.arena(), platform, &rejection_reports) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.HeaderParseFailed => {
                    try self.addHeaderRejection("the compiler-owned platform", compiler_platforms.identity(platform), &rejection_reports);
                    continue;
                },
                error.DownloadFailed,
                error.ExpandedSizeLimitExceeded,
                error.FileNotFound,
                error.Unsupported,
                => {
                    try self.addDiagnostic(
                        "Invalid Compiler Platform",
                        "Could not load the compiler-owned platform {s}: {s}.",
                        .{ compiler_platforms.identity(platform), @errorName(err) },
                    );
                    continue;
                },
            };
            const copied = try copyFetchedPackage(self.arena(), fetched);
            try self.compiler_owned_nodes.put(self.arena(), platform, copied);
        }

        if (missing_urls.len == 0) return;

        const Task = struct {
            fetcher: Fetcher,
            missing: Missing,
            max_expanded_bytes: ?u64,
            task_arena: base.SingleThreadArena,
            rejection_reports: HeaderReports,
            result: FetchError!FetchedPackage,

            fn run(task: *@This()) void {
                task.result = task.fetcher.fetchUrlFn(
                    task.fetcher.ctx,
                    task.task_arena.allocator(),
                    task.missing.url,
                    task.missing.hash,
                    task.max_expanded_bytes,
                    &task.rejection_reports,
                );
            }
        };

        var tasks = try self.gpa.alloc(Task, missing_urls.len);
        defer self.gpa.free(tasks);
        for (tasks, missing_urls) |*task, missing| {
            task.* = .{
                .fetcher = self.fetcher,
                .missing = missing,
                .max_expanded_bytes = if (missing.is_platform) self.config.max_platform_transitive_expanded_bytes else self.config.max_package_expanded_bytes,
                .task_arena = base.SingleThreadArena.init(self.gpa),
                .rejection_reports = HeaderReports.init(self.gpa),
                .result = error.DownloadFailed,
            };
        }
        defer for (tasks) |*task| {
            task.task_arena.deinit();
            deinitHeaderReports(&task.rejection_reports);
        };

        if (comptime is_freestanding) {
            for (tasks) |*task| task.run();
        } else if (tasks.len == 1) {
            tasks[0].run();
        } else {
            var next: usize = 0;
            while (next < tasks.len) {
                const batch_len = @min(MAX_CONCURRENT_DOWNLOADS, tasks.len - next);
                var threads: [MAX_CONCURRENT_DOWNLOADS]std.Thread = undefined;
                var spawned: usize = 0;
                for (tasks[next..][0..batch_len]) |*task| {
                    threads[spawned] = std.Thread.spawn(.{}, Task.run, .{task}) catch {
                        // Could not spawn (resource limits); run on this thread.
                        task.run();
                        continue;
                    };
                    spawned += 1;
                }
                for (threads[0..spawned]) |thread| thread.join();
                next += batch_len;
            }
        }

        for (tasks) |*task| {
            const fetched = task.result catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.ExpandedSizeLimitExceeded => {
                    try self.addDiagnostic(
                        "Package Too Large",
                        "The {s} at\n\n    {s}\n\nexpands to more than the per-bundle limit of {d} bytes.\n\n" ++
                            "You can raise the limit with the {s} flag, or stop depending on this package.",
                        .{
                            if (task.missing.is_platform) "platform" else "package",
                            task.missing.url,
                            task.max_expanded_bytes orelse base.invariant("package resolution invariant violated: a fetch without a size limit reported {s}", .{@errorName(err)}),
                            if (task.missing.is_platform) "--max-transitive-mb" else "--max-package-mb",
                        },
                    );
                    continue;
                },
                error.HeaderParseFailed => {
                    try self.addHeaderRejection("the package downloaded from", task.missing.url, &task.rejection_reports);
                    continue;
                },
                error.DownloadFailed,
                error.FileNotFound,
                error.Unsupported,
                => {
                    try self.addDiagnostic(
                        "Package Download Failed",
                        "Failed to download and extract this package:\n\n    {s}\n\nError: {s}.",
                        .{ task.missing.url, @errorName(err) },
                    );
                    continue;
                },
            };
            const copied = try copyFetchedPackage(self.arena(), fetched);
            const hash = try self.arena().dupe(u8, task.missing.hash);
            try self.url_nodes.put(self.arena(), hash, copied);
        }
    }

    /// Enforce the per-direct-dependency transitive size limit over every
    /// package any round has ever pulled into the graph (including retracted
    /// ones, and including already-cached ones).
    fn checkTransitiveLimits(self: *Resolver, root_node: FetchedPackage) Allocator.Error!void {
        for (root_node.deps) |dep| {
            const limit = (if (dep.is_platform)
                self.config.max_platform_transitive_expanded_bytes
            else
                self.config.max_transitive_expanded_bytes) orelse continue;
            const start_group = (try self.groupKeyForDep(root_node, dep)) orelse continue;

            var seen_groups: std.StringHashMapUnmanaged(void) = .{};
            var seen_hashes: std.StringHashMapUnmanaged(void) = .{};
            var total: u64 = 0;

            var frontier = std.ArrayListUnmanaged([]const u8).empty;
            try frontier.append(self.arena(), start_group);
            try seen_groups.put(self.arena(), start_group, {});

            var frontier_index: usize = 0;
            while (frontier_index < frontier.items.len) : (frontier_index += 1) {
                const group = frontier.items[frontier_index];

                var nodes = std.ArrayListUnmanaged(FetchedPackage).empty;
                if (self.seen_group_hashes.get(group)) |hashes| {
                    for (hashes.items) |hash| {
                        const node = self.url_nodes.get(hash) orelse continue;
                        const hash_gop = try seen_hashes.getOrPut(self.arena(), hash);
                        if (!hash_gop.found_existing) {
                            total += node.content_bytes;
                        }
                        try nodes.append(self.arena(), node);
                    }
                }
                if (self.seen_group_locals.get(group)) |abs| {
                    if (self.local_nodes.get(abs)) |node| {
                        try nodes.append(self.arena(), node);
                    }
                }
                if (compiler_platforms.fromGroupKey(group)) |platform| {
                    if (self.compiler_owned_nodes.get(platform)) |node| {
                        try nodes.append(self.arena(), node);
                    }
                }

                for (nodes.items) |node| {
                    for (node.deps) |child_dep| {
                        const child_group = (try self.groupKeyForDep(node, child_dep)) orelse continue;
                        const group_gop = try seen_groups.getOrPut(self.arena(), child_group);
                        if (!group_gop.found_existing) {
                            try frontier.append(self.arena(), child_group);
                        }
                    }
                }
            }

            if (total > limit) {
                try self.addDiagnostic(
                    "Dependency Tree Too Large",
                    "Depending on\n\n    {s}\n\nhas pulled more than {d} bytes of packages into the build ({d} bytes so far).\n\n" ++
                        "You can raise the limit with the --max-transitive-mb flag, or stop depending on this package.",
                    .{ dep.spec, limit, total },
                );
            }
        }
    }

    /// Build the sharing-group key for a parsed package URL. Versions in the
    /// same group may be swapped for one another during solving: 1.0.0+
    /// versions group by major, 0.X.Y versions group by 0.X (a 0.minor bump
    /// signals a breaking change), and versionless URLs only ever match
    /// themselves exactly. The url id is the prefix and suffix around the
    /// version, separated by NUL so a different version position cannot
    /// produce the same key. URL validation rejects NUL before this point.
    fn urlGroupKey(self: *Resolver, parsed: base.url.ParsedUrl, spec: []const u8) Allocator.Error![]const u8 {
        if (!parsed.version.isPresent()) {
            return try std.fmt.allocPrint(self.arena(), "u@{s}", .{spec});
        }
        if (parsed.version.major == 0) {
            return try std.fmt.allocPrint(self.arena(), "v0.{d}@{s}\x00{s}", .{
                parsed.version.minor,
                parsed.urlIdPrefix(spec),
                parsed.urlIdSuffix(spec),
            });
        }
        return try std.fmt.allocPrint(self.arena(), "v{d}@{s}\x00{s}", .{
            parsed.version.major,
            parsed.urlIdPrefix(spec),
            parsed.urlIdSuffix(spec),
        });
    }

    fn groupKeyForDep(self: *Resolver, parent: FetchedPackage, dep: ScannedDep) Allocator.Error!?[]const u8 {
        if (dep.compiler_owned_platform) |platform| {
            return compiler_platforms.groupKey(platform);
        }

        const spec = switch (try self.effectiveSource(parent, dep.spec)) {
            .source => |source| source.spec,
            .unresolvable_local => return null,
        };
        if (specIsUrlLike(spec)) {
            if (!base.url.isSafeUrl(spec)) return null;
            const parsed = base.url.parseUrlPath(spec) catch return null;
            return try self.urlGroupKey(parsed, spec);
        }
        const abs = try self.resolveLocalPath(parent.root_dir, spec);
        return try std.fmt.allocPrint(self.arena(), "l@{s}", .{abs});
    }

    fn finish(
        self: *Resolver,
        root_path: []const u8,
        root_node: FetchedPackage,
        walk_result: *const WalkResult,
    ) error{ OutOfMemory, ResolutionFailed }!Resolved {
        // Report invalid specs and kind violations over the final graph only:
        // edges that exist solely in retracted versions never get this far.
        for (walk_result.edges.items) |edge| {
            switch (edge.target) {
                .invalid => |reason| {
                    const owner = describeOwner(walk_result, edge.parent);
                    switch (reason) {
                        .insecure_url => try self.addOwnerDiagnostic(
                            "Insecure Package URL",
                            owner,
                            " depends on this URL, which does not use https:\n\n    {s}\n\n" ++
                                "Package URLs must use https (or http to localhost, for testing).",
                            .{edge.spec},
                        ),
                        .reserved_version => try self.addOwnerDiagnostic(
                            "Invalid Package Version",
                            owner,
                            " depends on this URL, which uses the reserved version 0.0.0:\n\n    {s}\n\n" ++
                                "The lowest publishable package version is 0.0.1.",
                            .{edge.spec},
                        ),
                        .ambiguous_version => try self.addOwnerDiagnostic(
                            "Ambiguous Package Version",
                            owner,
                            " depends on this URL, which contains more than one version number:\n\n    {s}\n\n" ++
                                "A package URL must contain exactly one MAJOR.MINOR.PATCH version before its hash, so the version is unambiguous.",
                            .{edge.spec},
                        ),
                        .unparsable_url => try self.addOwnerDiagnostic(
                            "Invalid Package URL",
                            owner,
                            " depends on this URL, which could not be parsed as a package URL:\n\n    {s}.",
                            .{edge.spec},
                        ),
                        .unresolvable_local => try self.addOwnerDiagnostic(
                            "Invalid Package Dependency",
                            owner,
                            " depends on this local path, which could not be resolved to an existing file:\n\n    {s}\n\n" ++
                                "--replace-dep matches local dependencies by their resolved file, so every local dependency in the graph must exist.",
                            .{edge.spec},
                        ),
                        .absolute_path => try self.addOwnerDiagnostic(
                            "Absolute Platform Path",
                            owner,
                            " declares this platform with an absolute path:\n\n    {s}\n\n" ++
                                "Absolute paths are not allowed for platform specifications. Use a relative path like ../path/to/platform or a URL.",
                            .{edge.spec},
                        ),
                    }
                },
                .url => |target| {
                    const choice = walk_result.candidates.get(target.group).?;
                    const node = self.url_nodes.get(choice.hash).?;
                    try self.checkEdgeKind(walk_result, edge, node.kind);
                },
                .local => |group| {
                    const abs = group[2..];
                    const node = self.local_nodes.get(abs).?;
                    try self.checkEdgeKind(walk_result, edge, node.kind);
                },
                .compiler_owned => |platform| {
                    const node = self.compiler_owned_nodes.get(platform).?;
                    try self.checkEdgeKind(walk_result, edge, node.kind);
                },
            }
        }
        if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

        // Platform selection is graph-wide and exact. Ordinary package
        // dependencies may participate in compatible version solving, but a
        // platform is part of the app/package execution contract and every
        // declaration must name the identical source.
        const selected_platform_edge = try self.validatePlatformSelection(walk_result);
        if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

        // App pinning: the root app's versioned URL deps are exact. Any edge
        // in the final graph mentioning a higher version is an error.
        if (root_node.kind == .app) {
            var pins: std.StringHashMapUnmanaged(UrlTarget) = .{};
            for (walk_result.edges.items) |edge| {
                if (edge.parent != null) continue;
                if (edge.target != .url) continue;
                const target = edge.target.url;
                if (!target.version.isPresent()) continue;
                const gop = try pins.getOrPut(self.arena(), target.group);
                if (gop.found_existing) {
                    if (!gop.value_ptr.version.eql(target.version)) {
                        try self.addDiagnostic(
                            "Conflicting Package Versions",
                            "This app's header depends on two different versions of the same package:\n\n" ++
                                "    {s}\n    {s}\n\n" ++
                                "An app's dependency versions are exact, so it can only declare one version per package.",
                            .{ gop.value_ptr.url, target.url },
                        );
                    }
                } else {
                    gop.value_ptr.* = target;
                }
            }

            for (walk_result.edges.items) |edge| {
                if (edge.parent == null) continue;
                if (edge.target != .url) continue;
                const target = edge.target.url;
                const pin = pins.get(target.group) orelse continue;
                if (pin.version.orderWithinMajor(target.version) == .lt) {
                    const chain = try self.describeChain(walk_result, edge.parent);
                    try self.addDiagnostic(
                        "Package Version Conflict",
                        "This app's header depends on exactly this package version:\n\n    {s}\n\n" ++
                            "but a dependency needs version {d}.{d}.{d} of it:\n\n{s}    which depends on {s}\n\n" ++
                            "An app's dependency versions are exact. Either upgrade the app's header to " ++
                            "version {d}.{d}.{d}, or stop depending on the package that needs it.",
                        .{
                            pin.url,
                            target.version.major,
                            target.version.minor,
                            target.version.patch,
                            chain,
                            target.url,
                            target.version.major,
                            target.version.minor,
                            target.version.patch,
                        },
                    );
                }
            }
            if (self.diagnostics.items.len > 0) return error.ResolutionFailed;
        }

        try self.checkCycles(walk_result);
        if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

        try self.checkReplacements(walk_result);
        if (self.diagnostics.items.len > 0) return error.ResolutionFailed;

        // Build the Resolved structure with its own arena so it can outlive
        // the resolver.
        const result_arena = try self.gpa.create(base.SingleThreadArena);
        result_arena.* = base.SingleThreadArena.init(self.gpa);
        errdefer {
            result_arena.deinit();
            self.gpa.destroy(result_arena);
        }
        const out = result_arena.allocator();

        var group_to_index: std.StringHashMapUnmanaged(u32) = .{};
        defer group_to_index.deinit(self.gpa);

        var packages = std.ArrayListUnmanaged(Resolved.Package).empty;

        // Index 0: the root. A URL-launched root carries its bundle URL as
        // both identity and UrlInfo, exactly like a URL dependency would.
        const root_url_info: ?Resolved.UrlInfo = if (self.root_url) |url| blk: {
            const parsed = base.url.parseUrlPath(url) catch unreachable; // BuildEnv.setRootUrl rejects URLs parseUrlPath does not accept
            break :blk .{
                .url = try out.dupe(u8, url),
                .url_id = parsed.url_id,
                .version = parsed.version,
                .hash = try out.dupe(u8, parsed.hash),
            };
        } else null;
        try packages.append(out, .{
            .kind = root_node.kind,
            .identity = if (root_url_info) |info| info.url else try out.dupe(u8, root_path),
            .root_file = try out.dupe(u8, root_node.root_file),
            .root_dir = try out.dupe(u8, root_node.root_dir),
            .root_source_hash = root_node.root_source_hash,
            .url = root_url_info,
            .compiler_owned_platform = root_node.compiler_owned_platform,
            .deps = &.{},
        });
        const root_local_group = try std.fmt.allocPrint(self.arena(), "l@{s}", .{root_path});
        try group_to_index.put(self.gpa, root_local_group, Resolved.root_index);

        for (walk_result.followed.items) |group| {
            if (group_to_index.contains(group)) continue;
            const choice = walk_result.candidates.get(group).?;

            if (group[0] == 'l') {
                const abs = group[2..];
                const node = self.local_nodes.get(abs).?;
                try group_to_index.put(self.gpa, try self.arena().dupe(u8, group), @intCast(packages.items.len));
                try packages.append(out, .{
                    .kind = node.kind,
                    .identity = try out.dupe(u8, abs),
                    .root_file = try out.dupe(u8, node.root_file),
                    .root_dir = try out.dupe(u8, node.root_dir),
                    .root_source_hash = node.root_source_hash,
                    .url = null,
                    .compiler_owned_platform = node.compiler_owned_platform,
                    .deps = &.{},
                    .exposes = if (node.exposes) |exposes| try exposes.copy(out) else null,
                });
            } else if (group[0] == 'c') {
                const platform = compiler_platforms.fromGroupKey(group) orelse return error.ResolutionFailed;
                const node = self.compiler_owned_nodes.get(platform).?;
                try group_to_index.put(self.gpa, try self.arena().dupe(u8, group), @intCast(packages.items.len));
                try packages.append(out, .{
                    .kind = node.kind,
                    .identity = try out.dupe(u8, compiler_platforms.identity(platform)),
                    .root_file = try out.dupe(u8, node.root_file),
                    .root_dir = try out.dupe(u8, node.root_dir),
                    .root_source_hash = node.root_source_hash,
                    .url = null,
                    .compiler_owned_platform = platform,
                    .deps = &.{},
                });
            } else {
                const node = self.url_nodes.get(choice.hash).?;
                const parsed = base.url.parseUrlPath(choice.url) catch unreachable; // URL-group candidates are recorded only after parseUrlPath accepted their spec
                try group_to_index.put(self.gpa, try self.arena().dupe(u8, group), @intCast(packages.items.len));
                try packages.append(out, .{
                    .kind = node.kind,
                    .identity = try out.dupe(u8, choice.url),
                    .root_file = try out.dupe(u8, node.root_file),
                    .root_dir = try out.dupe(u8, node.root_dir),
                    .root_source_hash = node.root_source_hash,
                    .url = .{
                        .url = try out.dupe(u8, choice.url),
                        .url_id = parsed.url_id,
                        .version = parsed.version,
                        .hash = try out.dupe(u8, parsed.hash),
                    },
                    .compiler_owned_platform = node.compiler_owned_platform,
                    .deps = &.{},
                    .exposes = if (node.exposes) |exposes| try exposes.copy(out) else null,
                });
            }
        }

        // Wire dependency lists.
        var dep_lists = try self.gpa.alloc(std.ArrayListUnmanaged(Resolved.Dep), packages.items.len);
        defer self.gpa.free(dep_lists);
        for (dep_lists) |*list| list.* = .empty;

        for (walk_result.edges.items) |edge| {
            const parent_index: u32 = if (edge.parent) |parent_group|
                group_to_index.get(parent_group).?
            else
                Resolved.root_index;

            const target_group = switch (edge.target) {
                .url => |t| t.group,
                .local => |g| g,
                .compiler_owned => |platform| compiler_platforms.groupKey(platform),
                .invalid => unreachable, // would have failed above
            };
            const target_index = group_to_index.get(target_group).?;

            try dep_lists[parent_index].append(out, .{
                .alias = try out.dupe(u8, edge.alias),
                .target = target_index,
                .is_platform = edge.is_platform,
                // A replaced declaration has no declared version of its
                // effective package, so solving cannot have "bumped" it.
                .declared_version = if (edge.replacement == null and edge.target == .url and edge.target.url.version.isPresent())
                    edge.target.url.version
                else
                    null,
                .declared_spec = try out.dupe(u8, edge.spec),
                .replaced_by = if (edge.replacement) |index| try out.dupe(u8, self.replacements[index].new_spec) else null,
                .through_link = edge.through_link,
            });
        }

        for (packages.items, dep_lists) |*package, *list| {
            package.deps = list.items;
        }

        const selected_platform_index: ?u32 = if (root_node.kind == .platform)
            Resolved.root_index
        else if (selected_platform_edge) |edge| blk: {
            const group = switch (edge.target) {
                .url => |target| target.group,
                .local => |group| group,
                .compiler_owned => |platform| compiler_platforms.groupKey(platform),
                .invalid => unreachable, // an invalid edge records a diagnostic, which returned ResolutionFailed above
            };
            break :blk group_to_index.get(group).?;
        } else null;

        return .{
            .arena = result_arena,
            .packages = packages.items,
            .selected_platform_index = selected_platform_index,
        };
    }

    fn validatePlatformSelection(self: *Resolver, walk_result: *const WalkResult) Allocator.Error!?Edge {
        var selected: ?Edge = null;

        // A root declaration is authoritative. If this is a package-root graph
        // with only transitive declarations, source-order BFS provides a stable
        // representative after equality has been checked.
        for (walk_result.edges.items) |edge| {
            if (edge.is_platform and edge.parent == null and edge.target != .invalid) {
                selected = edge;
                break;
            }
        }
        if (selected == null) {
            for (walk_result.edges.items) |edge| {
                if (edge.is_platform and edge.target != .invalid) {
                    selected = edge;
                    break;
                }
            }
        }
        const expected = selected orelse return null;

        for (walk_result.edges.items) |edge| {
            if (!edge.is_platform or edge.target == .invalid) continue;
            if (platformTargetsEqual(expected.target, edge.target)) continue;

            const expected_owner = describeOwner(walk_result, expected.parent);
            const actual_owner = describeOwner(walk_result, edge.parent);
            var parts = std.ArrayList(MessagePart).empty;
            try appendOwnerParts(self.arena(), &parts, expected_owner);
            try parts.append(self.arena(), .{ .text = try std.fmt.allocPrint(self.arena(), " selects this platform:\n\n    {s}\n\nbut ", .{try self.describeEdgeSource(expected)}) });
            try appendOwnerParts(self.arena(), &parts, actual_owner);
            try parts.append(self.arena(), .{ .text = try std.fmt.allocPrint(
                self.arena(),
                " selects a different platform:\n\n    {s}\n\n" ++
                    "Every app and package in one build must declare the identical platform version and content hash.",
                .{try self.describeEdgeSource(edge)},
            ) });
            try self.addPathDiagnostic("Platform Dependency Mismatch", parts.items);
        }
        return expected;
    }

    fn platformTargetsEqual(a: Edge.Target, b: Edge.Target) bool {
        if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
        return switch (a) {
            .url => |left| std.mem.eql(u8, left.group, b.url.group) and
                left.version.eql(b.url.version) and
                std.mem.eql(u8, left.hash, b.url.hash),
            .local => |left| std.mem.eql(u8, left, b.local),
            .compiler_owned => |left| left == b.compiler_owned,
            .invalid => false,
        };
    }

    /// A declaration's source for diagnostics: the declared spelling, plus
    /// the effective source when a flag redirected it.
    fn describeEdgeSource(self: *Resolver, edge: Edge) Allocator.Error![]const u8 {
        const index = edge.replacement orelse return edge.spec;
        return try std.fmt.allocPrint(self.arena(), "{s} (replaced by {s})", .{ edge.spec, self.replacements[index].new_spec });
    }

    fn checkEdgeKind(self: *Resolver, walk_result: *const WalkResult, declared_edge: Edge, target_kind: HeaderKind) Allocator.Error!void {
        var edge = declared_edge;
        edge.spec = try self.describeEdgeSource(declared_edge);
        const owner = describeOwner(walk_result, edge.parent);
        if (target_kind == .app) {
            try self.addOwnerDiagnostic(
                "Invalid Package Dependency",
                owner,
                " depends on {s}, which is an app. Packages may not depend on apps.",
                .{edge.spec},
            );
            return;
        }
        if (edge.is_platform) {
            if (target_kind != .platform) {
                try self.addOwnerDiagnostic(
                    "Invalid Platform",
                    owner,
                    " declares {s} as its platform, but that package does not have a platform header.",
                    .{edge.spec},
                );
            }
            return;
        }
        if (target_kind == .platform) {
            try self.addOwnerDiagnostic(
                "Invalid Package Dependency",
                owner,
                " depends on {s}, which is a platform. Mark this dependency with the `platform` keyword.",
                .{edge.spec},
            );
        } else if (target_kind == .module) {
            try self.addOwnerDiagnostic(
                "Invalid Package Dependency",
                owner,
                " depends on {s}, which is not a package. A package dependency must name a file with a `package` header.",
                .{edge.spec},
            );
            try self.locateLastDiagnostic(edge);
        }
    }

    /// Load source only on rejection; cached dependency offsets never require
    /// parsing a successful dependency graph again.
    fn locateLastDiagnostic(self: *Resolver, edge: Edge) Allocator.Error!void {
        if (edge.region.start.offset == edge.region.end.offset) return;
        const read_source = self.fetcher.readSourceFn orelse return;
        const source = (try read_source(self.fetcher.ctx, self.gpa, edge.declaring_file)) orelse return;
        defer self.gpa.free(source);
        // A file may have changed since its header was scanned. The existing
        // path diagnostic remains valid, but stale offsets cannot highlight it.
        if (edge.region.end.offset > source.len) return;
        var env = try base.CommonEnv.init(self.gpa, source);
        defer env.deinit(self.gpa);
        try env.calcLineStarts(self.gpa);
        const report = &self.diagnostics.items[self.diagnostics.items.len - 1].located.?;
        const filename = try report.addOwnedString(edge.declaring_file);
        try report.document.addSourceRegion(env.calcRegionInfo(edge.region), .error_highlight, filename, source, env.line_starts.items());
    }

    /// Who declared a dependency, as a diagnostic's text names it: lead
    /// text, then the declaring package's location when it has one.
    const Owner = struct {
        lead: []const u8,
        path: ?[]const u8 = null,
    };

    fn appendOwnerParts(arena_allocator: Allocator, parts: *std.ArrayList(MessagePart), owner: Owner) Allocator.Error!void {
        try parts.append(arena_allocator, .{ .text = owner.lead });
        if (owner.path) |path| try parts.append(arena_allocator, .{ .path = path });
    }

    fn describeOwner(walk_result: *const WalkResult, parent: ?[]const u8) Owner {
        const parent_group = parent orelse return .{ .lead = "This project's header" };
        const choice = walk_result.candidates.get(parent_group) orelse return .{ .lead = "A dependency" };
        return .{ .lead = "The package at ", .path = choice.url };
    }

    /// Render the chain of dependencies from the root down to (and including)
    /// `group`, one per line, for error messages.
    fn describeChain(self: *Resolver, walk_result: *const WalkResult, group: ?[]const u8) Allocator.Error![]const u8 {
        var links = std.ArrayListUnmanaged([]const u8).empty;
        var current = group;
        while (current) |g| {
            const choice = walk_result.candidates.get(g) orelse break;
            try links.append(self.arena(), choice.url);
            const link = walk_result.parents.get(g) orelse break;
            current = link.parent;
        }

        var out = std.ArrayListUnmanaged(u8).empty;
        try out.appendSlice(self.arena(), "    this app depends on ");
        var i = links.items.len;
        while (i > 0) {
            i -= 1;
            try out.appendSlice(self.arena(), links.items[i]);
            try out.appendSlice(self.arena(), "\n");
            if (i > 0) {
                try out.appendSlice(self.arena(), "    which depends on ");
            }
        }
        return out.items;
    }

    fn checkCycles(self: *Resolver, walk_result: *const WalkResult) Allocator.Error!void {
        // Build adjacency over final groups (root = "" sentinel).
        var adjacency: std.StringHashMapUnmanaged(std.ArrayListUnmanaged([]const u8)) = .{};
        for (walk_result.edges.items) |edge| {
            const from = edge.parent orelse "";
            const to = switch (edge.target) {
                .url => |t| t.group,
                .local => |g| g,
                .compiler_owned => |platform| compiler_platforms.groupKey(platform),
                .invalid => continue,
            };
            const gop = try adjacency.getOrPut(self.arena(), from);
            if (!gop.found_existing) gop.value_ptr.* = .empty;
            try gop.value_ptr.append(self.arena(), to);
        }

        const Color = enum { white, gray, black };
        var colors: std.StringHashMapUnmanaged(Color) = .{};

        const Frame = struct {
            group: []const u8,
            next_child: usize,
        };
        var stack = std.ArrayListUnmanaged(Frame).empty;
        try stack.append(self.arena(), .{ .group = "", .next_child = 0 });
        try colors.put(self.arena(), "", .gray);

        while (stack.items.len > 0) {
            const frame = &stack.items[stack.items.len - 1];
            const children: []const []const u8 = if (adjacency.get(frame.group)) |list| list.items else &.{};
            if (frame.next_child >= children.len) {
                try colors.put(self.arena(), frame.group, .black);
                stack.items.len -= 1;
                continue;
            }
            const child = children[frame.next_child];
            frame.next_child += 1;
            const color = colors.get(child) orelse .white;
            switch (color) {
                .white => {
                    try colors.put(self.arena(), child, .gray);
                    try stack.append(self.arena(), .{ .group = child, .next_child = 0 });
                },
                .gray => {
                    // Found a cycle: everything on the stack from `child` up.
                    var cycle = std.ArrayListUnmanaged(u8).empty;
                    var in_cycle = false;
                    for (stack.items) |entry| {
                        if (std.mem.eql(u8, entry.group, child)) in_cycle = true;
                        if (!in_cycle) continue;
                        const choice = walk_result.candidates.get(entry.group) orelse continue;
                        try cycle.appendSlice(self.arena(), "    ");
                        try cycle.appendSlice(self.arena(), choice.url);
                        try cycle.appendSlice(self.arena(), "\n");
                    }
                    if (walk_result.candidates.get(child)) |choice| {
                        try cycle.appendSlice(self.arena(), "    ");
                        try cycle.appendSlice(self.arena(), choice.url);
                        try cycle.appendSlice(self.arena(), "\n");
                    }
                    try self.addDiagnostic(
                        "Package Cycle",
                        "These packages depend on each other in a cycle:\n\n{s}\nPackages cannot depend on each other in cycles.",
                        .{cycle.items},
                    );
                    return;
                },
                .black => {},
            }
        }
    }
};

fn specIsUrlLike(spec: []const u8) bool {
    return std.mem.find(u8, spec, "://") != null;
}

fn stringLessThan(_: void, a: []const u8, b: []const u8) bool {
    return std.mem.lessThan(u8, a, b);
}

fn chosenEquals(
    a: *const std.StringHashMapUnmanaged(GroupChoice),
    b: *const std.StringHashMapUnmanaged(GroupChoice),
) bool {
    if (a.count() != b.count()) return false;
    var it = a.iterator();
    while (it.next()) |entry| {
        const other = b.get(entry.key_ptr.*) orelse return false;
        if (!entry.value_ptr.version.eql(other.version)) return false;
        if (!std.mem.eql(u8, entry.value_ptr.hash, other.hash)) return false;
    }
    return true;
}

fn copyFetchedPackage(allocator: Allocator, fetched: FetchedPackage) Allocator.Error!FetchedPackage {
    const deps = try allocator.alloc(ScannedDep, fetched.deps.len);
    for (deps, fetched.deps) |*dep, source| {
        dep.* = .{
            .alias = try allocator.dupe(u8, source.alias),
            .spec = try allocator.dupe(u8, source.spec),
            .region = source.region,
            .is_platform = source.is_platform,
            .compiler_owned_platform = source.compiler_owned_platform,
        };
    }
    return .{
        .kind = fetched.kind,
        .root_file = try allocator.dupe(u8, fetched.root_file),
        .root_dir = try allocator.dupe(u8, fetched.root_dir),
        .root_source_hash = fetched.root_source_hash,
        .content_bytes = fetched.content_bytes,
        .compiler_owned_platform = fetched.compiler_owned_platform,
        .deps = deps,
        .exposes = if (fetched.exposes) |exposes| try exposes.copy(allocator) else null,
    };
}

fn deinitHeaderReports(reports: *HeaderReports) void {
    for (reports.items) |*report| report.deinit();
    reports.deinit();
}

/// Scan a Roc source file's header for its kind and declared dependencies,
/// and a package's for what it exposes. Allocates returned strings with
/// `allocator`; uses `gpa` for scratch.
///
/// A header with tokenize or parse problems, or a file rejected by source
/// policy (see `parse.AST.source_rejected`) wherever the offending text is,
/// is rejected with `error.HeaderParseFailed`, after a located report for
/// each problem (allocated with `gpa`) is appended to `rejection_reports`.
/// Reports name the file as `root_file_abs`.
pub fn scanHeaderSource(
    allocator: Allocator,
    gpa: Allocator,
    root_file_abs: []const u8,
    src: []const u8,
    rejection_reports: *HeaderReports,
) error{ OutOfMemory, HeaderParseFailed }!FetchedPackage {
    var env = try base.CommonEnv.init(gpa, src);
    defer env.deinit(gpa);
    try env.calcLineStarts(gpa);

    const ast = try parse.header(gpa, &env);
    defer ast.deinit();

    const header = ast.store.getHeader(@fromBackingInt(@intCast(ast.root_node_idx)));

    // Only the header is scanned, so tokenizer problems past its end are the
    // module's own business, unless source policy rejects the file: then
    // nothing it declares is acted on, and every problem is reported. A
    // malformed header always carries a parse problem, so it is rejected
    // through the parse diagnostics.
    const header_end_offset = ast.headerEndOffset(header);
    var rejected = ast.source_rejected or ast.parse_diagnostics.items.len > 0;
    for (ast.tokenize_diagnostics.items) |diagnostic| {
        if (!ast.source_rejected and diagnostic.region.start.offset >= header_end_offset) continue;
        rejected = true;
        var report = try ast.tokenizeDiagnosticToReport(diagnostic, gpa, root_file_abs);
        errdefer report.deinit();
        try rejection_reports.append(report);
    }
    for (ast.parse_diagnostics.items) |diagnostic| {
        var report = try ast.parseDiagnosticToReport(&env, diagnostic, gpa, root_file_abs);
        errdefer report.deinit();
        try rejection_reports.append(report);
    }
    if (rejected) return error.HeaderParseFailed;

    var scanned = try scanParsedHeader(allocator, root_file_abs, ast, header);
    if (header == .package) {
        errdefer scanned.deinit(allocator);
        scanned.exposes = try scanPackageExposes(allocator, gpa, src);
    }
    return scanned;
}

/// What the package whose root source is `src`, with a header that parses
/// without problems, exposes. Exposed names can be bound by imports after
/// the header, so this parses the whole file.
fn scanPackageExposes(allocator: Allocator, gpa: Allocator, src: []const u8) Allocator.Error!Exposes {
    var env = try base.CommonEnv.init(gpa, src);
    defer env.deinit(gpa);
    const ast = try parse.file(gpa, &env);
    defer ast.deinit();

    // A package header that parses alone parses the same way at the start of
    // its file.
    const header = ast.store.getHeader(ast.store.getFile().header);
    std.debug.assert(header == .package);
    const exposes = header.package.exposes;
    var surface = module_discovery.extractPublicSurface(ast, exposes, .package, gpa) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.ImportEscapesPackageRoot => return .escapes_package_root,
    };
    defer surface.deinit(gpa);
    std.debug.assert(surface.root_names.items.len == 0);
    return try (Exposes{ .modules = surface.modules.items }).copy(allocator);
}

/// Extract dependency-resolution input from an already parsed Roc header.
/// This lets callers that need other header metadata hand the exact same parse
/// to the resolver instead of reading and parsing the root file a second time.
///
/// The header must have parsed without tokenize or parse problems: the parser
/// guarantees such a header's dependency record holds only plain string
/// sources and compiler-owned platform references.
pub fn scanParsedHeader(
    allocator: Allocator,
    root_file_abs: []const u8,
    ast: *parse.AST,
    header: parse.AST.Header,
) Allocator.Error!FetchedPackage {
    var deps = std.ArrayListUnmanaged(ScannedDep).empty;
    errdefer {
        for (deps.items) |dep| {
            allocator.free(dep.alias);
            allocator.free(dep.spec);
        }
        deps.deinit(allocator);
    }

    const root_file = try allocator.dupe(u8, root_file_abs);
    errdefer allocator.free(root_file);
    const root_dir = try allocator.dupe(u8, std.fs.path.dirname(root_file_abs) orelse ".");
    errdefer allocator.free(root_dir);

    const kind: HeaderKind = switch (header) {
        .app => |a| blk: {
            // An app header with no platform entry names the built-in Echo
            // platform, which the default-app staging supplies; there is no
            // platform edge to scan here.
            if (a.platform_idx) |platform_idx| try appendPlatformDep(allocator, ast, platform_idx, &deps);
            // The packages collection includes the platform field, which is
            // already recorded above as the platform edge, and the compiler
            // version pin, which is not a dependency at all.
            try appendPackagesCollection(allocator, ast, a.packages, a.platform_idx, a.roc_version, &deps);
            break :blk .app;
        },
        .package => |p| blk: {
            if (p.platform_idx) |platform_idx| try appendPlatformDep(allocator, ast, platform_idx, &deps);
            try appendPackagesCollection(allocator, ast, p.packages, p.platform_idx, p.roc_version, &deps);
            break :blk .package;
        },
        .platform => |p| blk: {
            try appendPackagesCollection(allocator, ast, p.packages, null, p.roc_version, &deps);
            break :blk .platform;
        },
        .module, .hosted, .type_module, .default_app => .module,
        .malformed => base.invariant("scanned a malformed header, which always carries a parse problem", .{}),
    };

    return .{
        .kind = kind,
        .root_file = root_file,
        .root_dir = root_dir,
        .root_source_hash = null,
        .content_bytes = 0,
        .compiler_owned_platform = null,
        .deps = try deps.toOwnedSlice(allocator),
    };
}

/// Record a header's platform field as its platform edge: a path or URL
/// string, or a compiler-owned platform ident.
fn appendPlatformDep(
    allocator: Allocator,
    ast: *parse.AST,
    platform_idx: parse.AST.RecordField.Idx,
    deps: *std.ArrayListUnmanaged(ScannedDep),
) Allocator.Error!void {
    const platform_field = ast.store.getRecordField(platform_idx);
    const value_expr = platform_field.value.asSupplied() orelse
        base.invariant("a parsed platform entry always has a value", .{});
    switch (ast.store.getExpr(value_expr)) {
        .string => {
            const spec = try stringFromExpr(allocator, ast, value_expr);
            try appendScannedDep(allocator, deps, ast.resolve(platform_field.name), spec, true);
            deps.items[deps.items.len - 1].region = ast.tokenizedRegionToRegion(ast.store.getExpr(value_expr).to_tokenized_region());
        },
        .ident => |ident| {
            const platform = compiler_platforms.fromHeaderIdent(ast.resolve(ident.token)) orelse
                base.invariant("the parser only accepts compiler-owned platform idents", .{});
            try appendCompilerOwnedScannedDep(allocator, deps, ast.resolve(platform_field.name), platform);
            deps.items[deps.items.len - 1].region = ast.tokenizedRegionToRegion(ast.store.getExpr(value_expr).to_tokenized_region());
        },
        .int,
        .frac,
        .typed_int,
        .typed_frac,
        .single_quote,
        .string_part,
        .multiline_string,
        .typed_string,
        .typed_multiline_string,
        .list,
        .tuple,
        .record,
        .tag,
        .lambda,
        .apply,
        .record_updater,
        .field_access,
        .method_call,
        .tuple_access,
        .incomplete_access,
        .arrow_call,
        .var_update_call,
        .bin_op,
        .suffix_single_question,
        .unary_op,
        .if_then_else,
        .if_without_else,
        .match,
        .dbg,
        .crash,
        .record_builder,
        .nominal_record,
        .nominal_apply,
        .ellipsis,
        .@"break",
        .@"return",
        .block,
        .for_expr,
        .malformed,
        => base.invariant("the parser only accepts a string or compiler-owned ident after `platform`", .{}),
    }
}

fn appendPackagesCollection(
    allocator: Allocator,
    ast: *parse.AST,
    packages: parse.AST.Collection.Idx,
    skip_platform: ?parse.AST.RecordField.Idx,
    skip_roc_version: ?parse.AST.RecordField.Idx,
    deps: *std.ArrayListUnmanaged(ScannedDep),
) Allocator.Error!void {
    const coll = ast.store.getCollection(packages);
    const fields = ast.store.recordFieldSlice(.{ .span = coll.span });
    for (fields) |idx| {
        if (skip_platform) |skip| {
            if (idx == skip) continue;
        }
        if (skip_roc_version) |skip| {
            if (idx == skip) continue;
        }
        const field = ast.store.getRecordField(idx);
        const value_expr = field.value.asSupplied() orelse
            base.invariant("the parser rejects punned dependency entries", .{});
        const spec = try stringFromExpr(allocator, ast, value_expr);
        try appendScannedDep(allocator, deps, ast.resolve(field.name), spec, false);
        deps.items[deps.items.len - 1].region = ast.tokenizedRegionToRegion(ast.store.getExpr(value_expr).to_tokenized_region());
    }
}

fn appendScannedDep(
    allocator: Allocator,
    deps: *std.ArrayListUnmanaged(ScannedDep),
    alias: []const u8,
    owned_spec: []const u8,
    is_platform: bool,
) Allocator.Error!void {
    errdefer allocator.free(owned_spec);
    const owned_alias = try allocator.dupe(u8, alias);
    errdefer allocator.free(owned_alias);
    try deps.append(allocator, .{
        .alias = owned_alias,
        .spec = owned_spec,
        .is_platform = is_platform,
    });
}

fn appendCompilerOwnedScannedDep(
    allocator: Allocator,
    deps: *std.ArrayListUnmanaged(ScannedDep),
    alias: []const u8,
    platform: CompilerOwnedPlatform,
) Allocator.Error!void {
    const owned_alias = try allocator.dupe(u8, alias);
    errdefer allocator.free(owned_alias);
    const spec = try allocator.dupe(u8, compiler_platforms.headerSpecText(platform));
    errdefer allocator.free(spec);
    try deps.append(allocator, .{
        .alias = owned_alias,
        .spec = spec,
        .is_platform = true,
        .compiler_owned_platform = platform,
    });
}

/// The text of a dependency source. The parser guarantees it is a string
/// literal made only of plain parts (no interpolation or escapes), and the
/// tokenizer rejects control characters such as NUL inside it.
fn stringFromExpr(allocator: Allocator, ast: *parse.AST, expr_idx: parse.AST.Expr.Idx) Allocator.Error![]const u8 {
    const expr = ast.store.getExpr(expr_idx);
    if (expr != .string) base.invariant("the parser only accepts string dependency sources", .{});

    var buf = std.ArrayListUnmanaged(u8).empty;
    errdefer buf.deinit(allocator);
    for (ast.store.exprSlice(expr.string.parts)) |part_idx| {
        const part = ast.store.getExpr(part_idx);
        if (part != .string_part) base.invariant("the parser rejects interpolated dependency sources", .{});
        try buf.appendSlice(allocator, ast.resolve(part.string_part.token));
    }
    return try buf.toOwnedSlice(allocator);
}

/// Move a finished staging directory into its final slot in the package
/// cache. Returns false when the package turned out to be there already, in
/// which case the staging copy has been discarded. The error is the final
/// rename's, when the slot could not be filled at all.
pub fn publishStagedPackage(
    fs: CoreCtx,
    allocator: Allocator,
    staging_dir: []const u8,
    package_dir: []const u8,
    root_file: []const u8,
) (Allocator.Error || CoreCtx.RenameError)!bool {
    fs.rename(staging_dir, package_dir) catch {
        // Losing this rename means another process published the same
        // hash first, which costs nothing: bundles are content-addressed
        // and the hash is verified while extracting, so their bytes are
        // our bytes.
        if (fs.fileExists(root_file)) {
            fs.deleteTree(staging_dir) catch {};
            return false;
        }

        // Otherwise the slot holds a directory with no entry point in it,
        // left by an interrupted extraction or by a compiler old enough
        // to have extracted in place. Nothing can ever resolve against
        // it, so replace it rather than leave the cache poisoned until
        // someone deletes it by hand.
        //
        // Replace it by moving it aside, not by deleting it in place. A
        // concurrent process may publish a good copy between the check
        // above and here, and deleting that copy would tear it out from
        // under whoever is already reading it, file by file. With two
        // renames the slot is only ever empty for the instant between
        // them.
        const trash_dir = try cacheStagingPath(fs.std_io, allocator, package_dir);
        fs.rename(package_dir, trash_dir) catch {};
        defer fs.deleteTree(trash_dir) catch {};
        fs.rename(staging_dir, package_dir) catch |rename_err| {
            fs.deleteTree(staging_dir) catch {};
            // Someone published in the gap between that move and this
            // retry. Their copy is as good as ours.
            if (fs.fileExists(root_file)) return false;
            return rename_err;
        };
    };
    return true;
}

/// How old a package staging directory must be before a sweep may delete it.
/// Far longer than any download lives, so age alone proves abandonment.
const stale_staging_ns: i128 = 24 * std.time.ns_per_hour;

/// Delete cache entries that nothing reads again and that only cost disk:
/// package staging directories and sidecar temp files left behind by
/// processes that died before publishing or cleaning up, and sidecar files
/// in the format older compilers named `<hash>.deps.json`. Only staging
/// entries older than `stale_staging_ns` go, since a younger one may belong
/// to a download or sidecar write still in flight. Best effort: a sweep that
/// fails costs nothing but the disk it would have freed.
pub fn sweepStalePackageCacheEntries(fs: CoreCtx, allocator: Allocator, cache_dir: []const u8) void {
    // Staging entries and sidecars only ever sit directly under the cache
    // directory, so the sweep never needs to walk into the cached packages
    // themselves.
    const entries = fs.listDirTop(cache_dir, allocator) catch return;
    const now = fs.timestampNow();
    for (entries) |entry| {
        switch (entry.kind) {
            .file => {
                if (std.mem.endsWith(u8, entry.path, Sidecar.json_file_suffix)) {
                    fs.deleteFile(entry.path) catch {};
                } else if (isStaleStagingEntry(fs, entry.path, now)) {
                    fs.deleteFile(entry.path) catch {};
                }
            },
            .directory => {
                if (isStaleStagingEntry(fs, entry.path, now)) fs.deleteTree(entry.path) catch {};
            },
            .other => {},
        }
    }
}

/// Whether `path` is a staging entry (named by `cacheStagingPath`) old enough
/// that no live process can still be writing it.
fn isStaleStagingEntry(fs: CoreCtx, path: []const u8, now: i128) bool {
    if (!std.mem.endsWith(u8, path, ".tmp")) return false;
    const info = fs.stat(path) catch return false;
    const mtime = info.mtime_ns orelse return false;
    return now - mtime > stale_staging_ns;
}

/// A staging path next to a cache entry's final path (a package directory
/// or a sidecar file), so publishing is a rename within a single directory
/// rather than a copy across filesystems. The random component keeps
/// concurrent processes writing the same entry out of each other's way, and
/// the `.tmp` suffix is what the stale sweep matches.
pub fn cacheStagingPath(std_io: std.Io, allocator: Allocator, final_path: []const u8) Allocator.Error![]u8 {
    var suffix: [8]u8 = undefined;
    std_io.random(&suffix);
    return std.fmt.allocPrint(allocator, "{s}.{s}.tmp", .{ final_path, std.fmt.bytesToHex(suffix, .lower) });
}

/// The production fetcher: downloads bundles through the CoreCtx vtable into
/// the hash-addressed cache, scans headers, and maintains sidecar files so
/// warm-cache resolution never re-parses bundle headers.
pub const CtxFetcher = struct {
    fs: CoreCtx,
    gpa: Allocator,
    /// Directory holding one subdirectory per bundle hash, or null when
    /// downloads are unsupported (freestanding targets).
    cache_packages_dir: ?[]const u8,
    /// Optional root for materialized compiler-owned source packages.
    compiler_owned_source_dir: ?[]const u8 = null,

    fn readSourceImpl(ctx: ?*anyopaque, allocator: Allocator, path: []const u8) Allocator.Error!?[]u8 {
        const self: *CtxFetcher = @ptrCast(@alignCast(ctx.?));
        return self.readNormalizedSource(allocator, path) catch |err| switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            else => null,
        };
    }

    pub fn fetcher(self: *CtxFetcher) Fetcher {
        return .{
            .ctx = self,
            .readSourceFn = readSourceImpl,
            .fetchUrlFn = fetchUrlImpl,
            .loadLocalFn = loadLocalImpl,
            .loadCompilerOwnedPlatformFn = loadCompilerOwnedPlatformImpl,
            .canonicalizeFn = canonicalizeImpl,
        };
    }

    fn canonicalizeImpl(ctx: ?*anyopaque, allocator: Allocator, path: []const u8) CanonicalizeError![]const u8 {
        const self: *CtxFetcher = @ptrCast(@alignCast(ctx.?));
        return self.fs.canonicalize(path, allocator) catch |err| switch (err) {
            error.OutOfMemory => error.OutOfMemory,
            error.FileNotFound,
            error.AccessDenied,
            error.IoError,
            => error.CannotCanonicalize,
        };
    }

    fn fetchUrlImpl(ctx: ?*anyopaque, allocator: Allocator, url: []const u8, hash: []const u8, max_expanded_bytes: ?u64, rejection_reports: *HeaderReports) FetchError!FetchedPackage {
        const self: *CtxFetcher = @ptrCast(@alignCast(ctx.?));
        const cache_dir = self.cache_packages_dir orelse return error.Unsupported;

        const package_dir = try std.fs.path.join(allocator, &.{ cache_dir, hash });
        const sidecar_path = try std.mem.concat(allocator, u8, &.{ package_dir, Sidecar.file_suffix });
        const root_file = try std.fs.path.join(allocator, &.{ package_dir, "main.roc" });

        // Warm path: a sidecar means the bundle was fully extracted and
        // scanned before. The size limit applies to cached bundles too, so
        // having a package cached never changes whether it is accepted.
        if (self.fs.fileExists(sidecar_path)) {
            if (try self.readSidecar(allocator, sidecar_path, package_dir, root_file)) |cached| {
                if (max_expanded_bytes) |max| {
                    if (cached.expanded_bytes > max) return error.ExpandedSizeLimitExceeded;
                }
                return cached.fetched;
            }
            // Unreadable or outdated sidecar: regenerate it from the
            // extracted bundle below.
        }

        var expanded_bytes: ?u64 = null;

        if (!self.fs.fileExists(root_file)) {
            expanded_bytes = try self.downloadAndPublish(allocator, url, cache_dir, package_dir, root_file, max_expanded_bytes);
            if (!self.fs.fileExists(root_file)) {
                // Bundles must have a main.roc entry point.
                return error.FileNotFound;
            }
        }

        const src = try self.readNormalizedSource(allocator, root_file);
        var scanned = try scanHeaderSource(allocator, self.gpa, root_file, src, rejection_reports);
        // The sidecar written below records this digest, so later builds
        // learn the cached root file's watch-mode state without reading it.
        const root_source_digest = base.SourceDigest.of(src);
        scanned.root_source_hash = root_source_digest.bytes;
        scanned.content_bytes = try self.measureContentBytes(allocator, package_dir, hash);

        // When the bundle was already extracted but had no sidecar, the tar
        // stream size is gone; the content size is the derivable equivalent.
        const recorded_expanded = expanded_bytes orelse scanned.content_bytes;
        if (max_expanded_bytes) |max| {
            if (recorded_expanded > max) return error.ExpandedSizeLimitExceeded;
        }

        self.writeSidecar(allocator, sidecar_path, scanned, root_source_digest, recorded_expanded) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            // A missing sidecar only costs a rescan next build.
            else => {},
        };

        return scanned;
    }

    /// Download `url` into a staging directory of our own and move it into
    /// `package_dir` once it is complete.
    ///
    /// Extracting straight into `package_dir` would publish the package the
    /// moment the download started rather than when it finished, and every
    /// other process reads this cache while we write it. A concurrent `roc`
    /// would find the directory, take it for a finished download, and either
    /// miss `main.roc` and report the package as broken or read a module that
    /// has not been written yet. Renaming a finished directory into place is
    /// atomic, so `package_dir` never exists in a half-built state.
    ///
    /// Returns the expanded size of the bundle, or null when the package was
    /// already in place, in which case the tar stream size is unknown and the
    /// caller derives the size from the extracted content instead.
    fn downloadAndPublish(
        self: *CtxFetcher,
        allocator: Allocator,
        url: []const u8,
        cache_dir: []const u8,
        package_dir: []const u8,
        root_file: []const u8,
        max_expanded_bytes: ?u64,
    ) FetchError!?u64 {
        self.fs.makePath(cache_dir) catch return error.DownloadFailed;
        sweepStalePackageCacheEntries(self.fs, allocator, cache_dir);

        const staging_dir = try cacheStagingPath(self.fs.std_io, allocator, package_dir);
        self.fs.createDir(staging_dir) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => return error.DownloadFailed,
        };

        const expanded_bytes = self.fs.fetchUrl(self.gpa, url, staging_dir, max_expanded_bytes) catch |err| {
            self.fs.deleteTree(staging_dir) catch {};
            return switch (err) {
                error.OutOfMemory => error.OutOfMemory,
                error.ExpandedSizeLimitExceeded => error.ExpandedSizeLimitExceeded,
                error.Unsupported, error.DownloadFailed => error.DownloadFailed,
            };
        };

        const published = publishStagedPackage(self.fs, allocator, staging_dir, package_dir, root_file) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => return error.DownloadFailed,
        };
        return if (published) expanded_bytes else null;
    }

    fn loadLocalImpl(ctx: ?*anyopaque, allocator: Allocator, root_file_abs: []const u8, rejection_reports: *HeaderReports) FetchError!FetchedPackage {
        const self: *CtxFetcher = @ptrCast(@alignCast(ctx.?));
        const src = try self.readNormalizedSource(allocator, root_file_abs);
        return try scanHeaderSource(allocator, self.gpa, root_file_abs, src, rejection_reports);
    }

    fn loadCompilerOwnedPlatformImpl(ctx: ?*anyopaque, allocator: Allocator, platform: CompilerOwnedPlatform, rejection_reports: *HeaderReports) FetchError!FetchedPackage {
        const self: *CtxFetcher = @ptrCast(@alignCast(ctx.?));
        const materialized = compiler_platforms.materialize(allocator, self.fs, self.compiler_owned_source_dir, platform) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => return error.Unsupported,
        };
        const src = try self.readNormalizedSource(allocator, materialized.root_file);
        var scanned = try scanHeaderSource(allocator, self.gpa, materialized.root_file, src, rejection_reports);
        scanned.content_bytes = materialized.content_bytes;
        scanned.compiler_owned_platform = platform;
        return scanned;
    }

    fn readNormalizedSource(self: *CtxFetcher, allocator: Allocator, root_file_abs: []const u8) FetchError![]u8 {
        var src = self.fs.readFile(root_file_abs, allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.AccessDenied,
            error.FileNotFound,
            error.IoError,
            error.StreamTooLong,
            => return error.FileNotFound,
        };
        src = base.source_utils.normalizeLineEndingsRealloc(allocator, src) catch return error.OutOfMemory;
        return src;
    }

    /// Sum the sizes of the bundle's extracted files. The cached archive
    /// itself ("<hash>.tar.zst") is excluded: it is the compressed input,
    /// not extracted content. Using content bytes (rather than the tar
    /// stream size) keeps the tally derivable from the extracted bundle
    /// alone, so cache deletion can never change it.
    fn measureContentBytes(self: *CtxFetcher, allocator: Allocator, package_dir: []const u8, hash: []const u8) error{OutOfMemory}!u64 {
        const archive_name = try std.fmt.allocPrint(allocator, "{s}.tar.zst", .{hash});
        const entries = self.fs.listDir(package_dir, allocator) catch return 0;
        var total: u64 = 0;
        for (entries) |entry| {
            if (std.mem.endsWith(u8, entry.path, archive_name)) continue;
            const info = self.fs.stat(entry.path) catch continue;
            if (info.kind == .file) total += info.size;
        }
        return total;
    }

    const CachedPackage = struct {
        fetched: FetchedPackage,
        expanded_bytes: u64,
    };

    fn readSidecar(self: *CtxFetcher, allocator: Allocator, sidecar_path: []const u8, package_dir: []const u8, root_file: []const u8) Allocator.Error!?CachedPackage {
        const bytes = self.fs.readFile(sidecar_path, allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.AccessDenied,
            error.FileNotFound,
            error.IoError,
            error.StreamTooLong,
            => return null,
        };
        defer allocator.free(bytes);
        const sidecar = try Sidecar.decode(allocator, bytes) orelse return null;
        defer sidecar.freeArrays(allocator);

        const deps = try allocator.alloc(ScannedDep, sidecar.deps.len);
        for (deps, sidecar.deps) |*dep, source| {
            dep.* = .{
                .alias = try allocator.dupe(u8, source.alias),
                .spec = try allocator.dupe(u8, source.spec),
                .region = source.region,
                .is_platform = source.is_platform,
                .compiler_owned_platform = source.compiler_owned_platform,
            };
        }

        return .{
            .fetched = .{
                .kind = sidecar.kind,
                .root_file = root_file,
                .root_dir = try allocator.dupe(u8, package_dir),
                .root_source_hash = sidecar.root_source_hash,
                .content_bytes = sidecar.content_bytes,
                .compiler_owned_platform = null,
                .deps = deps,
                .exposes = if (sidecar.exposes) |exposes| try exposes.copy(allocator) else null,
            },
            .expanded_bytes = sidecar.expanded_bytes,
        };
    }

    fn writeSidecar(
        self: *CtxFetcher,
        allocator: Allocator,
        sidecar_path: []const u8,
        scanned: FetchedPackage,
        root_source_digest: base.SourceDigest,
        expanded_bytes: u64,
    ) (Allocator.Error || CoreCtx.WriteError || CoreCtx.RenameError)!void {
        const sidecar = Sidecar{
            .kind = scanned.kind,
            .expanded_bytes = expanded_bytes,
            .content_bytes = scanned.content_bytes,
            .root_source_hash = root_source_digest.bytes,
            .deps = scanned.deps,
            .exposes = scanned.exposes,
        };
        const sidecar_bytes = try sidecar.encode(allocator);
        defer allocator.free(sidecar_bytes);

        // Write a temp file of this process's own and rename it into place,
        // so readers never see a partial sidecar and concurrent writers never
        // write into or rename away each other's temp files. Every writer's
        // file is correct: the content is a pure function of the
        // (content-addressed) bundle.
        const tmp_path = try cacheStagingPath(self.fs.std_io, allocator, sidecar_path);
        defer allocator.free(tmp_path);
        errdefer self.fs.deleteFile(tmp_path) catch {};
        try self.fs.writeFile(tmp_path, sidecar_bytes);
        try self.fs.rename(tmp_path, sidecar_path);
    }
};

// --- Tests ---

test "scanHeaderSource ignores tokenizer diagnostics after the header" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "app [main!] { pf: platform \"../platform/main.roc\" }\r\n" ++
        "\r\n" ++
        "multiline_str = |number|\r\n" ++
        "    \\\\Line 1\r\n" ++
        "    \\\\Line ${number.to_str()}\r\n";

    const fetched = try scanHeaderSource(gpa, gpa, "/tmp/root.roc", src, &reports);

    try std.testing.expectEqual(HeaderKind.app, fetched.kind);
    try std.testing.expectEqual(@as(usize, 1), fetched.deps.len);
    try std.testing.expectEqualStrings("pf", fetched.deps[0].alias);
    try std.testing.expectEqualStrings("../platform/main.roc", fetched.deps[0].spec);
    try std.testing.expect(fetched.deps[0].is_platform);
}

test "scanHeaderSource accepts compiler-owned glue platform" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "app [make_glue] { pf: platform glue }\n" ++
        "make_glue = |_| Ok([])\n";

    const fetched = try scanHeaderSource(gpa, gpa, "/tmp/root.roc", src, &reports);

    try std.testing.expectEqual(HeaderKind.app, fetched.kind);
    try std.testing.expectEqual(@as(usize, 1), fetched.deps.len);
    try std.testing.expectEqualStrings("pf", fetched.deps[0].alias);
    try std.testing.expectEqualStrings("platform glue", fetched.deps[0].spec);
    try std.testing.expect(fetched.deps[0].is_platform);
    try std.testing.expectEqual(CompilerOwnedPlatform.glue, fetched.deps[0].compiler_owned_platform.?);
}

test "scanHeaderSource accepts a package platform dependency" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const fetched = try scanHeaderSource(
        gpa,
        gpa,
        "/tmp/main.roc",
        "package [Wrapper] { pf: platform \"../platform/main.roc\", util: \"../util/main.roc\" }\n",
        &reports,
    );

    try std.testing.expectEqual(HeaderKind.package, fetched.kind);
    try std.testing.expectEqual(@as(usize, 2), fetched.deps.len);
    try std.testing.expectEqualStrings("pf", fetched.deps[0].alias);
    try std.testing.expect(fetched.deps[0].is_platform);
    try std.testing.expectEqualStrings("util", fetched.deps[1].alias);
    try std.testing.expect(!fetched.deps[1].is_platform);
}

test "scanHeaderSource rejects multiple package platform dependencies" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    try std.testing.expectError(
        error.HeaderParseFailed,
        scanHeaderSource(
            gpa,
            gpa,
            "/tmp/main.roc",
            "package [Wrapper] { one: platform \"../one/main.roc\", two: platform \"../two/main.roc\" }\n",
            &reports,
        ),
    );
}

test "scanHeaderSource rejects a repeated dependency shorthand" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    for ([_][]const u8{
        "package [Wrapper] { dep: \"../a/main.roc\", dep: \"../b/main.roc\" }\n",
        "app [main!] { pf: platform \"../platform/main.roc\", pf: \"../other/main.roc\" }\n",
        "platform \"p\"\n    requires {}\n    exposes []\n    packages { dep: \"../a/main.roc\", dep: \"../b/main.roc\" }\n    provides {}\n",
    }) |src| {
        reports.clearRetainingCapacity();
        try std.testing.expectError(error.HeaderParseFailed, scanHeaderSource(gpa, gpa, "/tmp/main.roc", src, &reports));
        try std.testing.expectEqual(@as(usize, 1), reports.items.len);
        try std.testing.expectEqualStrings("Duplicate Package Shorthand", reports.items[0].title);
    }
}

test "scanHeaderSource rejects dependency sources it cannot read as written" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const cases = [_]struct { src: []const u8, title: []const u8 }{
        .{ .src = "package [Wrapper] { dep: 42 }\n", .title = "Expected Package Path" },
        .{ .src = "package [Wrapper] { dep, }\n", .title = "Expected Dependency Colon" },
        .{ .src = "package [Wrapper] { dep: \"../${x}/main.roc\" }\n", .title = "Dependency Source Not Plain" },
        .{ .src = "app [main!] { pf: platform \"..\\u(2F)p/main.roc\" }\n", .title = "Dependency Source Not Plain" },
        .{ .src = "platform \"p\"\n    requires {}\n    exposes []\n    packages { dep: [] }\n    provides {}\n", .title = "Expected Package Path" },
    };
    for (cases) |case| {
        reports.clearRetainingCapacity();
        try std.testing.expectError(error.HeaderParseFailed, scanHeaderSource(gpa, gpa, "/tmp/main.roc", case.src, &reports));
        try std.testing.expectEqual(@as(usize, 1), reports.items.len);
        try std.testing.expectEqualStrings(case.title, reports.items[0].title);
    }
}

test "scanHeaderSource rejects malformed package headers" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "app [main!] { pf: platform }\n" ++
        "main! = |_| Ok({})\n";

    try std.testing.expectError(error.HeaderParseFailed, scanHeaderSource(gpa, gpa, "/tmp/root.roc", src, &reports));
}

test "scanHeaderSource rejects tokenizer diagnostics inside the header" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "app [main!] { pf: platform \"../bad\rpath\" }\n" ++
        "main! = |_| Ok({})\n";

    try std.testing.expectError(error.HeaderParseFailed, scanHeaderSource(gpa, gpa, "/tmp/root.roc", src, &reports));
    try std.testing.expect(reports.items.len > 0);
}

test "scanHeaderSource records what a package exposes, including names bound by imports after the header" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "package [Parser, Direct, Container.Blub] {}\n" ++
        "import /Internal/Parsing/Parser as Parser\n" ++
        "import Container\n";

    const scanned = try scanHeaderSource(gpa, gpa, "/tmp/main.roc", src, &reports);
    const modules = scanned.exposes.?.modules;
    try std.testing.expectEqual(@as(usize, 3), modules.len);
    try std.testing.expectEqualStrings("Parser", modules[0].name);
    try std.testing.expectEqualStrings("Internal/Parsing/Parser", modules[0].target);
    try std.testing.expectEqual(@as(?[]const u8, null), modules[0].nested_type);
    try std.testing.expectEqualStrings("Direct", modules[1].name);
    try std.testing.expectEqualStrings("Direct", modules[1].target);
    try std.testing.expectEqualStrings("Blub", modules[2].name);
    try std.testing.expectEqualStrings("Container", modules[2].target);
    try std.testing.expectEqualStrings("Blub", modules[2].nested_type.?);
}

test "scanHeaderSource records a package whose exposed name escapes its root" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "package [Parser] {}\n" ++
        "import ../Parser as Parser\n";

    const scanned = try scanHeaderSource(gpa, gpa, "/tmp/main.roc", src, &reports);
    try std.testing.expect(scanned.exposes.? == .escapes_package_root);
}

test "scanHeaderSource records no exposes for headers other than packages" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src = "platform \"p\"\n    requires {}\n    exposes []\n    packages {}\n    provides {}\n";

    const scanned = try scanHeaderSource(gpa, gpa, "/tmp/main.roc", src, &reports);
    try std.testing.expectEqual(HeaderKind.platform, scanned.kind);
    try std.testing.expectEqual(@as(?Exposes, null), scanned.exposes);
}

test "scanHeaderSource rejects a file whose source policy rejection lies after the header" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var reports = HeaderReports.init(gpa);

    const src =
        "package [Util] { dep: \"../dep/main.roc\" }\n" ++
        "# \u{202E}\n";

    try std.testing.expectError(error.HeaderParseFailed, scanHeaderSource(gpa, gpa, "/tmp/main.roc", src, &reports));
    try std.testing.expect(reports.items.len > 0);
}

const TestRegistry = struct {
    /// url -> package template. Specs inside templates are themselves
    /// registry keys (for URLs) or registry local keys (for paths).
    urls: std.StringHashMap(TestPackage),
    locals: std.StringHashMap(TestPackage),
    /// path -> canonical path, standing in for symlinks and for relative
    /// command-line paths. Paths of registered locals are already canonical.
    symlinks: std.StringHashMap([]const u8),

    const TestPackage = struct {
        kind: HeaderKind = .package,
        content_bytes: u64 = 1000,
        deps: []const ScannedDep = &.{},
    };

    fn init(gpa: Allocator) TestRegistry {
        return .{
            .urls = std.StringHashMap(TestPackage).init(gpa),
            .locals = std.StringHashMap(TestPackage).init(gpa),
            .symlinks = std.StringHashMap([]const u8).init(gpa),
        };
    }

    fn deinit(self: *TestRegistry) void {
        self.urls.deinit();
        self.locals.deinit();
        self.symlinks.deinit();
    }

    fn canonicalizeImpl(ctx: ?*anyopaque, allocator: Allocator, path: []const u8) CanonicalizeError![]const u8 {
        const self: *TestRegistry = @ptrCast(@alignCast(ctx.?));
        var key_buf: [512]u8 = undefined;
        const key = normalizedLookupKey(&key_buf, path);
        if (self.symlinks.get(key)) |target| return allocator.dupe(u8, target);
        if (self.locals.contains(key)) return allocator.dupe(u8, key);
        return error.CannotCanonicalize;
    }

    fn fetcher(self: *TestRegistry) Fetcher {
        return .{
            .ctx = self,
            .fetchUrlFn = fetchUrlImpl,
            .loadLocalFn = loadLocalImpl,
            .loadCompilerOwnedPlatformFn = loadCompilerOwnedPlatformImpl,
            .canonicalizeFn = canonicalizeImpl,
        };
    }

    fn toFetched(allocator: Allocator, package: TestPackage, root_file: []const u8, max_expanded_bytes: ?u64) FetchError!FetchedPackage {
        if (max_expanded_bytes) |max| {
            if (package.content_bytes > max) return error.ExpandedSizeLimitExceeded;
        }
        const deps = try allocator.alloc(ScannedDep, package.deps.len);
        for (deps, package.deps) |*dep, source| {
            dep.* = .{
                .alias = try allocator.dupe(u8, source.alias),
                .spec = try allocator.dupe(u8, source.spec),
                .region = source.region,
                .is_platform = source.is_platform,
                .compiler_owned_platform = source.compiler_owned_platform,
            };
        }
        return .{
            .kind = package.kind,
            .root_file = try allocator.dupe(u8, root_file),
            .root_dir = try allocator.dupe(u8, std.fs.path.dirname(root_file) orelse "/"),
            .root_source_hash = base.SourceDigest.of(root_file).bytes,
            .content_bytes = package.content_bytes,
            .compiler_owned_platform = null,
            .deps = deps,
        };
    }

    fn fetchUrlImpl(ctx: ?*anyopaque, allocator: Allocator, url: []const u8, hash: []const u8, max_expanded_bytes: ?u64, _: *HeaderReports) FetchError!FetchedPackage {
        const self: *TestRegistry = @ptrCast(@alignCast(ctx.?));
        const package = self.urls.get(url) orelse return error.DownloadFailed;
        var root_file_buf: [256]u8 = undefined;
        const root_file = std.fmt.bufPrint(&root_file_buf, "/cache/{s}/main.roc", .{hash}) catch return error.DownloadFailed;
        return toFetched(allocator, package, root_file, max_expanded_bytes);
    }

    /// Test paths in the registry are written Unix-style; on Windows the
    /// resolver hands back natively-resolved paths (backslashes, possibly a
    /// drive prefix), so lookups normalize before comparing.
    fn normalizedLookupKey(buf: []u8, path: []const u8) []const u8 {
        var trimmed = path;
        if (trimmed.len >= 2 and trimmed[1] == ':') {
            trimmed = trimmed[2..];
        }
        const len = @min(buf.len, trimmed.len);
        for (trimmed[0..len], 0..) |byte, i| {
            buf[i] = if (byte == '\\') '/' else byte;
        }
        return buf[0..len];
    }

    fn loadLocalImpl(ctx: ?*anyopaque, allocator: Allocator, root_file_abs: []const u8, _: *HeaderReports) FetchError!FetchedPackage {
        const self: *TestRegistry = @ptrCast(@alignCast(ctx.?));
        var key_buf: [512]u8 = undefined;
        const key = normalizedLookupKey(&key_buf, root_file_abs);
        const package = self.locals.get(key) orelse return error.FileNotFound;
        return toFetched(allocator, package, root_file_abs, null);
    }

    fn loadCompilerOwnedPlatformImpl(_: ?*anyopaque, allocator: Allocator, platform: CompilerOwnedPlatform, _: *HeaderReports) FetchError!FetchedPackage {
        const deps = try allocator.alloc(ScannedDep, 0);
        const root_file = switch (platform) {
            .glue => "/compiler/glue/main.roc",
        };
        return .{
            .kind = .platform,
            .root_file = try allocator.dupe(u8, root_file),
            .root_dir = try allocator.dupe(u8, std.fs.path.dirname(root_file) orelse "/"),
            .root_source_hash = compiler_platforms.sourceHash(platform),
            .content_bytes = 1,
            .compiler_owned_platform = platform,
            .deps = deps,
        };
    }
};

fn testFindPackage(resolved: *const Resolved, identity: []const u8) ?*const Resolved.Package {
    var needle_buf: [512]u8 = undefined;
    const needle = TestRegistry.normalizedLookupKey(&needle_buf, identity);
    for (resolved.packages) |*package| {
        var identity_buf: [512]u8 = undefined;
        const package_identity = TestRegistry.normalizedLookupKey(&identity_buf, package.identity);
        if (std.mem.eql(u8, package_identity, needle)) return package;
    }
    return null;
}

test "resolves a simple URL dependency" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = a_url, .is_platform = false }},
    });
    try registry.urls.put(a_url, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expectEqual(@as(usize, 2), resolved.packages.len);
    const root = resolved.packages[Resolved.root_index];
    try std.testing.expectEqual(@as(usize, 1), root.deps.len);
    try std.testing.expectEqualStrings("a", root.deps[0].alias);
    const a = resolved.packages[root.deps[0].target];
    try std.testing.expectEqualStrings(a_url, a.identity);
    try std.testing.expectEqual(Version{ .major = 1, .minor = 2, .patch = 3 }, a.url.?.version);
}

test "selects the highest minor.patch within a major version" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_123 = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    const a_131 = "https://example.com/foo/a/1.3.1/hashA131.tar.zst";
    const b_url = "https://example.com/foo/b/2.0.0/hashB2oo.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_123, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_131, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_131, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // Both the root's "a" alias and b's "a" alias point at 1.3.1.
    try std.testing.expectEqual(@as(usize, 3), resolved.packages.len);
    const winner = testFindPackage(&resolved, a_131).?;
    try std.testing.expect(testFindPackage(&resolved, a_123) == null);

    const root = resolved.packages[Resolved.root_index];
    for (root.deps) |dep| {
        if (std.mem.eql(u8, dep.alias, "a")) {
            try std.testing.expectEqualStrings(winner.identity, resolved.packages[dep.target].identity);
        }
    }
}

test "URL group keys distinguish where the version was removed" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    const good = "https://good.com/p/1.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst";
    const other_host = "https://1.2.9good.com/p/5ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXg.tar.zst";
    const good_key = try resolver.urlGroupKey(try base.url.parseUrlPath(good), good);
    const other_key = try resolver.urlGroupKey(try base.url.parseUrlPath(other_host), other_host);
    try std.testing.expectEqualStrings("v1@good.com/p\x00", good_key);
    try std.testing.expectEqualStrings("v1@\x00good.com/p", other_key);

    const good_zero = "https://good.com/p/0.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst";
    const other_zero = "https://0.2.9good.com/p/5ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXg.tar.zst";
    const good_zero_key = try resolver.urlGroupKey(try base.url.parseUrlPath(good_zero), good_zero);
    const other_zero_key = try resolver.urlGroupKey(try base.url.parseUrlPath(other_zero), other_zero);
    try std.testing.expectEqualStrings("v0.2@good.com/p\x00", good_zero_key);
    try std.testing.expectEqualStrings("v0.2@\x00good.com/p", other_zero_key);
}

test "transitive mention on another host does not replace a package" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/1.0.0/hashA.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const good = "https://good.com/p/1.2.3/4ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXf.tar.zst";
    const other_host = "https://1.2.9good.com/p/5ZGqXJtqH5n9wMmQ7nPQTU8zgHBNfZ3kcVnNcL3hKqXg.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_url, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_url, .{ .deps = &.{.{ .alias = "p", .spec = good, .is_platform = false }} });
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "other", .spec = other_host, .is_platform = false }} });
    try registry.urls.put(good, .{});
    try registry.urls.put(other_host, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expectEqual(@as(usize, 5), resolved.packages.len);
    const a = testFindPackage(&resolved, a_url).?;
    const b = testFindPackage(&resolved, b_url).?;
    try std.testing.expectEqualStrings(good, resolved.packages[a.deps[0].target].identity);
    try std.testing.expectEqualStrings(other_host, resolved.packages[b.deps[0].target].identity);
}

test "different major versions coexist as separate packages" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_v1 = "https://example.com/foo/a/1.2.3/hashA1.tar.zst";
    const a_v2 = "https://example.com/foo/a/2.4.5/hashA2.tar.zst";
    const b_url = "https://example.com/foo/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_v1, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_v1, .{});
    try registry.urls.put(a_v2, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_v2, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expectEqual(@as(usize, 4), resolved.packages.len);
    try std.testing.expect(testFindPackage(&resolved, a_v1) != null);
    try std.testing.expect(testFindPackage(&resolved, a_v2) != null);
}

test "retraction: versions mentioned only by losers do not count" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // root -> q 1.2.0 and s 1.0.0; q 1.2.0 -> r 1.5.0; s -> q 1.4.0;
    // q 1.4.0 -> r 1.2.0. Once q resolves to 1.4.0, the mention of r 1.5.0
    // is retracted and r resolves to 1.2.0.
    const q_120 = "https://example.com/q/1.2.0/hashQ12o.tar.zst";
    const q_140 = "https://example.com/q/1.4.0/hashQ14o.tar.zst";
    const r_150 = "https://example.com/r/1.5.0/hashR15o.tar.zst";
    const r_120 = "https://example.com/r/1.2.0/hashR12o.tar.zst";
    const s_100 = "https://example.com/s/1.0.0/hashS1oo.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "q", .spec = q_120, .is_platform = false },
            .{ .alias = "s", .spec = s_100, .is_platform = false },
        },
    });
    try registry.urls.put(q_120, .{ .deps = &.{.{ .alias = "r", .spec = r_150, .is_platform = false }} });
    try registry.urls.put(q_140, .{ .deps = &.{.{ .alias = "r", .spec = r_120, .is_platform = false }} });
    try registry.urls.put(r_150, .{});
    try registry.urls.put(r_120, .{});
    try registry.urls.put(s_100, .{ .deps = &.{.{ .alias = "q", .spec = q_140, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, q_140) != null);
    try std.testing.expect(testFindPackage(&resolved, r_120) != null);
    try std.testing.expect(testFindPackage(&resolved, q_120) == null);
    try std.testing.expect(testFindPackage(&resolved, r_150) == null);
}

test "app pin violation reports the dependency chain" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const a_123 = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    const a_124 = "https://example.com/foo/a/1.2.4/hashA124.tar.zst";
    const b_url = "https://example.com/foo/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = true },
            .{ .alias = "a", .spec = a_123, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(platform_url, .{ .kind = .platform });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_124, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_124, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
    const diagnostic = resolver.diagnostics.items[0];
    try std.testing.expectEqualStrings("Package Version Conflict", diagnostic.title);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, a_123) != null);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, b_url) != null);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, "1.2.4") != null);
}

test "app pin is satisfied by lower transitive versions" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const a_123 = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    const a_122 = "https://example.com/foo/a/1.2.2/hashA122.tar.zst";
    const b_url = "https://example.com/foo/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = true },
            .{ .alias = "a", .spec = a_123, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(platform_url, .{ .kind = .platform });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_122, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_122, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // Everything (including b's "a" alias) resolves to the pinned 1.2.3.
    try std.testing.expect(testFindPackage(&resolved, a_123) != null);
    try std.testing.expect(testFindPackage(&resolved, a_122) == null);
}

test "app declaring two versions of the same package is an error" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const a_123 = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    const a_140 = "https://example.com/foo/a/1.4.0/hashA14o.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = true },
            .{ .alias = "a1", .spec = a_123, .is_platform = false },
            .{ .alias = "a2", .spec = a_140, .is_platform = false },
        },
    });
    try registry.urls.put(platform_url, .{ .kind = .platform });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_140, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Conflicting Package Versions", resolver.diagnostics.items[0].title);
}

test "same version with two different hashes is an error" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_via_one = "https://example.com/foo/a/1.3.1/hashFirst.tar.zst";
    const a_via_two = "https://example.com/foo/a/1.3.1/hashTwo.tar.zst";
    const b_url = "https://example.com/foo/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_via_one, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_via_one, .{});
    try registry.urls.put(a_via_two, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_via_two, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Conflicting Package Contents", resolver.diagnostics.items[0].title);
}

test "versionless URLs do not participate in solving" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // The same url id, hashless-versionless in two different bundles, plus a
    // versioned release of the same url id: all three coexist.
    const a_plain_one = "https://example.com/foo/a/hashRetiredA.tar.zst";
    const a_plain_two = "https://example.com/foo/a/hashRetiredB.tar.zst";
    const a_versioned = "https://example.com/foo/a/1.2.3/hashNew.tar.zst";
    const b_url = "https://example.com/foo/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_plain_one, .is_platform = false },
            .{ .alias = "a_new", .spec = a_versioned, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_plain_one, .{});
    try registry.urls.put(a_plain_two, .{});
    try registry.urls.put(a_versioned, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_plain_two, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, a_plain_one) != null);
    try std.testing.expect(testFindPackage(&resolved, a_plain_two) != null);
    try std.testing.expect(testFindPackage(&resolved, a_versioned) != null);
}

test "oscillating graphs are reported instead of looping" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // root -> b 1.0.0; b 1.0.0 -> c 1.0.0; c 1.0.0 -> b 1.1.0; b 1.1.0 has no
    // deps. No stable solution exists: choosing b 1.1.0 retracts c, which
    // retracts the b 1.1.0 mention, which restores b 1.0.0, which restores c.
    const b_100 = "https://example.com/b/1.0.0/hashB1oo.tar.zst";
    const b_110 = "https://example.com/b/1.1.0/hashB11o.tar.zst";
    const c_100 = "https://example.com/c/1.0.0/hashC1oo.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "b", .spec = b_100, .is_platform = false }},
    });
    try registry.urls.put(b_100, .{ .deps = &.{.{ .alias = "c", .spec = c_100, .is_platform = false }} });
    try registry.urls.put(b_110, .{});
    try registry.urls.put(c_100, .{ .deps = &.{.{ .alias = "b", .spec = b_110, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Dependency Versions Do Not Converge", resolver.diagnostics.items[0].title);
}

test "transitive size limit counts each direct dependency's reachable packages" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/1.0.0/hashA.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const big_url = "https://example.com/big/1.0.0/hashBig.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = a_url, .is_platform = false }},
    });
    try registry.urls.put(a_url, .{
        .content_bytes = 100,
        .deps = &.{.{ .alias = "b", .spec = b_url, .is_platform = false }},
    });
    try registry.urls.put(b_url, .{
        .content_bytes = 100,
        .deps = &.{.{ .alias = "big", .spec = big_url, .is_platform = false }},
    });
    try registry.urls.put(big_url, .{ .content_bytes = 5000 });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{
        .max_transitive_expanded_bytes = 4000,
    });
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Dependency Tree Too Large", resolver.diagnostics.items[0].title);
    try std.testing.expect(std.mem.find(u8, resolver.diagnostics.items[0].message, a_url) != null);
    try std.testing.expect(std.mem.find(u8, resolver.diagnostics.items[0].message, "--max-transitive-mb") != null);
}

test "platform dependencies have a larger transitive size limit" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const package_url = "https://example.com/pkg/1.0.0/hashPkg.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = true },
            .{ .alias = "pkg", .spec = package_url, .is_platform = false },
        },
    });
    try registry.urls.put(platform_url, .{ .kind = .platform, .content_bytes = 4500 });
    try registry.urls.put(package_url, .{ .content_bytes = 4500 });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{
        .max_package_expanded_bytes = null,
        .max_transitive_expanded_bytes = 4000,
        .max_platform_transitive_expanded_bytes = 5000,
    });
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
    const diagnostic = resolver.diagnostics.items[0];
    try std.testing.expectEqualStrings("Dependency Tree Too Large", diagnostic.title);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, package_url) != null);
}

test "platform bundles use the larger platform size limit" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const a_url = "https://example.com/a/1.0.0/hashA.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = true },
            .{ .alias = "a", .spec = a_url, .is_platform = false },
        },
    });
    // Both exceed the package cap but fit within the platform cap.
    try registry.urls.put(platform_url, .{ .kind = .platform, .content_bytes = 9000 });
    try registry.urls.put(a_url, .{ .content_bytes = 9000 });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{
        .max_package_expanded_bytes = 5000,
        .max_platform_transitive_expanded_bytes = 10000,
        .max_transitive_expanded_bytes = null,
    });
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
    const diagnostic = resolver.diagnostics.items[0];
    try std.testing.expectEqualStrings("Package Too Large", diagnostic.title);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, a_url) != null);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, "--max-package-mb") != null);
}

test "platform bundle extraction limit rejects oversized downloads and permits explicit opt-out" {
    const gpa = std.testing.allocator;
    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    for ([_]?u64{ base.max_bundle_expanded_bytes, 5000, null }) |limit| {
        var registry = TestRegistry.init(gpa);
        defer registry.deinit();
        try registry.locals.put("/app/main.roc", .{
            .kind = .app,
            .deps = &.{.{ .alias = "pf", .spec = platform_url, .is_platform = true }},
        });
        try registry.urls.put(platform_url, .{
            .kind = .platform,
            .content_bytes = if (limit) |max| max + 1 else base.max_bundle_expanded_bytes + 1,
        });
        var resolver = Resolver.init(gpa, registry.fetcher(), .{
            .max_platform_transitive_expanded_bytes = limit,
        });
        defer resolver.deinit();
        if (limit) |max| {
            try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
            try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
            const diagnostic = resolver.diagnostics.items[0];
            try std.testing.expectEqualStrings("Package Too Large", diagnostic.title);
            try std.testing.expect(std.mem.find(u8, diagnostic.message, "--max-transitive-mb") != null);
            var size_buf: [32]u8 = undefined;
            const size = try std.fmt.bufPrint(&size_buf, "{d} bytes", .{max});
            try std.testing.expect(std.mem.find(u8, diagnostic.message, size) != null);
            // Failed downloads never enter the graph for a later transitive check.
            try std.testing.expectEqual(@as(usize, 0), resolver.url_nodes.count());
        } else {
            var resolved = try resolver.resolve("/app/main.roc");
            defer resolved.deinit();
            try std.testing.expectEqual(@as(usize, 0), resolver.diagnostics.items.len);
        }
    }
}

test "platform targets must be marked and packages may not depend on apps" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_url = "https://example.com/pf/1.0.0/hashPf.tar.zst";
    const app_url = "https://example.com/someapp/1.0.0/hashApp.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_url, .is_platform = false },
            .{ .alias = "other", .spec = app_url, .is_platform = false },
        },
    });
    try registry.urls.put(platform_url, .{ .kind = .platform });
    try registry.urls.put(app_url, .{ .kind = .app });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqual(@as(usize, 2), resolver.diagnostics.items.len);
}

test "issue 13111: a module cannot be a package dependency" {
    // https://github.com/roc-lang/roc/issues/13111
    // A valid module is a valid check root, but not a package dependency.
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/workspace/sub/main.roc", .{
        .deps = &.{.{ .alias = "base", .spec = "../Shared.roc", .is_platform = false }},
    });
    try registry.locals.put("/workspace/Shared.roc", .{ .kind = .module });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var outcome = resolver.resolve("/workspace/sub/main.roc");
    defer if (outcome) |*resolved| resolved.deinit() else |_| {};
    try std.testing.expectError(error.ResolutionFailed, outcome);
    try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
    try std.testing.expectEqualStrings("Invalid Package Dependency", resolver.diagnostics.items[0].title);
    try std.testing.expect(std.mem.find(u8, resolver.diagnostics.items[0].message, "../Shared.roc") != null);
}

test "issue 13111: a standalone module remains a valid resolution root" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try registry.locals.put("/workspace/Shared.roc", .{ .kind = .module });
    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();
    var resolved = try resolver.resolve("/workspace/Shared.roc");
    defer resolved.deinit();
    try std.testing.expectEqual(@as(usize, 1), resolved.packages.len);
    try std.testing.expectEqual(HeaderKind.module, resolved.packages[0].kind);
}

test "issue 13111: transitive URL dependencies must also have package headers" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    const url = "https://example.com/shared/1.0.0/hashShared.tar.zst";
    try registry.locals.put("/workspace/main.roc", .{
        .deps = &.{.{ .alias = "wrapper", .spec = "wrapper/main.roc", .is_platform = false }},
    });
    try registry.locals.put("/workspace/wrapper/main.roc", .{
        .deps = &.{.{ .alias = "base", .spec = url, .is_platform = false }},
    });
    try registry.urls.put(url, .{ .kind = .module });
    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();
    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/workspace/main.roc"));
    try std.testing.expectEqual(@as(usize, 1), resolver.diagnostics.items.len);
    try std.testing.expectEqualStrings("Invalid Package Dependency", resolver.diagnostics.items[0].title);
}

test "issue 13111: dependency rejection highlights the declaring header" {
    const gpa = std.testing.allocator;
    const Source = struct {
        const text = "package [Uses] {\n    base: \"../Shared.roc\",\n}\n";
        fn read(_: ?*anyopaque, allocator: Allocator, path: []const u8) Allocator.Error!?[]u8 {
            std.debug.assert(std.mem.endsWith(u8, path, "main.roc"));
            return try allocator.dupe(u8, text);
        }
    };
    var reports = HeaderReports.init(gpa);
    defer deinitHeaderReports(&reports);
    var scanned = try scanHeaderSource(gpa, gpa, "/workspace/sub/main.roc", Source.text, &reports);
    defer scanned.deinit(gpa);
    // Exercise the cached representation as well as the source scanner.
    const sidecar: Sidecar = .{
        .kind = scanned.kind,
        .expanded_bytes = 0,
        .content_bytes = 0,
        .root_source_hash = base.SourceDigest.of(Source.text).bytes,
        .deps = scanned.deps,
        .exposes = scanned.exposes,
    };
    const bytes = try sidecar.encode(gpa);
    defer gpa.free(bytes);
    const decoded = (try Sidecar.decode(gpa, bytes)).?;
    defer decoded.freeArrays(gpa);
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try registry.locals.put("/workspace/sub/main.roc", .{ .deps = decoded.deps });
    try registry.locals.put("/workspace/Shared.roc", .{ .kind = .module });
    var fetcher = registry.fetcher();
    fetcher.readSourceFn = Source.read;
    var resolver = Resolver.init(gpa, fetcher, .{});
    defer resolver.deinit();
    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/workspace/sub/main.roc"));
    const report = &resolver.diagnostics.items[0].located.?;
    var found_region = false;
    for (report.document.elements.items) |element| {
        if (element != .source_code_region) continue;
        const region = element.source_code_region;
        try std.testing.expectEqual(@as(u32, 2), region.start_line);
        try std.testing.expectEqual(@as(u32, 11), region.start_column);
        try std.testing.expectEqualStrings("/workspace/sub/main.roc", region.filename.?);
        found_region = true;
    }
    try std.testing.expect(found_region);
}

test "package platform dependencies select one exact local platform" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/workspace/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = "platform/main.roc", .is_platform = true },
            .{ .alias = "wrapper", .spec = "wrapper/main.roc", .is_platform = false },
        },
    });
    try registry.locals.put("/workspace/platform/main.roc", .{ .kind = .platform });
    try registry.locals.put("/workspace/wrapper/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "pf", .spec = "../platform/main.roc", .is_platform = true }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();
    var resolved = try resolver.resolve("/workspace/main.roc");
    defer resolved.deinit();

    const selected = resolved.selected_platform_index.?;
    try std.testing.expectEqual(HeaderKind.platform, resolved.packages[selected].kind);
    const sep = std.fs.path.sep_str;
    try std.testing.expectEqualStrings(sep ++ "workspace" ++ sep ++ "platform" ++ sep ++ "main.roc", resolved.packages[selected].identity);
}

test "compatible platform versions with different hashes are rejected" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const platform_100 = "https://example.com/pf/1.0.0/hashPf1oo.tar.zst";
    const platform_110 = "https://example.com/pf/1.1.0/hashPf11o.tar.zst";
    const wrapper_url = "https://example.com/wrapper/1.0.0/hashWrapper.tar.zst";
    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "pf", .spec = platform_110, .is_platform = true },
            .{ .alias = "wrapper", .spec = wrapper_url, .is_platform = false },
        },
    });
    try registry.urls.put(platform_100, .{ .kind = .platform });
    try registry.urls.put(platform_110, .{ .kind = .platform });
    try registry.urls.put(wrapper_url, .{
        .deps = &.{.{ .alias = "pf", .spec = platform_100, .is_platform = true }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();
    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Platform Dependency Mismatch", resolver.diagnostics.items[0].title);
}

test "local package cycles are reported" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = "a/main.roc", .is_platform = false }},
    });
    try registry.locals.put("/app/a/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "b", .spec = "../b/main.roc", .is_platform = false }},
    });
    try registry.locals.put("/app/b/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = "../a/main.roc", .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Package Cycle", resolver.diagnostics.items[0].title);
}

test "local packages mix with URL packages" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/2.0.1/hashA.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "helper", .spec = "vendored/helper/main.roc", .is_platform = false }},
    });
    try registry.locals.put("/app/vendored/helper/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = a_url, .is_platform = false }},
    });
    try registry.urls.put(a_url, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expectEqual(@as(usize, 3), resolved.packages.len);
    const helper = testFindPackage(&resolved, "/app/vendored/helper/main.roc").?;
    try std.testing.expectEqual(@as(usize, 1), helper.deps.len);
    try std.testing.expectEqualStrings(a_url, resolved.packages[helper.deps[0].target].identity);
}

test "pin violations report the full chain through deep indirect dependencies" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_100 = "https://example.com/a/1.0.0/hashA1oo.tar.zst";
    const a_101 = "https://example.com/a/1.0.1/hashA1o1.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const c_url = "https://example.com/c/1.0.0/hashC.tar.zst";
    const d_url = "https://example.com/d/1.0.0/hashD.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "a", .spec = a_100, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_100, .{});
    try registry.urls.put(a_101, .{});
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "c", .spec = c_url, .is_platform = false }} });
    try registry.urls.put(c_url, .{ .deps = &.{.{ .alias = "d", .spec = d_url, .is_platform = false }} });
    try registry.urls.put(d_url, .{ .deps = &.{.{ .alias = "a", .spec = a_101, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    const diagnostic = resolver.diagnostics.items[0];
    try std.testing.expectEqualStrings("Package Version Conflict", diagnostic.title);
    // Every link of the indirect chain appears, in order, plus the
    // violating version itself.
    const b_at = std.mem.find(u8, diagnostic.message, b_url).?;
    const c_at = std.mem.find(u8, diagnostic.message, c_url).?;
    const d_at = std.mem.find(u8, diagnostic.message, d_url).?;
    try std.testing.expect(b_at < c_at);
    try std.testing.expect(c_at < d_at);
    try std.testing.expect(std.mem.find(u8, diagnostic.message, a_101) != null);
}

test "retraction prunes a loser's entire subtree without downloading it" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // q 1.2.0 pulls in r, which pulls in t—but s bumps q to 1.4.0 (which
    // has no deps) before q 1.2.0's subtree is ever followed, so r and t are
    // never even downloaded.
    const q_120 = "https://example.com/q/1.2.0/hashQ12o.tar.zst";
    const q_140 = "https://example.com/q/1.4.0/hashQ14o.tar.zst";
    const r_150 = "https://example.com/r/1.5.0/hashR15o.tar.zst";
    const t_100 = "https://example.com/t/1.0.0/hashT1oo.tar.zst";
    const s_100 = "https://example.com/s/1.0.0/hashS1oo.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "q", .spec = q_120, .is_platform = false },
            .{ .alias = "s", .spec = s_100, .is_platform = false },
        },
    });
    try registry.urls.put(q_120, .{ .deps = &.{.{ .alias = "r", .spec = r_150, .is_platform = false }} });
    try registry.urls.put(q_140, .{});
    try registry.urls.put(r_150, .{ .deps = &.{.{ .alias = "t", .spec = t_100, .is_platform = false }} });
    try registry.urls.put(t_100, .{});
    try registry.urls.put(s_100, .{ .deps = &.{.{ .alias = "q", .spec = q_140, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, q_140) != null);
    try std.testing.expect(testFindPackage(&resolved, r_150) == null);
    try std.testing.expect(testFindPackage(&resolved, t_100) == null);
    // The subtree was retracted before ever being followed, so it was never
    // fetched at all.
    try std.testing.expect(!resolver.url_nodes.contains("hashR15o"));
    try std.testing.expect(!resolver.url_nodes.contains("hashT1oo"));
}

test "an over-downloaded intermediate version is retracted and does not violate the app's pin" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // c 1.2.0 mentions a 1.3.0, briefly making it the chosen version of a
    // (so it gets downloaded). Then d bumps c to 1.5.0, which does not
    // mention a at all—retracting the 1.3.0 mention, restoring the app's
    // pinned 1.2.3, and reporting no conflict. The intermediate download is
    // intended waste.
    const a_123 = "https://example.com/a/1.2.3/hashA123.tar.zst";
    const a_130 = "https://example.com/a/1.3.0/hashA13o.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const c_120 = "https://example.com/c/1.2.0/hashC12o.tar.zst";
    const c_150 = "https://example.com/c/1.5.0/hashC15o.tar.zst";
    const d_url = "https://example.com/d/1.0.0/hashD.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "a", .spec = a_123, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_130, .{});
    try registry.urls.put(b_url, .{ .deps = &.{
        .{ .alias = "c", .spec = c_120, .is_platform = false },
        .{ .alias = "d", .spec = d_url, .is_platform = false },
    } });
    try registry.urls.put(c_120, .{ .deps = &.{.{ .alias = "a", .spec = a_130, .is_platform = false }} });
    try registry.urls.put(c_150, .{});
    try registry.urls.put(d_url, .{ .deps = &.{.{ .alias = "c", .spec = c_150, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, a_123) != null);
    try std.testing.expect(testFindPackage(&resolved, a_130) == null);
    try std.testing.expect(testFindPackage(&resolved, c_150) != null);
    try std.testing.expect(testFindPackage(&resolved, c_120) == null);
    // The losing version really was downloaded along the way.
    try std.testing.expect(resolver.url_nodes.contains("hashA13o"));
}

test "a bumped winner's new dependencies join the graph" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // x 1.0.0 has no deps, but the winning x 1.1.0 introduces z.
    const x_100 = "https://example.com/x/1.0.0/hashX1oo.tar.zst";
    const x_110 = "https://example.com/x/1.1.0/hashX11o.tar.zst";
    const y_url = "https://example.com/y/1.0.0/hashY.tar.zst";
    const z_url = "https://example.com/z/1.0.0/hashZ.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "x", .spec = x_100, .is_platform = false },
            .{ .alias = "y", .spec = y_url, .is_platform = false },
        },
    });
    try registry.urls.put(x_100, .{});
    try registry.urls.put(x_110, .{ .deps = &.{.{ .alias = "z", .spec = z_url, .is_platform = false }} });
    try registry.urls.put(y_url, .{ .deps = &.{.{ .alias = "x", .spec = x_110, .is_platform = false }} });
    try registry.urls.put(z_url, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, x_110) != null);
    try std.testing.expect(testFindPackage(&resolved, z_url) != null);
    try std.testing.expect(testFindPackage(&resolved, x_100) == null);
}

test "diamond dependencies unify on a single package" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/1.0.0/hashA.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const c_11 = "https://example.com/c/1.1.0/hashC11.tar.zst";
    const c_12 = "https://example.com/c/1.2.0/hashC12.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_url, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_url, .{ .deps = &.{.{ .alias = "c", .spec = c_11, .is_platform = false }} });
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "c", .spec = c_12, .is_platform = false }} });
    try registry.urls.put(c_11, .{});
    try registry.urls.put(c_12, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // Exactly one c, and both sides of the diamond point at it.
    try std.testing.expectEqual(@as(usize, 4), resolved.packages.len);
    const a = testFindPackage(&resolved, a_url).?;
    const b = testFindPackage(&resolved, b_url).?;
    try std.testing.expectEqual(@as(usize, 1), a.deps.len);
    try std.testing.expectEqual(@as(usize, 1), b.deps.len);
    try std.testing.expectEqual(a.deps[0].target, b.deps[0].target);
    try std.testing.expectEqualStrings(c_12, resolved.packages[a.deps[0].target].identity);
}

test "app pins constrain only their own major version" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_v1 = "https://example.com/a/1.2.3/hashA1.tar.zst";
    const a_v2 = "https://example.com/a/2.5.0/hashA2.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "a", .spec = a_v1, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_v1, .{});
    try registry.urls.put(a_v2, .{});
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "a", .spec = a_v2, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // A different major version is a different package: no conflict, both
    // present.
    try std.testing.expect(testFindPackage(&resolved, a_v1) != null);
    try std.testing.expect(testFindPackage(&resolved, a_v2) != null);
}

test "an app may declare the identical version twice under different aliases" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/1.2.3/hashA.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "one", .spec = a_url, .is_platform = false },
            .{ .alias = "two", .spec = a_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_url, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // One package, two aliases pointing at it.
    try std.testing.expectEqual(@as(usize, 2), resolved.packages.len);
    const root = resolved.packages[Resolved.root_index];
    try std.testing.expectEqual(@as(usize, 2), root.deps.len);
    try std.testing.expectEqual(root.deps[0].target, root.deps[1].target);
}

test "transitive tally counts retracted downloads against every root that reached them" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // big is pulled in by q 1.0.0 and downloaded before t bumps q to 1.1.0
    // (which would retract it). The tally deliberately keeps counting it—
    // it is a safety mechanism over everything resolution caused to enter
    // the graph—and counts it against both direct dependencies, since
    // both reach it.
    const q_100 = "https://example.com/q/1.0.0/hashQ1oo.tar.zst";
    const q_110 = "https://example.com/q/1.1.0/hashQ11o.tar.zst";
    const s_url = "https://example.com/s/1.0.0/hashS.tar.zst";
    const t_url = "https://example.com/t/1.0.0/hashT.tar.zst";
    const big_url = "https://example.com/big/1.0.0/hashBig.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "q", .spec = q_100, .is_platform = false },
            .{ .alias = "s", .spec = s_url, .is_platform = false },
        },
    });
    try registry.urls.put(q_100, .{
        .content_bytes = 1000,
        .deps = &.{.{ .alias = "big", .spec = big_url, .is_platform = false }},
    });
    try registry.urls.put(q_110, .{ .content_bytes = 1000 });
    try registry.urls.put(s_url, .{
        .content_bytes = 1000,
        .deps = &.{.{ .alias = "t", .spec = t_url, .is_platform = false }},
    });
    try registry.urls.put(t_url, .{
        .content_bytes = 1000,
        .deps = &.{.{ .alias = "q", .spec = q_110, .is_platform = false }},
    });
    try registry.urls.put(big_url, .{ .content_bytes = 9000 });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{
        .max_transitive_expanded_bytes = 5000,
    });
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqual(@as(usize, 2), resolver.diagnostics.items.len);
    for (resolver.diagnostics.items) |diagnostic| {
        try std.testing.expectEqualStrings("Dependency Tree Too Large", diagnostic.title);
    }
    try std.testing.expect(std.mem.find(u8, resolver.diagnostics.items[0].message, q_100) != null);
    try std.testing.expect(std.mem.find(u8, resolver.diagnostics.items[1].message, s_url) != null);
}

test "mirrors of the same content are distinct packages sharing one download" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const mirror_one = "https://one.example.com/x/1.0.0/hashShared.tar.zst";
    const mirror_two = "https://two.example.com/x/1.0.0/hashShared.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "m1", .spec = mirror_one, .is_platform = false },
            .{ .alias = "m2", .spec = mirror_two, .is_platform = false },
        },
    });
    try registry.urls.put(mirror_one, .{});
    try registry.urls.put(mirror_two, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // Different url ids: two separate packages, even with identical hashes—
    // but the content was only fetched once and they share an extraction.
    try std.testing.expectEqual(@as(usize, 3), resolved.packages.len);
    const one = testFindPackage(&resolved, mirror_one).?;
    const two = testFindPackage(&resolved, mirror_two).?;
    try std.testing.expectEqualStrings(one.root_file, two.root_file);
}

test "version solving spans local packages bridging URL dependencies" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_10 = "https://example.com/a/1.0.0/hashA1o.tar.zst";
    const a_11 = "https://example.com/a/1.1.0/hashA11.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_10, .is_platform = false },
            .{ .alias = "helper", .spec = "vendored/helper/main.roc", .is_platform = false },
        },
    });
    try registry.locals.put("/app/vendored/helper/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = a_11, .is_platform = false }},
    });
    try registry.urls.put(a_10, .{});
    try registry.urls.put(a_11, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // The local package's mention participates in solving like any other.
    try std.testing.expect(testFindPackage(&resolved, a_11) != null);
    try std.testing.expect(testFindPackage(&resolved, a_10) == null);
}

test "versionBumpNotes reports packages compiled against undeclared versions" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_123 = "https://example.com/foo/a/1.2.3/hashA123.tar.zst";
    const a_131 = "https://example.com/foo/a/1.3.1/hashA131.tar.zst";
    const b_url = "https://example.com/foo/b/2.0.0/hashB2oo.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_123, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_123, .{});
    try registry.urls.put(a_131, .{});
    try registry.urls.put(b_url, .{
        .deps = &.{.{ .alias = "a", .spec = a_131, .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // The root declared a 1.2.3 but the build uses 1.3.1; b declared the
    // winner, so only the root gets a note.
    var note_arena = base.SingleThreadArena.init(gpa);
    defer note_arena.deinit();
    const identities = try note_arena.allocator().alloc([]const u8, resolved.packages.len);
    for (resolved.packages, identities) |package, *identity| identity.* = package.identity;
    const notes = try versionBumpNotes(&resolved, identities, note_arena.allocator());

    try std.testing.expectEqual(@as(usize, 1), notes.len);
    try std.testing.expectEqualStrings("/app/main.roc", notes[0].package_identity);
    try std.testing.expect(std.mem.find(u8, notes[0].message, "1.2.3") != null);
    try std.testing.expect(std.mem.find(u8, notes[0].message, a_131) != null);
}

test "insecure URLs are rejected" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = "http://example.com/a/1.0.0/hashA.tar.zst", .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Insecure Package URL", resolver.diagnostics.items[0].title);
}

test "URLs containing the group-key separator are rejected before download" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const invalid_url = "https://example.com/p\x00q/1.0.0/hashA.tar.zst";
    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = invalid_url, .is_platform = false }},
    });
    // This would resolve if the invalid URL were allowed into the download queue.
    try registry.urls.put(invalid_url, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Insecure Package URL", resolver.diagnostics.items[0].title);
}

test "0.x versions within the same 0.minor share one package" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_url = "https://example.com/a/1.0.0/hashA.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";
    const c_050 = "https://example.com/c/0.5.0/hashCo5o.tar.zst";
    const c_052 = "https://example.com/c/0.5.2/hashCo52.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{
            .{ .alias = "a", .spec = a_url, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_url, .{ .deps = &.{.{ .alias = "c", .spec = c_050, .is_platform = false }} });
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "c", .spec = c_052, .is_platform = false }} });
    try registry.urls.put(c_050, .{});
    try registry.urls.put(c_052, .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // 0.5.0 and 0.5.2 are the same compatibility group; the max wins.
    try std.testing.expectEqual(@as(usize, 4), resolved.packages.len);
    const a = testFindPackage(&resolved, a_url).?;
    const b = testFindPackage(&resolved, b_url).?;
    try std.testing.expectEqual(a.deps[0].target, b.deps[0].target);
    try std.testing.expectEqualStrings(c_052, resolved.packages[a.deps[0].target].identity);
}

test "different 0.minor versions are different packages" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_05 = "https://example.com/a/0.5.0/hashAo5.tar.zst";
    const a_06 = "https://example.com/a/0.6.1/hashAo6.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "a", .spec = a_05, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_05, .{});
    try registry.urls.put(a_06, .{});
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "a", .spec = a_06, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // A 0.minor bump is a breaking change, so 0.5.x and 0.6.x are different
    // packages: no conflict, both present.
    try std.testing.expect(testFindPackage(&resolved, a_05) != null);
    try std.testing.expect(testFindPackage(&resolved, a_06) != null);
}

test "app pins constrain their own 0.minor group" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const a_050 = "https://example.com/a/0.5.0/hashAo5o.tar.zst";
    const a_052 = "https://example.com/a/0.5.2/hashAo52.tar.zst";
    const b_url = "https://example.com/b/1.0.0/hashB.tar.zst";

    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "a", .spec = a_050, .is_platform = false },
            .{ .alias = "b", .spec = b_url, .is_platform = false },
        },
    });
    try registry.urls.put(a_050, .{});
    try registry.urls.put(a_052, .{});
    try registry.urls.put(b_url, .{ .deps = &.{.{ .alias = "a", .spec = a_052, .is_platform = false }} });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Package Version Conflict", resolver.diagnostics.items[0].title);
}

test "URLs with more than one version are rejected as ambiguous" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = "https://example.com/1.2.3/a-4.5.6-hashA.tar.zst", .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Ambiguous Package Version", resolver.diagnostics.items[0].title);
}

test "the reserved 0.0.0 version is rejected" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/app/main.roc", .{
        .kind = .package,
        .deps = &.{.{ .alias = "a", .spec = "https://example.com/a/0.0.0/hashA.tar.zst", .is_platform = false }},
    });

    var resolver = Resolver.init(gpa, registry.fetcher(), .{});
    defer resolver.deinit();

    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/app/main.roc"));
    try std.testing.expectEqualStrings("Invalid Package Version", resolver.diagnostics.items[0].title);
}

/// Stands in for a real download in the `CtxFetcher` cache tests: writes a
/// package bundle's worth of files into whatever directory it is handed.
///
/// The knobs are globals because `fetchUrl` is a bare function pointer in the
/// `CoreCtx` vtable, with nowhere to hang per-test state. The tests using them
/// run in one thread, one after another.
fn testReplaceConfig(args: []const ReplaceDepArg) error{TooManyReplacements}!Config {
    var config = Config{};
    for (args) |arg| try config.replace_deps.append(arg);
    return config;
}

fn testExpectDiagnostic(resolver: *const Resolver, title: []const u8) error{TestExpectedDiagnostic}!void {
    for (resolver.diagnostics.items) |diagnostic| {
        if (std.mem.eql(u8, diagnostic.title, title)) return;
    }
    for (resolver.diagnostics.items) |diagnostic| {
        std.debug.print("unexpected diagnostic: {s}: {s}\n", .{ diagnostic.title, diagnostic.message });
    }
    return error.TestExpectedDiagnostic;
}

fn testExpectResolutionFails(registry: *TestRegistry, root: []const u8, config: Config, title: []const u8) (Allocator.Error || error{ TestExpectedDiagnostic, TestExpectedError, TestUnexpectedError })!void {
    var resolver = Resolver.init(std.testing.allocator, registry.fetcher(), config);
    defer resolver.deinit();
    try std.testing.expectError(error.ResolutionFailed, resolver.resolve(root));
    try testExpectDiagnostic(&resolver, title);
}

const test_ascii_url = "https://example.com/ascii/0.5.0/hashAsciiz5z.tar.zst";
const test_ascii_other_url = "https://example.com/ascii/0.6.0/hashAsciiz6z.tar.zst";
const test_ansi_url = "https://example.com/ansi/0.13.0/hashAnsiz13z.tar.zst";
const test_platform_url = "https://example.com/cli/0.23.0/hashCmiz23z.tar.zst";

/// The proposal's worked example: an app depending on ASCII and ANSI, where
/// ANSI depends on ASCII under a different alias.
fn testRegisterAsciiAnsi(registry: *TestRegistry, ansi_ascii_url: []const u8) Allocator.Error!void {
    try registry.locals.put("/app/main.roc", .{
        .kind = .app,
        .deps = &.{
            .{ .alias = "cli", .spec = test_platform_url, .is_platform = true },
            .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
            .{ .alias = "ansi", .spec = test_ansi_url, .is_platform = false },
        },
    });
    try registry.urls.put(test_platform_url, .{ .kind = .platform });
    try registry.urls.put(test_ascii_url, .{});
    try registry.urls.put(test_ascii_other_url, .{});
    const ansi_deps = try registry.urls.allocator.alloc(ScannedDep, 1);
    ansi_deps[0] = .{ .alias = "characters", .spec = ansi_ascii_url, .is_platform = false };
    try registry.urls.put(test_ansi_url, .{ .deps = ansi_deps });
    try registry.locals.put("/work/roc-ascii/main.roc", .{});
}

fn testFreeAsciiAnsi(registry: *TestRegistry) void {
    registry.urls.allocator.free(registry.urls.get(test_ansi_url).?.deps);
}

test "replace-dep: a local replacement covers direct and transitive declarations under any alias" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    // The original ASCII release is absent; one local instance is shared.
    try std.testing.expect(testFindPackage(&resolved, test_ascii_url) == null);
    const local = testFindPackage(&resolved, "/work/roc-ascii/main.roc").?;
    try std.testing.expect(local.url == null);

    const root = resolved.packages[Resolved.root_index];
    const ansi = testFindPackage(&resolved, test_ansi_url).?;
    const from_root = root.deps[1];
    const from_ansi = ansi.deps[0];
    try std.testing.expectEqualStrings("ascii", from_root.alias);
    try std.testing.expectEqualStrings("characters", from_ansi.alias);
    try std.testing.expectEqual(from_root.target, from_ansi.target);
    try std.testing.expectEqualStrings(test_ascii_url, from_root.declared_spec);
    try std.testing.expect(from_root.replaced_by != null);
    try std.testing.expect(from_ansi.replaced_by != null);
    try std.testing.expect(from_root.declared_version == null);
    // Unselected declarations carry no replacement provenance.
    try std.testing.expect(root.deps[0].replaced_by == null);
    try std.testing.expect(root.deps[2].replaced_by == null);
}

test "replace-dep: separate release URLs require separate flags" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_other_url);
    defer testFreeAsciiAnsi(&registry);

    // One flag leaves ANSI's other release untouched.
    {
        var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
            .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
        }));
        defer resolver.deinit();
        var resolved = try resolver.resolve("/app/main.roc");
        defer resolved.deinit();
        try std.testing.expect(testFindPackage(&resolved, test_ascii_other_url) != null);
        try std.testing.expect(testFindPackage(&resolved, "/work/roc-ascii/main.roc") != null);
    }

    // Two flags map both releases to one shared instance, in either order.
    const orders = [_][2]ReplaceDepArg{
        .{ .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" }, .{ .old = test_ascii_other_url, .new = "/work/roc-ascii/main.roc" } },
        .{ .{ .old = test_ascii_other_url, .new = "/work/roc-ascii/main.roc" }, .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" } },
    };
    for (orders) |order| {
        var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&order));
        defer resolver.deinit();
        var resolved = try resolver.resolve("/app/main.roc");
        defer resolved.deinit();
        try std.testing.expectEqual(@as(usize, 4), resolved.packages.len);
        const root = resolved.packages[Resolved.root_index];
        const ansi = testFindPackage(&resolved, test_ansi_url).?;
        try std.testing.expectEqual(root.deps[1].target, ansi.deps[0].target);
    }
}

test "replace-dep: the replacement's header supplies dependencies, at every depth" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    const extra_url = "https://example.com/extra/1.0.0/hashExtra1zz.tar.zst";
    try registry.urls.put(extra_url, .{});
    // The local ANSI drops ASCII, adds `extra`, and reaches ASCII's exact
    // URL through a relative local package instead.
    try registry.locals.put("/work/roc-ansi/main.roc", .{ .deps = &.{
        .{ .alias = "extra", .spec = extra_url, .is_platform = false },
        .{ .alias = "helper", .spec = "helper/main.roc", .is_platform = false },
    } });
    try registry.locals.put("/work/roc-ansi/helper/main.roc", .{ .deps = &.{
        .{ .alias = "chars", .spec = test_ascii_url, .is_platform = false },
    } });

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ansi_url, .new = "/work/roc-ansi/main.roc" },
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, test_ansi_url) == null);
    try std.testing.expect(testFindPackage(&resolved, extra_url) != null);
    const helper = testFindPackage(&resolved, "/work/roc-ansi/helper/main.roc").?;
    const root = resolved.packages[Resolved.root_index];
    try std.testing.expectEqual(root.deps[1].target, helper.deps[0].target);
}

test "replace-dep: declarations only inside a discarded original do not count as uses" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_other_url);
    defer testFreeAsciiAnsi(&registry);
    try registry.locals.put("/work/roc-ansi/main.roc", .{});

    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ansi_url, .new = "/work/roc-ansi/main.roc" },
        .{ .old = test_ascii_other_url, .new = "/work/roc-ascii/main.roc" },
    }), "Unused Dependency Replacement");
}

test "replace-dep: an unused flag is an error" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    // A near-miss URL (different hash) matches nothing.
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = "https://example.com/ascii/0.5.0/hashTypo.tar.zst", .new = "/work/roc-ascii/main.roc" },
    }), "Unused Dependency Replacement");
}

test "replace-dep: aliases, directories, and the compiler are rejected for OLD and NEW" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    try std.testing.expectEqual(ReplaceDepSource.invalid, classifyReplaceDepSource("ascii"));
    try std.testing.expectEqual(ReplaceDepSource.invalid, classifyReplaceDepSource("../roc-ascii"));
    try std.testing.expectEqual(ReplaceDepSource.invalid, classifyReplaceDepSource("main.roc"));
    try std.testing.expectEqual(ReplaceDepSource.local_path, classifyReplaceDepSource("./main.roc"));
    try std.testing.expectEqual(ReplaceDepSource.local_path, classifyReplaceDepSource("../roc-ascii/main.roc"));
    try std.testing.expectEqual(ReplaceDepSource.url, classifyReplaceDepSource(test_ascii_url));
    try std.testing.expectEqual(ReplaceDepSource.compiler, classifyReplaceDepSource("roc"));

    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = "ascii", .new = "/work/roc-ascii/main.roc" },
    }), "Invalid Dependency Replacement");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "ascii" },
    }), "Invalid Dependency Replacement");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii" },
    }), "Invalid Dependency Replacement");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = "roc", .new = "/work/roc-ascii/main.roc" },
    }), "Compiler Cannot Be Replaced");
    // Malformed URLs and paths that do not exist are rejected too.
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "http://example.com/ascii/0.5.0/hashAscii.tar.zst" },
    }), "Invalid Dependency Replacement");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/missing/main.roc" },
    }), "Invalid Dependency Replacement");
}

test "replace-dep: duplicate sources, chains, and cycles are rejected" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);
    try registry.symlinks.put("/work/link/main.roc", "/work/roc-ascii/main.roc");
    try registry.locals.put("/work/other/main.roc", .{});

    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
        .{ .old = test_ascii_url, .new = "/work/other/main.roc" },
    }), "Duplicate Dependency Replacement");
    // Two spellings of one root file are one source.
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = "/work/roc-ascii/main.roc", .new = test_ascii_url },
        .{ .old = "/work/link/main.roc", .new = test_ascii_other_url },
    }), "Duplicate Dependency Replacement");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = test_ascii_other_url },
        .{ .old = test_ascii_other_url, .new = "/work/roc-ascii/main.roc" },
    }), "Dependency Replacement Chain");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = test_ascii_other_url },
        .{ .old = test_ascii_other_url, .new = test_ascii_url },
    }), "Dependency Replacement Chain");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = test_ascii_url },
    }), "Dependency Replacement Cycle");
}

test "replace-dep: replacing a package and a dependency declared inside it is not a chain" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);
    try registry.locals.put("/work/roc-ansi/main.roc", .{ .deps = &.{
        .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
    } });

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ansi_url, .new = "/work/roc-ansi/main.roc" },
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();
    try std.testing.expectEqual(@as(usize, 4), resolved.packages.len);
}

test "replace-dep: a published replacement is exact and never version-solved away" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    const fork_url = "https://example.com/fork/ascii/0.5.1/hashForkz51.tar.zst";
    const fork_newer_url = "https://example.com/fork/ascii/0.5.2/hashForkz52.tar.zst";
    try registry.urls.put(fork_url, .{});
    try registry.urls.put(fork_newer_url, .{});

    // A -> B replaces every A, and the app root accepts the new release.
    {
        var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
            .{ .old = test_ascii_url, .new = fork_url },
        }));
        defer resolver.deinit();
        var resolved = try resolver.resolve("/app/main.roc");
        defer resolved.deinit();
        try std.testing.expect(testFindPackage(&resolved, fork_url) != null);
        try std.testing.expect(testFindPackage(&resolved, test_ascii_url) == null);
    }

    // An independent declaration of a newer compatible fork release would
    // win ordinary solving; the exact replacement reports a conflict instead.
    try registry.locals.put("/pkg/main.roc", .{ .kind = .package, .deps = &.{
        .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
        .{ .alias = "newer", .spec = fork_newer_url, .is_platform = false },
    } });
    try testExpectResolutionFails(&registry, "/pkg/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = fork_url },
    }), "Dependency Replacement Conflict");

    // A lower compatible release shares the exact replacement.
    try registry.locals.put("/pkg2/main.roc", .{ .kind = .package, .deps = &.{
        .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
        .{ .alias = "older", .spec = fork_url, .is_platform = false },
    } });
    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = fork_newer_url },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/pkg2/main.roc");
    defer resolved.deinit();
    const root = resolved.packages[Resolved.root_index];
    try std.testing.expectEqual(root.deps[0].target, root.deps[1].target);
    try std.testing.expect(root.deps[0].replaced_by != null);
    try std.testing.expect(root.deps[1].replaced_by == null);
    try std.testing.expectEqualStrings(fork_newer_url, resolved.packages[root.deps[0].target].identity);
}

test "replace-dep: a failed replacement download never uses the original" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);

    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "https://example.com/gone/ascii/0.5.0/hashGone.tar.zst" },
    }), "Package Download Failed");
}

test "replace-dep: platforms are replaceable and must stay platforms" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();
    try testRegisterAsciiAnsi(&registry, test_ascii_url);
    defer testFreeAsciiAnsi(&registry);
    try registry.locals.put("/work/basic-cli/platform/main.roc", .{ .kind = .platform });

    {
        var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
            .{ .old = test_platform_url, .new = "/work/basic-cli/platform/main.roc" },
        }));
        defer resolver.deinit();
        var resolved = try resolver.resolve("/app/main.roc");
        defer resolved.deinit();
        const selected = resolved.packages[resolved.selected_platform_index.?];
        try std.testing.expect(selected.url == null);
        try std.testing.expectEqual(HeaderKind.platform, selected.kind);
    }

    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_platform_url, .new = "/work/roc-ascii/main.roc" },
    }), "Invalid Platform");
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/basic-cli/platform/main.roc" },
    }), "Invalid Package Dependency");
}

test "replace-dep: platform consistency is validated against effective sources" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const other_platform_url = "https://example.com/cli/0.24.0/hashCmiz24z.tar.zst";
    try registry.urls.put(test_platform_url, .{ .kind = .platform });
    try registry.urls.put(other_platform_url, .{ .kind = .platform });
    try registry.locals.put("/work/platform/main.roc", .{ .kind = .platform });
    try registry.locals.put("/app/main.roc", .{ .kind = .app, .deps = &.{
        .{ .alias = "cli", .spec = test_platform_url, .is_platform = true },
        .{ .alias = "wrapper", .spec = "wrapper/main.roc", .is_platform = false },
    } });
    try registry.locals.put("/app/wrapper/main.roc", .{ .deps = &.{
        .{ .alias = "pf", .spec = other_platform_url, .is_platform = true },
    } });

    // Replacing only one of two differing declarations is a mismatch...
    try testExpectResolutionFails(&registry, "/app/main.roc", try testReplaceConfig(&.{
        .{ .old = test_platform_url, .new = "/work/platform/main.roc" },
    }), "Platform Dependency Mismatch");

    // ...and mapping both onto one source makes the graph consistent.
    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_platform_url, .new = "/work/platform/main.roc" },
        .{ .old = other_platform_url, .new = "/work/platform/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();
    try std.testing.expectEqual(@as(usize, 3), resolved.packages.len);
}

test "a platform declared with an absolute path is rejected" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/work/platform/main.roc", .{ .kind = .platform });
    try registry.locals.put("/app/main.roc", .{ .kind = .app, .deps = &.{
        .{ .alias = "pf", .spec = "/work/platform/main.roc", .is_platform = true },
    } });

    try testExpectResolutionFails(&registry, "/app/main.roc", .{}, "Absolute Platform Path");
}

test "replace-dep: a relative platform declaration resolves while local sources are canonicalized" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/app/platform/main.roc", .{ .kind = .platform });
    try registry.locals.put("/app/main.roc", .{ .kind = .app, .deps = &.{
        .{ .alias = "pf", .spec = "platform/main.roc", .is_platform = true },
        .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
    } });
    try registry.urls.put(test_ascii_url, .{});
    try registry.locals.put("/work/roc-ascii/main.roc", .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/app/main.roc");
    defer resolved.deinit();
    const selected = resolved.packages[resolved.selected_platform_index.?];
    try std.testing.expectEqual(HeaderKind.platform, selected.kind);
}

test "replace-dep: local and versionless sources match by canonical path and exact URL" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const versionless_url = "https://example.com/tools/hashTooms.tar.zst";
    try registry.urls.put(versionless_url, .{});
    try registry.locals.put("/repo/main.roc", .{ .kind = .package, .deps = &.{
        .{ .alias = "json", .spec = "vendor/json/main.roc", .is_platform = false },
        .{ .alias = "mid", .spec = "mid/main.roc", .is_platform = false },
    } });
    // `mid` reaches the same json root file through a symlinked directory,
    // and also declares a versionless URL.
    try registry.locals.put("/repo/mid/main.roc", .{ .deps = &.{
        .{ .alias = "decoder", .spec = "../link/json/main.roc", .is_platform = false },
        .{ .alias = "tools", .spec = versionless_url, .is_platform = false },
    } });
    try registry.locals.put("/repo/vendor/json/main.roc", .{});
    try registry.symlinks.put("/repo/link/json/main.roc", "/repo/vendor/json/main.roc");
    try registry.locals.put("/work/json/main.roc", .{});
    try registry.locals.put("/work/tools/main.roc", .{});
    // The command-line selector is relative to the working directory.
    try registry.symlinks.put("./vendor/json/main.roc", "/repo/vendor/json/main.roc");

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = "./vendor/json/main.roc", .new = "/work/json/main.roc" },
        .{ .old = versionless_url, .new = "/work/tools/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/repo/main.roc");
    defer resolved.deinit();

    try std.testing.expect(testFindPackage(&resolved, "/repo/vendor/json/main.roc") == null);
    try std.testing.expect(testFindPackage(&resolved, versionless_url) == null);
    const root = resolved.packages[Resolved.root_index];
    const mid = testFindPackage(&resolved, "/repo/mid/main.roc").?;
    try std.testing.expectEqual(root.deps[0].target, mid.deps[0].target);
    try std.testing.expectEqualStrings("../link/json/main.roc", mid.deps[0].declared_spec);
}

test "replace-dep: a declaration through a link is told apart from one in a linked project" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    // The project is opened through a link, and in it `json` is one too.
    try registry.symlinks.put("/link/app/main.roc", "/real/app/main.roc");
    try registry.locals.put("/link/app/main.roc", .{ .kind = .app, .deps = &.{
        .{ .alias = "json", .spec = "./json/main.roc", .is_platform = false },
        .{ .alias = "util", .spec = "../util/main.roc", .is_platform = false },
        .{ .alias = "old", .spec = test_ascii_url, .is_platform = false },
    } });
    try registry.symlinks.put("/link/app/json/main.roc", "/real/app/vendor/json/main.roc");
    try registry.locals.put("/real/app/vendor/json/main.roc", .{ .deps = &.{
        .{ .alias = "inner", .spec = "../inner/main.roc", .is_platform = false },
    } });
    try registry.locals.put("/real/app/vendor/inner/main.roc", .{});
    try registry.symlinks.put("/link/util/main.roc", "/real/util/main.roc");
    try registry.locals.put("/real/util/main.roc", .{});
    try registry.urls.put(test_ascii_url, .{});
    try registry.locals.put("/work/roc-ascii/main.roc", .{});

    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/link/app/main.roc");
    defer resolved.deinit();
    const root = resolved.packages[Resolved.root_index];
    try std.testing.expect(root.deps[0].through_link);
    try std.testing.expect(!root.deps[1].through_link);
    // From where the link leads, the spelling is the path again.
    try std.testing.expect(!testFindPackage(&resolved, "/real/app/vendor/json/main.roc").?.deps[0].through_link);
}

test "replace-dep: a local declaration with no canonical path is an error, not a lexical match" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    try registry.locals.put("/repo/main.roc", .{ .kind = .package, .deps = &.{
        .{ .alias = "json", .spec = "vendor/json/main.roc", .is_platform = false },
        .{ .alias = "ghost", .spec = "missing/main.roc", .is_platform = false },
    } });
    try registry.locals.put("/repo/vendor/json/main.roc", .{});
    try registry.locals.put("/work/json/main.roc", .{});
    try registry.symlinks.put("./vendor/json/main.roc", "/repo/vendor/json/main.roc");

    // `/repo/missing/main.roc` is not registered, so it cannot be
    // canonicalized. Resolution must report that edge explicitly instead of
    // continuing with its spelling.
    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = "./vendor/json/main.roc", .new = "/work/json/main.roc" },
    }));
    defer resolver.deinit();
    try std.testing.expectError(error.ResolutionFailed, resolver.resolve("/repo/main.roc"));
    try testExpectDiagnostic(&resolver, "Invalid Package Dependency");
    for (resolver.diagnostics.items) |diagnostic| {
        // The path is joined with the host separator, so Windows reports `\repo\missing\main.roc`.
        const expected = if (@import("builtin").os.tag == .windows) "\\repo\\missing\\main.roc" else "/repo/missing/main.roc";
        try std.testing.expect(std.mem.find(u8, diagnostic.message, expected) != null);
    }
}

test "replace-dep: identical aliases for unrelated sources are not conflated" {
    const gpa = std.testing.allocator;
    var registry = TestRegistry.init(gpa);
    defer registry.deinit();

    const unrelated_url = "https://example.com/unrelated/ascii/2.0.0/hashUnremated.tar.zst";
    try registry.urls.put(test_ascii_url, .{});
    try registry.urls.put(unrelated_url, .{});
    try registry.locals.put("/work/roc-ascii/main.roc", .{});
    try registry.locals.put("/pf/main.roc", .{ .kind = .platform, .deps = &.{
        .{ .alias = "ascii", .spec = test_ascii_url, .is_platform = false },
        .{ .alias = "inner", .spec = "inner/main.roc", .is_platform = false },
    } });
    try registry.locals.put("/pf/inner/main.roc", .{ .deps = &.{
        .{ .alias = "ascii", .spec = unrelated_url, .is_platform = false },
    } });

    // A platform root works like any other root.
    var resolver = Resolver.init(gpa, registry.fetcher(), try testReplaceConfig(&.{
        .{ .old = test_ascii_url, .new = "/work/roc-ascii/main.roc" },
    }));
    defer resolver.deinit();
    var resolved = try resolver.resolve("/pf/main.roc");
    defer resolved.deinit();
    try std.testing.expect(testFindPackage(&resolved, unrelated_url) != null);
    try std.testing.expect(testFindPackage(&resolved, test_ascii_url) == null);
}

const StubDownload = struct {
    const main_roc = "package [Thing] {}\n";

    /// Number of downloads that have been attempted.
    var attempts: usize = 0;
    /// Whether the download should fail instead of extracting anything.
    var fails: bool = false;
    /// A directory to fill in before extracting, standing in for a second
    /// process that finishes its download while ours is still running.
    var published_by_another: ?[]const u8 = null;
    /// A path to look for mid-download, standing in for what a second process
    /// would see while ours is still running, and what that look found.
    var watched: ?[]const u8 = null;
    var watched_existed: bool = false;
    /// When set, exercise real tar.zst extraction instead of writing stub files.
    var archive_bytes: ?[]const u8 = null;
    var extraction_error: ?@import("unbundle").UnbundleError = null;

    fn reset() void {
        attempts = 0;
        fails = false;
        published_by_another = null;
        watched = null;
        watched_existed = false;
        archive_bytes = null;
        extraction_error = null;
    }

    fn fetchUrl(
        _: ?*anyopaque,
        io: std.Io,
        allocator: Allocator,
        url: []const u8,
        dest_path: []const u8,
        max_expanded_bytes: ?u64,
    ) CoreCtx.FetchUrlError!u64 {
        const fs = CoreCtx.default(allocator, allocator, io);

        attempts += 1;
        if (watched) |path| {
            watched_existed = fs.fileExists(path);
        }
        if (fails) return error.DownloadFailed;

        if (archive_bytes) |bytes| {
            const unbundle = @import("unbundle");
            const parsed = unbundle.download.validateUrl(url) catch return error.DownloadFailed;
            const expected_hash = (try unbundle.validateBase58Hash(parsed.hash)) orelse return error.DownloadFailed;
            var dir = std.Io.Dir.openDirAbsolute(io, dest_path, .{}) catch return error.DownloadFailed;
            defer dir.close(io);
            var writer = unbundle.DirExtractWriter.init(dir, io, allocator);
            defer writer.deinit();
            var reader = std.Io.Reader.fixed(bytes);
            return unbundle.unbundleStream(allocator, &reader, writer.extractWriter(), &expected_hash, null, .{
                .max_expanded_bytes = max_expanded_bytes,
            }) catch |err| {
                extraction_error = err;
                return switch (err) {
                    error.OutOfMemory => error.OutOfMemory,
                    error.ExpandedSizeLimitExceeded => error.ExpandedSizeLimitExceeded,
                    else => error.DownloadFailed,
                };
            };
        }

        if (published_by_another) |dir| {
            fs.makePath(dir) catch return error.DownloadFailed;
            extractInto(fs, allocator, dir) catch return error.DownloadFailed;
        }

        extractInto(fs, allocator, dest_path) catch return error.DownloadFailed;
        return main_roc.len;
    }

    fn extractInto(fs: CoreCtx, allocator: Allocator, dir: []const u8) (Allocator.Error || CoreCtx.WriteError)!void {
        const path = try std.fs.path.join(allocator, &.{ dir, "main.roc" });
        defer allocator.free(path);
        try fs.writeFile(path, main_roc);
    }
};

test "a downloaded bundle with header problems is rejected with located reports and no sidecar" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();
    const io = std.testing.io;

    const hash = CacheTestHarness.hash;
    try harness.tmp.dir.createDir(io, hash, .default_dir);
    try harness.tmp.dir.writeFile(io, .{
        .sub_path = hash ++ "/main.roc",
        .data = "package [Thing] { dep: \"../a/main.roc\", dep: \"../b/main.roc\" }\n",
    });

    var rejection_reports = HeaderReports.init(gpa);
    try std.testing.expectError(
        error.HeaderParseFailed,
        CtxFetcher.fetchUrlImpl(&harness.fetcher, gpa, CacheTestHarness.url, hash, null, &rejection_reports),
    );
    try std.testing.expectEqual(@as(usize, 1), rejection_reports.items.len);
    try std.testing.expectEqualStrings("Duplicate Package Shorthand", rejection_reports.items[0].title);
    try std.testing.expect(!harness.fetcher.fs.fileExists(try std.mem.concat(gpa, u8, &.{ try harness.packageDir(gpa), Sidecar.file_suffix })));
}

test "bundle links - rejected archives leave warm cache slots unchanged and no staging directories" {
    const unbundle = @import("unbundle");
    const test_support = unbundle.test_support;
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();
    const io = std.testing.io;

    const victim_hash = "21111111111111111111111111111111";
    const victim_url = "https://example.com/victim/" ++ victim_hash ++ ".tar.zst";
    try harness.tmp.dir.createDir(io, victim_hash, .default_dir);
    try harness.tmp.dir.writeFile(io, .{ .sub_path = victim_hash ++ "/main.roc", .data = StubDownload.main_roc });
    try harness.tmp.dir.writeFile(io, .{ .sub_path = victim_hash ++ "/Thing.roc", .data = "module [value]\nvalue = 42\n" });
    // Generate the real sidecar and confirm this slot is a warm-cache hit.
    var rejection_reports = HeaderReports.init(gpa);
    defer deinitHeaderReports(&rejection_reports);
    _ = try CtxFetcher.fetchUrlImpl(&harness.fetcher, gpa, victim_url, victim_hash, null, &rejection_reports);
    try std.testing.expectEqual(@as(usize, 0), StubDownload.attempts);

    const victim_files = [_][]const u8{
        victim_hash ++ "/main.roc",
        victim_hash ++ "/Thing.roc",
        victim_hash ++ Sidecar.file_suffix,
    };
    var original: [victim_files.len][]const u8 = undefined;
    for (victim_files, &original) |path, *bytes| {
        bytes.* = try harness.tmp.dir.readFileAlloc(io, path, gpa, .limited(1024 * 1024));
    }

    const cases = [_]struct { entry: test_support.Entry, expected_error: unbundle.UnbundleError }{
        .{
            .entry = .{ .name = "../" ++ victim_hash ++ "/main.roc", .data = "overwrite" },
            .expected_error = error.InvalidPath,
        },
        .{
            .entry = .{ .name = "a", .kind = .symlink, .data = "../" ++ victim_hash },
            .expected_error = error.InvalidPath,
        },
        .{
            .entry = .{ .name = "a", .kind = .hard_link, .data = "../" ++ victim_hash ++ "/main.roc" },
            .expected_error = error.InvalidTarHeader,
        },
    };
    for (cases, 0..) |case, index| {
        // Write a legitimate file before the attack so failure must also clean
        // up a partially populated staging directory.
        const bytes = try test_support.archive(gpa, &.{
            .{ .name = "main.roc", .data = StubDownload.main_roc },
            case.entry,
            .{ .name = "a/main.roc", .data = "overwrite" },
        });
        StubDownload.archive_bytes = bytes;
        StubDownload.extraction_error = null;
        var hash_buffer: [44]u8 = undefined;
        const hash = test_support.hashName(bytes, &hash_buffer);
        const url = try std.fmt.allocPrint(gpa, "https://example.com/attack/{s}.tar.zst", .{hash});

        try std.testing.expectError(error.DownloadFailed, CtxFetcher.fetchUrlImpl(&harness.fetcher, gpa, url, hash, null, &rejection_reports));
        try std.testing.expectEqual(case.expected_error, StubDownload.extraction_error.?);
        try std.testing.expectEqual(index + 1, StubDownload.attempts);
        for (victim_files, original) |path, expected| {
            const actual = try harness.tmp.dir.readFileAlloc(io, path, gpa, .limited(1024 * 1024));
            try std.testing.expectEqualStrings(expected, actual);
        }
        var victim_dir = try harness.tmp.dir.openDir(io, victim_hash, .{ .iterate = true });
        defer victim_dir.close(io);
        var victim_entries = victim_dir.iterate();
        var victim_entry_count: usize = 0;
        while (try victim_entries.next(io)) |entry| {
            try std.testing.expectEqual(std.Io.File.Kind.file, entry.kind);
            try std.testing.expect(std.mem.eql(u8, entry.name, "main.roc") or std.mem.eql(u8, entry.name, "Thing.roc"));
            victim_entry_count += 1;
        }
        try std.testing.expectEqual(@as(usize, 2), victim_entry_count);
        // The entire cache still consists of the victim and its sidecar: no
        // attacker slot, sidecar, or staging directory survives rejection.
        try std.testing.expectEqual(@as(usize, 2), (try harness.entryNames(gpa)).len);
        try std.testing.expect(try harness.hasEntry(gpa, victim_hash));
        try std.testing.expect(try harness.hasEntry(gpa, victim_hash ++ Sidecar.file_suffix));
        _ = try CtxFetcher.fetchUrlImpl(&harness.fetcher, gpa, victim_url, victim_hash, null, &rejection_reports);
        try std.testing.expectEqual(index + 1, StubDownload.attempts);
    }
}

/// A fake clock for the cache tests, so a test can make a staging directory
/// look abandoned without waiting a day. Starts at the real current time and
/// only moves when a test pushes it.
const StubClock = struct {
    var now: i128 = 0;

    fn timestampNow(_: ?*anyopaque, _: std.Io) i128 {
        return now;
    }
};

/// A `CtxFetcher` over a real temp directory, with downloads stubbed out.
const CacheTestHarness = struct {
    tmp: std.testing.TmpDir,
    cache_dir: []const u8,
    fetcher: CtxFetcher,
    gpa: Allocator,

    const hash = "1234567890abcdefghijkLMNOPQRSTUVWXYZ23456789";
    const url = "https://example.com/thing/1.0.0/" ++ hash ++ ".tar.zst";

    /// `gpa` must be an arena: paths here outlive the calls that make them,
    /// and none of them are freed individually.
    fn init(gpa: Allocator) std.Io.Dir.RealPathFileAllocError!CacheTestHarness {
        StubDownload.reset();

        var tmp = std.testing.tmpDir(.{});
        errdefer tmp.cleanup();

        const cache_dir = try tmp.dir.realPathFileAlloc(std.testing.io, ".", gpa);
        var fs = CoreCtx.default(gpa, gpa, std.testing.io);
        StubClock.now = fs.timestampNow();
        fs.vtable.fetchUrl = &StubDownload.fetchUrl;
        fs.vtable.timestampNow = &StubClock.timestampNow;

        return .{
            .tmp = tmp,
            .cache_dir = cache_dir,
            .fetcher = .{ .fs = fs, .gpa = gpa, .cache_packages_dir = cache_dir },
            .gpa = gpa,
        };
    }

    fn deinit(self: *CacheTestHarness) void {
        self.tmp.cleanup();
    }

    fn fetch(self: *CacheTestHarness, allocator: Allocator) FetchError!FetchedPackage {
        var rejection_reports = HeaderReports.init(self.gpa);
        defer deinitHeaderReports(&rejection_reports);
        return CtxFetcher.fetchUrlImpl(&self.fetcher, allocator, url, hash, null, &rejection_reports);
    }

    fn packageDir(self: *CacheTestHarness, allocator: Allocator) Allocator.Error![]u8 {
        return std.fs.path.join(allocator, &.{ self.cache_dir, hash });
    }

    /// Names of the cache directory's immediate children, so a test can assert
    /// on what a fetch left behind rather than only on what it returned.
    fn entryNames(self: *CacheTestHarness, allocator: Allocator) (Allocator.Error || CoreCtx.ListError)![][]const u8 {
        const entries = try self.fetcher.fs.listDirTop(self.cache_dir, allocator);
        var names: std.ArrayList([]const u8) = .empty;
        for (entries) |entry| {
            try names.append(allocator, std.fs.path.basename(entry.path));
        }
        return names.toOwnedSlice(allocator);
    }

    fn hasEntry(self: *CacheTestHarness, allocator: Allocator, name: []const u8) (Allocator.Error || CoreCtx.ListError)!bool {
        for (try self.entryNames(allocator)) |entry| {
            if (std.mem.eql(u8, entry, name)) return true;
        }
        return false;
    }
};

test "a downloaded package is published under its hash" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    const fetched = try harness.fetch(gpa);

    try std.testing.expectEqual(HeaderKind.package, fetched.kind);
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash));

    // The staging directory is an implementation detail that must not outlive
    // the download, so nothing beyond the package and its sidecar is left.
    const names = try harness.entryNames(gpa);
    try std.testing.expectEqual(@as(usize, 2), names.len);
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash ++ Sidecar.file_suffix));
}

test "a package directory does not appear until the download is complete" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // Look for the package's own directory from inside the download, which is
    // what a second `roc` racing this one would see.
    StubDownload.watched = try harness.packageDir(gpa);

    _ = try harness.fetch(gpa);

    // A directory under the hash is the only signal other processes have that
    // this package is cached and usable. It appearing while the bundle is
    // still being written is what makes them read a package that is missing
    // its entry point, or missing modules that arrive later in the stream.
    try std.testing.expect(!StubDownload.watched_existed);
}

test "a failed download leaves no package directory behind" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    StubDownload.fails = true;

    try std.testing.expectError(error.DownloadFailed, harness.fetch(gpa));

    // A directory named after the hash means "this package is cached and
    // complete" to every other process on the machine, so a download that
    // never produced one must not leave it, nor its staging directory.
    const names = try harness.entryNames(gpa);
    try std.testing.expectEqual(@as(usize, 0), names.len);
}

test "a package another process published first is used as-is" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // Publish the package while our own download is in flight, which is what
    // a second `roc` racing us on a cold cache does.
    StubDownload.published_by_another = try harness.packageDir(gpa);

    const fetched = try harness.fetch(gpa);

    try std.testing.expectEqual(HeaderKind.package, fetched.kind);

    // Losing that race is not an error, and it leaves no staging directory.
    const names = try harness.entryNames(gpa);
    try std.testing.expectEqual(@as(usize, 2), names.len);
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash));
}

test "a package directory with no entry point is replaced" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // What killing a compiler partway through an extraction used to leave:
    // a directory under the package's hash with no `main.roc` in it. It can
    // never resolve, so a later build has to replace it instead of trusting
    // the name.
    try harness.tmp.dir.createDir(std.testing.io, CacheTestHarness.hash, .default_dir);
    try harness.tmp.dir.writeFile(std.testing.io, .{
        .sub_path = CacheTestHarness.hash ++ "/Partial.roc",
        .data = "module []\n",
    });

    const fetched = try harness.fetch(gpa);

    try std.testing.expectEqual(HeaderKind.package, fetched.kind);
    try std.testing.expectEqual(@as(usize, 1), StubDownload.attempts);

    // Replaced rather than merged: the half-extracted file is gone.
    const package_dir = try harness.packageDir(gpa);
    try std.testing.expect(harness.fetcher.fs.fileExists(try std.fs.path.join(gpa, &.{ package_dir, "main.roc" })));
    try std.testing.expect(!harness.fetcher.fs.fileExists(try std.fs.path.join(gpa, &.{ package_dir, "Partial.roc" })));
}

test "a staging directory abandoned by a dead process is swept after a day" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // What a download whose process was killed leaves behind: a staging
    // directory that nothing will ever publish or delete.
    const orphan = CacheTestHarness.hash ++ ".orphanorphanorph.tmp";
    try harness.tmp.dir.createDir(std.testing.io, orphan, .default_dir);

    StubClock.now += 25 * std.time.ns_per_hour;

    _ = try harness.fetch(gpa);

    try std.testing.expect(!try harness.hasEntry(gpa, orphan));
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash));
}

test "a staging directory younger than a day is not swept" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // The same orphan, but young enough to be a download still in flight in
    // another process. Sweeping it would break that download, so it stays.
    const orphan = CacheTestHarness.hash ++ ".orphanorphanorph.tmp";
    try harness.tmp.dir.createDir(std.testing.io, orphan, .default_dir);

    _ = try harness.fetch(gpa);

    try std.testing.expect(try harness.hasEntry(gpa, orphan));
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash));
}

test "a sidecar temp file abandoned by a dead process is swept after a day" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // What a sidecar write whose process was killed leaves behind: a temp
    // file that nothing will ever rename or delete.
    const orphan = CacheTestHarness.hash ++ Sidecar.file_suffix ++ ".orphanorphanorph.tmp";
    try harness.tmp.dir.writeFile(std.testing.io, .{ .sub_path = orphan, .data = "roc-package-deps" });

    StubClock.now += 25 * std.time.ns_per_hour;

    _ = try harness.fetch(gpa);

    try std.testing.expect(!try harness.hasEntry(gpa, orphan));
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash ++ Sidecar.file_suffix));
}

test "a sidecar temp file younger than a day is not swept" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();

    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // The same orphan, but young enough to be another process's sidecar
    // write still in flight. Sweeping it would fail that write's rename.
    const orphan = CacheTestHarness.hash ++ Sidecar.file_suffix ++ ".orphanorphanorph.tmp";
    try harness.tmp.dir.writeFile(std.testing.io, .{ .sub_path = orphan, .data = "roc-package-deps" });

    _ = try harness.fetch(gpa);

    try std.testing.expect(try harness.hasEntry(gpa, orphan));
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash ++ Sidecar.file_suffix));
}

test "a sidecar round-trips aliases and specs containing any bytes" {
    const gpa = std.testing.allocator;
    const deps = [_]ScannedDep{
        .{ .alias = "pf", .spec = "https://example.com/pf/1.0.0/abc.tar.zst", .is_platform = true, .region = .{ .start = .{ .offset = 7 }, .end = .{ .offset = 50 } } },
        .{ .alias = "glue", .spec = "glue", .is_platform = true, .compiler_owned_platform = .glue },
        .{ .alias = "with space", .spec = "a b\nc 3:x \n", .is_platform = false },
        .{ .alias = "", .spec = "", .is_platform = false },
        .{ .alias = "dep 0 - 0: 0:\n", .spec = "\x00\xff:\r\t\\\"", .is_platform = false },
    };
    var hash: [32]u8 = undefined;
    for (&hash, 0..) |*b, i| b.* = @intCast(i * 8 + 1);
    const modules = [_]module_discovery.PublicModule{
        .{ .name = "Json", .target = "Json", .nested_type = null },
        .{ .name = "with space", .target = "sub/dir\nx -", .nested_type = "A.B" },
        .{ .name = "", .target = "", .nested_type = "" },
        .{ .name = "exposed 0: 0: -\n", .target = "\x00\xff:\r\t", .nested_type = "-" },
    };
    const original = Sidecar{
        .kind = .package,
        .expanded_bytes = std.math.maxInt(u64),
        .content_bytes = 0,
        .root_source_hash = hash,
        .deps = &deps,
        .exposes = .{ .modules = &modules },
    };

    const bytes = try original.encode(gpa);
    defer gpa.free(bytes);
    const decoded = (try Sidecar.decode(gpa, bytes)) orelse return error.TestUnexpectedResult;
    defer decoded.freeArrays(gpa);

    try std.testing.expectEqual(original.kind, decoded.kind);
    try std.testing.expectEqual(original.expanded_bytes, decoded.expanded_bytes);
    try std.testing.expectEqual(original.content_bytes, decoded.content_bytes);
    try std.testing.expectEqualSlices(u8, &original.root_source_hash, &decoded.root_source_hash);
    try std.testing.expectEqual(deps.len, decoded.deps.len);
    for (deps, decoded.deps) |expected, actual| {
        try std.testing.expectEqualStrings(expected.alias, actual.alias);
        try std.testing.expectEqualStrings(expected.spec, actual.spec);
        try std.testing.expectEqual(expected.region, actual.region);
        try std.testing.expectEqual(expected.is_platform, actual.is_platform);
        try std.testing.expectEqual(expected.compiler_owned_platform, actual.compiler_owned_platform);
    }
    const decoded_modules = decoded.exposes.?.modules;
    try std.testing.expectEqual(modules.len, decoded_modules.len);
    for (modules, decoded_modules) |expected, actual| {
        try std.testing.expectEqualStrings(expected.name, actual.name);
        try std.testing.expectEqualStrings(expected.target, actual.target);
        if (expected.nested_type) |nested| {
            try std.testing.expectEqualStrings(nested, actual.nested_type.?);
        } else {
            try std.testing.expectEqual(@as(?[]const u8, null), actual.nested_type);
        }
    }

    // A package that escapes its root, and a platform, which records no
    // exposes at all.
    for ([_]Sidecar{
        .{ .kind = .package, .expanded_bytes = 1, .content_bytes = 2, .root_source_hash = hash, .deps = &.{}, .exposes = .escapes_package_root },
        .{ .kind = .platform, .expanded_bytes = 1, .content_bytes = 2, .root_source_hash = hash, .deps = &deps, .exposes = null },
    }) |other| {
        const other_bytes = try other.encode(gpa);
        defer gpa.free(other_bytes);
        const other_decoded = (try Sidecar.decode(gpa, other_bytes)) orelse return error.TestUnexpectedResult;
        defer other_decoded.freeArrays(gpa);
        try std.testing.expectEqual(other.kind, other_decoded.kind);
        try std.testing.expectEqual(other.deps.len, other_decoded.deps.len);
        if (other.exposes) |exposes| {
            try std.testing.expect(exposes == .escapes_package_root);
            try std.testing.expect(other_decoded.exposes.? == .escapes_package_root);
        } else {
            try std.testing.expectEqual(@as(?Exposes, null), other_decoded.exposes);
        }
    }
}

test "a sidecar is written in the documented line format" {
    const gpa = std.testing.allocator;
    const deps = [_]ScannedDep{
        .{ .alias = "pf", .spec = "../pf/main.roc", .is_platform = true },
        .{ .alias = "glue", .spec = "glue", .is_platform = true, .compiler_owned_platform = .glue },
    };
    const modules = [_]module_discovery.PublicModule{
        .{ .name = "Json", .target = "Json", .nested_type = null },
        .{ .name = "Decode", .target = "codec/Json", .nested_type = "Decode" },
    };
    const sidecar = Sidecar{
        .kind = .package,
        .expanded_bytes = 1234,
        .content_bytes = 567,
        .root_source_hash = @splat(0xab),
        .deps = &deps,
        .exposes = .{ .modules = &modules },
    };
    const bytes = try sidecar.encode(gpa);
    defer gpa.free(bytes);
    try std.testing.expectEqualStrings(
        "roc-package-deps 8\n" ++
            "kind package\n" ++
            "expanded_bytes 1234\n" ++
            "content_bytes 567\n" ++
            "root_source_hash " ++ "abababababababababababababababababababababababababababababababab" ++ "\n" ++
            "deps 2\n" ++
            "dep 1 - 0 0 2:pf 14:../pf/main.roc\n" ++
            "dep 1 glue 0 0 4:glue 4:glue\n" ++
            "exposes 2\n" ++
            "exposed 4:Json 4:Json -\n" ++
            "exposed 6:Decode 10:codec/Json 6:Decode\n",
        bytes,
    );
}

test "a sidecar that does not match the format exactly is rejected" {
    const gpa = std.testing.allocator;
    const hash_line = "root_source_hash " ++ "0000000000000000000000000000000000000000000000000000000000000000" ++ "\n";
    const prefix = "roc-package-deps 8\nkind package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line;
    const valid = prefix ++ "deps 1\ndep 0 - 0 0 1:a 3:b c\nexposes 1\nexposed 1:A 1:A -\n";

    // The baseline the malformed cases below are variations of.
    const accepted = (try Sidecar.decode(gpa, valid)) orelse return error.TestUnexpectedResult;
    accepted.freeArrays(gpa);

    const malformed = [_][]const u8{
        "",
        "{\"format\":4}",
        // Unknown and non-canonical format numbers.
        "roc-package-deps 7\nkind package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 9\nkind package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 08\nkind package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps +8\nkind package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        // Bad scalar fields.
        "roc-package-deps 8\nkind library\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 8\nkind package\nexpanded_bytes 1_0\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 8\nkind package\nexpanded_bytes 18446744073709551616\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 8\nkind package\nexpanded_bytes \ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 8\nkind package\ncontent_bytes 20\nexpanded_bytes 10\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        "roc-package-deps 8\nkind  package\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        prefix[0 .. prefix.len - hash_line.len] ++ "root_source_hash " ++ "ABABABABABABABABABABABABABABABABABABABABABABABABABABABABABABABAB" ++ "\ndeps 0\nexposes 0\n",
        prefix[0 .. prefix.len - hash_line.len] ++ "root_source_hash " ++ "00000000000000000000000000000000000000000000000000000000000000" ++ "\ndeps 0\nexposes 0\n",
        prefix[0 .. prefix.len - hash_line.len] ++ "root_source_hash " ++ "000000000000000000000000000000000000000000000000000000000000000000" ++ "\ndeps 0\nexposes 0\n",
        // Dependency counts that disagree with the lines that follow.
        prefix ++ "deps 2\ndep 0 - 0 0 1:a 3:b c\n",
        prefix ++ "deps 0\ndep 0 - 0 0 1:a 3:b c\n",
        prefix ++ "deps 18446744073709551615\ndep 0 - 0 0 1:a 3:b c\n",
        // Bad dependency lines.
        prefix ++ "deps 1\ndep 2 - 0 0 1:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 other 0 0 1:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 - 4 3 1:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 4294967296 1:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 2:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 1:a 4:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 1:a 2:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 01:a 3:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 1:a 99:b c\n",
        prefix ++ "deps 1\ndep 0 - 0 0 1:a 3:b c",
        prefix ++ "deps 1\ndep 0 - 0 0 1:a\n",
        // Bad exposes sections.
        prefix ++ "deps 0\n",
        prefix ++ "deps 0\nexposes 2\nexposed 1:A 1:A -\n",
        prefix ++ "deps 0\nexposes 0\nexposed 1:A 1:A -\n",
        prefix ++ "deps 0\nexposes 18446744073709551615\nexposed 1:A 1:A -\n",
        prefix ++ "deps 0\nexposes escapes\n",
        prefix ++ "deps 0\nexposes 1\nexposed 1:A 1:A\n",
        prefix ++ "deps 0\nexposes 1\nexposed 1:A 1:A x\n",
        prefix ++ "deps 0\nexposes 1\nexposed 1:A 1:A --\n",
        prefix ++ "deps 0\nexposes 1\nexposed 1:A 2:A -\n",
        "roc-package-deps 8\nkind platform\nexpanded_bytes 10\ncontent_bytes 20\n" ++ hash_line ++ "deps 0\nexposes 0\n",
        // Trailing bytes.
        valid ++ "\n",
        valid ++ "extra 1\n",
    };
    for (malformed) |bytes| {
        if (try Sidecar.decode(gpa, bytes)) |decoded| {
            decoded.freeArrays(gpa);
            std.debug.print("accepted malformed sidecar: {s}\n", .{bytes});
            return error.TestUnexpectedResult;
        }
    }
}

test "a malformed sidecar is regenerated from the extracted bundle" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();
    const io = std.testing.io;

    _ = try harness.fetch(gpa);
    const sidecar_name = CacheTestHarness.hash ++ Sidecar.file_suffix;
    const generated = try harness.tmp.dir.readFileAlloc(io, sidecar_name, gpa, .limited(1024 * 1024));

    try harness.tmp.dir.writeFile(io, .{ .sub_path = sidecar_name, .data = "roc-package-deps 8\nkind package\n" });
    const fetched = try harness.fetch(gpa);

    try std.testing.expectEqual(HeaderKind.package, fetched.kind);
    try std.testing.expectEqual(@as(usize, 1), StubDownload.attempts);
    const regenerated = try harness.tmp.dir.readFileAlloc(io, sidecar_name, gpa, .limited(1024 * 1024));
    try std.testing.expectEqualStrings(generated, regenerated);
}

test "a download sweeps sidecars left in the old JSON format" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();

    // Sidecars older compilers wrote for this package and for another one.
    const own_json = CacheTestHarness.hash ++ Sidecar.json_file_suffix;
    const other_json = "21111111111111111111111111111111" ++ Sidecar.json_file_suffix;
    try harness.tmp.dir.writeFile(std.testing.io, .{ .sub_path = own_json, .data = "{\"format\":4}" });
    try harness.tmp.dir.writeFile(std.testing.io, .{ .sub_path = other_json, .data = "{\"format\":4}" });

    _ = try harness.fetch(gpa);

    try std.testing.expect(!try harness.hasEntry(gpa, own_json));
    try std.testing.expect(!try harness.hasEntry(gpa, other_json));
    try std.testing.expect(try harness.hasEntry(gpa, CacheTestHarness.hash ++ Sidecar.file_suffix));
    try std.testing.expectEqual(@as(usize, 2), (try harness.entryNames(gpa)).len);
}

// repro for https://github.com/roc-lang/roc/issues/13519
test "writing a sidecar leaves another writer's in-progress temp file alone" {
    var arena = base.SingleThreadArena.init(std.testing.allocator);
    defer arena.deinit();
    const gpa = arena.allocator();
    var harness = try CacheTestHarness.init(gpa);
    defer harness.deinit();
    const io = std.testing.io;

    _ = try harness.fetch(gpa);
    const sidecar_name = CacheTestHarness.hash ++ Sidecar.file_suffix;
    const generated = try harness.tmp.dir.readFileAlloc(io, sidecar_name, gpa, .limited(1024 * 1024));

    // Another `roc` process is regenerating this missing sidecar too, and is
    // partway through writing its temp file at the plain `<sidecar>.tmp` path.
    try harness.tmp.dir.deleteFile(io, sidecar_name);
    const other_tmp_name = sidecar_name ++ ".tmp";
    const other_partial = "roc-package-deps";
    try harness.tmp.dir.writeFile(io, .{ .sub_path = other_tmp_name, .data = other_partial });

    const fetched = try harness.fetch(gpa);
    try std.testing.expectEqual(HeaderKind.package, fetched.kind);

    // This process's sidecar is complete, and it neither truncated nor
    // renamed away the other writer's temp file.
    const regenerated = try harness.tmp.dir.readFileAlloc(io, sidecar_name, gpa, .limited(1024 * 1024));
    try std.testing.expectEqualStrings(generated, regenerated);
    try std.testing.expect(try harness.hasEntry(gpa, other_tmp_name));
    const other_after = try harness.tmp.dir.readFileAlloc(io, other_tmp_name, gpa, .limited(1024 * 1024));
    try std.testing.expectEqualStrings(other_partial, other_after);
}

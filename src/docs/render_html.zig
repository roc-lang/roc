//! HTML documentation renderer for Roc modules.
//!
//! Generates a standalone HTML documentation site from `PackageDocs`.
//! Each module gets its own page with linked type signatures, and an
//! index page lists all modules in the package.

const std = @import("std");
const reporting = @import("reporting");
const Allocator = std.mem.Allocator;
const DocModel = @import("DocModel.zig");
const render_markdown = @import("render_markdown.zig");
const collections = @import("collections");
const DocType = DocModel.DocType;
/// Errors that can occur while rendering HTML documentation.
pub const RenderError = Allocator.Error || std.Io.Dir.CreateDirPathError || std.Io.Dir.OpenError || std.Io.Dir.WriteFileError || std.Io.File.OpenError || std.Io.File.Writer.Error || std.Io.Writer.Error;

/// Creates `sub_path` (and any missing parents) under `dir`, treating an
/// already existing directory as success.
fn createDirPathIfMissing(dir: std.Io.Dir, io: std.Io, sub_path: []const u8) std.Io.Dir.CreateDirPathError!void {
    dir.createDirPath(io, sub_path) catch |err| switch (err) {
        error.PathAlreadyExists => {},
        error.AccessDenied,
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.DeviceBusy,
        error.DiskQuota,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileNotFound,
        error.FileTooBig,
        error.IsDir,
        error.LinkQuotaExceeded,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => return err,
    };
}

/// Synthetic `data-module-name` used for the Language Reference sidebar entry,
/// chosen so it cannot collide with a real module name.
const langref_sidebar_id = "__lang_ref__";

/// Links to the prose guides that live outside the generated docs. These are
/// surfaced both in the sidebar and on the package index's main content (for the
/// langref-enabled roc-lang.org site only), so they live here to stay in sync.
/// Site-absolute so they also resolve in local previews of the whole site.
const tutorial_url = "https://github.com/roc-lang/roc/blob/main/docs/mini-tutorial-new-compiler.md";
const faq_url = "/faq";
const examples_url = "https://roc-lang.org/examples/";

// Static assets embedded at compile time
const embedded_css = @embedFile("static/styles.css");
const embedded_search_core = @embedFile("static/search-core.js");
const embedded_js = @embedFile("static/search.js");
const embedded_favicon = @embedFile("static/favicon.svg");

const Writer = *std.Io.Writer;

/// Tree node for sidebar/content hierarchy
const SidebarNode = struct {
    name: []const u8, // The name component at this level
    full_path: []const u8, // Full qualified name (allocated)
    is_type: bool, // Is this a type definition?
    is_leaf: bool, // Is this a leaf entry?
    entry: ?*const DocModel.DocEntry, // Reference to the actual entry (if leaf)
    children: std.ArrayList(*SidebarNode),
    owns_full_path: bool, // Whether we own the full_path allocation

    fn init(gpa: Allocator, name: []const u8, full_path: []const u8, owns_full_path: bool) Allocator.Error!*SidebarNode {
        const node = try gpa.create(SidebarNode);
        const children = try std.ArrayList(*SidebarNode).initCapacity(gpa, 0);
        node.* = .{
            .name = name,
            .full_path = full_path,
            .is_type = false,
            .is_leaf = false,
            .entry = null,
            .children = children,
            .owns_full_path = owns_full_path,
        };
        return node;
    }

    fn deinit(self: *SidebarNode, gpa: Allocator) void {
        for (self.children.items) |child| {
            child.deinit(gpa);
        }
        self.children.deinit(gpa);
        if (self.owns_full_path) {
            gpa.free(self.full_path);
        }
        gpa.destroy(self);
    }
};

/// Base URL of the published builtin documentation, used when the docs being
/// generated reference builtin types but the builtins are not part of the
/// package being documented. Each builtin type is a top-level page here (e.g.
/// `…/Str`), matching how `reshapeBuiltin` lays the site out.
const builtins_docs_base_url = "https://roc-lang.org/docs/main/";

/// Builtin types documented as nested types on another type's page rather than
/// on their own top-level page, mapped to the owning page. Mirrors the builtins'
/// structure (the numeric types live under `Num`); an external reference to one
/// of these resolves to `…/Num#U8`. Types not listed here are assumed to have
/// their own page. The canonical roster of numeric types is the type system's
/// `types.Int.Precision`/`types.Frac.Precision` enums; the
/// "builtin_nested_type_owners lists every numeric type under Num" test asserts
/// every variant appears here, so adding a numeric precision fails CI until it
/// is listed. `Numeral` has no precision variant and is listed by hand.
const builtin_nested_type_owners = [_]struct { name: []const u8, owner: []const u8 }{
    .{ .name = "U8", .owner = "Num" },   .{ .name = "U16", .owner = "Num" },
    .{ .name = "U32", .owner = "Num" },  .{ .name = "U64", .owner = "Num" },
    .{ .name = "U128", .owner = "Num" }, .{ .name = "I8", .owner = "Num" },
    .{ .name = "I16", .owner = "Num" },  .{ .name = "I32", .owner = "Num" },
    .{ .name = "I64", .owner = "Num" },  .{ .name = "I128", .owner = "Num" },
    .{ .name = "F32", .owner = "Num" },  .{ .name = "F64", .owner = "Num" },
    .{ .name = "Dec", .owner = "Num" },  .{ .name = "Numeral", .owner = "Num" },
};

/// The `name`↔`type` separator for a record field: `?:` marks an optional
/// field, plain `:` a required or defaulted one (a defaulted field's `??`
/// default is written as a suffix after the type).
fn fieldSeparator(kind: DocType.Field.Kind) []const u8 {
    return switch (kind) {
        .optional => " ?: ",
        .required, .defaulted => " : ",
    };
}

/// Writes the published URL for a builtin type referenced from another package's
/// docs: `…/Num#U8` for a nested type, `…/Str` for a top-level one.
fn writeBuiltinTypeUrl(w: Writer, type_name: []const u8) (Allocator.Error || error{WriteFailed})!void {
    try w.writeAll(builtins_docs_base_url);
    for (builtin_nested_type_owners) |nested| {
        if (std.mem.eql(u8, nested.name, type_name)) {
            try reporting.writeEscapedHtml(w, nested.owner);
            try w.writeAll("#");
            break;
        }
    }
    try reporting.writeEscapedHtml(w, type_name);
}

/// A `[Name]` shorthand reference that resolved to an HTML anchor that does
/// not correspond to any `id="…"` in the rendered docs site.
pub const BrokenLink = struct {
    /// Module whose doc comment contained the bad reference.
    source_module: []const u8,
    /// Filesystem path to the source `.roc` file the doc comment was
    /// extracted from, when known. Empty when the source isn't tracked
    /// (e.g. in unit tests that build a `PackageDocs` in memory).
    source_path: []const u8,
    /// 1-based source line number of the line containing the `[Name]`.
    /// Zero when the source line couldn't be determined.
    source_line: u32,
    /// Label as written by the user, e.g. `div_by` or `Str.foo`. Slice is
    /// owned by the caller-provided allocator (see `renderPackageDocs`).
    label: []const u8,
    /// Anchor we resolved the label to. For same-page or relative refs this
    /// is the bare fragment (e.g. `Builtin.div_by`); for cross-module refs
    /// it is the anchor expected to exist on the target module's page.
    /// Slice is owned by the caller-provided allocator.
    resolved_anchor: []const u8,
};

/// A Markdown link whose URL has a scheme the generated docs never link to
/// (anything other than `http`, `https` and `mailto`, such as `javascript:`),
/// so it was rendered as its label alone.
pub const DisallowedLink = struct {
    /// Filesystem path of the `.roc` or `.md` file the link is written in.
    /// Empty when the source isn't tracked (e.g. in unit tests that build a
    /// `PackageDocs` in memory).
    source_path: []const u8,
    /// Module whose doc comment contains the link. Empty for a link in a
    /// language reference article.
    source_module: []const u8,
    /// 1-based source line number of the line the link starts on. Zero when
    /// the source line couldn't be determined.
    source_line: u32,
    /// The link's URL. Owned by the caller-provided allocator (see
    /// `renderPackageDocs`).
    url: []const u8,
};

/// Context for rendering, shared across all pages.
const RenderContext = struct {
    package_docs: *const DocModel.PackageDocs,
    known_modules: std.StringHashMapUnmanaged(void),
    current_module: ?[]const u8,
    current_module_entries: ?[]const DocModel.DocEntry = null,
    /// Maps a short type name (e.g. "U8", "Utf8Problem") to its module-relative
    /// dotted path (e.g. "Num.U8", "Str.Utf8Problem") within `current_module`.
    /// HTML anchors are built as `<module>.<relative_path>`, so without this
    /// table a reference to `U8` inside Builtin would link to `#Builtin.U8` even
    /// though the actual entry id is `#Builtin.Num.U8`. Type-name keys collide
    /// only across different sub-namespaces with the same final segment; the
    /// first-seen entry wins (matching source order).
    current_module_anchors: std.StringHashMapUnmanaged([]const u8) = .empty,
    /// When true, the single module's page is rendered at the root (index.html),
    /// so links to the module should point to the root instead of a subdirectory.
    single_module_at_root: bool = false,
    /// When true, renderDocTypeHtml emits plain <span> instead of <a> for type
    /// references. Used inside search entries to avoid invalid nested <a> tags.
    suppress_type_links: bool = false,
    /// When true, where clauses render on a single line instead of the
    /// multi-line layout. Used inside inline search entries, which must stay on
    /// one line.
    single_line_signatures: bool = false,
    /// True when the package being documented is Builtin itself, so references
    /// to builtin types stay local instead of pointing at roc-lang.org.
    documenting_builtin: bool = false,
    /// Names of the modules promoted out of `Builtin` by `reshapeBuiltin`. These
    /// use bare anchors (no `<module>.` prefix). Keys are slices into PackageDocs.
    builtin_modules: std.StringHashMapUnmanaged(void) = .empty,
    /// Every `id="…"` value that will be emitted across all module pages,
    /// computed up front so `writeDocRefHref` can verify each `[Name]`
    /// shorthand resolves to a real anchor. Keys are slices into
    /// `anchor_arena`.
    all_anchors: std.StringHashMapUnmanaged(void) = .empty,
    /// Backing storage for `all_anchors` keys.
    anchor_arena: collections.SingleThreadArena,
    /// When non-null, broken `[Name]` references are appended here as they
    /// are encountered. The list and its strings are allocated with
    /// `broken_links_gpa`; the caller owns and must free them.
    broken_links: ?*std.ArrayListUnmanaged(BrokenLink) = null,
    broken_links_gpa: ?Allocator = null,
    /// When non-null, links with a disallowed URL scheme are appended here
    /// as they are encountered, with their URLs allocated with
    /// `disallowed_links_gpa`; the caller owns and must free them.
    disallowed_links: ?*std.ArrayListUnmanaged(DisallowedLink) = null,
    disallowed_links_gpa: ?Allocator = null,
    /// Source path of the module currently being rendered, if known.
    /// Mutated as we move between modules, so it lives behind a pointer
    /// to keep `*const RenderContext` callers able to update it.
    current_source_path: *[]const u8,
    /// Tracks the doc comment currently being rendered (set by
    /// `renderDocComment`). Behind a pointer for the same reason as
    /// `current_source_path`. Used to translate a byte offset within
    /// the doc into a 1-based source line for broken-link diagnostics.
    active_doc: *ActiveDoc,
    /// The loaded language-reference articles, when `--with-lang-ref` is used.
    /// When set, a "Language Reference" section is added to the sidebar and the
    /// articles are rendered as additional pages under `langref/`.
    langref: ?*const render_markdown.LangRef = null,
    /// When rendering a language-reference page, identifies the active article
    /// (or the section index) so the sidebar can mark it `.active`.
    current_langref_slug: ?[]const u8 = null,
    current_langref_is_index: bool = false,
    /// Sidebar and search fragments shared by every page with the same
    /// relative path prefix. Set only while writing a package's pages, after
    /// `single_module_at_root` is final; renders without it build the
    /// fragments directly.
    chrome: ?*ChromeCache = null,

    pub const ActiveDoc = struct {
        /// Full doc-comment string currently being walked.
        doc: []const u8 = "",
        /// Resolved shorthand references in `doc`, in the order they appear.
        refs: []const DocModel.DocRef = &.{},
        /// How far `takeActiveDocRef` has consumed `refs`.
        next_ref: usize = 0,
        /// 1-based source line of the first character of `doc`. Zero
        /// when unknown—broken-link reports then get `source_line = 0`.
        start_line: u32 = 0,
    };

    fn init(package_docs: *const DocModel.PackageDocs, gpa: Allocator) Allocator.Error!RenderContext {
        var known = std.StringHashMapUnmanaged(void){};
        errdefer known.deinit(gpa);
        var documenting_builtin = false;
        var builtin_modules = std.StringHashMapUnmanaged(void){};
        errdefer builtin_modules.deinit(gpa);
        for (package_docs.modules) |mod| {
            try known.put(gpa, mod.name, {});
            // A module literally named "Builtin" means we're rendering the
            // builtins before reshaping; a `builtin_derived` module means the
            // types have been promoted out of `Builtin`. Either way we're
            // documenting the builtins, so builtin type refs stay on-site.
            if (std.mem.eql(u8, mod.name, "Builtin") or mod.builtin_derived) documenting_builtin = true;
            if (mod.builtin_derived) {
                try builtin_modules.put(gpa, mod.name, {});
            }
        }

        var arena = collections.SingleThreadArena.init(gpa);
        errdefer arena.deinit();
        var anchors = std.StringHashMapUnmanaged(void).empty;
        errdefer anchors.deinit(gpa);
        for (package_docs.modules) |mod| {
            // The bare module name on its own is a valid link target: a
            // same-module `[Foo]` writes `#Foo` and a cross-module `[Foo]`
            // navigates to the module page (no fragment).
            try addAnchor(&anchors, gpa, arena.allocator(), mod.name);
            try collectAnchorsForEntries(&anchors, gpa, arena.allocator(), mod.name, mod.entries, "", mod.builtin_derived);
        }

        const active_doc = try arena.allocator().create(ActiveDoc);
        active_doc.* = .{};
        const current_source_path = try arena.allocator().create([]const u8);
        current_source_path.* = "";

        return .{
            .package_docs = package_docs,
            .known_modules = known,
            .current_module = null,
            .current_module_entries = null,
            .documenting_builtin = documenting_builtin,
            .builtin_modules = builtin_modules,
            .all_anchors = anchors,
            .anchor_arena = arena,
            .current_source_path = current_source_path,
            .active_doc = active_doc,
        };
    }

    fn deinit(self: *RenderContext, gpa: Allocator) void {
        self.current_module_anchors.deinit(gpa);
        self.known_modules.deinit(gpa);
        self.builtin_modules.deinit(gpa);
        self.all_anchors.deinit(gpa);
        self.anchor_arena.deinit();
    }

    /// Whether `module_name` was promoted out of `Builtin` and therefore uses
    /// bare anchors (no `<module>.` prefix).
    fn isBuiltinDerived(self: *const RenderContext, module_name: []const u8) bool {
        return self.builtin_modules.contains(module_name);
    }

    /// Record a broken `[Name]` reference. `byte_offset` is the byte offset
    /// of the `[` within the active doc comment; together with
    /// `active_doc.start_line` it pins the report to a source line.
    /// No-op when collection is disabled.
    fn reportBrokenLink(
        self: *const RenderContext,
        label: []const u8,
        resolved_anchor: []const u8,
        byte_offset: u32,
    ) Allocator.Error!void {
        const list = self.broken_links orelse return;
        const gpa = self.broken_links_gpa orelse return;
        const source_module = self.current_module orelse "";

        const active = self.active_doc.*;
        const source_line: u32 = if (active.start_line == 0)
            0
        else blk: {
            const end = @min(@as(usize, byte_offset), active.doc.len);
            var newlines: u32 = 0;
            for (active.doc[0..end]) |c| {
                if (c == '\n') newlines += 1;
            }
            break :blk active.start_line + newlines;
        };

        const label_dup = try gpa.dupe(u8, label);
        errdefer gpa.free(label_dup);
        const anchor_dup = try gpa.dupe(u8, resolved_anchor);
        errdefer gpa.free(anchor_dup);
        try list.append(gpa, .{
            .source_module = source_module,
            .source_path = self.current_source_path.*,
            .source_line = source_line,
            .label = label_dup,
            .resolved_anchor = anchor_dup,
        });
    }

    /// The sink the Markdown renderer reports a doc comment's disallowed
    /// links to, or null when they are not being collected.
    fn docCommentLinkSink(self: *const RenderContext) ?render_markdown.DisallowedLinks {
        if (self.disallowed_links == null) return null;
        return .{ .ctx = self, .report = reportDocCommentLink };
    }

    /// Records a disallowed link in the active doc comment. `line` counts
    /// lines from the doc comment's first.
    fn reportDocCommentLink(erased_ctx: *const anyopaque, url: []const u8, line: u32) Allocator.Error!void {
        const self: *const RenderContext = @ptrCast(@alignCast(erased_ctx));
        const start_line = self.active_doc.start_line;
        try self.recordDisallowedLink(.{
            .source_path = self.current_source_path.*,
            .source_module = self.current_module orelse "",
            .source_line = if (start_line == 0) 0 else start_line + line,
            .url = url,
        });
    }

    /// Appends `link` to the collected disallowed links, with its own copy
    /// of the URL.
    fn recordDisallowedLink(self: *const RenderContext, link: DisallowedLink) Allocator.Error!void {
        const list = self.disallowed_links orelse unreachable; // the sink exists only while collecting
        const gpa = self.disallowed_links_gpa orelse unreachable; // set together with the list
        var owned = link;
        owned.url = try gpa.dupe(u8, link.url);
        errdefer gpa.free(owned.url);
        try list.append(gpa, owned);
    }

    /// Replace `current_module` and `current_module_entries`, then rebuild the
    /// anchor map from the new module's entries. Anchor map keys and values
    /// are slices into entry names owned by `PackageDocs`, so clearing the map
    /// retains the storage but invalidates no memory we own.
    fn enterModule(self: *RenderContext, gpa: Allocator, mod: *const DocModel.ModuleDocs) Allocator.Error!void {
        self.current_module = mod.name;
        self.current_module_entries = mod.entries;
        self.current_source_path.* = mod.source_path orelse "";
        self.current_module_anchors.clearRetainingCapacity();
        try populateAnchorMap(&self.current_module_anchors, gpa, self.anchor_arena.allocator(), mod.name, mod.entries, "");
    }

    fn leaveModule(self: *RenderContext) void {
        self.current_module = null;
        self.current_module_entries = null;
        self.current_source_path.* = "";
        self.current_module_anchors.clearRetainingCapacity();
    }

    /// Look up the head segment of `name` in the anchor map. Returns the
    /// remapped path (e.g. `Num.U8` for `U8`) when the head is mapped, or
    /// null otherwise. The optional `tail` is the dotted suffix to append
    /// after the remapped head (e.g. `.default`); callers handle writing it.
    fn lookupAnchorHead(self: *const RenderContext, head: []const u8) ?[]const u8 {
        return self.current_module_anchors.get(head);
    }
};

/// Build the anchor map for a module by walking every entry name. The
/// extractor produces flat entries whose `name` is the fully-qualified dotted
/// path (e.g. `Builtin.Num.U8.default`); intermediate path components like
/// `Num` and `U8` are not standalone entries but become group nodes in the
/// rendered tree (so anchors `id="Builtin.Num.U8"` exist on the page). For
/// each entry we walk its prefixes—minus the leaf component for value
/// entries—and record `short_name → module_relative_path` so a reference to
/// a bare `U8` can be linked to `Builtin.Num.U8`. Keys and values are slices
/// into `entry.name`, which is owned by the PackageDocs and lives for the
/// duration of rendering.
fn populateAnchorMap(
    map: *std.StringHashMapUnmanaged([]const u8),
    gpa: Allocator,
    arena: Allocator,
    module_name: []const u8,
    entries: []const DocModel.DocEntry,
    parent_rel_path: []const u8,
) Allocator.Error!void {
    for (entries) |entry| {
        const local_name = moduleRelativeEntryName(module_name, entry.name);
        const entry_rel_path = if (parent_rel_path.len == 0)
            try arena.dupe(u8, local_name)
        else
            try std.fmt.allocPrint(arena, "{s}.{s}", .{ parent_rel_path, local_name });

        // For value entries, the final dotted segment is the value's own name
        // (e.g. `default` in `Builtin.Num.U8.default`)—exclude it so we only
        // map type-like prefixes (`Num`, `Num.U8`).
        var rel_end: usize = entry_rel_path.len;
        if (entry.kind == .value) {
            const last_dot = std.mem.findScalarLast(u8, entry_rel_path, '.') orelse {
                try populateAnchorMap(map, gpa, arena, module_name, entry.children, entry_rel_path);
                continue;
            };
            rel_end = last_dot;
        }

        // Walk each `.`-separated prefix of the relative path.
        var seg_start: usize = 0;
        while (seg_start < rel_end) {
            const next_dot = std.mem.findScalarPos(u8, entry_rel_path[0..rel_end], seg_start, '.');
            const seg_end = next_dot orelse rel_end;
            const short_name = entry_rel_path[seg_start..seg_end];
            const prefix_path = entry_rel_path[0..seg_end];

            const result = try map.getOrPut(gpa, short_name);
            if (!result.found_existing) {
                result.value_ptr.* = prefix_path;
            }

            seg_start = if (next_dot) |d| d + 1 else rel_end;
        }

        try populateAnchorMap(map, gpa, arena, module_name, entry.children, entry_rel_path);
    }
}

fn moduleRelativeEntryName(module_name: []const u8, entry_name: []const u8) []const u8 {
    if (std.mem.startsWith(u8, entry_name, module_name) and
        entry_name.len > module_name.len and
        entry_name[module_name.len] == '.')
    {
        return entry_name[module_name.len + 1 ..];
    }
    return entry_name;
}

/// Add `name` to the anchor set, duplicating the slice into `arena` so the
/// stored key outlives any caller-owned input. No-op when already present.
fn addAnchor(
    set: *std.StringHashMapUnmanaged(void),
    gpa: Allocator,
    arena: Allocator,
    name: []const u8,
) Allocator.Error!void {
    const result = try set.getOrPut(gpa, name);
    if (!result.found_existing) {
        result.key_ptr.* = try arena.dupe(u8, name);
    }
}

/// Walk every entry recursively and add each dotted prefix of its full path
/// (including the leaf segment, even for value entries) to `set`. Mirrors the
/// shape of `buildEntryTree` so every `id="…"` value emitted by the renderer—
/// both leaf entry ids and intermediate group-node ids—has a matching
/// entry here. `parent_path` is the full path of the entry whose `children`
/// we are walking, or empty for top-level entries (whose own `name` already
/// contains the module prefix).
fn collectAnchorsForEntries(
    set: *std.StringHashMapUnmanaged(void),
    gpa: Allocator,
    arena: Allocator,
    module_name: []const u8,
    entries: []const DocModel.DocEntry,
    parent_path: []const u8,
    builtin_derived: bool,
) Allocator.Error!void {
    for (entries) |entry| {
        const full_path = if (parent_path.len == 0) blk: {
            if (entryNameHasModulePrefix(module_name, entry.name)) {
                break :blk try arena.dupe(u8, entry.name);
            }
            break :blk try std.fmt.allocPrint(arena, "{s}.{s}", .{ module_name, entry.name });
        } else try std.fmt.allocPrint(arena, "{s}.{s}", .{ parent_path, entry.name });

        // Add every dotted prefix of `full_path` as a valid anchor. For promoted
        // builtin modules, also add the prefix-stripped form, since their ids and
        // links are bare (`U8` rather than `Num.U8`).
        const variants = [_][]const u8{ full_path, if (builtin_derived) moduleRelativeEntryName(module_name, full_path) else full_path };
        for (variants) |path| {
            var i: usize = 0;
            while (i <= path.len) : (i += 1) {
                if (i == path.len or path[i] == '.') {
                    const result = try set.getOrPut(gpa, path[0..i]);
                    if (!result.found_existing) {
                        // Key slice points into `path`, which lives in `arena`.
                        result.key_ptr.* = path[0..i];
                    }
                }
            }
        }

        try collectAnchorsForEntries(set, gpa, arena, module_name, entry.children, full_path, builtin_derived);
    }
}

fn entryNameHasModulePrefix(module_name: []const u8, entry_name: []const u8) bool {
    return std.mem.eql(u8, entry_name, module_name) or
        (std.mem.startsWith(u8, entry_name, module_name) and
            entry_name.len > module_name.len and
            entry_name[module_name.len] == '.');
}

/// Generate the complete HTML documentation site from PackageDocs.
/// Creates directories and writes all files under `output_dir_path`.
///
/// When `broken_links_out` is non-null, every `[Name]` shorthand reference
/// that resolves to a non-existent anchor is appended to it. The entries
/// (including their `label` and `resolved_anchor` strings) are allocated
/// with `gpa` and become the caller's responsibility. Likewise, when
/// `disallowed_links_out` is non-null, every Markdown link rendered as its
/// label alone because its URL scheme is disallowed is appended to it, each
/// with its `url` allocated with `gpa`.
pub fn renderPackageDocs(
    gpa: Allocator,
    io: std.Io,
    package_docs: *const DocModel.PackageDocs,
    output_dir_path: []const u8,
    broken_links_out: ?*std.ArrayListUnmanaged(BrokenLink),
    disallowed_links_out: ?*std.ArrayListUnmanaged(DisallowedLink),
    langref: ?*const render_markdown.LangRef,
) RenderError!void {
    // Ensure the output directory exists
    try createDirPathIfMissing(std.Io.Dir.cwd(), io, output_dir_path);

    var output_dir = try std.Io.Dir.cwd().openDir(io, output_dir_path, .{});
    defer output_dir.close(io);

    var ctx = try RenderContext.init(package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.broken_links = broken_links_out;
    ctx.broken_links_gpa = if (broken_links_out != null) gpa else null;
    ctx.disallowed_links = disallowed_links_out;
    ctx.disallowed_links_gpa = if (disallowed_links_out != null) gpa else null;
    ctx.langref = langref;
    // A single module's page is the package's root page.
    ctx.single_module_at_root = package_docs.modules.len == 1;

    var chrome = ChromeCache.init(gpa);
    defer chrome.deinit();
    ctx.chrome = &chrome;

    // Write static assets
    try writeStaticAssets(io, output_dir);

    if (package_docs.modules.len == 1) {
        // Single module: write module content directly to root index.html
        const mod = &package_docs.modules[0];
        try ctx.enterModule(gpa, mod);
        try writeModulePageToDir(&ctx, gpa, io, output_dir, mod, "");
        ctx.leaveModule();
    } else {
        // Multiple modules: write package index and per-module pages
        try writePackageIndex(&ctx, gpa, io, output_dir);

        for (package_docs.modules) |*mod| {
            try ctx.enterModule(gpa, mod);
            try writeModulePage(&ctx, gpa, io, output_dir, mod);
        }
        ctx.leaveModule();
    }

    try writeSearchIndex(&ctx, gpa, io, output_dir);

    // Language Reference articles (rendered into a `langref/` subdirectory).
    if (langref) |lr| {
        try writeLangRefPages(&ctx, gpa, io, output_dir, lr);
    }
}

/// Writes each langref article as a page under `langref/`: the README becomes
/// `langref/index.html` (the section landing page, served at `/langref/`) and
/// every other article becomes `langref/<slug>/index.html`, so its URL is the
/// extensionless `/langref/<slug>`. The README sits one level below the site
/// root and each article two levels below, so their relative asset/link bases
/// differ (see `writeLangRefArticlePage`).
fn writeLangRefPages(
    ctx: *const RenderContext,
    gpa: Allocator,
    io: std.Io,
    dir: std.Io.Dir,
    langref: *const render_markdown.LangRef,
) RenderError!void {
    try createDirPathIfMissing(dir, io, "langref");
    var sub_dir = try dir.openDir(io, "langref", .{});
    defer sub_dir.close(io);

    for (langref.articles) |*article| {
        if (article.is_index) {
            try writeLangRefArticlePage(ctx, gpa, io, sub_dir, langref, article, "index.html");
            continue;
        }

        // Each article gets its own directory so the page can be `index.html`,
        // giving the extensionless `/langref/<slug>` URL. Slugs are filename-safe.
        try createDirPathIfMissing(sub_dir, io, article.slug);
        var article_dir = try sub_dir.openDir(io, article.slug, .{});
        defer article_dir.close(io);
        try writeLangRefArticlePage(ctx, gpa, io, article_dir, langref, article, "index.html");
    }
}

/// Records the disallowed links of one language reference article.
const ArticleLinks = struct {
    ctx: *const RenderContext,
    article: *const render_markdown.Article,

    /// `line` counts lines from the start of the article's Markdown.
    fn report(erased: *const anyopaque, url: []const u8, line: u32) Allocator.Error!void {
        const self: *const ArticleLinks = @ptrCast(@alignCast(erased));
        try self.ctx.recordDisallowedLink(.{
            .source_path = self.article.source_path,
            .source_module = "",
            .source_line = line + 1,
            .url = url,
        });
    }
};

fn writeLangRefArticlePage(
    ctx: *const RenderContext,
    gpa: Allocator,
    io: std.Io,
    dir: std.Io.Dir,
    langref: *const render_markdown.LangRef,
    article: *const render_markdown.Article,
    file_name: []const u8,
) RenderError!void {
    const file = try dir.createFile(io, file_name, .{});
    defer file.close(io);
    var buf: [4096]u8 = undefined;
    var bw = file.writer(io, &buf);
    const w = &bw.interface;

    // Page title comes from the article's first heading; fall back to its slug.
    var title_buf: [256]u8 = undefined;
    const plain_title = render_markdown.titlePlainText(gpa, article) catch null;
    defer if (plain_title) |t| gpa.free(t);
    const title = std.fmt.bufPrint(&title_buf, "{s} Docs", .{plain_title orelse article.slug}) catch (plain_title orelse article.slug);

    // The README landing page is served at `/langref/` (one level below the
    // site root), while every other article is served at `/langref/<slug>/`
    // (two levels below). `base` reaches the site root—for assets, module
    // links and search entries—and `langref_base` reaches the `langref/`
    // directory, for links to sibling articles.
    const base = if (article.is_index) "../" else "../../";
    const langref_base = if (article.is_index) "" else "../";
    var page_ctx = ctx.*;
    page_ctx.current_langref_slug = article.slug;
    page_ctx.current_langref_is_index = article.is_index;
    try writeHtmlHead(w, title, base);
    try writeBodyOpen(w, false);
    try renderSidebar(w, &page_ctx, gpa, base);

    try writeMainOpen(w, ctx, gpa, base);
    const article_links = ArticleLinks{ .ctx = ctx, .article = article };
    const link_sink: ?render_markdown.DisallowedLinks = if (ctx.disallowed_links != null)
        .{ .ctx = &article_links, .report = ArticleLinks.report }
    else
        null;
    try render_markdown.renderArticleBody(w, gpa, langref.articles, article, langref_base, link_sink);
    try writeFooter(w);
    try w.writeAll("    </main>\n");
    try writeBodyClose(w);
    try bw.interface.flush();
}

fn writeStaticAssets(io: std.Io, dir: std.Io.Dir) RenderError!void {
    try dir.writeFile(io, .{ .sub_path = "styles.css", .data = embedded_css });
    try dir.writeFile(io, .{ .sub_path = "search.js", .data = embedded_js });
    try dir.writeFile(io, .{ .sub_path = "search-core.js", .data = embedded_search_core });
    try dir.writeFile(io, .{ .sub_path = "favicon.svg", .data = embedded_favicon });
}

fn writePackageIndex(ctx: *const RenderContext, gpa: Allocator, io: std.Io, dir: std.Io.Dir) RenderError!void {
    const file = try dir.createFile(io, "index.html", .{});
    defer file.close(io);
    var buf: [4096]u8 = undefined;
    var bw = file.writer(io, &buf);
    const w = &bw.interface;

    // The builtins package's real name ("Builtin") is an implementation detail
    // we keep out of the docs; the site is presented generically as
    // "Documentation".
    const display_name = if (ctx.documenting_builtin) "Documentation" else ctx.package_docs.name;

    var index_title_buf: [256]u8 = undefined;
    const index_title = std.fmt.bufPrint(&index_title_buf, "{s} Docs", .{display_name}) catch display_name;
    try writeHtmlHead(w, index_title, "");
    try writeBodyOpen(w, true);
    try renderSidebar(w, ctx, gpa, "");

    // Main content
    //
    // The index page's center content used to repeat the module list (and a
    // "Builtin Docs"/package-name heading) that's already in the sidebar. It's
    // now just the guide links (see writeMainOpen) plus the search bar, so
    // there's nothing package-specific to render here—just a decorative logo
    // filling the otherwise-empty space.
    try writeMainOpen(w, ctx, gpa, "");

    try w.writeAll("        <div class=\"index-decoration\">\n            ");
    try w.writeAll(index_decoration_svg);
    try w.writeAll("\n        </div>\n");

    try writeFooter(w);
    try w.writeAll("    </main>\n");
    try writeBodyClose(w);
    try bw.interface.flush();
}

fn writeModulePage(ctx: *const RenderContext, gpa: Allocator, io: std.Io, dir: std.Io.Dir, mod: *const DocModel.ModuleDocs) RenderError!void {
    // Create module subdirectory
    try createDirPathIfMissing(dir, io, mod.name);

    var sub_dir = try dir.openDir(io, mod.name, .{});
    defer sub_dir.close(io);

    try writeModulePageToDir(ctx, gpa, io, sub_dir, mod, "../");
}

/// Write a module's documentation page as index.html in the given directory.
/// `base` is the relative path prefix for static assets (e.g. "" for root, "../" for subdirs).
fn writeModulePageToDir(ctx: *const RenderContext, gpa: Allocator, io: std.Io, dir: std.Io.Dir, mod: *const DocModel.ModuleDocs, base: []const u8) RenderError!void {
    const file = try dir.createFile(io, "index.html", .{});
    defer file.close(io);
    var buf: [4096]u8 = undefined;
    var bw = file.writer(io, &buf);
    const w = &bw.interface;

    var title_buf: [256]u8 = undefined;
    const title = std.fmt.bufPrint(&title_buf, "{s} Docs", .{mod.name}) catch mod.name;
    try writeHtmlHead(w, title, base);
    try writeBodyOpen(w, false);
    try renderSidebar(w, ctx, gpa, base);

    // Main content
    try writeMainOpen(w, ctx, gpa, base);
    try w.writeAll("        <h1 class=\"module-name\">");
    try reporting.writeEscapedHtml(w, mod.name);
    try w.writeAll("</h1>\n");
    try writeDocsStreamChunk(w);

    // Build entry tree (automatically collapses redundant top-level node
    // matching the module name, e.g. Parser > Parser or Builtin > Builtin).
    const entry_tree = try buildEntryTree(gpa, mod.entries, mod.name, mod.builtin_derived);
    defer entry_tree.deinit(gpa);

    // Show collapsed type definition at module level
    if (entry_tree.collapsed_entry) |entry| {
        if (entry.kind == .nominal) {
            if (entry.type_signature) |sig| {
                try w.writeAll("        <pre class=\"entry-type-def\"><code class=\"entry-type-def-code\">");
                try w.writeAll(":= ");
                try renderDocTypeHtml(w, ctx, gpa, sig, false);
                try w.writeAll("</code></pre>\n");
                try writeDocsStreamChunk(w);
            }
        } else if (entry.kind == .@"opaque") {
            try w.writeAll("        <pre class=\"entry-type-def\"><code class=\"entry-type-def-code\">");
            try reporting.writeEscapedHtml(w, entry.type_header orelse entry.name);
            try w.writeAll(" :: # (opaque)</code></pre>\n");
            try writeDocsStreamChunk(w);
        }
    }

    // Module doc comment (fall back to collapsed entry's doc if module has none)
    const doc_with_line: ?struct { doc: []const u8, refs: []const DocModel.DocRef, start_line: u32 } = if (mod.module_doc) |doc|
        .{ .doc = doc, .refs = mod.module_doc_refs, .start_line = mod.module_doc_start_line }
    else if (entry_tree.collapsed_entry) |entry|
        if (entry.doc_comment) |doc| .{ .doc = doc, .refs = entry.doc_refs, .start_line = entry.doc_comment_start_line } else null
    else
        null;
    // Assigns ids to the headings of every doc comment on the page. The ids
    // the entries and entry groups carry are reserved first, so no heading
    // id can collide with one of them.
    var heading_ids = render_markdown.Slugger.init(gpa);
    defer heading_ids.deinit();
    try reserveEntryTreeIds(&heading_ids, entry_tree.root);

    if (doc_with_line) |dwl| {
        try w.writeAll("        <div class=\"module-doc\">\n");
        try renderDocComment(w, ctx, gpa, dwl.doc, dwl.refs, dwl.start_line, &heading_ids, "");
        try w.writeAll("        </div>\n");
        try writeDocsStreamChunk(w);
    }

    // Render entries
    try renderEntryTree(w, ctx, gpa, &heading_ids, entry_tree.root, 0);

    try writeFooter(w);
    try w.writeAll("    </main>\n");
    try writeBodyClose(w);
    try bw.interface.flush();
}

fn writeHtmlHead(w: Writer, title: []const u8, base: []const u8) (Allocator.Error || error{WriteFailed})!void {
    try w.writeAll("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n");
    try w.writeAll("    <meta charset=\"utf-8\">\n");
    try w.writeAll("    <title>");
    try reporting.writeEscapedHtml(w, title);
    try w.writeAll("</title>\n");
    try w.writeAll("    <meta name=\"viewport\" content=\"width=device-width\">\n");
    try w.writeAll("    <link rel=\"icon\" type=\"image/svg+xml\" href=\"");
    try w.writeAll(base);
    try w.writeAll("favicon.svg\">\n");
    try w.writeAll("    <link rel=\"stylesheet\" href=\"");
    try w.writeAll(base);
    try w.writeAll("styles.css\">\n");
    try w.writeAll("    <script src=\"");
    try w.writeAll(base);
    try w.writeAll("search-core.js\" defer></script>\n");
    try w.writeAll("    <script src=\"");
    try reporting.writeEscapedHtml(w, base);
    try w.writeAll("search.js\" defer></script>\n");
    try w.writeAll("</head>\n");
}

const link_svg_defs =
    \\<svg xmlns="http://www.w3.org/2000/svg" style="display:none">
    \\  <defs>
    \\    <symbol id="link-icon" viewBox="0 0 640 512">
    \\      <path d="M562.8 267.7c56.5-56.5 56.5-148 0-204.5c-50-50-128.8-56.5-186.3-15.4l-1.6 1.1c-14.4 10.3-17.7 30.3-7.4 44.6s30.3 17.7 44.6 7.4l1.6-1.1c32.1-22.9 76-19.3 103.8 8.6c31.5 31.5 31.5 82.5 0 114L405.3 334.8c-31.5 31.5-82.5 31.5-114 0c-27.9-27.9-31.5-71.8-8.6-103.8l1.1-1.6c10.3-14.4 6.9-34.4-7.4-44.6s-34.4-6.9-44.6 7.4l-1.1 1.6C189.5 251.2 196 330 246 380c56.5 56.5 148 56.5 204.5 0L562.8 267.7zM43.2 244.3c-56.5 56.5-56.5 148 0 204.5c50 50 128.8 56.5 186.3 15.4l1.6-1.1c14.4-10.3 17.7-30.3 7.4-44.6s-30.3-17.7-44.6-7.4l-1.6 1.1c-32.1 22.9-76 19.3-103.8-8.6C57 372 57 321 88.5 289.5L200.7 177.2c31.5-31.5 82.5-31.5 114 0c27.9 27.9 31.5 71.8 8.6 103.9l-1.1 1.6c-10.3 14.4-6.9 34.4 7.4 44.6s34.4 6.9 44.6-7.4l1.1-1.6C416.5 260.8 410 182 360 132c-56.5-56.5-148-56.5-204.5 0L43.2 244.3z"/>
    \\    </symbol>
    \\  </defs>
    \\</svg>
;

const link_svg_use =
    \\<svg class="link-icon"><use href="#link-icon"/></svg>
;

fn writeBodyOpen(w: Writer, is_index: bool) error{WriteFailed}!void {
    // The "docs-index" class shows the guide links in the main content on the
    // docs landing page, in addition to the sidebar; search.js toggles the
    // same class during soft navigation to keep it in sync on every other
    // docs page.
    if (is_index) {
        try w.writeAll("<body class=\"docs-index\">\n");
    } else {
        try w.writeAll("<body>\n");
    }
    try w.writeAll(link_svg_defs);
    try w.writeAll("\n");
}

fn writeBodyClose(w: Writer) error{WriteFailed}!void {
    try w.writeAll("</body>\n</html>\n");
}

const menu_toggle_svg =
    \\<svg viewBox="0 6 18 12" fill="currentColor" xmlns="http://www.w3.org/2000/svg">
    \\    <path d="M0 6h18v2H0V6zm0 5h18v2H0v-2zm0 5h18v2H0v-2z"/>
    \\</svg>
;

fn writeMainOpen(w: Writer, ctx: *const RenderContext, gpa: Allocator, base: []const u8) (Allocator.Error || error{WriteFailed})!void {
    try w.writeAll("    <main>\n");

    try w.writeAll("        <form id=\"module-search-form\" data-search-index=\"");
    try reporting.writeEscapedHtml(w, base);
    try w.writeAll("search-index.html\">\n");
    try w.writeAll("            <input type=\"search\" id=\"module-search\" placeholder=\"Search Documentation\" autocomplete=\"off\" />\n");
    // The no-JS input must be a sibling (not nested inside <noscript>) so it
    // participates in the form's flex layout. With JS enabled it is hidden by
    // default CSS; the <noscript><style> below swaps which input is visible
    // when JS is disabled. Avoid putting layout-relevant elements inside
    // <noscript>—Chrome can render them as literal text.
    try w.writeAll("            <input type=\"search\" id=\"module-search-nojs\" placeholder=\"Enable JavaScript to search\" autocomplete=\"off\" disabled aria-label=\"Search requires JavaScript\" />\n");
    try w.writeAll("            <noscript><style>#module-search{display:none}#module-search-nojs{display:block}</style></noscript>\n");
    try w.writeAll("            <button class=\"menu-toggle\" type=\"button\" aria-label=\"Toggle sidebar\">");
    try w.writeAll(menu_toggle_svg);
    try w.writeAll("</button>\n");
    try w.writeAll("            <ul id=\"search-type-ahead\" class=\"hidden\">\n");
    try renderSearchEntries(w, ctx, gpa, base);
    try w.writeAll("            </ul>\n");
    try w.writeAll("        </form>\n");

    // Prose-guide links (Language Reference, Examples, Tutorial, FAQ)—the same links
    // shown in the sidebar. Written into every docs page (gated only on
    // langref, not on page type) because this element is part of the
    // persistent chrome search.js carries across soft navigations, alongside
    // the search form above (see createMainShell): it needs to already exist
    // wherever the user first loads a full page, so it's there, correctly
    // positioned, whenever a later soft navigation lands back on the index
    // page and CSS (the "docs-index" body class) makes it visible. The
    // langref link is base-relative like the sidebar's; both get normalized to
    // an absolute pathname once at setup (see search.js's normalizeDocsLinks),
    // so it keeps resolving correctly even after this element moves across
    // page contexts as part of that persistent chrome.
    if (ctx.langref != null) {
        try w.writeAll("        <ul id=\"index-guide-links\" class=\"index-guide-links\">\n");
        try w.writeAll("            <li><a href=\"");
        try w.writeAll(base);
        try w.writeAll("langref/\">Language Reference</a></li>\n");
        try w.writeAll("            <li><a href=\"");
        try w.writeAll(examples_url);
        try w.writeAll("\">Examples</a></li>\n");
        try w.writeAll("            <li><a href=\"");
        try w.writeAll(tutorial_url);
        try w.writeAll("\">Tutorial</a></li>\n");
        try w.writeAll("            <li><a href=\"");
        try w.writeAll(faq_url);
        try w.writeAll("\">FAQ</a></li>\n");
        try w.writeAll("        </ul>\n");
    }

    try w.writeAll("        <div class=\"main-content\">\n");
    try writeDocsStreamStart(w);
}

// These bang comments are invisible during ordinary document loads, but the
// docs soft-navigation code fetches pages as bytes and uses them as stream
// boundaries. The NUL start marker tells the runtime where .main-content
// begins; chunk markers are emitted only after complete top-level chunks that
// can be safely appended to the live DOM and syntax-highlighted immediately;
// the end marker lets the runtime flush the final content chunk and cancel the
// response before reading footer/closing document HTML. This lets long docs
// pages show useful highlighted content before the whole HTML file has loaded.
// NUL, Unit Separator, and Record Separator are all one-byte unprintable
// ASCII control characters, and Roc source cannot contain any of them
// naturally. Browsers replace NULs while parsing HTML, but fetch() exposes the
// original byte before the HTML parser sees it.
fn writeDocsStreamStart(w: Writer) error{WriteFailed}!void {
    try w.writeAll("<!--!\x00-->\n");
}

fn writeDocsStreamChunk(w: Writer) error{WriteFailed}!void {
    try w.writeAll("<!--!\x1f-->\n");
}

fn writeDocsStreamEnd(w: Writer) error{WriteFailed}!void {
    try w.writeAll("<!--!\x1e-->\n");
}

fn writeFooter(w: Writer) error{WriteFailed}!void {
    try writeDocsStreamEnd(w);
    try w.writeAll("        </div>\n");
    try w.writeAll("        <footer><p>Made by people who like to make nice things.</p></footer>\n");
}

const EntryTree = struct {
    root: *SidebarNode,
    /// When the tree had a single top-level child whose name matched the
    /// module name (e.g. Parser.roc defining only `Parser`, or Builtin where
    /// every entry lives under `Builtin.*`), that redundant level is collapsed
    /// and the child's entry is stored here so callers can surface its type
    /// definition at the module level.
    collapsed_entry: ?*const DocModel.DocEntry,

    fn deinit(self: EntryTree, gpa: Allocator) void {
        self.root.deinit(gpa);
    }
};

fn buildEntryTree(gpa: Allocator, entries: []const DocModel.DocEntry, module_name: []const u8, builtin_derived: bool) Allocator.Error!EntryTree {
    const root = try SidebarNode.init(gpa, "", "", false);

    for (entries) |*entry| {
        var current = root;

        // Split entry name by dots
        var parts = try std.ArrayList([]const u8).initCapacity(gpa, 8);
        defer parts.deinit(gpa);

        var start: usize = 0;
        for (entry.name, 0..) |char, i| {
            if (char == '.') {
                try parts.append(gpa, entry.name[start..i]);
                start = i + 1;
            }
        }
        try parts.append(gpa, entry.name[start..]);

        // Build path through tree
        var path_so_far = try std.ArrayList(u8).initCapacity(gpa, 256);
        defer path_so_far.deinit(gpa);
        if (!entryNameHasModulePrefix(module_name, entry.name)) {
            try path_so_far.appendSlice(gpa, module_name);
        }

        for (parts.items, 0..) |part, idx| {
            if (idx > 0 or path_so_far.items.len > 0) try path_so_far.append(gpa, '.');
            try path_so_far.appendSlice(gpa, part);

            const is_last = (idx == parts.items.len - 1);

            // Find or create child node
            var found: ?*SidebarNode = null;
            for (current.children.items) |child| {
                if (std.mem.eql(u8, child.name, part)) {
                    found = child;
                    break;
                }
            }

            if (found == null) {
                const full_path = try gpa.dupe(u8, path_so_far.items);
                const new_node = try SidebarNode.init(gpa, part, full_path, true);
                try current.children.append(gpa, new_node);
                found = new_node;
            }

            var node = found.?;

            if (is_last) {
                node.is_leaf = true;
                node.is_type = (entry.kind != .value);
                node.entry = entry;

                // Also add entry's children as nested nodes,
                // splitting dotted names into sub-trees
                for (entry.children) |*child_entry| {
                    try addChildToEntryTree(gpa, node, node.full_path, child_entry);
                }
            }

            current = node;
        }
    }

    // Collapse: when the tree has a single top-level child whose name matches
    // the module, promote its children to the root and return its entry.
    var collapsed_entry: ?*const DocModel.DocEntry = null;
    if (root.children.items.len == 1 and
        std.mem.eql(u8, root.children.items[0].name, module_name))
    {
        const collapsed = root.children.items[0];
        collapsed_entry = collapsed.entry;

        root.children.deinit(gpa);
        root.children = collapsed.children;

        collapsed.children = std.ArrayList(*SidebarNode).empty;
        collapsed.deinit(gpa);
    }

    // Promoted builtin modules drop the redundant `<module>.` prefix from every
    // anchor (id, sidebar, search, permalink all read `node.full_path`), so e.g.
    // `Hasher.write_u8` renders as `write_u8`.
    if (builtin_derived) {
        for (root.children.items) |child| {
            try stripModulePrefixFromTree(gpa, child, module_name);
        }
    }

    return .{ .root = root, .collapsed_entry = collapsed_entry };
}

/// Recursively rewrite each node's `full_path` to drop a leading `<module>.`.
fn stripModulePrefixFromTree(gpa: Allocator, node: *SidebarNode, module_name: []const u8) Allocator.Error!void {
    const fp = node.full_path;
    if (fp.len > module_name.len and
        std.mem.startsWith(u8, fp, module_name) and
        fp[module_name.len] == '.')
    {
        const stripped = try gpa.dupe(u8, fp[module_name.len + 1 ..]);
        if (node.owns_full_path) gpa.free(node.full_path);
        node.full_path = stripped;
        node.owns_full_path = true;
    }
    for (node.children.items) |child| {
        try stripModulePrefixFromTree(gpa, child, module_name);
    }
}

/// Add a child entry to the content tree, splitting its name on dots
/// to create intermediate group nodes.
fn addChildToEntryTree(
    gpa: Allocator,
    parent_node: *SidebarNode,
    parent_entry_name: []const u8,
    child_entry: *const DocModel.DocEntry,
) Allocator.Error!void {
    var current = parent_node;

    // Split child name by dots
    var child_parts = try std.ArrayList([]const u8).initCapacity(gpa, 8);
    defer child_parts.deinit(gpa);

    var start: usize = 0;
    for (child_entry.name, 0..) |char, ci| {
        if (char == '.') {
            try child_parts.append(gpa, child_entry.name[start..ci]);
            start = ci + 1;
        }
    }
    try child_parts.append(gpa, child_entry.name[start..]);

    // Build path through tree
    var child_path = try std.ArrayList(u8).initCapacity(gpa, 256);
    defer child_path.deinit(gpa);
    try child_path.appendSlice(gpa, parent_entry_name);

    for (child_parts.items, 0..) |part, idx| {
        try child_path.append(gpa, '.');
        try child_path.appendSlice(gpa, part);

        const is_child_last = (idx == child_parts.items.len - 1);

        // Find or create child node
        var found: ?*SidebarNode = null;
        for (current.children.items) |child| {
            if (std.mem.eql(u8, child.name, part)) {
                found = child;
                break;
            }
        }

        if (found == null) {
            const fp = try gpa.dupe(u8, child_path.items);
            const new_node = try SidebarNode.init(gpa, part, fp, true);
            try current.children.append(gpa, new_node);
            found = new_node;
        }

        const child_node = found.?;

        if (is_child_last) {
            child_node.is_leaf = true;
            child_node.is_type = (child_entry.kind != .value);
            child_node.entry = child_entry;

            // Recursively add this entry's own children
            for (child_entry.children) |*grandchild| {
                try addChildToEntryTree(gpa, child_node, child_path.items, grandchild);
            }
        }

        current = child_node;
    }
}

fn writeIndent(w: Writer, level: usize) error{WriteFailed}!void {
    const max_indent = "                                        "; // 40 spaces (10 levels of 4)
    const spaces = @min(level * 4, max_indent.len);
    try w.writeAll(max_indent[0..spaces]);
}

/// Reserves the `id` each node of the entry tree renders with (see
/// `renderEntryTree`), so doc-comment heading ids never collide with them.
fn reserveEntryTreeIds(heading_ids: *render_markdown.Slugger, node: *const SidebarNode) Allocator.Error!void {
    if (node.full_path.len > 0) try heading_ids.reserve(node.full_path);
    for (node.children.items) |child| {
        try reserveEntryTreeIds(heading_ids, child);
    }
}

fn renderEntryTree(
    w: Writer,
    ctx: *const RenderContext,
    gpa: Allocator,
    heading_ids: *render_markdown.Slugger,
    node: *const SidebarNode,
    depth: usize,
) (Allocator.Error || error{WriteFailed})!void {
    // Skip the root node (empty name), process its children
    if (depth == 0) {
        for (node.children.items) |child| {
            try renderEntryTree(w, ctx, gpa, heading_ids, child, depth + 1);
        }
        return;
    }

    // Base indent: depth 1 = 2 levels (8 spaces), depth 2 = 4 levels (16 spaces), etc.
    // Each depth adds 2 indent levels: one for the entry, one for the children-container wrapper.
    const base = depth * 2;

    // Render this node if it's a leaf entry
    if (node.is_leaf) {
        if (node.entry) |entry| {
            // Determine CSS classes
            const type_class = if (node.is_type) "entry-type" else "entry-value";

            try writeIndent(w, base);
            try w.writeAll("<article class=\"entry ");
            try w.writeAll(type_class);
            try w.writeAll("\" id=\"");
            try reporting.writeEscapedHtml(w, node.full_path);
            try w.writeAll("\">\n");

            const anchor_id = node.full_path;
            if (entry.kind == .@"opaque" or entry.kind == .nominal) {
                // Types rendered as a heading, with an optional type definition below.
                // Heading level scales with depth: depth 1 -> h2, depth 2 -> h3, etc.
                const heading_level: u8 = @intCast(@min(depth + 1, 6));
                try writeIndent(w, base + 1);
                try w.print("<h{d}>", .{heading_level});
                try w.writeAll("<a href=\"#");
                try reporting.writeEscapedHtml(w, anchor_id);
                try w.writeAll("\" class=\"entry-anchor\" aria-label=\"Permalink to ");
                try reporting.writeEscapedHtml(w, node.name);
                try w.writeAll("\">");
                try w.writeAll(link_svg_use);
                try w.writeAll("</a> ");
                try w.writeAll("<a href=\"#");
                try reporting.writeEscapedHtml(w, anchor_id);
                try w.writeAll("\" class=\"entry-name-link\">");
                try reporting.writeEscapedHtml(w, node.name);
                try w.writeAll("</a>");
                try w.print("</h{d}>\n", .{heading_level});

                // Type definitions appear below their heading. Opaque types expose
                // their public header but not their backing representation.
                if (entry.kind == .nominal) {
                    if (entry.type_signature) |sig| {
                        try writeIndent(w, base + 1);
                        try w.writeAll("<pre class=\"entry-type-def\"><code class=\"entry-type-def-code\">");
                        try w.writeAll(":= ");
                        try renderDocTypeHtml(w, ctx, gpa, sig, false);
                        try w.writeAll("</code></pre>\n");
                    }
                } else if (entry.kind == .@"opaque") {
                    try writeIndent(w, base + 1);
                    try w.writeAll("<pre class=\"entry-type-def\"><code class=\"entry-type-def-code\">");
                    try reporting.writeEscapedHtml(w, entry.type_header orelse entry.name);
                    try w.writeAll(" :: # (opaque)</code></pre>\n");
                }
            } else {
                // Signature block - styled as code, not a heading
                try writeIndent(w, base + 1);
                try w.writeAll("<div class=\"entry-signature\">\n");
                try writeIndent(w, base + 2);
                try w.writeAll("<a href=\"#");
                try reporting.writeEscapedHtml(w, anchor_id);
                try w.writeAll("\" class=\"entry-anchor\" aria-label=\"Permalink to ");
                try reporting.writeEscapedHtml(w, node.name);
                try w.writeAll("\">");
                try w.writeAll(link_svg_use);
                try w.writeAll("</a>\n");
                try writeIndent(w, base + 2);
                // Use a preformatted element so production HTML minification
                // preserves the relative indentation in multiline signatures.
                try w.writeAll("<pre class=\"entry-signature-pre\"><code class=\"entry-signature-code\">");
                try renderEntrySignature(w, ctx, gpa, entry, anchor_id);
                try w.writeAll("</code></pre>\n");
                try writeIndent(w, base + 1);
                try w.writeAll("</div>\n");
            }

            // Doc comment
            if (entry.doc_comment) |doc| {
                try writeIndent(w, base + 1);
                try w.writeAll("<div class=\"entry-doc\">\n");
                try renderDocComment(w, ctx, gpa, doc, entry.doc_refs, entry.doc_comment_start_line, heading_ids, anchor_id);
                try writeIndent(w, base + 1);
                try w.writeAll("</div>\n");
            }

            // Children container
            if (node.children.items.len > 0) {
                try writeIndent(w, base + 1);
                try w.writeAll("<div class=\"entry-children-container\">\n");
                for (node.children.items) |child| {
                    try renderEntryTree(w, ctx, gpa, heading_ids, child, depth + 1);
                }
                try writeIndent(w, base + 1);
                try w.writeAll("</div>\n");
            }

            try writeIndent(w, base);
            try w.writeAll("</article>\n");
            if (depth == 1) {
                try writeDocsStreamChunk(w);
            }
        }
    } else if (node.children.items.len > 0) {
        // Non-leaf group node—render a group header and recurse at deeper depth
        try writeIndent(w, base);
        try w.writeAll("<section class=\"entry-group\" id=\"");
        try reporting.writeEscapedHtml(w, node.full_path);
        try w.writeAll("\">\n");
        const heading_level: u8 = @intCast(@min(depth + 1, 6));
        try writeIndent(w, base + 1);
        try w.print("<h{d} class=\"entry-group-header\"><a href=\"#", .{heading_level});
        try reporting.writeEscapedHtml(w, node.full_path);
        try w.writeAll("\" class=\"heading-link\">");
        try reporting.writeEscapedHtml(w, node.name);
        try w.print("</a></h{d}>\n", .{heading_level});
        for (node.children.items) |child| {
            try renderEntryTree(w, ctx, gpa, heading_ids, child, depth + 1);
        }
        try writeIndent(w, base);
        try w.writeAll("</section>\n");
        if (depth == 1) {
            try writeDocsStreamChunk(w);
        }
    }
}

const roc_logo_svg =
    \\<svg viewBox="0 -6 51 58" fill="none" xmlns="http://www.w3.org/2000/svg" role="img" aria-labelledby="logo-link">
    \\    <title id="logo-link">Home</title>
    \\    <polygon role="presentation" points="0,0 23.8834,3.21052 37.2438,19.0101 45.9665,16.6324 50.5,22 45,22 44.0315,26.3689 26.4673,39.3424 27.4527,45.2132 17.655,53 23.6751,22.7086" />
    \\</svg>
;

/// Large outline-only rendering of the Roc logo shown as background decoration
/// in the otherwise-empty center of the docs landing page.
const index_decoration_svg =
    \\<svg class="index-decoration-logo" viewBox="-0.5 -0.5 51.5 54" xmlns="http://www.w3.org/2000/svg" aria-hidden="true" focusable="false">
    \\    <polygon points="0,0 23.8834,3.21052 37.2438,19.0101 45.9665,16.6324 50.5,22 45,22 44.0315,26.3689 26.4673,39.3424 27.4527,45.2132 17.655,53 23.6751,22.7086" />
    \\</svg>
;

fn renderSidebarTree(
    w: Writer,
    module_name: []const u8,
    module_link_prefix: []const u8,
    node: *SidebarNode,
    depth: usize,
) (Allocator.Error || error{WriteFailed})!void {
    // Skip root node
    if (depth > 0) {
        if (node.children.items.len > 0) {
            // Render as a type section with expandable sub-entries
            try w.writeAll("                        ");
            for (0..depth - 1) |_| {
                try w.writeAll("  ");
            }
            try w.writeAll("<li class=\"sidebar-type\">\n");
            try w.writeAll("                        ");
            for (0..depth - 1) |_| {
                try w.writeAll("  ");
            }
            try w.writeAll("  <a class=\"sidebar-type-name\" href=\"");
            try w.writeAll(module_link_prefix);
            try w.writeAll("#");
            try reporting.writeEscapedHtml(w, node.full_path);
            try w.writeAll("\">");
            try reporting.writeEscapedHtml(w, node.name);
            try w.writeAll("</a>\n");
            try w.writeAll("                        ");
            for (0..depth - 1) |_| {
                try w.writeAll("  ");
            }
            try w.writeAll("  <ul class=\"sidebar-sub-entries\">\n");

            // Recurse for children
            for (node.children.items) |child| {
                try renderSidebarTree(w, module_name, module_link_prefix, child, depth + 1);
            }

            try w.writeAll("                        ");
            for (0..depth - 1) |_| {
                try w.writeAll("  ");
            }
            try w.writeAll("  </ul>\n");
            try w.writeAll("                        ");
            for (0..depth - 1) |_| {
                try w.writeAll("  ");
            }
            try w.writeAll("</li>\n");
        } else if (node.is_leaf) {
            if (depth == 1 and node.is_type) {
                // Top-level type with no children—render with the same
                // structure as types that have children so they all share
                // a consistent visual style in the sidebar.
                try w.writeAll("                        ");
                try w.writeAll("<li class=\"sidebar-type\">\n");
                try w.writeAll("                        ");
                try w.writeAll("  <a class=\"sidebar-type-name\" href=\"");
                try w.writeAll(module_link_prefix);
                try w.writeAll("#");
                try reporting.writeEscapedHtml(w, node.full_path);
                try w.writeAll("\">");
                try reporting.writeEscapedHtml(w, node.name);
                try w.writeAll("</a>\n");
                try w.writeAll("                        ");
                try w.writeAll("</li>\n");
            } else {
                // Render as link. The `sidebar-value` class marks it as a value
                // or method (not a type), which is what gets the left bar.
                try w.writeAll("                        ");
                for (0..depth - 1) |_| {
                    try w.writeAll("  ");
                }
                try w.writeAll("<li><a class=\"sidebar-value\" href=\"");
                try w.writeAll(module_link_prefix);
                try w.writeAll("#");
                try reporting.writeEscapedHtml(w, node.full_path);
                try w.writeAll("\">");
                try reporting.writeEscapedHtml(w, node.name);
                try w.writeAll("</a></li>\n");
            }
        }
    } else {
        // Root node - just recurse
        for (node.children.items) |child| {
            try renderSidebarTree(w, module_name, module_link_prefix, child, depth + 1);
        }
    }
}

fn renderSidebarEntries(
    w: Writer,
    gpa: std.mem.Allocator,
    module_name: []const u8,
    module_link_prefix: []const u8,
    entries: []const DocModel.DocEntry,
    builtin_derived: bool,
    _depth: usize,
) (Allocator.Error || error{WriteFailed})!void {
    _ = _depth; // No longer needed

    const entry_tree = try buildEntryTree(gpa, entries, module_name, builtin_derived);
    defer entry_tree.deinit(gpa);

    try renderSidebarTree(w, module_name, module_link_prefix, entry_tree.root, 0);
}

/// Render one module's sidebar entry with sibling navigation and disclosure
/// controls. The anchor navigates to the module page, while the native
/// `details`/`summary` toggles the member list without JavaScript.
fn renderSidebarModuleEntry(w: Writer, ctx: *const RenderContext, gpa: Allocator, base: []const u8, module_idx: usize) (Allocator.Error || error{WriteFailed})!void {
    const mod = ctx.package_docs.modules[module_idx];
    const is_active = if (ctx.current_module) |cur|
        std.mem.eql(u8, cur, mod.name)
    else
        false;

    var module_link_prefix = std.ArrayList(u8).empty;
    defer module_link_prefix.deinit(gpa);
    try appendModuleLinkPrefix(gpa, &module_link_prefix, ctx, base, mod.name);

    try w.writeAll("                <li class=\"sidebar-entry\">\n");
    try w.writeAll("                    <a class=\"sidebar-module-link");
    if (is_active) try w.writeAll(" active");
    try w.writeAll("\" data-module-name=\"");
    try reporting.writeEscapedHtml(w, mod.name);
    try w.writeAll("\" href=\"");
    if (module_link_prefix.items.len == 0) {
        try w.writeAll(".");
    } else {
        try w.writeAll(module_link_prefix.items);
    }
    try w.writeAll("\"><span>");
    try reporting.writeEscapedHtml(w, mod.name);
    try w.writeAll("</span></a>\n");
    try w.writeAll("                    <details");
    if (is_active) try w.writeAll(" open");
    try w.writeAll(">\n");
    try w.writeAll("                        <summary class=\"sidebar-module-summary\" aria-label=\"");
    try reporting.writeEscapedHtml(w, mod.name);
    try w.writeAll(" entries\"><span class=\"entry-toggle\" aria-hidden=\"true\"></span></summary>\n");

    // Sub-entries - grouped hierarchically
    try w.writeAll("                        <ul class=\"sidebar-sub-entries\">\n");
    if (ctx.chrome) |chrome| {
        const fragments = try chrome.forBase(ctx, gpa, base);
        try w.writeAll(fragments.sidebar_entries[module_idx]);
    } else {
        try renderSidebarEntries(w, gpa, mod.name, module_link_prefix.items, mod.entries, mod.builtin_derived, 0);
    }
    try w.writeAll("                        </ul>\n");
    try w.writeAll("                    </details>\n");
    try w.writeAll("                </li>\n");
}

/// Append the href prefix for entries inside module `module_name`, so that
/// clicking a sidebar entry from another module's page navigates to the
/// correct module page (not just changes the fragment on the current page).
fn appendModuleLinkPrefix(
    gpa: Allocator,
    prefix: *std.ArrayList(u8),
    ctx: *const RenderContext,
    base: []const u8,
    module_name: []const u8,
) Allocator.Error!void {
    try prefix.appendSlice(gpa, base);
    if (!ctx.single_module_at_root) {
        // module names contain only identifier characters, no escaping needed for href
        try prefix.appendSlice(gpa, module_name);
        try prefix.append(gpa, '/');
    }
}

/// The sidebar's per-module entry lists and the search type-ahead rows,
/// rendered once per relative path prefix. Both depend only on the package,
/// the prefix and `single_module_at_root`; the current page changes only the
/// markers around them. A site uses at most three prefixes, so pages copy
/// these fragments instead of rebuilding entry trees and signatures.
const ChromeCache = struct {
    arena: collections.SingleThreadArena,
    prefixes: std.ArrayListUnmanaged(Fragments) = .empty,

    const Fragments = struct {
        base: []const u8,
        search_rows: []const u8,
        /// Indexed like `PackageDocs.modules`.
        sidebar_entries: []const []const u8,
    };

    fn init(gpa: Allocator) ChromeCache {
        return .{ .arena = collections.SingleThreadArena.init(gpa) };
    }

    fn deinit(self: *ChromeCache) void {
        self.arena.deinit();
    }

    fn forBase(self: *ChromeCache, ctx: *const RenderContext, gpa: Allocator, base: []const u8) (Allocator.Error || error{WriteFailed})!Fragments {
        for (self.prefixes.items) |fragments| {
            if (std.mem.eql(u8, fragments.base, base)) return fragments;
        }
        const arena = self.arena.allocator();
        const modules = ctx.package_docs.modules;

        var out: std.Io.Writer.Allocating = .init(gpa);
        defer out.deinit();

        try renderSearchRows(&out.writer, ctx, gpa, base);
        const search_rows = try arena.dupe(u8, out.written());

        const sidebar_entries = try arena.alloc([]const u8, modules.len);
        var link_prefix = std.ArrayList(u8).empty;
        defer link_prefix.deinit(gpa);
        for (modules, sidebar_entries) |mod, *entries| {
            out.clearRetainingCapacity();
            link_prefix.clearRetainingCapacity();
            try appendModuleLinkPrefix(gpa, &link_prefix, ctx, base, mod.name);
            try renderSidebarEntries(&out.writer, gpa, mod.name, link_prefix.items, mod.entries, mod.builtin_derived, 0);
            entries.* = try arena.dupe(u8, out.written());
        }

        const fragments: Fragments = .{
            .base = try arena.dupe(u8, base),
            .search_rows = search_rows,
            .sidebar_entries = sidebar_entries,
        };
        try self.prefixes.append(arena, fragments);
        return fragments;
    }
};

fn renderSidebar(w: Writer, ctx: *const RenderContext, gpa: Allocator, base: []const u8) (Allocator.Error || error{WriteFailed})!void {
    try w.writeAll("    <nav id=\"sidebar-nav\">\n");
    try w.writeAll("        <div class=\"pkg-and-logo\">\n");
    try w.writeAll("            <a class=\"logo\" href=\"");
    // Use explicit path for empty base (index page)
    if (base.len == 0) {
        try w.writeAll(".");
    } else {
        try w.writeAll(base);
    }
    try w.writeAll("\">");
    try w.writeAll(roc_logo_svg);
    try w.writeAll("</a>\n");
    // The roc builtins site (the only docs rendered with a langref) covers the
    // whole language, not just the "Builtin" package, so its title is the
    // generic "Documentation" in the page font rather than the package name in
    // the monospace used for code identifiers.
    try w.writeAll("            <h1 class=\"pkg-full-name");
    if (ctx.langref != null) try w.writeAll(" prose-label");
    try w.writeAll("\"><a href=\"");
    try w.writeAll(base);
    try w.writeAll("\">");
    if (ctx.langref != null) {
        try w.writeAll("Documentation");
    } else {
        try reporting.writeEscapedHtml(w, ctx.package_docs.name);
    }
    try w.writeAll("</a></h1>\n");
    try w.writeAll("        </div>\n");

    try w.writeAll("        <div class=\"module-links-container\">\n");
    try w.writeAll("            <ul class=\"module-links\">\n");

    // The langref-enabled docs are only built for the roc-lang.org site (see
    // the title comment above), which serves them as the site's central docs
    // page, so link the prose guides that live outside the generated docs:
    // the tutorial on GitHub and the FAQ on the website (site-absolute so they
    // also work in local previews of the site). Platforms are covered by the
    // langref's own "Platforms" article, so they need no separate link here.
    if (ctx.langref != null) {
        try w.writeAll("                <li class=\"sidebar-entry\">\n");
        try w.writeAll("                    <a class=\"sidebar-module-link prose-label\" href=\"");
        try w.writeAll(examples_url);
        try w.writeAll("\"><span>Examples</span></a>\n");
        try w.writeAll("                </li>\n");
        try w.writeAll("                <li class=\"sidebar-entry\">\n");
        try w.writeAll("                    <a class=\"sidebar-module-link prose-label\" href=\"");
        try w.writeAll(tutorial_url);
        try w.writeAll("\"><span>Tutorial</span></a>\n");
        try w.writeAll("                </li>\n");
        try w.writeAll("                <li class=\"sidebar-entry\">\n");
        try w.writeAll("                    <a class=\"sidebar-module-link prose-label\" href=\"");
        try w.writeAll(faq_url);
        try w.writeAll("\"><span>FAQ</span></a>\n");
        try w.writeAll("                </li>\n");
    }

    // The promoted builtin types are grouped under one collapsible "Builtin
    // Types" entry so the (long) list can be hidden in one click and doesn't
    // push the Language Reference section down. Everything else renders as a
    // top-level module entry.
    var rendered_builtin_group = false;
    for (ctx.package_docs.modules, 0..) |mod, module_idx| {
        if (mod.builtin_derived and !rendered_builtin_group) {
            rendered_builtin_group = true;
            try w.writeAll("                <li class=\"sidebar-entry\">\n");
            try w.writeAll("                    <a class=\"sidebar-module-link prose-label\" data-module-name=\"__builtin_types__\" href=\"");
            try reporting.writeEscapedHtml(w, base);
            try w.writeAll("\"><span>Builtin Types</span></a>\n");
            try w.writeAll("                    <details open>\n");
            try w.writeAll("                        <summary class=\"sidebar-module-summary\" aria-label=\"Builtin Types entries\"><span class=\"entry-toggle\" aria-hidden=\"true\"></span></summary>\n");
            try w.writeAll("                        <ul class=\"sidebar-sub-entries\">\n");
            for (ctx.package_docs.modules, 0..) |inner, inner_idx| {
                if (inner.builtin_derived) try renderSidebarModuleEntry(w, ctx, gpa, base, inner_idx);
            }
            try w.writeAll("                        </ul>\n");
            try w.writeAll("                    </details>\n");
            try w.writeAll("                </li>\n");
        } else if (!mod.builtin_derived) {
            try renderSidebarModuleEntry(w, ctx, gpa, base, module_idx);
        }
    }

    if (ctx.langref) |lr| {
        try renderLangRefSidebar(w, ctx, gpa, lr, base);
    }

    try w.writeAll("            </ul>\n");
    try w.writeAll("        </div>\n");
    try w.writeAll("    </nav>\n");
}

/// Renders the "Language Reference" sidebar section: an expandable entry (open
/// by default) whose landing link points at `langref/` (the README) and whose
/// sub-entries link to each article page.
fn renderLangRefSidebar(
    w: Writer,
    ctx: *const RenderContext,
    gpa: Allocator,
    langref: *const render_markdown.LangRef,
    base: []const u8,
) (Allocator.Error || error{WriteFailed})!void {
    // Links to langref pages are always `<base>langref/…`, because `base`
    // resolves to the site root from the current page and every langref page
    // lives directly under `langref/`.
    try w.writeAll("                <li class=\"sidebar-entry\">\n");
    try w.writeAll("                    <a class=\"sidebar-module-link");
    if (ctx.current_langref_is_index) try w.writeAll(" active");
    try w.writeAll(" prose-label\" data-module-name=\"");
    try w.writeAll(langref_sidebar_id);
    try w.writeAll("\" href=\"");
    try reporting.writeEscapedHtml(w, base);
    try w.writeAll("langref/\"><span>Language Reference</span></a>\n");
    try w.writeAll("                    <details open>\n");
    try w.writeAll("                        <summary class=\"sidebar-module-summary\" aria-label=\"Language Reference entries\"><span class=\"entry-toggle\" aria-hidden=\"true\"></span></summary>\n");

    try w.writeAll("                        <ul class=\"sidebar-sub-entries langref-articles\">\n");
    for (langref.articles) |*article| {
        if (article.is_index) continue; // the README is the section landing page

        const is_active = !ctx.current_langref_is_index and
            if (ctx.current_langref_slug) |slug| std.mem.eql(u8, slug, article.slug) else false;
        try w.writeAll("                        <li><a");
        if (is_active) try w.writeAll(" class=\"active\"");
        try w.writeAll(" href=\"");
        try reporting.writeEscapedHtml(w, base);
        try w.writeAll("langref/");
        // Slugs contain only filename-safe characters, but escape defensively.
        // No `.html`: each article is served from `<slug>/index.html`. The
        // trailing slash matches the module links above (`<Module>/`) and keeps
        // the article's own relative links resolving correctly even when the
        // server doesn't redirect the extensionless URL to its slashed form.
        try reporting.writeEscapedHtml(w, article.slug);
        try w.writeAll("/\">");
        // Render the title inline so backtick spans (e.g. the "`if` / `else`"
        // heading) become inline `<code>` rather than literal backticks.
        try render_markdown.renderTitleInline(w, gpa, langref.articles, article);
        try w.writeAll("</a></li>\n");
    }
    try w.writeAll("                        </ul>\n");
    try w.writeAll("                    </details>\n");
    try w.writeAll("                </li>\n");
}

fn renderSearchEntries(w: Writer, ctx: *const RenderContext, gpa: Allocator, base: []const u8) (Allocator.Error || error{WriteFailed})!void {
    if (ctx.chrome) |chrome| {
        const fragments = try chrome.forBase(ctx, gpa, base);
        try w.writeAll(fragments.search_rows);
    } else {
        try renderSearchRows(w, ctx, gpa, base);
    }
}

fn renderSearchRows(w: Writer, ctx: *const RenderContext, gpa: Allocator, base: []const u8) (Allocator.Error || error{WriteFailed})!void {
    for (ctx.package_docs.modules) |mod| {
        // A type module's own type is displayed at the page top, outside the entry tree.
        if (mod.kind == .type_module) {
            try w.writeAll("            <li class=\"hidden\" data-search-kind=\"type\"><a class=\"type-ahead-link\" href=\"");
            try w.writeAll(base);
            if (!ctx.single_module_at_root) {
                try reporting.writeEscapedHtml(w, mod.name);
                try w.writeAll("/");
            }
            try w.writeAll("\"><span class=\"type-ahead-def-name\">");
            try reporting.writeEscapedHtml(w, mod.name);
            try w.writeAll("</span></a></li>\n");
        }
        const entry_tree = try buildEntryTree(gpa, mod.entries, mod.name, mod.builtin_derived);
        defer entry_tree.deinit(gpa);
        try renderSearchTree(w, ctx, gpa, mod.name, entry_tree.root, base);
    }
}

/// Prose is stored once per site, separately from the immediately available API rows.
fn writeSearchIndex(ctx: *const RenderContext, gpa: Allocator, io: std.Io, dir: std.Io.Dir) RenderError!void {
    const file = try dir.createFile(io, "search-index.html", .{});
    defer file.close(io);
    var buf: [4096]u8 = undefined;
    var bw = file.writer(io, &buf);
    const w = &bw.interface;
    try w.writeAll("<meta charset=\"utf-8\"><nav data-search-categories><span data-category=\"api\">API</span><span data-category=\"guides\">Guides &amp; examples</span></nav>\n");
    for (ctx.package_docs.modules) |mod| {
        if (mod.module_doc) |doc| {
            try w.writeAll("<article data-category=\"api\" data-title=\"");
            try reporting.writeEscapedHtml(w, mod.name);
            try w.writeAll("\" data-href=\"");
            if (!ctx.single_module_at_root) {
                try reporting.writeEscapedHtml(w, mod.name);
                try w.writeAll("/");
            }
            try w.writeAll("\"><p>");
            try reporting.writeEscapedHtml(w, doc);
            try w.writeAll("</p></article>\n");
        }
        const tree = try buildEntryTree(gpa, mod.entries, mod.name, mod.builtin_derived);
        defer tree.deinit(gpa);
        try writeSearchProseTree(w, ctx, mod.name, tree.root);
    }
    if (ctx.langref) |lr| {
        for (lr.articles) |*article| {
            try w.writeAll("<article data-category=\"guides\" data-sections data-title=\"");
            const title = try render_markdown.titlePlainText(gpa, article);
            defer gpa.free(title);
            try reporting.writeEscapedHtml(w, title);
            try w.writeAll("\" data-href=\"langref/");
            if (!article.is_index) {
                try reporting.writeEscapedHtml(w, article.slug);
                try w.writeAll("/");
            }
            try w.writeAll("\">");
            // The article's own page reports its disallowed links.
            try render_markdown.renderArticleBody(w, gpa, lr.articles, article, "", null);
            try w.writeAll("</article>\n");
        }
    }
    try w.flush();
}

/// Emit documentation using the same entry paths as the sidebar and API rows.
fn writeSearchProseTree(w: Writer, ctx: *const RenderContext, module_name: []const u8, node: *const SidebarNode) (Allocator.Error || error{WriteFailed})!void {
    if (node.entry) |entry| {
        if (entry.doc_comment) |doc| {
            try w.writeAll("<article data-category=\"api\" data-title=\"");
            if (!std.mem.eql(u8, node.full_path, module_name) and
                !(std.mem.startsWith(u8, node.full_path, module_name) and node.full_path.len > module_name.len and node.full_path[module_name.len] == '.'))
            {
                try reporting.writeEscapedHtml(w, module_name);
                try w.writeAll(".");
            }
            try reporting.writeEscapedHtml(w, node.full_path);
            try w.writeAll("\" data-href=\"");
            if (!ctx.single_module_at_root) {
                try reporting.writeEscapedHtml(w, module_name);
                try w.writeAll("/");
            }
            try w.writeAll("#");
            try reporting.writeEscapedHtml(w, node.full_path);
            try w.writeAll("\"><p>");
            try reporting.writeEscapedHtml(w, doc);
            try w.writeAll("</p></article>\n");
        }
    }
    for (node.children.items) |child| try writeSearchProseTree(w, ctx, module_name, child);
}

/// Walk the entry tree depth-first, emitting a search type-ahead <li> for
/// every leaf node that carries a DocEntry.
fn renderSearchTree(
    w: Writer,
    ctx: *const RenderContext,
    gpa: Allocator,
    module_name: []const u8,
    node: *const SidebarNode,
    base: []const u8,
) (Allocator.Error || error{WriteFailed})!void {
    if (node.entry) |entry| {
        try w.writeAll("            <li class=\"hidden\" data-search-kind=\"");
        try w.writeAll(if (node.is_type) "type" else "value");
        try w.writeAll("\"><a class=\"type-ahead-link\" href=\"");
        if (ctx.single_module_at_root) {
            try w.writeAll(base);
            try w.writeAll("#");
        } else {
            try w.writeAll(base);
            try reporting.writeEscapedHtml(w, module_name);
            try w.writeAll("/#");
        }
        try reporting.writeEscapedHtml(w, node.full_path);
        try w.writeAll("\">");

        // Build the display prefix from full_path minus the last component (node.name).
        // The full_path may still contain the module name prefix from before tree
        // collapse (e.g. "Builtin.Str.is_empty" → prefix "Builtin.Str"). Strip the
        // module name so we display "Str" instead of "Builtin.Str" (or avoid
        // "Pipeline.Pipeline" duplication in multi-module packages).
        const full_path_prefix = if (node.full_path.len > node.name.len)
            node.full_path[0 .. node.full_path.len - node.name.len - 1] // strip ".defName"
        else
            ""; // full_path == node.name, no intermediate path

        const display_prefix = if (std.mem.startsWith(u8, full_path_prefix, module_name) and
            full_path_prefix.len > module_name.len and
            full_path_prefix[module_name.len] == '.')
            full_path_prefix[module_name.len + 1 ..]
        else if (std.mem.eql(u8, full_path_prefix, module_name))
            "" // entire prefix is just the module name
        else
            full_path_prefix;

        const has_prefix = !ctx.single_module_at_root or display_prefix.len > 0;
        if (has_prefix) {
            try w.writeAll("<span class=\"type-ahead-module-name\">");
            if (!ctx.single_module_at_root) {
                try reporting.writeEscapedHtml(w, module_name);
                if (display_prefix.len > 0) {
                    try w.writeAll(".");
                }
            }
            try reporting.writeEscapedHtml(w, display_prefix);
            try w.writeAll("</span>");
            try w.writeAll(".");
        }
        try w.writeAll("<span class=\"type-ahead-def-name\">");
        try reporting.writeEscapedHtml(w, node.name);
        try w.writeAll("</span>");
        if (entry.type_signature) |sig| {
            // Suppress type links inside search entries to avoid invalid
            // nested <a> tags (the entire entry is already wrapped in <a>).
            var no_links_ctx = ctx.*;
            no_links_ctx.suppress_type_links = true;
            no_links_ctx.single_line_signatures = true;
            const sig_ctx: *const RenderContext = &no_links_ctx;

            try w.writeAll(" <span class=\"type-ahead-signature\">");
            switch (entry.kind) {
                .value, .alias, .where_alias => {
                    try w.writeAll(": ");
                    try renderDocTypeHtml(w, sig_ctx, gpa, sig, false);
                },
                .nominal => {
                    try w.writeAll(":= ");
                    try renderDocTypeHtml(w, sig_ctx, gpa, sig, false);
                },
                .@"opaque" => {},
            }
            try w.writeAll("</span>");
        }
        try w.writeAll("</a></li>\n");
    }

    for (node.children.items) |child| {
        try renderSearchTree(w, ctx, gpa, module_name, child, base);
    }
}

fn renderEntrySignature(w: Writer, ctx: *const RenderContext, gpa: Allocator, entry: *const DocModel.DocEntry, anchor_id: []const u8) (Allocator.Error || error{WriteFailed})!void {
    // Display only the identifier (last component) of the entry name
    // For "Builtin.Str.Utf8Problem.is_eq", display as "is_eq"
    const display_name = if (std.mem.findScalarLast(u8, entry.name, '.')) |idx|
        entry.name[idx + 1 ..]
    else
        entry.name;

    try w.writeAll("<a href=\"#");
    try reporting.writeEscapedHtml(w, anchor_id);
    try w.writeAll("\" class=\"entry-name-link\"><strong>");
    try reporting.writeEscapedHtml(w, display_name);
    try w.writeAll("</strong></a>");

    if (entry.type_signature) |sig| {
        switch (entry.kind) {
            .value => {
                try w.writeAll(" : ");
                try renderDocTypeHtml(w, ctx, gpa, sig, false);
            },
            .alias, .where_alias => {
                try w.writeAll(" : ");
                try renderDocTypeHtml(w, ctx, gpa, sig, false);
            },
            .nominal => {
                try w.writeAll(" := ");
                try renderDocTypeHtml(w, ctx, gpa, sig, false);
            },
            .@"opaque" => {
                try w.writeAll(" :: <span class=\"type\">&lt;hidden&gt;</span>");
            },
        }
    }
}

fn renderDocComment(
    w: Writer,
    ctx: *const RenderContext,
    gpa: Allocator,
    doc: []const u8,
    refs: []const DocModel.DocRef,
    start_line: u32,
    heading_ids: *render_markdown.Slugger,
    heading_id_prefix: []const u8,
) (Allocator.Error || error{WriteFailed})!void {
    // Track the active doc so `renderShorthandRef` can match each `[label]`
    // it encounters against the refs the resolver collected from this same
    // doc. Restored on exit to support nested rendering (e.g. a module doc
    // above an entry doc).
    const previous = ctx.active_doc.*;
    defer ctx.active_doc.* = previous;
    ctx.active_doc.* = .{ .doc = doc, .refs = refs, .start_line = start_line };

    try render_markdown.renderDocComment(w, gpa, doc, doc_comment_indent, .{
        .ctx = ctx,
        .render = renderShorthandRef,
    }, heading_ids, heading_id_prefix, ctx.docCommentLinkSink());
}

/// Indent written before each block element of a rendered doc comment.
const doc_comment_indent = "                ";

/// Renders a `[Str]`/`[Str.reserve]` shorthand reference as a link to the
/// entry it names. Installed as the Markdown renderer's doc-comment hook, so
/// it is called for every `[` that isn't a `[label](url)` link; returns null
/// when the bracket isn't a shorthand reference either. When `linked` is false
/// (inside a heading, which already links to its own anchor) it renders the
/// label alone, still consuming the resolved ref so later ones stay matched.
fn renderShorthandRef(
    erased_ctx: *const anyopaque,
    w: Writer,
    text: []const u8,
    start: usize,
    linked: bool,
) (Allocator.Error || error{WriteFailed})!?usize {
    const ctx: *const RenderContext = @ptrCast(@alignCast(erased_ctx));
    const ref = DocModel.parseDocRef(text, start) orelse return null;

    if (!linked) {
        _ = takeActiveDocRef(ctx, ref.label);
        try w.writeAll("<code>");
        try reporting.writeEscapedHtml(w, ref.label);
        try w.writeAll("</code>");
        return ref.end;
    }

    try w.writeAll("<a href=\"");
    if (takeActiveDocRef(ctx, ref.label)) |resolved| {
        try writeDocRefHref(w, ctx, resolved);
    } else {
        try writeMissingDocRefHref(w, ctx, ref.label);
    }
    try w.writeAll("\"><code>");
    try reporting.writeEscapedHtml(w, ref.label);
    try w.writeAll("</code></a>");
    return ref.end;
}

/// Finds the resolved reference for the `[label]` the renderer just reached.
///
/// A label always resolves to the same target (`resolveLabel` is a function of
/// the label alone), so any ref with a matching label carries the right link.
/// The refs were collected in the order they appear in the doc and the
/// renderer walks them in that same order, so consuming them with a cursor
/// also pins down *which* occurrence this is—and with it the source line to
/// report if the target turns out not to exist. Refs the resolver never saw
/// (a shorthand nested inside a Markdown link label, which it skips over) find
/// no match and are reported as broken.
fn takeActiveDocRef(ctx: *const RenderContext, label: []const u8) ?*const DocModel.DocRef {
    const active = ctx.active_doc;
    for (active.refs[active.next_ref..], active.next_ref..) |*ref, i| {
        if (std.mem.eql(u8, ref.label, label)) {
            active.next_ref = i + 1;
            return ref;
        }
    }
    return null;
}

/// Writes the href for a shorthand doc reference whose target was resolved by
/// `PackageDocs.resolveDocRefs`.
fn writeDocRefHref(
    w: Writer,
    ctx: *const RenderContext,
    ref: *const DocModel.DocRef,
) (Allocator.Error || error{WriteFailed})!void {
    switch (ref.target) {
        .local_anchor => |anchor| {
            try w.writeAll("#");
            try reporting.writeEscapedHtml(w, anchor);
            try validateAnchor(ctx, ref.label, anchor, ref.byte_offset);
        },
        .module_page => |module| {
            try writeModuleRefPrefix(w, ctx, module);
        },
        .module_anchor => |target| {
            try writeModuleAnchorPrefix(w, ctx, target.module);
            try reporting.writeEscapedHtml(w, target.anchor);
            try validateAnchor(ctx, ref.label, target.anchor, ref.byte_offset);
        },
        .builtin_type => |builtin_ref| {
            try writeBuiltinDocRefUrl(w, builtin_ref);
        },
        .unresolved_anchor => |anchor| {
            try w.writeAll("#");
            try reporting.writeEscapedHtml(w, anchor);
            try validateAnchor(ctx, ref.label, anchor, ref.byte_offset);
        },
    }
}

/// Writes the href for a shorthand reference that has no resolved counterpart,
/// and reports it as broken. The resolver collected a ref for every shorthand
/// in the doc except those nested inside a Markdown link label, so there is no
/// recorded position to report; the diagnostic points at the doc's first line.
fn writeMissingDocRefHref(
    w: Writer,
    ctx: *const RenderContext,
    label: []const u8,
) (Allocator.Error || error{WriteFailed})!void {
    try w.writeAll("#");
    try reporting.writeEscapedHtml(w, label);
    try ctx.reportBrokenLink(label, label, 0);
}

fn writeModuleRefPrefix(w: Writer, ctx: *const RenderContext, module: []const u8) (Allocator.Error || error{WriteFailed})!void {
    const is_same_module = if (ctx.current_module) |cur| std.mem.eql(u8, module, cur) else false;
    if (is_same_module) {
        try w.writeAll("#");
        return;
    }
    if (ctx.current_module != null and !ctx.single_module_at_root) {
        try w.writeAll("../");
    }
    try reporting.writeEscapedHtml(w, module);
    try w.writeAll("/");
}

fn writeModuleAnchorPrefix(w: Writer, ctx: *const RenderContext, module: []const u8) (Allocator.Error || error{WriteFailed})!void {
    const is_same_module = if (ctx.current_module) |cur| std.mem.eql(u8, module, cur) else false;
    if (is_same_module) {
        try w.writeAll("#");
        return;
    }
    if (ctx.current_module != null and !ctx.single_module_at_root) {
        try w.writeAll("../");
    }
    try reporting.writeEscapedHtml(w, module);
    try w.writeAll("/#");
}

fn writeBuiltinDocRefUrl(w: Writer, builtin_ref: []const u8) (Allocator.Error || error{WriteFailed})!void {
    const first_dot = std.mem.findScalar(u8, builtin_ref, '.');
    const head = if (first_dot) |d| builtin_ref[0..d] else builtin_ref;
    const tail: []const u8 = if (first_dot) |d| builtin_ref[d + 1 ..] else "";

    try w.writeAll(builtins_docs_base_url);
    for (builtin_nested_type_owners) |nested| {
        if (std.mem.eql(u8, nested.name, head)) {
            try reporting.writeEscapedHtml(w, nested.owner);
            try w.writeAll("#");
            try reporting.writeEscapedHtml(w, head);
            if (tail.len > 0) {
                try w.writeAll(".");
                try reporting.writeEscapedHtml(w, tail);
            }
            return;
        }
    }

    try reporting.writeEscapedHtml(w, head);
    if (tail.len > 0) {
        try w.writeAll("#");
        try reporting.writeEscapedHtml(w, tail);
    }
}

/// Report `label` as broken when its resolved anchor isn't in `all_anchors`.
fn validateAnchor(
    ctx: *const RenderContext,
    label: []const u8,
    anchor: []const u8,
    byte_offset: u32,
) Allocator.Error!void {
    if (anchor.len == 0) return;
    if (ctx.all_anchors.contains(anchor)) return;
    try ctx.reportBrokenLink(label, anchor, byte_offset);
}

const MultilineLayoutSet = struct {
    values: std.AutoHashMapUnmanaged(*const DocType, void) = .empty,

    fn init(gpa: Allocator, root: *const DocType) Allocator.Error!MultilineLayoutSet {
        const Frame = struct {
            value: *const DocType,
            children_visited: bool,
        };

        var result = MultilineLayoutSet{};
        errdefer result.deinit(gpa);

        var frames = std.ArrayList(Frame).empty;
        defer frames.deinit(gpa);
        try frames.append(gpa, .{ .value = root, .children_visited = false });

        while (frames.pop()) |frame| {
            if (frame.children_visited) {
                if (result.nodeIsMultiline(frame.value)) {
                    try result.values.put(gpa, frame.value, {});
                }
                continue;
            }

            try frames.append(gpa, .{ .value = frame.value, .children_visited = true });
            switch (frame.value.*) {
                .type_ref, .type_var, .wildcard, .@"error" => {},
                .function => |func| {
                    try frames.append(gpa, .{ .value = func.ret, .children_visited = false });
                    for (func.args) |arg| {
                        try frames.append(gpa, .{ .value = arg, .children_visited = false });
                    }
                },
                .record => |rec| {
                    if (rec.ext) |ext| try frames.append(gpa, .{ .value = ext, .children_visited = false });
                    for (rec.fields) |field| {
                        try frames.append(gpa, .{ .value = field.type, .children_visited = false });
                    }
                },
                .tag_union => |tu| {
                    if (tu.ext) |ext| try frames.append(gpa, .{ .value = ext, .children_visited = false });
                    for (tu.tags) |tag| {
                        for (tag.args) |arg| {
                            try frames.append(gpa, .{ .value = arg, .children_visited = false });
                        }
                    }
                },
                .tuple => |tup| {
                    for (tup.elems) |elem| {
                        try frames.append(gpa, .{ .value = elem, .children_visited = false });
                    }
                },
                .apply => |app| {
                    try frames.append(gpa, .{ .value = app.constructor, .children_visited = false });
                    for (app.args) |arg| {
                        try frames.append(gpa, .{ .value = arg, .children_visited = false });
                    }
                },
                .where_clause => |wc| {
                    try frames.append(gpa, .{ .value = wc.type, .children_visited = false });
                    for (wc.constraints) |constraint| {
                        try frames.append(gpa, .{ .value = constraint.child(), .children_visited = false });
                    }
                },
            }
        }

        return result;
    }

    fn deinit(self: *MultilineLayoutSet, gpa: Allocator) void {
        self.values.deinit(gpa);
    }

    fn contains(self: *const MultilineLayoutSet, value: *const DocType) bool {
        return self.values.contains(value);
    }

    fn tagIsMultiline(self: *const MultilineLayoutSet, tag: DocType.Tag) bool {
        if (tag.layout == .multiline and tag.args.len > 0) return true;
        for (tag.args) |arg| {
            if (self.contains(arg)) return true;
        }
        return false;
    }

    fn nodeIsMultiline(self: *const MultilineLayoutSet, value: *const DocType) bool {
        return switch (value.*) {
            .type_ref, .type_var, .wildcard, .@"error" => false,
            .function => |func| blk: {
                for (func.args) |arg| {
                    if (self.contains(arg)) break :blk true;
                }
                break :blk self.contains(func.ret);
            },
            .record => |rec| blk: {
                if (rec.layout == .multiline and (rec.fields.len > 0 or rec.is_open)) break :blk true;
                for (rec.fields) |field| {
                    if (self.contains(field.type)) break :blk true;
                }
                break :blk if (rec.ext) |ext| self.contains(ext) else false;
            },
            .tag_union => |tu| blk: {
                if (tu.layout == .multiline and (tu.tags.len > 0 or tu.is_open)) break :blk true;
                for (tu.tags) |tag| {
                    if (self.tagIsMultiline(tag)) break :blk true;
                }
                break :blk if (tu.ext) |ext| self.contains(ext) else false;
            },
            .tuple => |tup| blk: {
                if (tup.layout == .multiline and tup.elems.len > 0) break :blk true;
                for (tup.elems) |elem| {
                    if (self.contains(elem)) break :blk true;
                }
                break :blk false;
            },
            .apply => |app| blk: {
                if (app.layout == .multiline and app.args.len > 0) break :blk true;
                for (app.args) |arg| {
                    if (self.contains(arg)) break :blk true;
                }
                break :blk false;
            },
            .where_clause => |wc| blk: {
                if (wc.layout == .multiline and wc.constraints.len > 0) break :blk true;
                if (self.contains(wc.type)) break :blk true;
                for (wc.constraints) |constraint| {
                    if (self.contains(constraint.child())) break :blk true;
                }
                break :blk false;
            },
        };
    }
};

fn renderDocTypeHtml(
    w: Writer,
    ctx: *const RenderContext,
    gpa: Allocator,
    doc_type: *const DocType,
    needs_parens: bool,
) (Allocator.Error || error{WriteFailed})!void {
    const RenderFrame = union(enum) {
        doc_type: struct {
            value: *const DocType,
            needs_parens: bool,
            indent: usize,
        },
        tag: struct {
            value: DocType.Tag,
            indent: usize,
        },
        indent: usize,
        html: []const u8,
        escaped: []const u8,
        type_ref: DocType.TypeRef,
    };

    const RenderFrames = std.ArrayList(RenderFrame);
    const pushTypeList = struct {
        /// Pushes the opening paren and the comma-separated `values` of a
        /// parenthesized type list, in reverse because frames pop LIFO.
        fn push(
            allocator: Allocator,
            stack: *RenderFrames,
            values: []const *const DocType,
            indent: usize,
            multiline: bool,
        ) Allocator.Error!void {
            if (multiline) try stack.append(allocator, .{ .indent = indent });
            var i = values.len;
            while (i > 0) {
                i -= 1;
                if (multiline) try stack.append(allocator, .{ .html = ",\n" });
                try stack.append(allocator, .{ .doc_type = .{
                    .value = values[i],
                    .needs_parens = false,
                    .indent = if (multiline) indent + 1 else indent,
                } });
                if (multiline) {
                    try stack.append(allocator, .{ .indent = indent + 1 });
                } else if (i > 0) {
                    try stack.append(allocator, .{ .html = ", " });
                }
            }
            try stack.append(allocator, .{ .html = if (multiline) "(\n" else "(" });
        }
    }.push;

    var multiline_layouts = try MultilineLayoutSet.init(gpa, doc_type);
    defer multiline_layouts.deinit(gpa);

    var frames = RenderFrames.empty;
    defer frames.deinit(gpa);

    try frames.append(gpa, .{ .doc_type = .{
        .value = doc_type,
        .needs_parens = needs_parens,
        .indent = 0,
    } });
    while (frames.pop()) |frame| {
        switch (frame) {
            .html => |html| try w.writeAll(html),
            .indent => |level| for (0..level) |_| try w.writeAll("    "),
            .escaped => |text| try reporting.writeEscapedHtml(w, text),
            .type_ref => |ref| {
                const display_name = if (std.mem.findScalarLast(u8, ref.type_name, '.')) |idx|
                    ref.type_name[idx + 1 ..]
                else
                    ref.type_name;

                if (!ctx.suppress_type_links and resolveTypeLink(ctx, ref.module_path)) {
                    try w.writeAll("<a href=\"");
                    try writeTypeLink(w, ctx, ref.module_path, ref.type_name);
                    try w.writeAll("\"><span class=\"type\">");
                    try reporting.writeEscapedHtml(w, display_name);
                    try w.writeAll("</span></a>");
                } else {
                    try w.writeAll("<span class=\"type\">");
                    try reporting.writeEscapedHtml(w, display_name);
                    try w.writeAll("</span>");
                }
            },
            .doc_type => |item| {
                switch (item.value.*) {
                    .type_ref => |ref| {
                        try frames.append(gpa, .{ .type_ref = ref });
                    },
                    .type_var => |name| {
                        try frames.append(gpa, .{ .html = "</span>" });
                        try frames.append(gpa, .{ .escaped = name });
                        try frames.append(gpa, .{ .html = "<span class=\"type-var\">" });
                    },
                    .function => |func| {
                        if (item.needs_parens) try frames.append(gpa, .{ .html = ")" });
                        // A function returning a function needs parens around the
                        // result: `a -> (b -> c)` and `a, b -> c` are different
                        // types, and only the parenthesized spelling round-trips
                        // back through the parser.
                        const ret_needs_parens = func.ret.* == .function;
                        try frames.append(gpa, .{ .doc_type = .{
                            .value = func.ret,
                            .needs_parens = ret_needs_parens,
                            .indent = item.indent,
                        } });
                        try frames.append(gpa, .{ .html = if (func.effectful)
                            "<span class=\"sig-arrow\"> =&gt; </span>"
                        else
                            "<span class=\"sig-arrow\"> -&gt; </span>" });
                        var i = func.args.len;
                        while (i > 0) {
                            i -= 1;
                            try frames.append(gpa, .{ .doc_type = .{
                                .value = func.args[i],
                                .needs_parens = true,
                                .indent = item.indent,
                            } });
                            if (i > 0) try frames.append(gpa, .{ .html = ", " });
                        }
                        if (func.args.len == 0) try frames.append(gpa, .{ .html = "()" });
                        if (item.needs_parens) try frames.append(gpa, .{ .html = "(" });
                    },
                    .record => |rec| {
                        // The empty record type is spelled `{}`, with no
                        // interior space to separate fields that aren't there.
                        if (rec.fields.len == 0 and !rec.is_open) {
                            try frames.append(gpa, .{ .html = "{}" });
                            continue;
                        }
                        const multiline = !ctx.single_line_signatures and multiline_layouts.contains(item.value);
                        if (multiline) {
                            try frames.append(gpa, .{ .html = "}" });
                            try frames.append(gpa, .{ .indent = item.indent });
                            if (rec.is_open) {
                                try frames.append(gpa, .{ .html = ",\n" });
                                if (rec.ext) |ext| {
                                    try frames.append(gpa, .{ .doc_type = .{
                                        .value = ext,
                                        .needs_parens = false,
                                        .indent = item.indent + 1,
                                    } });
                                }
                                try frames.append(gpa, .{ .html = ".." });
                                try frames.append(gpa, .{ .indent = item.indent + 1 });
                            }
                            var i = rec.fields.len;
                            while (i > 0) {
                                i -= 1;
                                const field = rec.fields[i];
                                try frames.append(gpa, .{ .html = ",\n" });
                                if (field.kind == .defaulted) {
                                    try frames.append(gpa, .{ .escaped = field.kind.defaulted orelse "…" });
                                    try frames.append(gpa, .{ .html = " ?? " });
                                }
                                try frames.append(gpa, .{ .doc_type = .{
                                    .value = field.type,
                                    .needs_parens = false,
                                    .indent = item.indent + 1,
                                } });
                                try frames.append(gpa, .{ .html = fieldSeparator(field.kind) });
                                try frames.append(gpa, .{ .escaped = field.name });
                                try frames.append(gpa, .{ .indent = item.indent + 1 });
                            }
                            try frames.append(gpa, .{ .html = "{\n" });
                        } else {
                            try frames.append(gpa, .{ .html = " }" });
                            var i = rec.fields.len;
                            while (i > 0) {
                                i -= 1;
                                const field = rec.fields[i];
                                if (field.kind == .defaulted) {
                                    try frames.append(gpa, .{ .escaped = field.kind.defaulted orelse "…" });
                                    try frames.append(gpa, .{ .html = " ?? " });
                                }
                                try frames.append(gpa, .{ .doc_type = .{
                                    .value = field.type,
                                    .needs_parens = false,
                                    .indent = item.indent,
                                } });
                                try frames.append(gpa, .{ .html = fieldSeparator(field.kind) });
                                try frames.append(gpa, .{ .escaped = field.name });
                                if (i > 0) try frames.append(gpa, .{ .html = ", " });
                            }
                            if (rec.is_open) {
                                if (rec.fields.len > 0) try frames.append(gpa, .{ .html = ", " });
                                if (rec.ext) |ext| {
                                    try frames.append(gpa, .{ .doc_type = .{
                                        .value = ext,
                                        .needs_parens = false,
                                        .indent = item.indent,
                                    } });
                                }
                                try frames.append(gpa, .{ .html = ".." });
                            }
                            try frames.append(gpa, .{ .html = "{ " });
                        }
                    },
                    .tag_union => |tu| {
                        const multiline = !ctx.single_line_signatures and multiline_layouts.contains(item.value);
                        if (multiline) {
                            try frames.append(gpa, .{ .html = "]" });
                            try frames.append(gpa, .{ .indent = item.indent });
                            if (tu.is_open) {
                                try frames.append(gpa, .{ .html = ",\n" });
                                if (tu.ext) |ext| {
                                    try frames.append(gpa, .{ .doc_type = .{
                                        .value = ext,
                                        .needs_parens = false,
                                        .indent = item.indent + 1,
                                    } });
                                }
                                try frames.append(gpa, .{ .html = ".." });
                                try frames.append(gpa, .{ .indent = item.indent + 1 });
                            }
                            var i = tu.tags.len;
                            while (i > 0) {
                                i -= 1;
                                try frames.append(gpa, .{ .html = ",\n" });
                                try frames.append(gpa, .{ .tag = .{
                                    .value = tu.tags[i],
                                    .indent = item.indent + 1,
                                } });
                                try frames.append(gpa, .{ .indent = item.indent + 1 });
                            }
                            try frames.append(gpa, .{ .html = "[\n" });
                        } else {
                            try frames.append(gpa, .{ .html = "]" });
                            if (tu.is_open) {
                                if (tu.ext) |ext| {
                                    try frames.append(gpa, .{ .doc_type = .{
                                        .value = ext,
                                        .needs_parens = false,
                                        .indent = item.indent,
                                    } });
                                }
                                try frames.append(gpa, .{ .html = ".." });
                                if (tu.tags.len > 0) try frames.append(gpa, .{ .html = ", " });
                            }
                            var i = tu.tags.len;
                            while (i > 0) {
                                i -= 1;
                                try frames.append(gpa, .{ .tag = .{
                                    .value = tu.tags[i],
                                    .indent = item.indent,
                                } });
                                if (i > 0) try frames.append(gpa, .{ .html = ", " });
                            }
                            try frames.append(gpa, .{ .html = "[" });
                        }
                    },
                    .tuple => |tup| {
                        try frames.append(gpa, .{ .html = ")" });
                        try pushTypeList(gpa, &frames, tup.elems, item.indent, !ctx.single_line_signatures and multiline_layouts.contains(item.value));
                    },
                    .apply => |app| {
                        try frames.append(gpa, .{ .html = ")" });
                        try pushTypeList(gpa, &frames, app.args, item.indent, !ctx.single_line_signatures and multiline_layouts.contains(item.value));
                        try frames.append(gpa, .{ .doc_type = .{
                            .value = app.constructor,
                            .needs_parens = false,
                            .indent = item.indent,
                        } });
                    },
                    .where_clause => |wc| {
                        const multiline = !ctx.single_line_signatures and multiline_layouts.contains(item.value);
                        if (!multiline) {
                            // Inline layout keeps the whole where clause on one
                            // line, matching the nowrap search entries.
                            try frames.append(gpa, .{ .html = "]" });
                            var i = wc.constraints.len;
                            while (i > 0) {
                                i -= 1;
                                switch (wc.constraints[i]) {
                                    .method => |method| {
                                        try frames.append(gpa, .{ .doc_type = .{
                                            .value = method.signature,
                                            .needs_parens = false,
                                            .indent = item.indent,
                                        } });
                                        try frames.append(gpa, .{ .html = " : " });
                                        try frames.append(gpa, .{ .escaped = method.method_name });
                                    },
                                    .where_alias => |alias| {
                                        try frames.append(gpa, .{ .doc_type = .{
                                            .value = alias.alias,
                                            .needs_parens = false,
                                            .indent = item.indent,
                                        } });
                                    },
                                }
                                try frames.append(gpa, .{ .html = "</span>." });
                                try frames.append(gpa, .{ .escaped = wc.constraints[i].typeVar() });
                                try frames.append(gpa, .{ .html = "<span class=\"type-var\">" });
                                if (i > 0) try frames.append(gpa, .{ .html = ", " });
                            }
                            try frames.append(gpa, .{ .html = " <span class=\"kw\">where</span> [" });
                            try frames.append(gpa, .{ .doc_type = .{
                                .value = wc.type,
                                .needs_parens = item.needs_parens,
                                .indent = item.indent,
                            } });
                        } else {
                            // Multi-line layout mirrors how `roc fmt` lays
                            // out where clauses; the enclosing block uses
                            // white-space: pre-wrap so the literal newlines and
                            // indentation render as written.
                            try frames.append(gpa, .{ .html = "]" });
                            try frames.append(gpa, .{ .indent = item.indent + 1 });
                            var i = wc.constraints.len;
                            while (i > 0) {
                                i -= 1;
                                try frames.append(gpa, .{ .html = ",\n" });
                                switch (wc.constraints[i]) {
                                    .method => |method| {
                                        try frames.append(gpa, .{ .doc_type = .{
                                            .value = method.signature,
                                            .needs_parens = false,
                                            .indent = item.indent + 2,
                                        } });
                                        try frames.append(gpa, .{ .html = " : " });
                                        try frames.append(gpa, .{ .escaped = method.method_name });
                                    },
                                    .where_alias => |alias| {
                                        try frames.append(gpa, .{ .doc_type = .{
                                            .value = alias.alias,
                                            .needs_parens = false,
                                            .indent = item.indent + 2,
                                        } });
                                    },
                                }
                                try frames.append(gpa, .{ .html = "</span>." });
                                try frames.append(gpa, .{ .escaped = wc.constraints[i].typeVar() });
                                try frames.append(gpa, .{ .html = "<span class=\"type-var\">" });
                                try frames.append(gpa, .{ .indent = item.indent + 2 });
                            }
                            try frames.append(gpa, .{ .html = "<span class=\"kw\">where</span> [\n" });
                            try frames.append(gpa, .{ .indent = item.indent + 1 });
                            try frames.append(gpa, .{ .html = "\n" });
                            try frames.append(gpa, .{ .doc_type = .{
                                .value = wc.type,
                                .needs_parens = item.needs_parens,
                                .indent = item.indent,
                            } });
                        }
                    },
                    .wildcard => {
                        try frames.append(gpa, .{ .html = "_" });
                    },
                    .@"error" => {
                        try frames.append(gpa, .{ .html = "?" });
                    },
                }
            },
            .tag => |item| {
                const multiline = !ctx.single_line_signatures and multiline_layouts.tagIsMultiline(item.value);
                if (item.value.args.len > 0) {
                    try frames.append(gpa, .{ .html = ")" });
                    if (multiline) {
                        try frames.append(gpa, .{ .indent = item.indent });
                        var i = item.value.args.len;
                        while (i > 0) {
                            i -= 1;
                            try frames.append(gpa, .{ .html = ",\n" });
                            try frames.append(gpa, .{ .doc_type = .{
                                .value = item.value.args[i],
                                .needs_parens = false,
                                .indent = item.indent + 1,
                            } });
                            try frames.append(gpa, .{ .indent = item.indent + 1 });
                        }
                        try frames.append(gpa, .{ .html = "(\n" });
                    } else {
                        var i = item.value.args.len;
                        while (i > 0) {
                            i -= 1;
                            try frames.append(gpa, .{ .doc_type = .{
                                .value = item.value.args[i],
                                .needs_parens = false,
                                .indent = item.indent,
                            } });
                            if (i > 0) try frames.append(gpa, .{ .html = ", " });
                        }
                        try frames.append(gpa, .{ .html = "(" });
                    }
                }
                try frames.append(gpa, .{ .html = "</span>" });
                try frames.append(gpa, .{ .escaped = item.value.name });
                try frames.append(gpa, .{ .html = "<span class=\"type\">" });
            },
        }
    }
}

/// Check whether a type reference is linkable.
fn resolveTypeLink(
    ctx: *const RenderContext,
    module_path: []const u8,
) bool {
    if (module_path.len == 0) return true; // anchor in current page
    if (ctx.current_module) |cur| {
        if (std.mem.eql(u8, module_path, cur)) return true;
    }
    if (ctx.known_modules.contains(module_path)) return true;
    return false;
}

/// Write the href value for a type link.
fn writeTypeLink(
    w: Writer,
    ctx: *const RenderContext,
    module_path: []const u8,
    type_name: []const u8,
) (Allocator.Error || error{WriteFailed})!void {
    // An empty module_path comes from `resolveModulePathFromBase` for `.builtin`
    // references (Str, List, Bool, etc). When we are not documenting the builtins
    // ourselves, point at their published docs instead of a same-page anchor.
    if (module_path.len == 0 and !ctx.documenting_builtin) {
        try writeBuiltinTypeUrl(w, type_name);
        return;
    }

    const target_module = if (module_path.len > 0)
        module_path
    else if (ctx.current_module) |cur|
        cur
    else
        "";

    if (target_module.len == 0) {
        // Fallback: unqualified anchor (shouldn't happen)
        try w.writeAll("#");
        try reporting.writeEscapedHtml(w, type_name);
        return;
    }

    const is_same_module = if (ctx.current_module) |cur|
        std.mem.eql(u8, target_module, cur)
    else
        false;

    // The compiler reports types by their short name (e.g. "U8"), but the HTML
    // anchor for a type nested under a sub-namespace is built from its full
    // path within the module (e.g. "Builtin.Num.U8"). When linking inside the
    // current module, look the head segment up in the anchor map so the link
    // resolves to the actual entry id.
    const first_dot = std.mem.findScalar(u8, type_name, '.');
    const head = if (first_dot) |d| type_name[0..d] else type_name;
    const tail: []const u8 = if (first_dot) |d| type_name[d..] else "";
    const remapped_head: ?[]const u8 = if (is_same_module) ctx.lookupAnchorHead(head) else null;
    const effective_head = remapped_head orelse head;

    // HTML anchors use module-qualified dotted paths (e.g. "Builtin.Str.Utf8Problem").
    // The compiler may provide a bare type_name ("Str") or a partial path
    // ("Str.Utf8Problem"); prepend the module name unless it's already there.
    const already_qualified = std.mem.startsWith(u8, effective_head, target_module) and
        effective_head.len > target_module.len and
        effective_head[target_module.len] == '.';

    if (is_same_module) {
        try w.writeAll("#");
    } else {
        if (ctx.current_module) |_| {
            try w.writeAll("../");
        }
        try reporting.writeEscapedHtml(w, target_module);
        try w.writeAll("/#");
    }

    // Compute the reference path relative to its module (i.e. without a leading
    // `<module>.`). The module name may already be present in one of two shapes:
    // folded into a multi-segment `effective_head` ("Num.U8"), or as a bare head
    // whose tail holds the rest ("Encoding" + ".JsonState"). Detect and drop it
    // in both, so the fragment we emit matches the id actually on the page.
    var rel_head = effective_head;
    var rel_tail = tail;
    if (already_qualified) {
        rel_head = effective_head[target_module.len + 1 ..];
    } else if (std.mem.eql(u8, effective_head, target_module) and tail.len > 1 and tail[0] == '.') {
        rel_head = tail[1..];
        rel_tail = "";
    }

    // Promoted builtin modules use bare ids (the `<module>.` prefix is stripped
    // from them), so emit the relative path as-is. Every other module keeps the
    // prefix on its ids, so re-add it. Doing the stripping first means a
    // reference that already carried the module name isn't prefixed twice.
    if (!ctx.isBuiltinDerived(target_module)) {
        try reporting.writeEscapedHtml(w, target_module);
        try w.writeAll(".");
    }
    try reporting.writeEscapedHtml(w, rel_head);
    try reporting.writeEscapedHtml(w, rel_tail);
}

test "renderDocTypeHtml handles deeply nested types without call stack recursion" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const leaf = try gpa.create(DocType);
    leaf.* = .{ .type_var = try gpa.dupe(u8, "a") };

    var root: *const DocType = leaf;
    for (0..20_000) |_| {
        const constructor = try gpa.create(DocType);
        constructor.* = .{ .type_ref = .{
            .module_path = try gpa.dupe(u8, ""),
            .type_name = try gpa.dupe(u8, "Wrap"),
        } };

        const args = try gpa.alloc(*const DocType, 1);
        args[0] = root;

        const app = try gpa.create(DocType);
        app.* = .{ .apply = .{
            .constructor = constructor,
            .args = args,
        } };
        root = app;
    }
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expect(std.mem.startsWith(u8, output.written(), "<span class=\"type\">Wrap</span>("));
}

test "writeTypeLink strips the module prefix for same-module builtin refs" {
    const testing = std.testing;
    const gpa = testing.allocator;

    // A promoted builtin module ("Encoding") uses bare ids (`JsonState`,
    // `HttpHeaderState`), but the compiler can report a same-module reference
    // module-qualified (`Encoding.JsonState`). The link must drop the redundant
    // `Encoding.` so the fragment matches the id on the page—otherwise it
    // points at `#Encoding.JsonState`, which doesn't exist. A regular module
    // ("Parser") keeps the prefix on its ids, and must not have it doubled.
    const encoding_entries = try gpa.alloc(DocModel.DocEntry, 1);
    encoding_entries[0] = .{
        .name = try gpa.dupe(u8, "Encoding.JsonState"),
        .kind = .alias,
        .type_signature = null,
        .doc_comment = null,
        .children = try gpa.alloc(DocModel.DocEntry, 0),
    };
    const parser_entries = try gpa.alloc(DocModel.DocEntry, 1);
    parser_entries[0] = .{
        .name = try gpa.dupe(u8, "State"),
        .kind = .alias,
        .type_signature = null,
        .doc_comment = null,
        .children = try gpa.alloc(DocModel.DocEntry, 0),
    };

    const modules = try gpa.alloc(DocModel.ModuleDocs, 2);
    modules[0] = .{
        .name = try gpa.dupe(u8, "Encoding"),
        .package_name = try gpa.dupe(u8, "test"),
        .kind = .type_module,
        .module_doc = null,
        .entries = encoding_entries,
        .builtin_derived = true,
    };
    modules[1] = .{
        .name = try gpa.dupe(u8, "Parser"),
        .package_name = try gpa.dupe(u8, "test"),
        .kind = .type_module,
        .module_doc = null,
        .entries = parser_entries,
    };
    defer {
        for (modules) |*m| m.deinit(gpa);
        gpa.free(modules);
    }

    var package_docs = DocModel.PackageDocs{
        .name = try gpa.dupe(u8, "test"),
        .modules = modules,
    };
    defer gpa.free(package_docs.name);

    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);

    const expect = struct {
        fn link(a: Allocator, c: *RenderContext, module_path: []const u8, type_name: []const u8, want: []const u8) (Allocator.Error || error{ WriteFailed, TestExpectedEqual })!void {
            var out: std.Io.Writer.Allocating = .init(a);
            defer out.deinit();
            try writeTypeLink(&out.writer, c, module_path, type_name);
            try std.testing.expectEqualStrings(want, out.written());
        }
    }.link;

    // Same-module builtin refs: the `Encoding.` prefix is dropped, whether the
    // type is top-level or nested under a sub-namespace.
    try ctx.enterModule(gpa, &modules[0]);
    try expect(gpa, &ctx, "Encoding", "Encoding.JsonState", "#JsonState");
    try expect(gpa, &ctx, "Encoding", "Encoding.HttpHeaderState", "#HttpHeaderState");
    try expect(gpa, &ctx, "Encoding", "JsonState", "#JsonState");
    ctx.leaveModule();

    // A regular module keeps the prefix on its ids and must not double it.
    try ctx.enterModule(gpa, &modules[1]);
    try expect(gpa, &ctx, "Parser", "Parser.State", "#Parser.State");
    try expect(gpa, &ctx, "Parser", "State", "#Parser.State");
    ctx.leaveModule();
}

test "writeDocRefHref reports broken shorthand refs" {
    const testing = std.testing;
    const gpa = testing.allocator;

    // Build a minimal PackageDocs whose Builtin module exposes
    // `Builtin.Num.U8` with a child `div_by`. The doc comment on `div_by`
    // contains a `[div_by]` reference that, per the existing resolver,
    // produces `#Builtin.div_by`—a fragment that does not exist on the
    // page. The renderer should report exactly that ref as broken, while
    // leaving correct refs (`[U8]`, `[U8.div_by]`) alone.
    // Doc spans three lines so we can verify the reported source line equals
    // `doc_comment_start_line + offset_of_line_with_ref`.
    const doc_with_refs = try gpa.dupe(u8,
        \\First line, no refs.
        \\Second line: [U8] is valid.
        \\Third line: [div_by] is broken.
    );
    const div_by_name = try gpa.dupe(u8, "div_by");
    const div_by_entry = DocModel.DocEntry{
        .name = div_by_name,
        .kind = .value,
        .type_signature = null,
        .doc_comment = doc_with_refs,
        .children = try gpa.alloc(DocModel.DocEntry, 0),
        // Pretend the first ## line of this doc lives on source line 41.
        .doc_comment_start_line = 41,
    };

    const u8_children = try gpa.alloc(DocModel.DocEntry, 1);
    u8_children[0] = div_by_entry;
    const u8_name = try gpa.dupe(u8, "Builtin.Num.U8");
    const u8_entry = DocModel.DocEntry{
        .name = u8_name,
        .kind = .nominal,
        .type_signature = null,
        .doc_comment = null,
        .children = u8_children,
    };

    const entries = try gpa.alloc(DocModel.DocEntry, 1);
    entries[0] = u8_entry;
    var module = DocModel.ModuleDocs{
        .name = try gpa.dupe(u8, "Builtin"),
        .package_name = try gpa.dupe(u8, "Builtin"),
        .kind = .package,
        .module_doc = null,
        .entries = entries,
        .source_path = try gpa.dupe(u8, "/fake/Builtin.roc"),
    };
    defer module.deinit(gpa);

    const modules = try gpa.alloc(DocModel.ModuleDocs, 1);
    modules[0] = module;
    // Leak the outer modules slice intentionally—`module.deinit` already
    // freed everything inside, and we want the module struct itself to
    // remain valid for that deinit call. Free the slice here to balance.
    defer gpa.free(modules);

    var package_docs = DocModel.PackageDocs{
        .name = try gpa.dupe(u8, "Builtin"),
        .modules = modules,
    };
    defer gpa.free(package_docs.name);
    try package_docs.resolveDocRefs(gpa);

    // Render to a tmp dir so we exercise the full pipeline.
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const tmp_path = try tmp.dir.realPathFileAlloc(std.testing.io, ".", gpa);
    defer gpa.free(tmp_path);

    var broken_links: std.ArrayListUnmanaged(BrokenLink) = .empty;
    defer {
        for (broken_links.items) |bl| {
            gpa.free(bl.label);
            gpa.free(bl.resolved_anchor);
        }
        broken_links.deinit(gpa);
    }

    try renderPackageDocs(gpa, std.testing.io, &package_docs, tmp_path, &broken_links, null, null);

    // Exactly the `[div_by]` ref should be flagged. It sits on the third
    // line of the doc, which started at source line 41 → expected line 43.
    try testing.expectEqual(@as(usize, 1), broken_links.items.len);
    const bl = broken_links.items[0];
    try testing.expectEqualStrings("Builtin", bl.source_module);
    try testing.expectEqualStrings("/fake/Builtin.roc", bl.source_path);
    try testing.expectEqual(@as(u32, 43), bl.source_line);
    try testing.expectEqualStrings("div_by", bl.label);
    try testing.expectEqualStrings("Builtin.div_by", bl.resolved_anchor);
}

test "renderPackageDocs collects each link with a disallowed URL scheme once, with its source line" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const entries = try gpa.alloc(DocModel.DocEntry, 1);
    entries[0] = .{
        .name = try gpa.dupe(u8, "run"),
        .kind = .value,
        .type_signature = null,
        .doc_comment = try gpa.dupe(u8, "Runs it.\n\nSee [the docs](javascript:alert(1)).\n"),
        .children = try gpa.alloc(DocModel.DocEntry, 0),
        .doc_comment_start_line = 10,
    };
    const modules = try gpa.alloc(DocModel.ModuleDocs, 1);
    defer gpa.free(modules);
    modules[0] = .{
        .name = try gpa.dupe(u8, "Thing"),
        .package_name = try gpa.dupe(u8, "thing"),
        .kind = .type_module,
        .module_doc = try gpa.dupe(u8, "A [safe](https://roc-lang.org) link and a [bad](vbscript:x) one.\n"),
        .module_doc_start_line = 1,
        .entries = entries,
        .source_path = try gpa.dupe(u8, "/fake/Thing.roc"),
    };
    defer modules[0].deinit(gpa);
    var package_docs = DocModel.PackageDocs{ .name = "thing", .modules = modules };
    try package_docs.resolveDocRefs(gpa);

    var articles = [_]render_markdown.Article{.{
        .slug = "intro",
        .title = "Intro",
        .source_path = "docs/langref/intro.md",
        .markdown = "# Intro\n\nRead [this](data:text/html,x).\n",
        .is_index = false,
    }};
    const langref = render_markdown.LangRef{ .articles = &articles, .gpa = gpa };

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const tmp_path = try tmp.dir.realPathFileAlloc(std.testing.io, ".", gpa);
    defer gpa.free(tmp_path);

    var disallowed: std.ArrayListUnmanaged(DisallowedLink) = .empty;
    defer {
        for (disallowed.items) |link| gpa.free(link.url);
        disallowed.deinit(gpa);
    }
    try renderPackageDocs(gpa, std.testing.io, &package_docs, tmp_path, null, &disallowed, &langref);

    try testing.expectEqual(@as(usize, 3), disallowed.items.len);
    const module_link = disallowed.items[0];
    try testing.expectEqualStrings("Thing", module_link.source_module);
    try testing.expectEqualStrings("/fake/Thing.roc", module_link.source_path);
    try testing.expectEqual(@as(u32, 1), module_link.source_line);
    try testing.expectEqualStrings("vbscript:x", module_link.url);
    const entry_link = disallowed.items[1];
    try testing.expectEqualStrings("Thing", entry_link.source_module);
    try testing.expectEqual(@as(u32, 12), entry_link.source_line);
    try testing.expectEqualStrings("javascript:alert(1)", entry_link.url);
    const article_link = disallowed.items[2];
    try testing.expectEqualStrings("", article_link.source_module);
    try testing.expectEqualStrings("docs/langref/intro.md", article_link.source_path);
    try testing.expectEqual(@as(u32, 3), article_link.source_line);
    try testing.expectEqualStrings("data:text/html,x", article_link.url);
}

test "doc shorthand refs in package docs resolve builtins and nested type-module anchors" {
    const testing = std.testing;
    const gpa = testing.allocator;

    // Repro for https://github.com/roc-lang/roc/issues/9886.
    // `[Str]` should link to the published builtin docs, and `[Utf8]` should
    // link to the nested alias in this type module.
    const utf8_entry = DocModel.DocEntry{
        .name = try gpa.dupe(u8, "Utf8"),
        .kind = .alias,
        .type_signature = null,
        .doc_comment = null,
        .children = try gpa.alloc(DocModel.DocEntry, 0),
    };

    const any_thing_type = try gpa.create(DocType);
    any_thing_type.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "Bool"),
    } };
    const any_thing_entry = DocModel.DocEntry{
        .name = try gpa.dupe(u8, "any_thing"),
        .kind = .value,
        .type_signature = any_thing_type,
        .doc_comment = try gpa.dupe(u8, "Matches any [Utf8] and consumes all the input without fail."),
        .children = try gpa.alloc(DocModel.DocEntry, 0),
        .doc_comment_start_line = 8,
    };

    const string_children = try gpa.alloc(DocModel.DocEntry, 2);
    string_children[0] = utf8_entry;
    string_children[1] = any_thing_entry;

    const string_entry = DocModel.DocEntry{
        .name = try gpa.dupe(u8, "String"),
        .type_header = try gpa.dupe(u8, "String(item)"),
        .kind = .@"opaque",
        .type_signature = null,
        .doc_comment = try gpa.dupe(u8, "Parse a [Str] using a parser."),
        .children = string_children,
        .doc_comment_start_line = 4,
    };

    const entries = try gpa.alloc(DocModel.DocEntry, 1);
    entries[0] = string_entry;

    var module = DocModel.ModuleDocs{
        .name = try gpa.dupe(u8, "String"),
        .package_name = try gpa.dupe(u8, "roc-parser"),
        .kind = .type_module,
        .module_doc = null,
        .entries = entries,
        .source_path = try gpa.dupe(u8, "/fake/roc-parser/package/String.roc"),
    };
    defer module.deinit(gpa);

    const modules = try gpa.alloc(DocModel.ModuleDocs, 1);
    modules[0] = module;
    defer gpa.free(modules);

    var package_docs = DocModel.PackageDocs{
        .name = try gpa.dupe(u8, "roc-parser"),
        .modules = modules,
    };
    defer gpa.free(package_docs.name);
    try package_docs.resolveDocRefs(gpa);

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const tmp_path = try tmp.dir.realPathFileAlloc(std.testing.io, ".", gpa);
    defer gpa.free(tmp_path);

    var broken_links: std.ArrayListUnmanaged(BrokenLink) = .empty;
    defer {
        for (broken_links.items) |bl| {
            gpa.free(bl.label);
            gpa.free(bl.resolved_anchor);
        }
        broken_links.deinit(gpa);
    }

    try renderPackageDocs(gpa, std.testing.io, &package_docs, tmp_path, &broken_links, null, null);

    if (broken_links.items.len != 0) {
        for (broken_links.items) |bl| {
            std.debug.print("[{s}] -> #{s}\n", .{ bl.label, bl.resolved_anchor });
        }
    }
    try testing.expectEqual(@as(usize, 0), broken_links.items.len);

    const html = try tmp.dir.readFileAlloc(std.testing.io, "index.html", gpa, .limited(1024 * 1024));
    defer gpa.free(html);

    try testing.expect(std.mem.find(u8, html, "href=\"https://roc-lang.org/docs/main/Str\"") != null);
    try testing.expect(std.mem.find(u8, html, "href=\"#String.Utf8\"") != null);

    // Shorthand `[Name]` refs wrap their label in <code>.
    try testing.expect(std.mem.find(u8, html, "href=\"https://roc-lang.org/docs/main/Str\"><code>Str</code></a>") != null);
    try testing.expect(std.mem.find(u8, html, "href=\"#String.Utf8\"><code>Utf8</code></a>") != null);
    try testing.expect(std.mem.find(
        u8,
        html,
        "<pre class=\"entry-type-def\"><code class=\"entry-type-def-code\">String(item) :: # (opaque)</code></pre>",
    ) != null);
    try testing.expect(std.mem.find(
        u8,
        html,
        "<pre class=\"entry-signature-pre\"><code class=\"entry-signature-code\">",
    ) != null);
}

test "renderDocTypeHtml includes the unit argument for zero-argument functions" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const ret = try gpa.create(DocType);
    ret.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "Result"),
    } };
    const root = try gpa.create(DocType);
    root.* = .{ .function = .{
        .args = try gpa.alloc(*const DocType, 0),
        .ret = ret,
        .effectful = false,
    } };
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "()<span class=\"sig-arrow\"> -&gt; </span><span class=\"type\">Result</span>",
        output.written(),
    );
}

test "renderDocTypeHtml renders where clause multi-line with square brackets" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const root = try buildWhereClauseFixture(gpa);
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "<span class=\"type\">Bool</span>\n" ++
            "    <span class=\"kw\">where</span> [\n" ++
            "        <span class=\"type-var\">k</span>.is_eq : <span class=\"type-var\">k</span>,\n" ++
            "        <span class=\"type-var\">v</span>.to_hash : <span class=\"type-var\">v</span>,\n" ++
            "    ]",
        output.written(),
    );
}

test "renderDocTypeHtml renders where clause single-line when single_line_signatures set" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const root = try buildWhereClauseFixture(gpa);
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;
    ctx.single_line_signatures = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "<span class=\"type\">Bool</span> <span class=\"kw\">where</span> [" ++
            "<span class=\"type-var\">k</span>.is_eq : <span class=\"type-var\">k</span>, " ++
            "<span class=\"type-var\">v</span>.to_hash : <span class=\"type-var\">v</span>]",
        output.written(),
    );
}

fn buildOptionalFieldsRecordFixture(gpa: Allocator) Allocator.Error!*const DocType {
    const u8_req = try gpa.create(DocType);
    u8_req.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "U8"),
    } };
    const str_opt = try gpa.create(DocType);
    str_opt.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "Str"),
    } };
    const u8_def = try gpa.create(DocType);
    u8_def.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "U8"),
    } };

    const fields = try gpa.alloc(DocType.Field, 3);
    fields[0] = .{ .name = try gpa.dupe(u8, "req"), .type = u8_req, .kind = .required };
    fields[1] = .{ .name = try gpa.dupe(u8, "opt"), .type = str_opt, .kind = .optional };
    fields[2] = .{ .name = try gpa.dupe(u8, "def"), .type = u8_def, .kind = .{ .defaulted = try gpa.dupe(u8, "3") } };

    const root = try gpa.create(DocType);
    root.* = .{ .record = .{
        .fields = fields,
        .ext = null,
        .is_open = false,
        .layout = .compact,
    } };
    return root;
}

test "renderDocTypeHtml renders required, optional, and defaulted record fields" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const root = try buildOptionalFieldsRecordFixture(gpa);
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "{ req : <span class=\"type\">U8</span>, " ++
            "opt ?: <span class=\"type\">Str</span>, " ++
            "def : <span class=\"type\">U8</span> ?? 3 }",
        output.written(),
    );
}

test "renderDocTypeHtml renders the empty record without an interior space" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const empty = try gpa.create(DocType);
    empty.* = .{ .record = .{
        .fields = try gpa.alloc(DocModel.DocType.Field, 0),
        .ext = null,
        .is_open = false,
    } };
    const root = try gpa.create(DocType);
    root.* = .{ .function = .{
        .args = try gpa.dupe(*const DocType, &[_]*const DocType{empty}),
        .ret = empty,
        .effectful = true,
    } };
    defer {
        // `empty` is shared between the argument and the return position, so
        // free the function's own allocations without recursing into it twice.
        empty.deinit(gpa);
        gpa.destroy(empty);
        gpa.free(root.function.args);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "{}<span class=\"sig-arrow\"> =&gt; </span>{}",
        output.written(),
    );
}

test "record field kinds round-trip through writeToSExpr" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const root = try buildOptionalFieldsRecordFixture(gpa);
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try root.writeToSExpr(&output.writer, 0);
    try testing.expectEqualStrings(
        "(record" ++
            " (field \"req\" (type-ref (name \"U8\")))" ++
            " (field-optional \"opt\" (type-ref (name \"Str\")))" ++
            " (field-defaulted \"def\" (type-ref (name \"U8\")) \"3\"))",
        output.written(),
    );
}

test "renderDocTypeHtml expands trailing-comma collections and their parents" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const list_constructor = try gpa.create(DocType);
    list_constructor.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "List"),
    } };
    const u8_type = try gpa.create(DocType);
    u8_type.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "U8"),
    } };
    const list_args = try gpa.alloc(*const DocType, 1);
    list_args[0] = u8_type;
    const list_type = try gpa.create(DocType);
    list_type.* = .{ .apply = .{
        .constructor = list_constructor,
        .args = list_args,
        .layout = .multiline,
    } };
    const tuple_elems = try gpa.alloc(*const DocType, 1);
    tuple_elems[0] = list_type;
    const root = try gpa.create(DocType);
    root.* = .{ .tuple = .{
        .elems = tuple_elems,
        .layout = .compact,
    } };
    defer {
        root.deinit(gpa);
        gpa.destroy(root);
    }

    const package_docs = DocModel.PackageDocs{
        .name = "Test",
        .modules = &[_]DocModel.ModuleDocs{},
    };
    var ctx = try RenderContext.init(&package_docs, gpa);
    defer ctx.deinit(gpa);
    ctx.suppress_type_links = true;

    var output: std.Io.Writer.Allocating = .init(gpa);
    defer output.deinit();

    try renderDocTypeHtml(&output.writer, &ctx, gpa, root, false);
    try testing.expectEqualStrings(
        "(\n" ++
            "    <span class=\"type\">List</span>(\n" ++
            "        <span class=\"type\">U8</span>,\n" ++
            "    ),\n" ++
            ")",
        output.written(),
    );
}

/// Builds a heap-allocated `where` clause DocType for the rendering tests:
/// `Bool where [ k.is_eq : k, v.to_hash : v ]`.
fn buildWhereClauseFixture(gpa: Allocator) Allocator.Error!*const DocType {
    const bool_type = try gpa.create(DocType);
    bool_type.* = .{ .type_ref = .{
        .module_path = try gpa.dupe(u8, ""),
        .type_name = try gpa.dupe(u8, "Bool"),
    } };

    const k_sig = try gpa.create(DocType);
    k_sig.* = .{ .type_var = try gpa.dupe(u8, "k") };

    const v_sig = try gpa.create(DocType);
    v_sig.* = .{ .type_var = try gpa.dupe(u8, "v") };

    const constraints = try gpa.alloc(DocType.Constraint, 2);
    constraints[0] = .{ .method = .{
        .type_var = try gpa.dupe(u8, "k"),
        .method_name = try gpa.dupe(u8, "is_eq"),
        .signature = k_sig,
    } };
    constraints[1] = .{ .method = .{
        .type_var = try gpa.dupe(u8, "v"),
        .method_name = try gpa.dupe(u8, "to_hash"),
        .signature = v_sig,
    } };

    const root = try gpa.create(DocType);
    root.* = .{ .where_clause = .{
        .type = bool_type,
        .constraints = constraints,
        .layout = .multiline,
    } };
    return root;
}

test "builtin_nested_type_owners lists every numeric type under Num" {
    // External references to builtin numeric types (e.g. `U8` in another
    // package's signature) link to `…/Num#U8` via `builtin_nested_type_owners`.
    // The type system's precision enums are the source of truth for which
    // numeric types exist, so if a new one is added there it must also be added
    // to the table—otherwise its external links would 404 at `…/U8`.
    const tt = @import("types").types;
    inline for (.{ tt.Int.Precision, tt.Frac.Precision }) |Precision| {
        inline for (@typeInfo(Precision).@"enum".field_names) |field_name| {
            var owner: ?[]const u8 = null;
            for (builtin_nested_type_owners) |nested| {
                // Enum fields are lower-case (`u8`, `dec`); the docs names are
                // capitalized (`U8`, `Dec`).
                if (std.ascii.eqlIgnoreCase(nested.name, field_name)) {
                    owner = nested.owner;
                    break;
                }
            }
            if (owner) |o| {
                try std.testing.expectEqualStrings("Num", o);
            } else {
                std.debug.print(
                    "numeric type '{s}' is missing from builtin_nested_type_owners " ++
                        "in render_html.zig; add it (owner \"Num\") so external doc " ++
                        "links resolve to the right page.\n",
                    .{field_name},
                );
                return error.NumericTypeMissingFromTable;
            }
        }
    }
}

test "bidi controls render as visible text in documentation" {
    var output = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer output.deinit();
    for (@import("base").bidi.controls) |control| {
        try reporting.writeEscapedHtml(&output.writer, control.utf8);
    }
    var iter = @import("base").bidi.Iterator{ .bytes = output.written() };
    try std.testing.expect(iter.next() == null);
    try std.testing.expect(std.mem.find(u8, output.written(), "&lt;U+202E RLO&gt;") != null);
    const start = output.written().len;
    try reporting.writeEscapedHtml(&output.writer, "שלום مرحبا");
    try std.testing.expectEqualStrings("שלום مرحبا", output.written()[start..]);
}

test "search index preserves API anchors for packages, single modules, and builtins" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    var entries = [_]DocModel.DocEntry{ .{
        .name = "read",
        .kind = .value,
        .type_signature = null,
        .doc_comment = "Read <input> & preserve text",
        .children = &.{},
    }, .{
        .name = "Input",
        .kind = .nominal,
        .type_signature = null,
        .doc_comment = null,
        .children = &.{},
    } };
    var modules = [_]DocModel.ModuleDocs{
        .{ .name = "Reader", .package_name = "test", .kind = .type_module, .module_doc = "Reader documentation", .entries = &entries },
        .{ .name = "Other", .package_name = "test", .kind = .type_module, .module_doc = null, .entries = &.{} },
    };
    const package: DocModel.PackageDocs = .{ .name = "test", .modules = &modules };
    var ctx = try RenderContext.init(&package, gpa);
    defer ctx.deinit(gpa);
    for ([_]bool{ false, true }) |single_module| {
        ctx.single_module_at_root = single_module;
        for ([_]bool{ false, true }) |builtin_derived| {
            modules[0].builtin_derived = builtin_derived;
            try writeSearchIndex(&ctx, gpa, io, tmp.dir);
            const index = try tmp.dir.readFileAlloc(io, "search-index.html", gpa, .limited(4096));
            defer gpa.free(index);
            const anchor = if (builtin_derived) "read" else "Reader.read";
            const prefix = if (single_module) "" else "Reader/";
            const link = try std.fmt.allocPrint(gpa, "data-href=\"{s}#{s}\"", .{ prefix, anchor });
            defer gpa.free(link);
            try std.testing.expect(std.mem.find(u8, index, link) != null);
            try std.testing.expect(std.mem.find(u8, index, "Read &lt;input&gt; &amp; preserve text") != null);
            try std.testing.expect(std.mem.find(u8, index, "data-title=\"Reader.read\"") != null);

            var rows: std.Io.Writer.Allocating = .init(gpa);
            defer rows.deinit();
            try renderSearchEntries(&rows.writer, &ctx, gpa, "../../");
            const row_link = try std.fmt.allocPrint(gpa, "href=\"../../{s}#{s}\"", .{ prefix, anchor });
            defer gpa.free(row_link);
            try std.testing.expect(std.mem.find(u8, rows.written(), row_link) != null);
            const type_row = try std.fmt.allocPrint(gpa, "data-search-kind=\"type\"><a class=\"type-ahead-link\" href=\"../../{s}\"><span class=\"type-ahead-def-name\">Reader</span>", .{prefix});
            defer gpa.free(type_row);
            try std.testing.expect(std.mem.find(u8, rows.written(), type_row) != null);
            try std.testing.expect(std.mem.find(u8, rows.written(), "data-search-kind=\"type\"") != null);
            try std.testing.expect(std.mem.find(u8, rows.written(), "data-search-kind=\"value\"") != null);
        }
    }
}

test "issue 13541: a shorthand ref inside a link label leaves later refs matched" {
    const testing = std.testing;
    const gpa = testing.allocator;

    const utf8_entry = DocModel.DocEntry{
        .name = try gpa.dupe(u8, "Utf8"),
        .kind = .alias,
        .type_signature = null,
        .doc_comment = null,
        .children = try gpa.alloc(DocModel.DocEntry, 0),
    };
    const children = try gpa.alloc(DocModel.DocEntry, 1);
    children[0] = utf8_entry;
    const entries = try gpa.alloc(DocModel.DocEntry, 1);
    entries[0] = .{
        .name = try gpa.dupe(u8, "String"),
        .type_header = try gpa.dupe(u8, "String"),
        .kind = .@"opaque",
        .type_signature = null,
        .doc_comment = try gpa.dupe(u8, "Like [[Utf8]](other.html), see [Str] and [Utf8]."),
        .children = children,
        .doc_comment_start_line = 1,
    };
    var module = DocModel.ModuleDocs{
        .name = try gpa.dupe(u8, "String"),
        .package_name = try gpa.dupe(u8, "pkg"),
        .kind = .type_module,
        .module_doc = null,
        .entries = entries,
        .source_path = try gpa.dupe(u8, "/fake/pkg/String.roc"),
    };
    defer module.deinit(gpa);
    const modules = try gpa.alloc(DocModel.ModuleDocs, 1);
    modules[0] = module;
    defer gpa.free(modules);
    var package_docs = DocModel.PackageDocs{ .name = try gpa.dupe(u8, "pkg"), .modules = modules };
    defer gpa.free(package_docs.name);
    try package_docs.resolveDocRefs(gpa);

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const tmp_path = try tmp.dir.realPathFileAlloc(std.testing.io, ".", gpa);
    defer gpa.free(tmp_path);
    var broken_links: std.ArrayListUnmanaged(BrokenLink) = .empty;
    defer {
        for (broken_links.items) |bl| {
            gpa.free(bl.label);
            gpa.free(bl.resolved_anchor);
        }
        broken_links.deinit(gpa);
    }
    try renderPackageDocs(gpa, std.testing.io, &package_docs, tmp_path, &broken_links, null, null);
    try testing.expectEqual(@as(usize, 0), broken_links.items.len);

    const html = try tmp.dir.readFileAlloc(std.testing.io, "index.html", gpa, .limited(1024 * 1024));
    defer gpa.free(html);
    try testing.expect(std.mem.find(u8, html, "<a href=\"other.html\">[Utf8]</a>") != null);
    try testing.expect(std.mem.find(u8, html, "href=\"https://roc-lang.org/docs/main/Str\"><code>Str</code></a>") != null);
    try testing.expect(std.mem.find(u8, html, "href=\"#String.Utf8\"><code>Utf8</code></a>") != null);
}

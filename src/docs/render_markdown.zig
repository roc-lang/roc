//! Markdown -> HTML renderer for the documentation site: both the language
//! reference ("langref") articles and the Markdown inside Roc doc comments.
//!
//! The langref lives as a directory of CommonMark-ish `.md` files (see
//! `docs/langref`). When `roc docs --with-lang-ref` is used, those files are
//! read from disk, ordered to match the README outline, and rendered into the
//! generated documentation site using the same page chrome as module pages.
//! Doc comments come from `##` lines in `.roc` sources and are rendered into
//! the module pages by `render_html.zig`.
//!
//! This renderer supports the Markdown subset the docs actually use: ATX
//! headings, fenced code blocks, ordered/unordered nested lists, GitHub pipe
//! tables, blockquotes, and inline code/emphasis/links.
//!
//! The two flavors differ only where they must: langref articles get
//! GitHub-style anchor slugs on their headings and have relative links (e.g.
//! `functions#effectful-functions` or `types.md#nominal-types`) rewritten to
//! point at the generated article pages, while doc comments pass their link
//! URLs through untouched and resolve `[Str.reserve]` shorthand references
//! through the `DocCommentRefs` hook their caller supplies.

const std = @import("std");
const reporting = @import("reporting");
const Allocator = std.mem.Allocator;

const Writer = *std.Io.Writer;
const RenderError = Allocator.Error || error{WriteFailed};

/// A single language-reference article, sourced from one `.md` file.
pub const Article = struct {
    /// File stem (e.g. "expressions"). README's stem is "README".
    slug: []const u8,
    /// Raw Markdown of the first level-1 heading, used as the page/sidebar
    /// title (may contain inline `code`/_emphasis_). Falls back to the slug
    /// when the file has no `# ` heading.
    title: []const u8,
    /// Filesystem path the article was read from (for diagnostics).
    source_path: []const u8,
    /// Full Markdown contents of the file.
    markdown: []const u8,
    /// True for the README, which becomes the section's landing page
    /// (`langref/index.html`).
    is_index: bool,
};

/// The loaded set of langref articles, ordered for display (README first, then
/// README-outline order, then any remaining files alphabetically). Owns all of
/// its backing allocations.
pub const LangRef = struct {
    articles: []Article,
    gpa: Allocator,

    pub fn deinit(self: *LangRef) void {
        for (self.articles) |a| {
            self.gpa.free(a.slug);
            self.gpa.free(a.title);
            self.gpa.free(a.source_path);
            self.gpa.free(a.markdown);
        }
        self.gpa.free(self.articles);
    }

    /// Returns the article designated as the landing page (README), if any.
    pub fn index(self: *const LangRef) ?*const Article {
        for (self.articles) |*a| {
            if (a.is_index) return a;
        }
        return null;
    }
};

/// Maximum size of a single langref `.md` file we will read.
const max_article_bytes = 8 * 1024 * 1024;

/// Errors that can occur while loading a `LangRef` from disk.
pub const LoadError = std.Io.Dir.OpenError ||
    std.Io.Dir.Iterator.Error ||
    std.Io.Dir.ReadFileAllocError ||
    Allocator.Error ||
    error{LangRefDirEmpty};

/// Reads every `.md` file in `dir_path`, derives titles and ordering, and
/// returns the resulting `LangRef`. The caller owns the result and must call
/// `deinit`. Returns an error if the directory cannot be opened or is empty.
pub fn load(gpa: Allocator, io: std.Io, dir_path: []const u8) LoadError!LangRef {
    var dir = try std.Io.Dir.cwd().openDir(io, dir_path, .{ .iterate = true });
    defer dir.close(io);

    // Collect the articles in filesystem (non-deterministic) order first.
    var raw = std.ArrayList(Article).empty;
    errdefer {
        for (raw.items) |a| {
            gpa.free(a.slug);
            gpa.free(a.title);
            gpa.free(a.source_path);
            gpa.free(a.markdown);
        }
        raw.deinit(gpa);
    }

    var it = dir.iterate();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file) continue;
        if (!std.mem.endsWith(u8, entry.name, ".md")) continue;
        // Hidden files are not articles. This also guarantees every slug is a
        // non-empty name other than `.` and `..`, so it is safe to use as the
        // article's output directory.
        if (entry.name[0] == '.') continue;

        const full_path = try std.fs.path.join(gpa, &.{ dir_path, entry.name });
        defer gpa.free(full_path);

        const content = try std.Io.Dir.cwd().readFileAlloc(io, full_path, gpa, .limited(max_article_bytes));
        errdefer gpa.free(content);

        const stem = entry.name[0 .. entry.name.len - ".md".len];
        const is_index = std.ascii.eqlIgnoreCase(stem, "README");

        const title_src = firstHeading1(content) orelse stem;

        const slug = try gpa.dupe(u8, stem);
        errdefer gpa.free(slug);
        const title = try gpa.dupe(u8, title_src);
        errdefer gpa.free(title);
        const src = try gpa.dupe(u8, full_path);
        errdefer gpa.free(src);

        try raw.append(gpa, .{
            .slug = slug,
            .title = title,
            .source_path = src,
            .markdown = content,
            .is_index = is_index,
        });
    }

    if (raw.items.len == 0) return error.LangRefDirEmpty;

    const order = try computeOrder(gpa, raw.items);
    defer gpa.free(order);

    const articles = try gpa.alloc(Article, raw.items.len);
    for (order, 0..) |src_idx, dst_idx| {
        articles[dst_idx] = raw.items[src_idx];
    }
    // `articles` now owns every Article's allocations; release the temporary
    // list container without freeing the moved contents.
    raw.deinit(gpa);

    return .{ .articles = articles, .gpa = gpa };
}

/// Builds a display-order permutation of `raw`: the README index first, then
/// articles in the order they are first referenced by the README outline, then
/// any remaining articles alphabetically by slug.
fn computeOrder(gpa: Allocator, raw: []const Article) Allocator.Error![]usize {
    const order = try gpa.alloc(usize, raw.len);
    errdefer gpa.free(order);

    const used = try gpa.alloc(bool, raw.len);
    defer gpa.free(used);
    @memset(used, false);

    var n: usize = 0;

    // 1. README (index) goes first and becomes the landing page.
    var readme_md: ?[]const u8 = null;
    for (raw, 0..) |a, i| {
        if (a.is_index) {
            order[n] = i;
            n += 1;
            used[i] = true;
            readme_md = a.markdown;
            break;
        }
    }

    // 2. Articles in the order their slug is first referenced by the README.
    if (readme_md) |md| {
        var pos: usize = 0;
        while (std.mem.findPos(u8, md, pos, "](")) |open| {
            pos = open + 2;
            const close = std.mem.findScalarPos(u8, md, pos, ')') orelse break;
            const target = md[pos..close];
            pos = close + 1;

            const slug = linkTargetSlug(target) orelse continue;
            for (raw, 0..) |a, i| {
                if (used[i] or a.is_index) continue;
                if (std.mem.eql(u8, a.slug, slug)) {
                    order[n] = i;
                    n += 1;
                    used[i] = true;
                    break;
                }
            }
        }
    }

    // 3. Remaining articles alphabetically by slug.
    while (n < raw.len) {
        var best: ?usize = null;
        for (raw, 0..) |a, i| {
            if (used[i]) continue;
            if (best == null or std.mem.lessThan(u8, a.slug, raw[best.?].slug)) {
                best = i;
            }
        }
        const b = best.?;
        order[n] = b;
        n += 1;
        used[b] = true;
    }

    return order;
}

/// Extracts the article slug a relative Markdown link target refers to, or null
/// for external/absolute/anchor-only links. e.g. "types.md#nominal" -> "types",
/// "pattern-matching" -> "pattern-matching", "#values" -> null,
/// "https://x" -> null.
fn linkTargetSlug(target: []const u8) ?[]const u8 {
    if (target.len == 0) return null;
    if (target[0] == '#' or target[0] == '/') return null;
    if (linkUrlScheme(target) != .none) return null;

    var path = target;
    if (std.mem.findScalar(u8, path, '#')) |hash| path = path[0..hash];
    if (std.mem.endsWith(u8, path, ".md")) path = path[0 .. path.len - ".md".len];
    if (path.len == 0) return null;
    return resolveSlugAlias(path);
}

/// Returns the raw text of the first `# ` (level-1) heading, or null.
fn firstHeading1(md: []const u8) ?[]const u8 {
    var lines = std.mem.splitScalar(u8, md, '\n');
    while (lines.next()) |raw_line| {
        const line = std.mem.trimEnd(u8, raw_line, "\r");
        const trimmed = std.mem.trimStart(u8, line, " ");
        if (trimmed.len >= 2 and trimmed[0] == '#' and trimmed[1] == ' ') {
            return splitHeadingAttr(trimmed[2..]).text;
        }
    }
    return null;
}

/// A heading's display text together with an optional explicit anchor id from a
/// trailing `{#custom-id}` attribute (Pandoc/kramdown style).
const HeadingText = struct { text: []const u8, id: ?[]const u8 };

/// Strips surrounding whitespace, a trailing `#` ATX closing sequence, and a
/// trailing `{#id}` attribute. The captured id (when present and well-formed)
/// is returned so the heading can use it verbatim as its anchor.
fn splitHeadingAttr(text: []const u8) HeadingText {
    var t = std.mem.trim(u8, text, " \t");

    var id: ?[]const u8 = null;
    if (t.len >= 4 and t[t.len - 1] == '}') {
        // Find the matching opening brace.
        var open: usize = t.len - 1;
        while (open > 0) : (open -= 1) {
            if (t[open] == '{') break;
        }
        if (t[open] == '{' and open + 1 < t.len - 1 and t[open + 1] == '#') {
            const inner = std.mem.trim(u8, t[open + 2 .. t.len - 1], " \t");
            if (inner.len > 0 and isValidAttrId(inner)) {
                id = inner;
                t = std.mem.trim(u8, t[0..open], " \t");
            }
        }
    }

    // Drop a trailing run of '#'s (optionally space-separated), as in
    // "## Heading ##".
    t = std.mem.trimEnd(u8, t, "#");
    t = std.mem.trim(u8, t, " \t");
    return .{ .text = t, .id = id };
}

/// A `{#id}` attribute id may only contain anchor-safe characters; anything
/// else means the `{…}` is literal heading text, not an attribute.
fn isValidAttrId(id: []const u8) bool {
    for (id) |c| {
        if (!isAsciiAlnum(c) and c != '-' and c != '_') return false;
    }
    return true;
}

// Rendering

/// Renders the `[Str.reserve]` shorthand references that appear in Roc doc
/// comments. Doc comments are the only Markdown here that has them, and
/// resolving one needs the surrounding module's entry anchors, so both the
/// parsing and the rendering are left to the caller.
pub const DocCommentRefs = struct {
    ctx: *const anyopaque,
    /// Called for a `[` that did not parse as a `[label](url)` link. Returns
    /// the index just past the reference it rendered, or null to leave the
    /// bracket as literal text. `linked` is false inside a heading, which is
    /// itself a link to its own anchor and so cannot contain another link:
    /// the reference then renders as its label alone.
    render: *const fn (ctx: *const anyopaque, w: Writer, text: []const u8, start: usize, linked: bool) RenderError!?usize,
};

/// Receives every link whose URL has a disallowed scheme (such as
/// `javascript:`). Such a link renders as its label alone, so the caller
/// collects them to warn that the link was dropped.
pub const DisallowedLinks = struct {
    ctx: *const anyopaque,
    /// `line` is the 0-based index of the source line the link starts on,
    /// within the Markdown passed to the render function.
    report: *const fn (ctx: *const anyopaque, url: []const u8, line: u32) Allocator.Error!void,
};

const RenderCtx = struct {
    w: Writer,
    gpa: Allocator,
    articles: []const Article,
    /// Assigns each heading its anchor id. Shared by everything rendered onto
    /// one page, so ids stay unique across the page.
    slugger: *Slugger,
    /// Prepended (with a `-` separator) to every auto-generated heading id.
    /// A doc comment's headings are scoped to the entry it documents, so the
    /// same heading text under two entries gets two stable ids.
    heading_id_prefix: []const u8 = "",
    /// True while rendering a heading's text, which is wrapped in a link to
    /// the heading's own anchor. HTML forbids nested links, so links inside
    /// the heading render as their label alone.
    in_heading_link: bool = false,
    /// Written before every block-level element, so the generated HTML nests
    /// under whatever chrome the caller has already opened.
    block_indent: []const u8 = "            ",
    /// Non-null when rendering a Roc doc comment rather than a langref
    /// article. Besides supplying the shorthand-reference hook, it selects the
    /// doc-comment behavior for the two constructs the flavors disagree on:
    /// link URLs pass through unrewritten, and a level-1 heading is not taken
    /// as the page title.
    doc_comment: ?DocCommentRefs = null,
    /// Relative path from the current page to the `langref/` directory, used to
    /// build links to other articles. Empty for the README landing page (served
    /// at `/langref/`, so siblings are bare slugs); "../" for an article page
    /// (served at `/langref/<slug>/`, so siblings live one level up).
    langref_base: []const u8 = "",
    /// Set once the first level-1 heading is skipped (it is rendered as the
    /// page title by `renderArticleBody`).
    h1_consumed: bool = false,
    /// `renderInline`'s stack of open links and emphasis, kept here so its
    /// capacity is reused across every inline run of the document.
    inline_frames: std.ArrayList(InlineFrame) = .empty,
    /// `renderInline`'s bracket matches, kept here for the same reason.
    brackets: BracketMatches = .{},
    /// Where to report links whose URL has a disallowed scheme, if anywhere.
    disallowed_links: ?DisallowedLinks = null,
    /// The Markdown being rendered. Every inline run starts on one of its
    /// lines, which is how a disallowed link's source line is found.
    source: []const u8 = "",
    /// The source line of the most recently reported disallowed link.
    /// Blocks render in source order, so counting lines onward from here
    /// keeps the total counting linear in the source's length.
    line_cursor: LineCursor = .{},

    fn deinit(self: *RenderCtx) void {
        self.inline_frames.deinit(self.gpa);
        self.brackets.deinit(self.gpa);
    }

    /// The 0-based index of the source line containing `byte`, a pointer
    /// into `source`.
    fn sourceLine(self: *RenderCtx, byte: [*]const u8) u32 {
        const offset = @intFromPtr(byte) - @intFromPtr(self.source.ptr);
        std.debug.assert(offset <= self.source.len);
        if (offset < self.line_cursor.offset) self.line_cursor = .{};
        self.line_cursor.line += @intCast(std.mem.countScalar(u8, self.source[self.line_cursor.offset..offset], '\n'));
        self.line_cursor.offset = offset;
        return self.line_cursor.line;
    }

    /// Writes the block indent followed by `rest`, which carries both the
    /// extra spaces of any nesting inside another block element and the
    /// markup that opens or closes this one.
    fn indent(self: *const RenderCtx, rest: []const u8) RenderError!void {
        try self.w.writeAll(self.block_indent);
        try self.w.writeAll(rest);
    }
};

/// Returns the article's title as plain text (inline formatting removed), for
/// use in `<title>` tags and the sidebar. Caller owns the returned slice.
pub fn titlePlainText(gpa: Allocator, article: *const Article) Allocator.Error![]u8 {
    return plainText(gpa, article.title);
}

/// Renders an article's title as inline HTML, preserving inline formatting:
/// `code` spans become `<code>`, emphasis becomes `<em>`/`<strong>`. Used for
/// sidebar links so e.g. the "`if` / `else`" heading shows its keywords as
/// inline code rather than literal backticks.
pub fn renderTitleInline(
    w: Writer,
    gpa: Allocator,
    articles: []const Article,
    article: *const Article,
) RenderError!void {
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();
    var rctx = RenderCtx{
        .w = w,
        .gpa = gpa,
        .articles = articles,
        .slugger = &slugger,
    };
    defer rctx.deinit();
    try renderInline(&rctx, article.title, article.title.ptr);
}

/// Renders an article's body—everything that goes inside `.main-content`:
/// an `<h1 class="module-name">` title followed by a `<section>` with the
/// converted Markdown. Links whose URL has a disallowed scheme are reported to
/// `disallowed_links` when it is non-null, with lines counted in
/// `article.markdown`.
pub fn renderArticleBody(
    w: Writer,
    gpa: Allocator,
    articles: []const Article,
    article: *const Article,
    langref_base: []const u8,
    disallowed_links: ?DisallowedLinks,
) RenderError!void {
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();

    var rctx = RenderCtx{
        .w = w,
        .gpa = gpa,
        .articles = articles,
        .slugger = &slugger,
        .langref_base = langref_base,
    };
    defer rctx.deinit();

    // Page title (rendered from the first `# ` heading; the heading itself is
    // skipped while rendering the body so it is not duplicated). The title is
    // its own copy of the heading, so the heading's links are reported when
    // the body skips it rather than here.
    try w.writeAll("        <h1 class=\"module-name langref-title\">");
    try renderInline(&rctx, article.title, article.title.ptr);
    try w.writeAll("</h1>\n");
    rctx.disallowed_links = disallowed_links;
    rctx.source = article.markdown;

    var lines = std.ArrayList([]const u8).empty;
    defer lines.deinit(gpa);
    try splitLines(gpa, article.markdown, &lines);

    try w.writeAll("        <section class=\"langref-article\">\n");
    try renderBlocks(&rctx, lines.items);
    try w.writeAll("        </section>\n");
}

/// Renders the Markdown of a Roc doc comment (the text of its `##` lines,
/// with the `##` prefixes already stripped). Unlike `renderArticleBody` this
/// emits no page chrome of its own—just the converted blocks, each prefixed
/// with `block_indent`—because the caller has already opened the element the
/// doc comment belongs to. Links whose URL has a disallowed scheme are
/// reported to `disallowed_links` when it is non-null, with lines counted in
/// `doc`.
pub fn renderDocComment(
    w: Writer,
    gpa: Allocator,
    doc: []const u8,
    block_indent: []const u8,
    refs: DocCommentRefs,
    slugger: *Slugger,
    heading_id_prefix: []const u8,
    disallowed_links: ?DisallowedLinks,
) RenderError!void {
    var lines = std.ArrayList([]const u8).empty;
    defer lines.deinit(gpa);
    try splitLines(gpa, doc, &lines);

    var rctx = RenderCtx{
        .w = w,
        .gpa = gpa,
        .articles = &.{},
        .slugger = slugger,
        .heading_id_prefix = heading_id_prefix,
        .block_indent = block_indent,
        .doc_comment = refs,
        .disallowed_links = disallowed_links,
        .source = doc,
    };
    defer rctx.deinit();
    try renderBlocks(&rctx, lines.items);
}

fn splitLines(gpa: Allocator, text: []const u8, out: *std.ArrayList([]const u8)) Allocator.Error!void {
    var start: usize = 0;
    var i: usize = 0;
    while (i < text.len) : (i += 1) {
        if (text[i] == '\n') {
            try out.append(gpa, std.mem.trimEnd(u8, text[start..i], "\r"));
            start = i + 1;
        }
    }
    if (start < text.len) {
        try out.append(gpa, std.mem.trimEnd(u8, text[start..], "\r"));
    }
}

/// Renders a sequence of block-level elements.
///
/// A blockquote's content is rendered in place, without recursion: `outer`
/// holds where to resume each enclosing sequence, so nesting depth costs heap
/// rather than stack.
fn renderBlocks(rctx: *RenderCtx, top_lines: []const []const u8) RenderError!void {
    const Resume = struct {
        lines: []const []const u8,
        /// The line after the blockquote.
        next: usize,
    };
    var outer = std.ArrayList(Resume).empty;
    // The sequence being rendered: `top_lines`, or the content of the
    // innermost open blockquote (its lines with the `>` markers stripped),
    // which this function owns.
    var lines = top_lines;
    defer {
        // Only an error leaves blockquotes open here.
        if (outer.items.len > 0) {
            rctx.gpa.free(lines);
            for (outer.items[1..]) |frame| rctx.gpa.free(frame.lines);
        }
        outer.deinit(rctx.gpa);
    }

    var i: usize = 0;
    while (true) {
        if (i >= lines.len) {
            const enclosing = outer.pop() orelse break;
            rctx.gpa.free(lines);
            lines = enclosing.lines;
            i = enclosing.next;
            try rctx.indent("</blockquote>\n");
            continue;
        }
        const line = lines[i];

        if (isBlank(line)) {
            i += 1;
            continue;
        }

        // Fenced code block.
        if (fenceInfo(line)) |fence| {
            i += 1;
            const code_start = i;
            while (i < lines.len and !isFenceClose(lines[i], fence)) : (i += 1) {}
            try renderCodeBlock(rctx, lines[code_start..i]);
            if (i < lines.len) i += 1; // consume closing fence
            continue;
        }

        // ATX heading.
        if (headingInfo(line)) |h| {
            // An article's first level-1 heading is its page title, rendered
            // separately by `renderArticleBody`. A doc comment has no title
            // line of its own, so its `# ` headings all render here.
            if (h.level == 1 and rctx.doc_comment == null and !rctx.h1_consumed) {
                rctx.h1_consumed = true;
                if (rctx.disallowed_links != null) try reportHeadingLinks(rctx, h.text);
                i += 1;
                continue;
            }
            try renderHeading(rctx, h.level, h.text, h.id);
            i += 1;
            continue;
        }

        // Blockquote: open it and continue with its content.
        if (isBlockquote(line)) {
            const start = i;
            while (i < lines.len and isBlockquote(lines[i])) : (i += 1) {}
            const inner = try blockquoteContent(rctx.gpa, lines[start..i]);
            {
                errdefer rctx.gpa.free(inner);
                try outer.append(rctx.gpa, .{ .lines = lines, .next = i });
            }
            lines = inner;
            i = 0;
            try rctx.indent("<blockquote>\n");
            continue;
        }

        // GitHub pipe table (header row followed by a delimiter row).
        if (i + 1 < lines.len and isTableRow(line) and isTableDelimiter(lines[i + 1])) {
            const start = i;
            i += 2;
            while (i < lines.len and isTableRow(lines[i])) : (i += 1) {}
            try renderTable(rctx, lines[start..i]);
            continue;
        }

        // List.
        if (listItemInfo(line) != null) {
            i = try renderList(rctx, lines, i);
            continue;
        }

        // Paragraph: gather until a blank line or a line that begins another
        // block construct.
        {
            const start = i;
            i += 1;
            while (i < lines.len and !isBlank(lines[i]) and !startsNewBlock(lines, i)) : (i += 1) {}
            try renderParagraph(rctx, lines[start..i]);
            continue;
        }
    }
}

/// Reports the disallowed links in the text of a heading that is not rendered
/// in place (an article's title heading), by rendering it to nowhere.
fn reportHeadingLinks(rctx: *RenderCtx, text: []const u8) RenderError!void {
    var discarding = std.Io.Writer.Discarding.init(&.{});
    const w = rctx.w;
    defer rctx.w = w;
    rctx.w = &discarding.writer;
    try renderInline(rctx, text, text.ptr);
}

/// Whether the line at `i` begins a block that should interrupt a paragraph.
fn startsNewBlock(lines: []const []const u8, i: usize) bool {
    const line = lines[i];
    if (headingInfo(line) != null) return true;
    if (fenceInfo(line) != null) return true;
    if (isBlockquote(line)) return true;
    if (listItemInfo(line) != null) return true;
    if (i + 1 < lines.len and isTableRow(line) and isTableDelimiter(lines[i + 1])) return true;
    return false;
}

fn renderParagraph(rctx: *RenderCtx, lines: []const []const u8) RenderError!void {
    // Join soft-wrapped lines into a single buffer so inline constructs that
    // span a line break (e.g. a link) still parse.
    var buf = std.ArrayList(u8).empty;
    defer buf.deinit(rctx.gpa);
    for (lines, 0..) |ln, idx| {
        if (idx > 0) try buf.append(rctx.gpa, '\n');
        try buf.appendSlice(rctx.gpa, std.mem.trim(u8, ln, " \t"));
    }
    try rctx.indent("<p>");
    try renderInline(rctx, buf.items, lines[0].ptr);
    try rctx.w.writeAll("</p>\n");
}

fn renderHeading(rctx: *RenderCtx, level: u8, text: []const u8, explicit_id: ?[]const u8) RenderError!void {
    const w = rctx.w;
    const tag: [2]u8 = .{ 'h', '0' + level };

    // An explicit `{#id}` attribute wins; otherwise derive a GitHub-style slug
    // from the heading text. Either way the id is recorded with the slugger so
    // later auto-generated slugs don't collide with it.
    var owned_slug: ?[]u8 = null;
    defer if (owned_slug) |slug| rctx.gpa.free(slug);
    const id: []const u8 = if (explicit_id) |eid| blk: {
        try rctx.slugger.reserve(eid);
        break :blk eid;
    } else blk: {
        const plain = try plainText(rctx.gpa, text);
        defer rctx.gpa.free(plain);
        const slug = try rctx.slugger.makePrefixedSlug(rctx.heading_id_prefix, plain);
        owned_slug = slug;
        break :blk slug;
    };

    // Every heading links to its own anchor, so readers can copy a deep link
    // to any section.
    try rctx.indent("<");
    try w.writeAll(&tag);
    try w.writeAll(" id=\"");
    try reporting.writeEscapedHtml(w, id);
    try w.writeAll("\"><a href=\"#");
    try reporting.writeEscapedHtml(w, id);
    try w.writeAll("\" class=\"heading-link\">");
    rctx.in_heading_link = true;
    defer rctx.in_heading_link = false;
    try renderInline(rctx, text, text.ptr);
    try w.writeAll("</a></");
    try w.writeAll(&tag);
    try w.writeAll(">\n");
}

fn renderCodeBlock(rctx: *RenderCtx, lines: []const []const u8) RenderError!void {
    const w = rctx.w;
    try rctx.indent("<pre><code>");
    for (lines, 0..) |ln, idx| {
        if (idx > 0) try w.writeAll("\n");
        try reporting.writeEscapedHtml(w, ln);
    }
    try w.writeAll("</code></pre>\n");
}

/// Returns a blockquote's lines with their `>` marker (and one following
/// space) removed. Caller owns the returned slice.
fn blockquoteContent(gpa: Allocator, lines: []const []const u8) Allocator.Error![]const []const u8 {
    const inner = try gpa.alloc([]const u8, lines.len);
    for (lines, inner) |ln, *content_line| {
        const t = std.mem.trimStart(u8, ln, " ");
        var content = t[1..]; // drop '>'
        if (content.len > 0 and content[0] == ' ') content = content[1..];
        content_line.* = content;
    }
    return inner;
}

fn renderTable(rctx: *RenderCtx, lines: []const []const u8) RenderError!void {
    const w = rctx.w;
    std.debug.assert(lines.len >= 2);

    try rctx.indent("<table>\n");

    // Header row. Its width is what every body row is padded out to.
    try rctx.indent("    <thead><tr>");
    const columns = try renderTableCells(rctx, lines[0], "th", 0);
    try w.writeAll("</tr></thead>\n");

    // Body rows (lines[1] is the delimiter; further delimiter-looking rows,
    // as used by the numbers table's grid separators, are skipped).
    try rctx.indent("    <tbody>\n");
    for (lines[2..]) |row| {
        if (isTableDelimiter(row)) continue;
        try rctx.indent("        <tr>");
        _ = try renderTableCells(rctx, row, "td", columns);
        try w.writeAll("</tr>\n");
    }
    try rctx.indent("    </tbody>\n");
    try rctx.indent("</table>\n");
}

/// Renders one table row's cells, emitting at least `min_cells` of them so a
/// row that trails off short of the header still lines up under it. Returns
/// the number of cells written.
fn renderTableCells(
    rctx: *RenderCtx,
    row: []const u8,
    comptime cell_tag: []const u8,
    min_cells: usize,
) RenderError!usize {
    const w = rctx.w;
    var trimmed = std.mem.trim(u8, row, " \t");
    // Strip the outer pipes if present.
    if (trimmed.len > 0 and trimmed[0] == '|') trimmed = trimmed[1..];
    if (trimmed.len > 0 and trimmed[trimmed.len - 1] == '|') trimmed = trimmed[0 .. trimmed.len - 1];

    var cells: usize = 0;
    var start: usize = 0;
    var i: usize = 0;
    var in_code = false;
    while (i <= trimmed.len) : (i += 1) {
        const at_end = i == trimmed.len;
        if (!at_end and trimmed[i] == '`') in_code = !in_code;
        if (at_end or (trimmed[i] == '|' and !in_code)) {
            const cell = std.mem.trim(u8, trimmed[start..i], " \t");
            try w.writeAll("<" ++ cell_tag ++ ">");
            try renderInline(rctx, cell, cell.ptr);
            try w.writeAll("</" ++ cell_tag ++ ">");
            cells += 1;
            start = i + 1;
        }
    }

    while (cells < min_cells) : (cells += 1) {
        try w.writeAll("<" ++ cell_tag ++ "></" ++ cell_tag ++ ">");
    }
    return cells;
}

/// Renders the list starting at `lines[start]`, including any lists nested
/// in its items. Returns the index of the first line after it.
///
/// Nested lists are rendered in place, without recursion: `outer` holds the
/// enclosing lists, so nesting depth costs heap rather than stack.
fn renderList(rctx: *RenderCtx, lines: []const []const u8, start: usize) RenderError!usize {
    const w = rctx.w;
    const List = struct {
        /// How many spaces this list's items are indented by.
        indent: usize,
        ordered: bool,
    };
    var outer = std.ArrayList(List).empty;
    defer outer.deinit(rctx.gpa);

    const first = listItemInfo(lines[start]).?;
    var list: List = .{ .indent = first.indent, .ordered = first.ordered };
    try rctx.indent(if (list.ordered) "<ol>\n" else "<ul>\n");

    var i = start;
    // Whether an item of `list` is open, so the lines that follow may belong
    // to it.
    var in_item = false;
    while (true) {
        if (!in_item) {
            if (nextListItem(lines, &i, list.indent, list.ordered)) |info| {
                try rctx.indent("    <li>");
                try renderInline(rctx, lines[i][info.content_start..], lines[i].ptr);
                i += 1;
                in_item = true;
            } else {
                try rctx.indent(if (list.ordered) "</ol>\n" else "</ul>\n");
                // Back in the enclosing list's item, if there is one.
                list = outer.pop() orelse return i;
                in_item = true;
            }
            continue;
        }

        // Gather the content belonging to the open item: nested lists or
        // continuation lines, all indented deeper than the list.
        const nested: ?ListItem = while (i < lines.len) {
            if (isBlank(lines[i])) {
                const j = nextNonBlank(lines, i + 1) orelse break null;
                if (indentOf(lines[j]) <= list.indent) break null;
                i = j;
                continue;
            }
            const child = listItemInfo(lines[i]);
            if (child) |c| {
                if (c.indent > list.indent) break c;
            } else if (indentOf(lines[i]) > list.indent) {
                // Continuation text for the current item.
                try w.writeAll(" ");
                try renderInline(rctx, std.mem.trimStart(u8, lines[i], " "), lines[i].ptr);
                i += 1;
                continue;
            }
            break null;
        } else null;

        if (nested) |child| {
            try w.writeAll("\n");
            try rctx.indent(if (child.ordered) "<ol>\n" else "<ul>\n");
            try outer.append(rctx.gpa, list);
            list = .{ .indent = child.indent, .ordered = child.ordered };
        } else {
            try w.writeAll("</li>\n");
        }
        in_item = false;
    }
}

/// Finds the next item of a list whose items are indented by `list_indent`,
/// starting at `i.*`. A blank line continues the list only if a following line
/// is part of it (a same-level item or deeper-indented content). On success
/// `i.*` is the item's line; otherwise it is the first line after the list.
fn nextListItem(lines: []const []const u8, i: *usize, list_indent: usize, ordered: bool) ?ListItem {
    while (i.* < lines.len) {
        if (isBlank(lines[i.*])) {
            const j = nextNonBlank(lines, i.* + 1) orelse return null;
            if (indentOf(lines[j]) < list_indent) return null;
            if (listItemInfo(lines[j]) == null and indentOf(lines[j]) <= list_indent) return null;
            i.* = j;
            continue;
        }
        const info = listItemInfo(lines[i.*]) orelse return null;
        if (info.indent != list_indent) return null;
        if (info.ordered != ordered) return null; // a different list type starts a new list
        return info;
    }
    return null;
}

fn nextNonBlank(lines: []const []const u8, from: usize) ?usize {
    var j = from;
    while (j < lines.len and isBlank(lines[j])) : (j += 1) {}
    return if (j < lines.len) j else null;
}

// Inline rendering

/// A position in the source together with the 0-based index of its line.
const LineCursor = struct { offset: usize = 0, line: u32 = 0 };

/// Renders inline Markdown: `code` spans, **strong**/_em_ emphasis, and
/// `[label](url)` links (with relative links rewritten to article pages).
///
/// A link label or emphasized run is rendered in place, without recursion:
/// `rctx.inline_frames` holds one entry per enclosing construct, so nesting
/// depth costs heap rather than stack.
///
/// `origin` points into `rctx.source` somewhere on the line `text` starts
/// on. Each line break in `text` is a line break in the source (a paragraph
/// joins its source lines with them), which is how a disallowed link's
/// source line is found. It is only read when disallowed links are reported.
fn renderInline(rctx: *RenderCtx, text: []const u8, origin: [*]const u8) RenderError!void {
    const w = rctx.w;
    const open = &rctx.inline_frames;
    std.debug.assert(open.items.len == 0);
    // An error can leave frames open; the next run starts empty regardless.
    defer open.clearRetainingCapacity();
    try rctx.brackets.compute(rctx.gpa, text);

    // Rendering is confined to `text[0..limit]`, the innermost open
    // construct's content.
    var limit = text.len;
    var i: usize = 0;
    var plain_start: usize = 0;
    // Line breaks in `text` before the last disallowed link reported. Links
    // are reached in order of position, so this only ever counts onward.
    var run_cursor: LineCursor = .{};
    // How many of the open frames are link labels.
    var links_open: usize = 0;
    while (true) {
        if (i >= limit) {
            try reporting.writeEscapedHtml(w, text[plain_start..limit]);
            const frame = open.pop() orelse break;
            try w.writeAll(frame.close);
            if (frame.link) links_open -= 1;
            i = frame.resume_at;
            plain_start = i;
            limit = if (open.getLastOrNull()) |outer| outer.content_end else text.len;
            continue;
        }
        const scope = text[0..limit];
        switch (scope[i]) {
            '\\' => {
                // Backslash escapes the next ASCII punctuation char.
                if (i + 1 < scope.len and isAsciiPunct(scope[i + 1])) {
                    try reporting.writeEscapedHtml(w, scope[plain_start..i]);
                    try reporting.writeEscapedHtml(w, scope[i + 1 .. i + 2]);
                    i += 2;
                    plain_start = i;
                } else {
                    i += 1;
                }
            },
            '`' => {
                if (parseCodeSpan(scope, i)) |span| {
                    try reporting.writeEscapedHtml(w, scope[plain_start..i]);
                    try w.writeAll("<code>");
                    try reporting.writeEscapedHtml(w, span.content);
                    try w.writeAll("</code>");
                    i = span.end;
                    plain_start = i;
                } else {
                    i += 1;
                }
            },
            '[' => {
                if (rctx.brackets.parseLink(scope, i)) |link| {
                    try reporting.writeEscapedHtml(w, scope[plain_start..i]);
                    // A link inside a heading (which is itself a link to its
                    // own anchor) or whose URL has a disallowed scheme (such
                    // as `javascript:`) renders as its label alone.
                    const disallowed = linkUrlScheme(link.url) == .disallowed;
                    if (disallowed) if (rctx.disallowed_links) |sink| {
                        run_cursor.line += @intCast(std.mem.countScalar(u8, text[run_cursor.offset..i], '\n'));
                        run_cursor.offset = i;
                        try sink.report(sink.ctx, link.url, rctx.sourceLine(origin) + run_cursor.line);
                    };
                    const linked = !rctx.in_heading_link and !disallowed;
                    if (linked) {
                        try w.writeAll("<a href=\"");
                        try writeLinkHref(rctx, link.url);
                        try w.writeAll("\">");
                    }
                    try open.append(rctx.gpa, .{
                        .content_end = link.label_end,
                        .resume_at = link.end,
                        .close = if (linked) "</a>" else "",
                        .link = true,
                    });
                    i = link.label_start;
                    plain_start = i;
                    limit = link.label_end;
                    links_open += 1;
                } else if (links_open > 0) {
                    // Doc-comment shorthand references are never collected
                    // inside a link (see `DocModel.ModuleDocRefResolver`), so
                    // a `[Name]` in a link's label is literal text.
                    i += 1;
                } else if (rctx.doc_comment) |refs| {
                    // The hook writes as it goes, so flush the pending plain
                    // text first. Resuming from `plain_start = i` leaves the
                    // `[` itself for the next flush when the hook declines.
                    try reporting.writeEscapedHtml(w, scope[plain_start..i]);
                    plain_start = i;
                    if (try refs.render(refs.ctx, w, scope, i, !rctx.in_heading_link)) |end| {
                        i = end;
                        plain_start = i;
                    } else {
                        i += 1;
                    }
                } else {
                    i += 1;
                }
            },
            '*', '_' => {
                if (parseEmphasis(scope, i)) |emph| {
                    try reporting.writeEscapedHtml(w, scope[plain_start..i]);
                    try w.writeAll(if (emph.strong) "<strong>" else "<em>");
                    try open.append(rctx.gpa, .{
                        .content_end = emph.content_end,
                        .resume_at = emph.end,
                        .close = if (emph.strong) "</strong>" else "</em>",
                        .link = false,
                    });
                    i = emph.content_start;
                    plain_start = i;
                    limit = emph.content_end;
                } else {
                    i += 1;
                }
            },
            else => i += 1,
        }
    }
}

/// A link label or emphasized run that inline rendering is inside of.
const InlineFrame = struct {
    /// Where the construct's content ends.
    content_end: usize,
    /// Where rendering continues once the content is done: just past the
    /// construct's closing markup.
    resume_at: usize,
    /// The HTML that closes the construct.
    close: []const u8,
    /// Whether the construct is a link label.
    link: bool,
};

const CodeSpan = struct { content: []const u8, end: usize };

/// Parses an inline code span starting at a run of backticks. The closing run
/// must have the same number of backticks. A single leading/trailing space is
/// stripped (CommonMark). Returns null if there is no matching close.
fn parseCodeSpan(text: []const u8, start: usize) ?CodeSpan {
    var run: usize = 0;
    while (start + run < text.len and text[start + run] == '`') run += 1;
    const content_start = start + run;

    var i = content_start;
    while (i < text.len) {
        if (text[i] == '`') {
            var close: usize = 0;
            while (i + close < text.len and text[i + close] == '`') close += 1;
            if (close == run) {
                var content = text[content_start..i];
                if (content.len >= 2 and content[0] == ' ' and content[content.len - 1] == ' ') {
                    content = content[1 .. content.len - 1];
                }
                return .{ .content = content, .end = i + close };
            }
            i += close;
        } else {
            i += 1;
        }
    }
    return null;
}

const Link = struct { label_start: usize, label_end: usize, url: []const u8, end: usize };

/// For every `[` and `(` of an inline run, the `]` or `)` that closes it.
///
/// A `[label](url)` link's label ends at the `]` that balances its `[`, and its
/// URL at the `)` that balances the `(` after that; brackets and parentheses
/// are balanced independently, and neither crosses a line break. Matching them
/// all in one pass up front lets each link parse in constant time, where
/// scanning forward from every `[` would take time quadratic in the length of
/// a line full of nested or unclosed brackets.
const BracketMatches = struct {
    /// Indexed by position in the run; meaningful only at a `[` or `(`.
    closer: std.ArrayList(usize) = .empty,
    open_brackets: std.ArrayList(usize) = .empty,
    open_parens: std.ArrayList(usize) = .empty,

    const unmatched = std.math.maxInt(usize);

    fn deinit(self: *BracketMatches, gpa: Allocator) void {
        self.closer.deinit(gpa);
        self.open_brackets.deinit(gpa);
        self.open_parens.deinit(gpa);
    }

    fn compute(self: *BracketMatches, gpa: Allocator, text: []const u8) Allocator.Error!void {
        self.closer.clearRetainingCapacity();
        self.open_brackets.clearRetainingCapacity();
        self.open_parens.clearRetainingCapacity();
        try self.closer.appendNTimes(gpa, unmatched, text.len);
        for (text, 0..) |c, i| {
            switch (c) {
                '\n' => {
                    self.open_brackets.clearRetainingCapacity();
                    self.open_parens.clearRetainingCapacity();
                },
                '[' => try self.open_brackets.append(gpa, i),
                '(' => try self.open_parens.append(gpa, i),
                ']' => if (self.open_brackets.pop()) |open| {
                    self.closer.items[open] = i;
                },
                ')' => if (self.open_parens.pop()) |open| {
                    self.closer.items[open] = i;
                },
                else => {},
            }
        }
    }

    /// Parses a `[label](url)` link starting at the `[` at `start`, within
    /// `scope`, a prefix of the run the matches were computed for. Returns null
    /// when the pattern does not match (caller treats `[` as literal).
    fn parseLink(self: *const BracketMatches, scope: []const u8, start: usize) ?Link {
        std.debug.assert(scope[start] == '[');
        const label_end = self.closer.items[start];
        if (label_end >= scope.len) return null;
        const url_start = label_end + 1;
        if (url_start >= scope.len or scope[url_start] != '(') return null;
        const url_end = self.closer.items[url_start];
        if (url_end >= scope.len) return null;
        return .{
            .label_start = start + 1,
            .label_end = label_end,
            .url = linkDestination(scope[url_start + 1 .. url_end]),
            .end = url_end + 1,
        };
    }
};

/// The destination of a link's `(...)` part: strips surrounding whitespace, the
/// `<...>` destination delimiters, and an optional trailing title, so that
/// `[label](url "title")` links to `url`. Anything after the destination that
/// is not a quoted or parenthesized title is left alone, so obfuscated URLs
/// still reach `linkUrlScheme` intact.
fn linkDestination(raw: []const u8) []const u8 {
    const trimmed = std.mem.trim(u8, raw, " \t");
    if (trimmed.len > 0 and trimmed[0] == '<') {
        if (std.mem.findScalar(u8, trimmed, '>')) |close| return trimmed[1..close];
    }
    var end: usize = 0;
    while (end < trimmed.len and trimmed[end] != ' ' and trimmed[end] != '\t') end += 1;
    if (end == trimmed.len) return trimmed;
    const title = std.mem.trim(u8, trimmed[end..], " \t");
    const is_title = title.len >= 2 and switch (title[0]) {
        '"' => title[title.len - 1] == '"',
        '\'' => title[title.len - 1] == '\'',
        '(' => title[title.len - 1] == ')',
        else => false,
    };
    return if (is_title) trimmed[0..end] else trimmed;
}

const Emphasis = struct { content_start: usize, content_end: usize, strong: bool, end: usize };

/// Parses `*em*`, `_em_`, `**strong**`, or `__strong__` starting at `start`.
/// Uses simplified CommonMark flanking rules so intraword underscores
/// (`snake_case`) are not treated as emphasis. Returns null on no match.
fn parseEmphasis(text: []const u8, start: usize) ?Emphasis {
    const delim = text[start];
    var run: usize = 0;
    while (start + run < text.len and text[start + run] == delim) run += 1;
    const strong = run >= 2;
    const marker_len: usize = if (strong) 2 else 1;
    const content_start = start + marker_len;
    if (content_start >= text.len) return null;
    // Opening delimiter must be left-flanking: not followed by whitespace.
    if (isSpace(text[content_start])) return null;
    // Intraword underscore: `_` is not an opener after an alphanumeric char.
    if (delim == '_' and start > 0 and isAsciiAlnum(text[start - 1])) return null;

    var i = content_start;
    while (i < text.len) {
        if (text[i] == delim) {
            var close: usize = 0;
            while (i + close < text.len and text[i + close] == delim) close += 1;
            if (close >= marker_len and i > content_start and !isSpace(text[i - 1])) {
                // Intraword underscore: `_` is not a closer before an alnum.
                const after = i + marker_len;
                if (!(delim == '_' and after < text.len and isAsciiAlnum(text[after]))) {
                    return .{
                        .content_start = content_start,
                        .content_end = i,
                        .strong = strong,
                        .end = i + marker_len,
                    };
                }
            }
            i += close;
        } else {
            i += 1;
        }
    }
    return null;
}

/// Writes the (HTML-escaped) href for a Markdown link URL, rewriting relative
/// links to other langref articles so they point at the generated pages.
fn writeLinkHref(rctx: *RenderCtx, url: []const u8) RenderError!void {
    const w = rctx.w;
    if (url.len == 0) return;

    // Only langref articles have sibling pages to resolve against; a doc
    // comment's URLs are written to be used as-is.
    if (rctx.doc_comment != null) {
        try reporting.writeEscapedHtml(w, url);
        return;
    }

    // Anchors, absolute paths, and URLs with a scheme pass through unchanged.
    // (`renderInline` links only URLs whose scheme is allowed.)
    if (url[0] == '#' or url[0] == '/' or linkUrlScheme(url) != .none) {
        try reporting.writeEscapedHtml(w, url);
        return;
    }

    var path = url;
    var anchor: []const u8 = "";
    if (std.mem.findScalar(u8, url, '#')) |hash| {
        path = url[0..hash];
        anchor = url[hash..]; // includes the '#'
    }
    if (std.mem.endsWith(u8, path, ".md")) path = path[0 .. path.len - ".md".len];

    if (path.len == 0) {
        // Same-page anchor (e.g. "#section" written as a bare fragment).
        try reporting.writeEscapedHtml(w, anchor);
        return;
    }

    // Resolve aliases (e.g. `conditionals` -> the `if-else` article).
    path = resolveSlugAlias(path);

    // Links to other articles are resolved relative to the current page via
    // `langref_base` (the path back to the `langref/` directory): empty on the
    // README landing page (served at `/langref/`), "../" on an article page
    // (served at `/langref/<slug>/`). A reference to another article is that
    // base plus its extensionless slug; the README is the `langref/` directory
    // itself ("./" when we are already in it, otherwise `langref_base`).
    //
    // Every target is a directory-index page (`<slug>/index.html`, a module's
    // `<Module>/index.html`, ...), so we emit a trailing slash. Without it the
    // link relies on the server redirecting the extensionless URL to its
    // slashed form before the browser resolves the *next* relative link: on
    // `/langref/statements` (no slash) a bare `../pattern-matching` resolves to
    // `/pattern-matching` (dropping `langref/`), whereas from the slashed
    // `/langref/statements/` it correctly lands on `/langref/pattern-matching`.
    // The README case already ends in a slash ("./" or `langref_base`).
    if (std.ascii.eqlIgnoreCase(path, "README")) {
        try reporting.writeEscapedHtml(w, if (rctx.langref_base.len == 0) "./" else rctx.langref_base);
    } else {
        try reporting.writeEscapedHtml(w, rctx.langref_base);
        try reporting.writeEscapedHtml(w, path);
        if (!std.mem.endsWith(u8, path, "/")) try reporting.writeEscapedHtml(w, "/");
    }
    try reporting.writeEscapedHtml(w, anchor);
}

const LinkUrlScheme = enum {
    /// A relative URL: a path, a `?query` or a `#fragment`.
    none,
    /// `http:`, `https:` or `mailto:`.
    allowed,
    /// Any other scheme, including the script-capable `javascript:`,
    /// `vbscript:` and `data:`.
    disallowed,
};

/// Classifies a link URL by the scheme a browser would find in it. Only
/// relative URLs and allowed schemes may be written into an `href`.
///
/// This follows the WHATWG URL parser, which is what decides the scheme of an
/// `href`: it strips leading C0 controls and spaces, removes ASCII tabs and
/// newlines anywhere, and then reads a scheme as an ASCII letter followed by
/// letters, digits, `+`, `-` or `.`, ending at a `:`. Anything else before the
/// first `:` makes the URL relative.
fn linkUrlScheme(url: []const u8) LinkUrlScheme {
    const allowed = [_][]const u8{ "http", "https", "mailto" };
    const longest_allowed = 6;

    var scheme_buf: [longest_allowed]u8 = undefined;
    var scheme_len: usize = 0;
    var started = false;
    for (url) |c| {
        if (!started and c <= 0x20) continue;
        if (c == '\t' or c == '\n' or c == '\r') continue;
        if (c == ':') {
            if (!started) return .none;
            if (scheme_len > longest_allowed) return .disallowed;
            for (allowed) |scheme| {
                if (std.ascii.eqlIgnoreCase(scheme_buf[0..scheme_len], scheme)) return .allowed;
            }
            return .disallowed;
        }
        const is_scheme_char = if (started)
            isAsciiAlnum(c) or c == '+' or c == '-' or c == '.'
        else
            std.ascii.isAlphabetic(c);
        if (!is_scheme_char) return .none;
        started = true;
        if (scheme_len < longest_allowed) scheme_buf[scheme_len] = c;
        scheme_len += 1;
    }
    return .none;
}

/// Maps a link's slug to another article's slug. Used where the langref refers
/// to a topic by a name that does not have its own page, so the link should
/// land on the page that actually covers it.
const SlugAlias = struct { from: []const u8, to: []const u8 };
const slug_aliases = [_]SlugAlias{
    // "Conditionals" is documented on the `if` / `else` page.
    .{ .from = "conditionals", .to = "if-else" },
};

fn resolveSlugAlias(slug: []const u8) []const u8 {
    for (slug_aliases) |alias| {
        if (std.ascii.eqlIgnoreCase(slug, alias.from)) return alias.to;
    }
    return slug;
}

/// Produces the plain-text content of an inline Markdown string (formatting
/// markers removed, link labels kept). Caller owns the returned slice.
///
/// Like `renderInline`, it walks link labels and emphasized runs in place
/// rather than recursing: `resume_stack` holds, for each enclosing construct,
/// where its content ends and where to continue after it.
fn plainText(gpa: Allocator, text: []const u8) Allocator.Error![]u8 {
    const Frame = struct { content_end: usize, resume_at: usize };
    var resume_stack = std.ArrayList(Frame).empty;
    defer resume_stack.deinit(gpa);
    var brackets: BracketMatches = .{};
    defer brackets.deinit(gpa);
    try brackets.compute(gpa, text);

    var out = std.ArrayList(u8).empty;
    errdefer out.deinit(gpa);
    var limit = text.len;
    var i: usize = 0;
    while (true) {
        if (i >= limit) {
            const frame = resume_stack.pop() orelse break;
            i = frame.resume_at;
            limit = if (resume_stack.getLastOrNull()) |outer| outer.content_end else text.len;
            continue;
        }
        const scope = text[0..limit];
        const c = scope[i];
        switch (c) {
            '\\' => {
                if (i + 1 < scope.len and isAsciiPunct(scope[i + 1])) {
                    try out.append(gpa, scope[i + 1]);
                    i += 2;
                } else {
                    try out.append(gpa, c);
                    i += 1;
                }
            },
            '`' => {
                if (parseCodeSpan(scope, i)) |span| {
                    try out.appendSlice(gpa, span.content);
                    i = span.end;
                } else {
                    try out.append(gpa, c);
                    i += 1;
                }
            },
            '[' => {
                if (brackets.parseLink(scope, i)) |link| {
                    try resume_stack.append(gpa, .{ .content_end = link.label_end, .resume_at = link.end });
                    i = link.label_start;
                    limit = link.label_end;
                } else {
                    try out.append(gpa, c);
                    i += 1;
                }
            },
            '*', '_' => {
                if (parseEmphasis(scope, i)) |emph| {
                    try resume_stack.append(gpa, .{ .content_end = emph.content_end, .resume_at = emph.end });
                    i = emph.content_start;
                    limit = emph.content_end;
                } else {
                    try out.append(gpa, c);
                    i += 1;
                }
            },
            else => {
                try out.append(gpa, c);
                i += 1;
            },
        }
    }
    return out.toOwnedSlice(gpa);
}

// Block predicates

fn isBlank(line: []const u8) bool {
    return std.mem.trim(u8, line, " \t").len == 0;
}

fn indentOf(line: []const u8) usize {
    var n: usize = 0;
    while (n < line.len and line[n] == ' ') n += 1;
    return n;
}

const Fence = struct { char: u8, count: usize };

fn fenceInfo(line: []const u8) ?Fence {
    const t = std.mem.trimStart(u8, line, " ");
    if (t.len < 3) return null;
    const ch = t[0];
    if (ch != '`' and ch != '~') return null;
    var count: usize = 0;
    while (count < t.len and t[count] == ch) count += 1;
    if (count < 3) return null;
    return .{ .char = ch, .count = count };
}

fn isFenceClose(line: []const u8, fence: Fence) bool {
    const t = std.mem.trim(u8, line, " ");
    if (t.len < fence.count) return false;
    for (t) |ch| {
        if (ch != fence.char) return false;
    }
    return true;
}

const Heading = struct { level: u8, text: []const u8, id: ?[]const u8 };

fn headingInfo(line: []const u8) ?Heading {
    var t = line;
    // Up to 3 leading spaces are allowed before the '#'s.
    var spaces: usize = 0;
    while (spaces < t.len and spaces < 4 and t[spaces] == ' ') spaces += 1;
    if (spaces > 3) return null;
    t = t[spaces..];

    var level: u8 = 0;
    while (level < t.len and t[level] == '#') level += 1;
    if (level == 0 or level > 6) return null;
    if (level >= t.len) return null; // "###" with nothing after is not a heading
    if (t[level] != ' ') return null;

    const attr = splitHeadingAttr(t[level + 1 ..]);
    return .{ .level = level, .text = attr.text, .id = attr.id };
}

fn isBlockquote(line: []const u8) bool {
    const t = std.mem.trimStart(u8, line, " ");
    return t.len > 0 and t[0] == '>';
}

fn isTableRow(line: []const u8) bool {
    if (isBlank(line)) return false;
    return std.mem.findScalar(u8, line, '|') != null;
}

/// A GitHub table delimiter row: only `|`, `-`, `:`, and spaces, with at least
/// one `-`.
fn isTableDelimiter(line: []const u8) bool {
    const t = std.mem.trim(u8, line, " \t");
    if (t.len == 0) return false;
    var seen_dash = false;
    for (t) |ch| {
        switch (ch) {
            '-' => seen_dash = true,
            '|', ':', ' ', '\t' => {},
            else => return false,
        }
    }
    return seen_dash;
}

const ListItem = struct { indent: usize, ordered: bool, content_start: usize };

fn listItemInfo(line: []const u8) ?ListItem {
    const indent = indentOf(line);
    const rest = line[indent..];
    if (rest.len < 2) return null;

    // Unordered: '-', '*', or '+' followed by a space.
    if ((rest[0] == '-' or rest[0] == '*' or rest[0] == '+') and rest[1] == ' ') {
        return .{ .indent = indent, .ordered = false, .content_start = indent + 2 };
    }

    // Ordered: one or more digits, then '.' or ')', then a space.
    var d: usize = 0;
    while (d < rest.len and isAsciiDigit(rest[d])) d += 1;
    if (d > 0 and d + 1 < rest.len and (rest[d] == '.' or rest[d] == ')') and rest[d + 1] == ' ') {
        return .{ .indent = indent, .ordered = true, .content_start = indent + d + 2 };
    }

    return null;
}

// Slugger (GitHub-compatible heading anchors)

/// Generates GitHub-style heading anchor slugs, appending `-1`, `-2`, … to
/// disambiguate repeated slugs within a single document.
pub const Slugger = struct {
    gpa: Allocator,
    occurrences: std.StringHashMapUnmanaged(u32) = .empty,

    pub fn init(gpa: Allocator) Slugger {
        return .{ .gpa = gpa };
    }

    pub fn deinit(self: *Slugger) void {
        var it = self.occurrences.keyIterator();
        while (it.next()) |key| {
            self.gpa.free(key.*);
        }
        self.occurrences.deinit(self.gpa);
    }

    /// Returns an owned slug for `plain`. Caller frees.
    fn makeSlug(self: *Slugger, plain: []const u8) Allocator.Error![]u8 {
        return self.makePrefixedSlug("", plain);
    }

    /// Returns an owned slug for `plain`, preceded by `prefix` and a `-` when
    /// `prefix` is non-empty. The prefix is used verbatim. Caller frees.
    fn makePrefixedSlug(self: *Slugger, prefix: []const u8, plain: []const u8) Allocator.Error![]u8 {
        const slug = try slugify(self.gpa, plain);
        const base = if (prefix.len == 0) slug else blk: {
            defer self.gpa.free(slug);
            break :blk try std.fmt.allocPrint(self.gpa, "{s}-{s}", .{ prefix, slug });
        };
        defer self.gpa.free(base);

        var result = try self.gpa.dupe(u8, base);
        errdefer self.gpa.free(result);

        while (self.occurrences.contains(result)) {
            const gop = try self.occurrences.getOrPut(self.gpa, base);
            if (!gop.found_existing) {
                // `base` should already be present once a collision occurs, but
                // guard against an unexpected state by seeding it.
                gop.key_ptr.* = try self.gpa.dupe(u8, base);
                gop.value_ptr.* = 0;
            }
            gop.value_ptr.* += 1;
            const count = gop.value_ptr.*;
            self.gpa.free(result);
            result = try std.fmt.allocPrint(self.gpa, "{s}-{d}", .{ base, count });
        }

        // Record `result` as seen (with a stable, owned key).
        const gop = try self.occurrences.getOrPut(self.gpa, result);
        if (!gop.found_existing) {
            gop.key_ptr.* = try self.gpa.dupe(u8, result);
            gop.value_ptr.* = 0;
        }

        return result;
    }

    /// Records an id as taken (an author-provided explicit id, or an id the
    /// page assigns to something other than a heading), so a later
    /// auto-generated slug that would match it gets disambiguated instead.
    pub fn reserve(self: *Slugger, id: []const u8) Allocator.Error!void {
        const gop = try self.occurrences.getOrPut(self.gpa, id);
        if (!gop.found_existing) {
            gop.key_ptr.* = try self.gpa.dupe(u8, id);
            gop.value_ptr.* = 0;
        }
    }
};

/// GitHub slug rules: lowercase ASCII, drop characters that are not letters,
/// digits, `-`, or `_`, and convert spaces to `-`. Non-ASCII bytes pass
/// through. Surrounding whitespace is trimmed first.
fn slugify(gpa: Allocator, plain: []const u8) Allocator.Error![]u8 {
    const trimmed = std.mem.trim(u8, plain, " \t\r\n");
    var out = std.ArrayList(u8).empty;
    errdefer out.deinit(gpa);
    for (trimmed) |ch| {
        if (ch >= 'A' and ch <= 'Z') {
            try out.append(gpa, ch - 'A' + 'a');
        } else if (isAsciiAlnum(ch) or ch == '-' or ch == '_') {
            try out.append(gpa, ch);
        } else if (ch == ' ' or ch == '\t') {
            try out.append(gpa, '-');
        } else if (ch >= 0x80) {
            try out.append(gpa, ch);
        }
        // else: drop punctuation
    }
    return out.toOwnedSlice(gpa);
}

// Small helpers

fn isSpace(c: u8) bool {
    return c == ' ' or c == '\t' or c == '\n' or c == '\r';
}

fn isAsciiDigit(c: u8) bool {
    return c >= '0' and c <= '9';
}

fn isAsciiAlnum(c: u8) bool {
    return (c >= 'a' and c <= 'z') or (c >= 'A' and c <= 'Z') or isAsciiDigit(c);
}

fn isAsciiPunct(c: u8) bool {
    return switch (c) {
        '!', '"', '#', '$', '%', '&', '\'', '(', ')', '*', '+', ',', '-', '.', '/', ':', ';', '<', '=', '>', '?', '@', '[', '\\', ']', '^', '_', '`', '{', '|', '}', '~' => true,
        else => false,
    };
}

// Tests

const testing = std.testing;

fn expectInline(gpa: Allocator, text: []const u8, expected: []const u8) (RenderError || error{TestExpectedEqual})!void {
    var aw = std.Io.Writer.Allocating.init(gpa);
    defer aw.deinit();
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();
    var rctx = RenderCtx{
        .w = &aw.writer,
        .gpa = gpa,
        .articles = &[_]Article{},
        .slugger = &slugger,
    };
    defer rctx.deinit();
    try renderInline(&rctx, text, text.ptr);
    try testing.expectEqualStrings(expected, aw.written());
}

fn renderInlineForTest(gpa: Allocator, text: []const u8) RenderError![]u8 {
    var aw = std.Io.Writer.Allocating.init(gpa);
    errdefer aw.deinit();
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();
    var rctx = RenderCtx{
        .w = &aw.writer,
        .gpa = gpa,
        .articles = &[_]Article{},
        .slugger = &slugger,
    };
    defer rctx.deinit();
    try renderInline(&rctx, text, text.ptr);
    return aw.toOwnedSlice();
}

fn expectBody(gpa: Allocator, article: *const Article, needle: []const u8) (RenderError || error{NeedleNotFound})!void {
    var aw = std.Io.Writer.Allocating.init(gpa);
    defer aw.deinit();
    try renderArticleBody(&aw.writer, gpa, &[_]Article{}, article, "", null);
    if (std.mem.find(u8, aw.written(), needle) == null) {
        std.debug.print("expected body to contain:\n{s}\n--- actual ---\n{s}\n", .{ needle, aw.written() });
        return error.NeedleNotFound;
    }
}

test "slugify follows GitHub rules" {
    const gpa = testing.allocator;

    const cases = [_]struct { in: []const u8, out: []const u8 }{
        .{ .in = "Effectful Functions", .out = "effectful-functions" },
        .{ .in = "if and else", .out = "if-and-else" },
        .{ .in = "and / or", .out = "and--or" },
        .{ .in = "Type Modules", .out = "type-modules" },
        .{ .in = "  Trailing  ", .out = "trailing" },
        .{ .in = "snake_case", .out = "snake_case" },
    };
    for (cases) |c| {
        const got = try slugify(gpa, c.in);
        defer gpa.free(got);
        try testing.expectEqualStrings(c.out, got);
    }
}

test "Slugger disambiguates repeated slugs" {
    const gpa = testing.allocator;
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();

    const a = try slugger.makeSlug("Heading");
    defer gpa.free(a);
    const b = try slugger.makeSlug("Heading");
    defer gpa.free(b);
    const c = try slugger.makeSlug("Heading");
    defer gpa.free(c);

    try testing.expectEqualStrings("heading", a);
    try testing.expectEqualStrings("heading-1", b);
    try testing.expectEqualStrings("heading-2", c);
}

test "renderInline emphasis, code, and escaping" {
    const gpa = testing.allocator;
    try expectInline(gpa, "_total_", "<em>total</em>");
    try expectInline(gpa, "**bold**", "<strong>bold</strong>");
    try expectInline(gpa, "`code`", "<code>code</code>");
    // Intraword underscores are not emphasis.
    try expectInline(gpa, "snake_case_name", "snake_case_name");
    // HTML is escaped.
    try expectInline(gpa, "a < b & c", "a &lt; b &amp; c");
    // Inline code is escaped, not interpreted.
    try expectInline(gpa, "`a -> b`", "<code>a -&gt; b</code>");
}

test "renderInline rewrites relative links and preserves external ones" {
    const gpa = testing.allocator;
    try expectInline(gpa, "[match](pattern-matching#match)", "<a href=\"pattern-matching/#match\">match</a>");
    try expectInline(gpa, "[v](types.md#nominal-types)", "<a href=\"types/#nominal-types\">v</a>");
    try expectInline(gpa, "[home](README.md)", "<a href=\"./\">home</a>");
    try expectInline(gpa, "[here](#values)", "<a href=\"#values\">here</a>");
    try expectInline(gpa, "[ext](https://roc-lang.org)", "<a href=\"https://roc-lang.org\">ext</a>");
    try expectInline(gpa, "[ext](https://roc-lang.org \"Home\")", "<a href=\"https://roc-lang.org\">ext</a>");
    try expectInline(gpa, "[v](types.md 'Types')", "<a href=\"types/\">v</a>");
    try expectInline(gpa, "[doc](<https://roc-lang.org/a b> \"Doc\")", "<a href=\"https://roc-lang.org/a b\">doc</a>");
}

test "headingInfo and listItemInfo" {
    try testing.expectEqual(@as(?u8, 2), if (headingInfo("## Hello")) |h| h.level else null);
    try testing.expectEqual(@as(?u8, 4), if (headingInfo("#### Deep")) |h| h.level else null);
    try testing.expect(headingInfo("#NoSpace") == null);
    try testing.expect(headingInfo("Just text") == null);

    try testing.expect(listItemInfo("- item") != null);
    try testing.expect(listItemInfo("  - nested").?.indent == 2);
    try testing.expect(listItemInfo("1. first").?.ordered);
    try testing.expect(listItemInfo("not a list") == null);
}

test "renderArticleBody produces titled, anchored output" {
    const gpa = testing.allocator;
    const md =
        "# Title\n\nHello _world_.\n\n## A Section\n\n- one\n- two\n";
    const article = Article{
        .slug = "demo",
        .title = "Title",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };
    try expectBody(gpa, &article, "<h1 class=\"module-name langref-title\">Title</h1>");
    try expectBody(gpa, &article, "<h2 id=\"a-section\"><a href=\"#a-section\" class=\"heading-link\">A Section</a></h2>");
    try expectBody(gpa, &article, "<em>world</em>");
    try expectBody(gpa, &article, "<li>one</li>");
    // The first H1 is rendered as the page title, not duplicated in the body.
    try expectBody(gpa, &article, "<section class=\"langref-article\">");
}

test "renderArticleBody resolves cross-article links against langref_base" {
    const gpa = testing.allocator;
    const md =
        "# T\n\nSee [values](expressions.md#value) and the [home](README.md).\n";
    const article = Article{
        .slug = "statements",
        .title = "T",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };

    // README landing page (served at `/langref/`): siblings are bare slugs and
    // the README self-link is the current directory.
    {
        var aw = std.Io.Writer.Allocating.init(gpa);
        defer aw.deinit();
        try renderArticleBody(&aw.writer, gpa, &[_]Article{}, &article, "", null);
        try testing.expect(std.mem.find(u8, aw.written(), "href=\"expressions/#value\"") != null);
        try testing.expect(std.mem.find(u8, aw.written(), "href=\"./\"") != null);
    }

    // Article page (served at `/langref/<slug>/`): siblings and the README both
    // live one level up, so links are prefixed with "../".
    {
        var aw = std.Io.Writer.Allocating.init(gpa);
        defer aw.deinit();
        try renderArticleBody(&aw.writer, gpa, &[_]Article{}, &article, "../", null);
        try testing.expect(std.mem.find(u8, aw.written(), "href=\"../expressions/#value\"") != null);
        try testing.expect(std.mem.find(u8, aw.written(), "href=\"../\"") != null);
    }
}

test "renderArticleBody honors explicit heading ids and hides the attribute" {
    const gpa = testing.allocator;
    const md =
        "# T\n\n## [Values](#values) {#values}\n\nbody\n";
    const article = Article{
        .slug = "t",
        .title = "T",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };
    // The explicit id is used verbatim...
    try expectBody(gpa, &article, "<h2 id=\"values\">");
    // ...and the `{#values}` attribute is not rendered as visible text.
    var aw = std.Io.Writer.Allocating.init(gpa);
    defer aw.deinit();
    try renderArticleBody(&aw.writer, gpa, &[_]Article{}, &article, "", null);
    try testing.expect(std.mem.find(u8, aw.written(), "{#values}") == null);
}

test "splitHeadingAttr parses and strips the id" {
    const a = splitHeadingAttr("Values {#custom-id}");
    try testing.expectEqualStrings("Values", a.text);
    try testing.expectEqualStrings("custom-id", a.id.?);

    // A brace group that is not a valid `{#id}` attribute stays literal.
    const b = splitHeadingAttr("Set {a, b}");
    try testing.expectEqualStrings("Set {a, b}", b.text);
    try testing.expect(b.id == null);
}

test "linkTargetSlug extracts article slugs" {
    try testing.expectEqualStrings("types", linkTargetSlug("types.md#nominal").?);
    try testing.expectEqualStrings("pattern-matching", linkTargetSlug("pattern-matching").?);
    try testing.expect(linkTargetSlug("#values") == null);
    try testing.expect(linkTargetSlug("https://x.org") == null);
}

test "conditionals links resolve to the if-else page" {
    const gpa = testing.allocator;
    try expectInline(gpa, "[c](conditionals.md)", "<a href=\"if-else/\">c</a>");
    try expectInline(gpa, "[if](conditionals.md#if)", "<a href=\"if-else/#if\">if</a>");
    try testing.expectEqualStrings("if-else", linkTargetSlug("conditionals.md#if").?);
}

test "renderArticleBody pads a short row out to the header's width" {
    const gpa = testing.allocator;
    const md =
        "# T\n\nA | B | C\n:-: | :-: | :-:\n0 |  |\n";
    const article = Article{
        .slug = "t",
        .title = "T",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };
    try expectBody(gpa, &article, "<tr><td>0</td><td></td><td></td></tr>");
}

test "renderArticleBody renders a pipe table" {
    const gpa = testing.allocator;
    const md =
        "# T\n\n| A | B |\n|---|---|\n| 1 | 2 |\n";
    const article = Article{
        .slug = "t",
        .title = "T",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };
    try expectBody(gpa, &article, "<thead><tr><th>A</th><th>B</th></tr></thead>");
    try expectBody(gpa, &article, "<td>1</td><td>2</td>");
}

/// Stands in for `render_html.zig`'s shorthand-ref hook: renders `[Label]` as
/// a bare link so the doc-comment tests can check that block constructs reach
/// the hook, without pulling in a whole `RenderContext`.
fn testShorthandRef(_: *const anyopaque, w: Writer, text: []const u8, start: usize, linked: bool) RenderError!?usize {
    const close = std.mem.findScalarPos(u8, text, start, ']') orelse return null;
    const label = text[start + 1 .. close];
    if (label.len == 0 or std.mem.findScalar(u8, label, ' ') != null) return null;
    if (linked) {
        try w.writeAll("<a href=\"#");
        try reporting.writeEscapedHtml(w, label);
        try w.writeAll("\">");
    }
    try w.writeAll("<code>");
    try reporting.writeEscapedHtml(w, label);
    try w.writeAll("</code>");
    if (linked) try w.writeAll("</a>");
    return close + 1;
}

fn renderDocCommentForTest(gpa: Allocator, doc: []const u8) Allocator.Error![]u8 {
    var aw = std.Io.Writer.Allocating.init(gpa);
    errdefer aw.deinit();
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();
    renderDocComment(&aw.writer, gpa, doc, "", .{
        .ctx = undefined, // testShorthandRef needs no context

        .render = testShorthandRef,
    }, &slugger, "List.map", null) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.WriteFailed => unreachable, // Allocating writer only fails on OOM
    };
    return aw.toOwnedSlice();
}

fn expectDocComment(gpa: Allocator, doc: []const u8, expected: []const u8) (Allocator.Error || error{TestUnexpectedResult})!void {
    const html = try renderDocCommentForTest(gpa, doc);
    defer gpa.free(html);
    testing.expect(std.mem.find(u8, html, expected) != null) catch |err| {
        std.debug.print("expected to find:\n{s}\nin:\n{s}\n", .{ expected, html });
        return err;
    };
}

test "renderDocComment converts ATX headings" {
    const gpa = testing.allocator;
    const doc =
        \\Run the given function on each item.
        \\
        \\## Performance Details
        \\
        \\It allocates once.
    ;
    try expectDocComment(gpa, doc, "<p>Run the given function on each item.</p>");
    // A doc comment's heading ids are scoped to the entry it documents, since
    // the same heading text recurs across a module's entries.
    try expectDocComment(gpa, doc, "<h2 id=\"List.map-performance-details\"><a href=\"#List.map-performance-details\" class=\"heading-link\">Performance Details</a></h2>");
    try expectDocComment(gpa, doc, "<p>It allocates once.</p>");

    // A level-1 heading is not swallowed as a title the way an article's is.
    try expectDocComment(gpa, "# Top\n\nbody\n", "<h1 id=\"List.map-top\"><a href=\"#List.map-top\" class=\"heading-link\">Top</a></h1>");
}

test "links inside a heading render as their label, since the heading is itself a link" {
    const gpa = testing.allocator;
    const md =
        "# T\n\n## See [records](records.md) Here\n";
    const article = Article{
        .slug = "t",
        .title = "T",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };
    try expectBody(gpa, &article, "<h2 id=\"see-records-here\"><a href=\"#see-records-here\" class=\"heading-link\">See records Here</a></h2>");
}

test "renderDocComment converts the rest of the Markdown block set" {
    const gpa = testing.allocator;
    try expectDocComment(gpa, "- one\n- two\n", "<ul>\n    <li>one</li>\n    <li>two</li>\n</ul>");
    try expectDocComment(gpa, "1. first\n", "<ol>\n    <li>first</li>\n</ol>");
    try expectDocComment(gpa, "> quoted\n", "<blockquote>\n<p>quoted</p>\n</blockquote>");
    try expectDocComment(gpa, "```roc\nList.len([1])\n```\n", "<pre><code>List.len([1])</code></pre>");
    try expectDocComment(gpa, "| A | B |\n|---|---|\n| 1 | 2 |\n", "<th>A</th><th>B</th>");
    try expectDocComment(gpa, "Uses _emphasis_ and `code`.\n", "<p>Uses <em>emphasis</em> and <code>code</code>.</p>");
    // Roc identifiers are full of underscores, and those are not emphasis.
    try expectDocComment(gpa, "Calls keep_if and drop_if.\n", "<p>Calls keep_if and drop_if.</p>");
}

test "renderDocComment passes link URLs through and hands brackets to the hook" {
    const gpa = testing.allocator;
    // Doc comments have no sibling articles to resolve against, so a URL is
    // written exactly as the author typed it.
    try expectDocComment(gpa, "See [the guide](tutorial.md#lists).\n", "<a href=\"tutorial.md#lists\">the guide</a>");

    // Shorthand refs reach the hook from inside every block construct, not
    // just paragraphs.
    // Inside a heading, which links to its own anchor, the hook renders the
    // label without a link of its own.
    try expectDocComment(gpa, "## See [List.keep_if]\n", "class=\"heading-link\">See <code>List.keep_if</code></a></h2>");
    try expectDocComment(gpa, "- see [Str.reserve]\n", "<li>see <a href=\"#Str.reserve\"><code>Str.reserve</code></a></li>");

    // A bracket the hook declines stays literal text.
    try expectDocComment(gpa, "An [unclosed bracket.\n", "<p>An [unclosed bracket.</p>");
}

// repro for https://github.com/roc-lang/roc/issues/13454
// A link whose URL uses a script-capable scheme (`javascript:`, `data:`,
// `vbscript:`, in any letter case) must never reach an `href`, in doc comments
// or langref articles; clicking such a link would run attacker-chosen script.
test "Markdown links never emit a script-capable URL scheme into href" {
    const gpa = testing.allocator;
    const urls = [_][]const u8{
        "javascript:alert(1)",
        "JavaScript:alert(1)",
        "javascript://%0aalert(1)",
        "data:text/html,<script>alert(1)</script>",
        "vbscript:msgbox(1)",
    };
    const forbidden = [_][]const u8{ "href=\"javascript:", "href=\"data:", "href=\"vbscript:" };

    for (urls) |url| {
        const doc = try std.fmt.allocPrint(gpa, "Click [here]({s}).\n", .{url});
        defer gpa.free(doc);

        const doc_html = try renderDocCommentForTest(gpa, doc);
        defer gpa.free(doc_html);
        const inline_html = try renderInlineForTest(gpa, doc);
        defer gpa.free(inline_html);

        for ([_][]const u8{ doc_html, inline_html }) |html| {
            const lower = try std.ascii.allocLowerString(gpa, html);
            defer gpa.free(lower);
            for (forbidden) |needle| {
                testing.expect(std.mem.find(u8, lower, needle) == null) catch |err| {
                    std.debug.print("unsafe href for URL {s}:\n{s}\n", .{ url, html });
                    return err;
                };
            }
        }
    }
}

test "a link with a disallowed URL scheme renders as its label alone" {
    const gpa = testing.allocator;
    try expectDocComment(gpa, "Click [here](javascript:alert(1)).\n", "<p>Click here.</p>");
    try expectDocComment(gpa, "Click [**here**](vbscript:x).\n", "<p>Click <strong>here</strong>.</p>");
    // Browsers ignore leading controls and spaces and drop tabs and newlines
    // anywhere before reading the scheme.
    try expectDocComment(gpa, "Click [here](\x01 java\tscript:alert(1)).\n", "<p>Click here.</p>");
    try expectInline(gpa, "[here](javascript://%0aalert(1))", "here");
    try expectInline(gpa, "[here](data:text/html,x)", "here");

    // Allowed schemes and relative URLs still link.
    try expectDocComment(gpa, "[a](https://roc-lang.org)\n", "<a href=\"https://roc-lang.org\">a</a>");
    try expectDocComment(gpa, "[a](HTTP://roc-lang.org)\n", "<a href=\"HTTP://roc-lang.org\">a</a>");
    try expectDocComment(gpa, "[a](mailto:x@y.z)\n", "<a href=\"mailto:x@y.z\">a</a>");
    try expectDocComment(gpa, "[a](docs/a:b)\n", "<a href=\"docs/a:b\">a</a>");
    try expectInline(gpa, "[a](https://roc-lang.org)", "<a href=\"https://roc-lang.org\">a</a>");
}

/// Writes each disallowed link a render reports to `out`, as `<line>: <url>`.
const CollectedLinks = struct {
    out: *std.Io.Writer,

    fn sink(self: *const CollectedLinks) DisallowedLinks {
        return .{ .ctx = self, .report = report };
    }

    fn report(ctx: *const anyopaque, url: []const u8, line: u32) Allocator.Error!void {
        const self: *const CollectedLinks = @ptrCast(@alignCast(ctx));
        self.out.print("{d}: {s}\n", .{ line, url }) catch return error.OutOfMemory; // an Allocating writer only fails on OOM
    }
};

test "a doc comment reports each disallowed link with the source line it starts on" {
    const gpa = testing.allocator;
    var reported = std.Io.Writer.Allocating.init(gpa);
    defer reported.deinit();
    const collected = CollectedLinks{ .out = &reported.writer };
    var slugger = Slugger.init(gpa);
    defer slugger.deinit();
    var html = std.Io.Writer.Allocating.init(gpa);
    defer html.deinit();

    const doc =
        \\A [fine](https://roc-lang.org) link and a [bad](javascript:a) one,
        \\then a soft-wrapped [second](vbscript:b) and [third](data:c).
        \\
        \\```
        \\[in code](javascript:not-a-link)
        \\```
        \\
        \\## A [heading](javascript:d)
        \\
        \\- item [e](javascript:e)
        \\
        \\> quoted [f](javascript:f)
        \\
        \\| a | b |
        \\| - | - |
        \\| [g](javascript:g) | `[h](javascript:h)` |
        \\
    ;
    try renderDocComment(&html.writer, gpa, doc, "", .{
        .ctx = undefined, // testShorthandRef needs no context
        .render = testShorthandRef,
    }, &slugger, "x", collected.sink());
    try testing.expectEqualStrings(
        \\0: javascript:a
        \\1: vbscript:b
        \\1: data:c
        \\7: javascript:d
        \\9: javascript:e
        \\11: javascript:f
        \\15: javascript:g
        \\
    , reported.written());
}

test "an article reports a disallowed link in its title heading once" {
    const gpa = testing.allocator;
    var reported = std.Io.Writer.Allocating.init(gpa);
    defer reported.deinit();
    const collected = CollectedLinks{ .out = &reported.writer };
    var html = std.Io.Writer.Allocating.init(gpa);
    defer html.deinit();

    const markdown =
        \\Intro line.
        \\
        \\# Title [t](javascript:t)
        \\
        \\Body [b](javascript:b).
        \\
    ;
    const article = Article{
        .slug = "a",
        .title = "Title [t](javascript:t)",
        .source_path = "a.md",
        .markdown = markdown,
        .is_index = false,
    };
    try renderArticleBody(&html.writer, gpa, &[_]Article{}, &article, "", collected.sink());
    try testing.expectEqualStrings(
        \\2: javascript:t
        \\4: javascript:b
        \\
    , reported.written());
    // The skipped title heading renders nothing into the page body.
    try testing.expect(std.mem.find(u8, html.written(), "<h1 id=") == null);
}

test "linkUrlScheme reads the scheme the way a browser does" {
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("types.md#nominal"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("#values"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("/Str"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("a/b:c"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("?q=a:b"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme("1http:x"));
    try testing.expectEqual(LinkUrlScheme.none, linkUrlScheme(":x"));
    try testing.expectEqual(LinkUrlScheme.allowed, linkUrlScheme("http://x"));
    try testing.expectEqual(LinkUrlScheme.allowed, linkUrlScheme("HttpS://x"));
    try testing.expectEqual(LinkUrlScheme.allowed, linkUrlScheme("mailto:a@b"));
    try testing.expectEqual(LinkUrlScheme.allowed, linkUrlScheme(" \x00ht\ttp:x"));
    try testing.expectEqual(LinkUrlScheme.disallowed, linkUrlScheme("javascript:x"));
    try testing.expectEqual(LinkUrlScheme.disallowed, linkUrlScheme("\x0bjava\nscript:x"));
    try testing.expectEqual(LinkUrlScheme.disallowed, linkUrlScheme("httpsx:x"));
    try testing.expectEqual(LinkUrlScheme.disallowed, linkUrlScheme("data:x"));
    try testing.expectEqual(LinkUrlScheme.disallowed, linkUrlScheme("x-y.z+w:x"));
}

test "renderDocComment nests lists and blockquotes" {
    const gpa = testing.allocator;
    try expectDocComment(
        gpa,
        "- a\n  - b\n    1. c\n  - d\n- e\n",
        "<ul>\n    <li>a\n<ul>\n    <li>b\n<ol>\n    <li>c</li>\n</ol>\n</li>\n    <li>d</li>\n</ul>\n</li>\n    <li>e</li>\n</ul>\n",
    );
    try expectDocComment(
        gpa,
        "> outer\n> > inner\n> back\n",
        "<blockquote>\n<p>outer</p>\n<blockquote>\n<p>inner</p>\n</blockquote>\n<p>back</p>\n</blockquote>\n",
    );
}

const DeepNestingTestError = RenderError || std.Thread.SpawnError || error{ TestUnexpectedResult, TestExpectedEqual };

/// Runs `func` on a thread whose stack is far too small for rendering that
/// recursed once per level of the deeply nested inputs below.
fn runOnSmallStack(comptime func: fn () DeepNestingTestError!void) DeepNestingTestError!void {
    const Runner = struct {
        fn run(result: *DeepNestingTestError!void) void {
            result.* = func();
        }
    };
    var result: DeepNestingTestError!void = {};
    const thread = try std.Thread.spawn(.{ .stack_size = 256 * 1024 }, Runner.run, .{&result});
    thread.join();
    return result;
}

const deep_nesting = 10_000;

fn renderDeeplyNestedBlockquotes() DeepNestingTestError!void {
    const gpa = testing.allocator;
    var doc = std.ArrayList(u8).empty;
    defer doc.deinit(gpa);
    try doc.appendNTimes(gpa, '>', deep_nesting);
    try doc.appendSlice(gpa, " deep\n");

    const html = try renderDocCommentForTest(gpa, doc.items);
    defer gpa.free(html);
    try testing.expectEqual(deep_nesting, std.mem.count(u8, html, "<blockquote>"));
    try testing.expectEqual(deep_nesting, std.mem.count(u8, html, "</blockquote>"));
    try testing.expect(std.mem.find(u8, html, "<p>deep</p>") != null);
}

fn renderDeeplyNestedLists() DeepNestingTestError!void {
    const gpa = testing.allocator;
    // Each level needs its own, deeper-indented line, so the input grows with
    // the square of the depth; a shallower nest still overflows recursion.
    const depth = 2_000;
    var doc = std.ArrayList(u8).empty;
    defer doc.deinit(gpa);
    for (0..depth) |level| {
        try doc.appendNTimes(gpa, ' ', level);
        try doc.appendSlice(gpa, "- x\n");
    }

    const html = try renderDocCommentForTest(gpa, doc.items);
    defer gpa.free(html);
    try testing.expectEqual(depth, std.mem.count(u8, html, "<ul>"));
    try testing.expectEqual(depth, std.mem.count(u8, html, "</ul>"));
    try testing.expectEqual(depth, std.mem.count(u8, html, "</li>"));
}

fn renderDeeplyNestedInlines() DeepNestingTestError!void {
    const gpa = testing.allocator;
    var doc = std.ArrayList(u8).empty;
    defer doc.deinit(gpa);
    try doc.appendNTimes(gpa, '[', deep_nesting);
    try doc.appendSlice(gpa, "x");
    for (0..deep_nesting) |_| try doc.appendSlice(gpa, "](u)");
    try doc.appendSlice(gpa, " and **y**");

    const html = try renderInlineForTest(gpa, doc.items);
    defer gpa.free(html);
    try testing.expectEqual(deep_nesting, std.mem.count(u8, html, "<a href=\"u/\">"));
    try testing.expectEqual(deep_nesting, std.mem.count(u8, html, "</a>"));
    try testing.expect(std.mem.find(u8, html, "<a href=\"u/\">x</a></a>") != null);
    try testing.expect(std.mem.endsWith(u8, html, "</a></a> and <strong>y</strong>"));

    const plain = try plainText(gpa, doc.items);
    defer gpa.free(plain);
    try testing.expectEqualStrings("x and y", plain);
}

test "deeply nested blockquotes render without exhausting the stack" {
    try runOnSmallStack(renderDeeplyNestedBlockquotes);
}

test "deeply nested lists render without exhausting the stack" {
    try runOnSmallStack(renderDeeplyNestedLists);
}

test "deeply nested links render without exhausting the stack" {
    try runOnSmallStack(renderDeeplyNestedInlines);
}

test "load skips hidden files, whose names would not be safe article slugs" {
    const gpa = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    for ([_][]const u8{ "README.md", "types.md", ".md", "..md", "...md", ".notes.md" }) |name| {
        try tmp.dir.writeFile(io, .{ .sub_path = name, .data = "# Title\n" });
    }
    const dir_path = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(dir_path);

    var langref = try load(gpa, io, dir_path);
    defer langref.deinit();
    try testing.expectEqual(@as(usize, 2), langref.articles.len);
    try testing.expectEqualStrings("README", langref.articles[0].slug);
    try testing.expectEqualStrings("types", langref.articles[1].slug);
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

// repro for https://github.com/roc-lang/roc/issues/13743
// Every h2–h6 section heading in a langref article must link to its own
// anchor, not only the ones the Markdown source wraps in `[…](#id)` by hand.
test "renderArticleBody links every section heading to its own anchor" {
    const gpa = testing.allocator;
    const md =
        "# Numbers\n\n" ++
        "## Number Literals\n\nbody\n\n" ++
        "### Type Suffixes\n\nbody\n\n" ++
        "#### Top-level `expect`\n\nbody\n\n" ++
        "##### Performance\n\nbody\n\n" ++
        "###### Deep Heading\n\nbody\n";
    const article = Article{
        .slug = "numbers",
        .title = "Numbers",
        .source_path = "",
        .markdown = md,
        .is_index = false,
    };

    var aw = std.Io.Writer.Allocating.init(gpa);
    defer aw.deinit();
    try renderArticleBody(&aw.writer, gpa, &[_]Article{}, &article, "", null);
    const html = aw.written();

    var headings_seen: usize = 0;
    var level: u8 = '2';
    while (level <= '6') : (level += 1) {
        const open = [_]u8{ '<', 'h', level };
        const close = [_]u8{ '<', '/', 'h', level, '>' };
        const start = std.mem.find(u8, html, &open) orelse {
            std.debug.print("no <h{c}> in:\n{s}\n", .{ level, html });
            return error.TestUnexpectedResult;
        };
        const end = start + (std.mem.find(u8, html[start..], &close) orelse return error.TestUnexpectedResult);
        const heading = html[start..end];

        const id_attr = "id=\"";
        const id_start = (std.mem.find(u8, heading, id_attr) orelse return error.TestUnexpectedResult) + id_attr.len;
        const id_len = std.mem.findScalar(u8, heading[id_start..], '"') orelse return error.TestUnexpectedResult;
        const id = heading[id_start..][0..id_len];

        const href = try std.fmt.allocPrint(gpa, "href=\"#{s}\"", .{id});
        defer gpa.free(href);
        if (std.mem.find(u8, heading, href) == null) {
            std.debug.print("heading is not a link to its own anchor (#{s}):\n{s}</h{c}>\n", .{ id, heading, level });
            return error.TestUnexpectedResult;
        }
        headings_seen += 1;
    }
    try testing.expectEqual(@as(usize, 5), headings_seen);
}

test "issue 13541: plain-text titles keep unmatched backticks and brackets" {
    const gpa = testing.allocator;
    const article = Article{
        .slug = "demo",
        .title = "A [ bracket, a ` tick",
        .source_path = "",
        .markdown = "",
        .is_index = false,
    };
    const plain = try titlePlainText(gpa, &article);
    defer gpa.free(plain);
    try testing.expectEqualStrings("A [ bracket, a ` tick", plain);
}

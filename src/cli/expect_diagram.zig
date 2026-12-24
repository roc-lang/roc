//! Failure diagrams for top-level `expect`s (design.md "Expect Failure
//! Diagrams").
//!
//! A failing diagrammed expect reports the rendering of every intermediate
//! value its final expression produced. `plan` joins that report with the
//! capture records canonicalization left in the module, and `render` draws
//! the expect's source with each value hanging below the token that names
//! it:
//!
//! ```text
//! expect (foo.bar().baz() > blah.etc()) != stuff
//!         |   |     |     | |    |      |  |
//!         |   |     3     | |    5      |  False
//!         |   [1, 2, 3]   | "hey"       False
//!         [3, 1, 2]       False
//! ```

const std = @import("std");
const base = @import("base");
const can = @import("can");
const parse = @import("parse");
const reporting = @import("reporting");

const Allocator = std.mem.Allocator;
const ModuleEnv = can.ModuleEnv;
const CIR = can.CIR;
const Region = base.Region;
const tokenize = parse.tokenize;
const displayWidth = reporting.source_region.displayWidth;

/// The columns a piece of a line too long for the output is indented past
/// the piece it continues.
const continuation_columns: usize = 4;
/// The least room a value gets, however far right its anchor is.
const min_value_columns: usize = 20;
/// The columns a tab in the expect's source occupies.
const tab_columns: usize = 4;

const not_evaluated_label = "(not evaluated)";
const err_here_label = "(returned Err here)";
const err_here_rest_label = "(returned Err here; rest not evaluated)";

/// One thing drawn under a source line.
pub const Item = struct {
    /// Where in the module's source the item hangs.
    offset: u32,
    /// The end of the source the item marks as not evaluated; `offset` for
    /// an item that marks none.
    span_end: u32,
    kind: Kind,
    /// What is written below the item: a value's rendering or a label.
    /// Empty for the later lines of a region that spans several.
    text: []const u8,

    pub const Kind = enum(u8) {
        /// A captured value, under `|`.
        value,
        /// Source that never ran, under `~`.
        unreached,
        /// The `?` whose `Err` ended the expect, under `^`.
        err_site,
    };
};

/// Everything `render` draws for one failed expect.
pub const Diagram = struct {
    /// The whole `expect` statement, whose lines are shown.
    statement: Region,
    /// The items, in source order, each within one source line.
    items: []Item,
    /// A sentence printed below the diagram, when the failure needs one.
    detail: ?[]const u8,

    pub fn deinit(self: Diagram, allocator: Allocator) void {
        for (self.items) |item| allocator.free(item.text);
        allocator.free(self.items);
        if (self.detail) |detail| allocator.free(detail);
    }

    pub fn clone(self: Diagram, allocator: Allocator) Allocator.Error!Diagram {
        var items = try std.ArrayList(Item).initCapacity(allocator, self.items.len);
        errdefer {
            for (items.items) |item| allocator.free(item.text);
            items.deinit(allocator);
        }
        for (self.items) |item| {
            var copy = item;
            copy.text = try allocator.dupe(u8, item.text);
            items.appendAssumeCapacity(copy);
        }
        const detail = if (self.detail) |detail| try allocator.dupe(u8, detail) else null;
        errdefer if (detail) |owned| allocator.free(owned);
        return .{ .statement = self.statement, .items = try items.toOwnedSlice(allocator), .detail = detail };
    }
};

/// Decode the text `Str.inspect` renders for a `List(Str)` into its
/// elements. Returns null when `text` is not such a rendering.
fn decodeStrList(allocator: Allocator, text: []const u8) Allocator.Error!?[][]u8 {
    var elements = std.ArrayList([]u8).empty;
    var owned = true;
    defer if (owned) {
        for (elements.items) |element| allocator.free(element);
        elements.deinit(allocator);
    };

    if (text.len < 2 or text[0] != '[' or text[text.len - 1] != ']') return null;
    var index: usize = 1;
    const end = text.len - 1;
    while (index < end) {
        if (elements.items.len != 0) {
            if (!std.mem.startsWith(u8, text[index..end], ", ")) return null;
            index += 2;
        }
        if (index >= end or text[index] != '"') return null;
        index += 1;
        var element = std.ArrayList(u8).empty;
        errdefer element.deinit(allocator);
        while (true) {
            if (index >= end) {
                element.deinit(allocator);
                return null;
            }
            const byte = text[index];
            index += 1;
            if (byte == '"') break;
            if (byte == '\\') {
                if (index >= end) {
                    element.deinit(allocator);
                    return null;
                }
                try element.append(allocator, text[index]);
                index += 1;
                continue;
            }
            try element.append(allocator, byte);
        }
        const finished = try element.toOwnedSlice(allocator);
        errdefer allocator.free(finished);
        try elements.append(allocator, finished);
    }
    owned = false;
    return try elements.toOwnedSlice(allocator);
}

/// The value inside a slot's rendering, or null for a slot never written.
fn slotValue(rendering: []const u8) ?[]const u8 {
    const opening = "Ok(";
    if (!std.mem.startsWith(u8, rendering, opening) or rendering[rendering.len - 1] != ')') return null;
    return rendering[opening.len .. rendering.len - 1];
}

/// A value's rendering as one line: control characters become the escapes
/// that would write them in Roc source.
fn appendOneLine(allocator: Allocator, out: *std.ArrayList(u8), text: []const u8) Allocator.Error!void {
    for (text) |byte| switch (byte) {
        '\n' => try out.appendSlice(allocator, "\\n"),
        '\r' => try out.appendSlice(allocator, "\\r"),
        '\t' => try out.appendSlice(allocator, "\\t"),
        0...8, 11, 12, 14...31, 127 => {
            var buf: [8]u8 = undefined;
            try out.appendSlice(allocator, std.fmt.bufPrint(&buf, "\\u({x})", .{byte}) catch unreachable); // "\u(" plus two hex digits plus ")" fits in 8 bytes
        },
        else => try out.append(allocator, byte),
    };
}

/// The end of `text`'s longest prefix of whole codepoints that occupies at
/// most `columns`.
fn prefixWithin(text: []const u8, columns: usize) usize {
    var index: usize = 0;
    var used: usize = 0;
    while (index < text.len) {
        const len = std.unicode.utf8ByteSequenceLength(text[index]) catch 1;
        const next = @min(text.len, index + len);
        const width = displayWidth(text[index..next]);
        if (used + width > columns) break;
        used += width;
        index = next;
    }
    return index;
}

/// Build the diagram of a failed top-level `expect`.
///
/// `failure_region` and `message` are what the failing `e_expect_err`
/// reported. Returns null when the failure is not a diagrammed one: the
/// expect captured nothing, or it failed before its final expression began.
pub fn plan(
    allocator: Allocator,
    env: *const ModuleEnv,
    expect_stmt: CIR.Statement.Idx,
    failure_region: Region,
    message: []const u8,
) Allocator.Error!?Diagram {
    const ExpectCapture = ModuleEnv.ExpectCapture;
    const raw_stmt = @backingInt(expect_stmt);
    const all_captures = env.expectCapturesOf(expect_stmt);

    // The failing site, and the final expression the diagram is about.
    var failing: ?ExpectCapture = null;
    var root: ?ExpectCapture = null;
    for (all_captures) |capture| {
        if (capture.expect_stmt != raw_stmt) continue;
        switch (capture.kindOf()) {
            .value, .region, .slot_decl => continue,
            .root_site => root = capture,
            .try_site => {},
        }
        const node_region = env.store.getExprRegion(@fromBackingInt(@intCast(capture.node_idx)));
        if (node_region.start.offset == failure_region.start.offset and node_region.end.offset == failure_region.end.offset) {
            failing = capture;
        }
    }
    const site = failing orelse return null;
    const final = root orelse return null;
    const site_kind = site.kindOf();
    // Only a `?` inside the final expression reports captures.
    std.debug.assert(site.region_start >= final.region_start and site.region_end <= final.region_end);

    const site_expr: CIR.Expr.Idx = @fromBackingInt(@intCast(site.node_idx));
    const snippet = env.getString(env.store.exprView(site_expr).e_expect_err.get(.snippet));
    const list_text = (try base.expect_err_message.rendering(allocator, message, snippet)) orelse return null;
    const renderings = (try decodeStrList(allocator, list_text)) orelse return null;
    defer {
        for (renderings) |rendering| allocator.free(rendering);
        allocator.free(renderings);
    }
    const slot_count: usize = site.slot;
    const expected_len = slot_count + @intFromBool(site_kind == .try_site);
    if (renderings.len != expected_len) return null;

    const source = env.common.getSourceAll();

    var items = std.ArrayList(Item).empty;
    errdefer {
        for (items.items) |item| allocator.free(item.text);
        items.deinit(allocator);
    }

    // Everything written after a failing `?` never ran.
    const ran_until: u32 = if (site_kind == .try_site) site.region_end else final.region_end;

    // Records are in node order: a region's record follows the records of
    // everything inside it. Walking them backwards meets each region before
    // its contents and after everything written after it, so a region lies
    // inside an unreached one exactly when it lies inside the last one found.
    var unreached_start: u32 = 0;
    var unreached_end: u32 = 0;
    var index = all_captures.len;
    while (index > 0) {
        index -= 1;
        const capture = all_captures[index];
        if (capture.expect_stmt != raw_stmt or capture.slot >= slot_count) continue;
        switch (capture.kindOf()) {
            .root_site, .try_site, .slot_decl => continue,
            .value => {
                const value = slotValue(renderings[capture.slot]) orelse continue;
                if (std.mem.eql(u8, value, "<function>")) continue;
                var text = std.ArrayList(u8).empty;
                errdefer text.deinit(allocator);
                try appendOneLine(allocator, &text, value);
                const owned_text = try text.toOwnedSlice(allocator);
                errdefer allocator.free(owned_text);
                try items.append(allocator, .{
                    .offset = capture.anchor_start,
                    .span_end = capture.anchor_start,
                    .kind = .value,
                    .text = owned_text,
                });
            },
            .region => {
                if (slotValue(renderings[capture.slot]) != null) continue;
                if (capture.region_start >= ran_until) continue;
                if (capture.region_start >= unreached_start and capture.region_end <= unreached_end) continue;
                unreached_start = capture.region_start;
                unreached_end = capture.region_end;
                try appendUnreached(allocator, &items, source, capture.region_start, capture.region_end, not_evaluated_label);
            },
        }
    }

    var detail: ?[]const u8 = null;
    errdefer if (detail) |owned| allocator.free(owned);
    if (site_kind == .try_site) {
        const rest_start = items.items.len;
        try appendUnreached(allocator, &items, source, site.region_end, final.region_end, "");
        const has_rest = items.items.len != rest_start;
        const label = try allocator.dupe(u8, if (has_rest) err_here_rest_label else err_here_label);
        errdefer allocator.free(label);
        try items.append(allocator, .{
            .offset = site.region_end - 1,
            .span_end = site.region_end - 1,
            .kind = .err_site,
            .text = label,
        });

        const prefix = try base.expect_err_message.prefix(allocator, snippet);
        defer allocator.free(prefix);
        detail = try std.mem.concat(allocator, u8, &.{ prefix, renderings[renderings.len - 1], base.expect_err_message.suffix });
    }

    std.mem.sort(Item, items.items, {}, struct {
        fn lessThan(_: void, a: Item, b: Item) bool {
            return a.offset < b.offset;
        }
    }.lessThan);

    const statement_region = env.store.getStatementRegion(expect_stmt);
    return .{ .statement = statement_region, .items = try items.toOwnedSlice(allocator), .detail = detail };
}

/// Mark `source[start..end]` as not evaluated: one item per source line it
/// covers, without a block's braces, a line's surrounding whitespace, or a
/// line of only closing delimiters. The first item carries `label`.
fn appendUnreached(
    allocator: Allocator,
    items: *std.ArrayList(Item),
    source: []const u8,
    region_start: u32,
    region_end: u32,
    label: []const u8,
) Allocator.Error!void {
    var start: usize = region_start;
    var end: usize = region_end;
    if (end > start + 1 and source[start] == '{' and source[end - 1] == '}') {
        start += 1;
        end -= 1;
    }
    var labeled = false;
    var line_start = start;
    while (line_start < end) {
        const line_end = if (std.mem.findScalarPos(u8, source[0..end], line_start, '\n')) |newline| newline else end;
        var piece_start = line_start;
        var piece_end = line_end;
        while (piece_start < piece_end and std.ascii.isWhitespace(source[piece_start])) piece_start += 1;
        while (piece_end > piece_start and std.ascii.isWhitespace(source[piece_end - 1])) piece_end -= 1;
        // A line holding only closing delimiters has no source of its own.
        const only_closers = std.mem.findNone(u8, source[piece_start..piece_end], "})] \t") == null;
        if (piece_start < piece_end and !only_closers) {
            const text = try allocator.dupe(u8, if (labeled) "" else label);
            errdefer allocator.free(text);
            try items.append(allocator, .{
                .offset = @intCast(piece_start),
                .span_end = @intCast(piece_end),
                .kind = .unreached,
                .text = text,
            });
            labeled = true;
        }
        line_start = line_end + 1;
    }
}

/// One item's place on its line: the column it hangs from, and the columns
/// its text occupies.
pub const Placement = struct {
    column: usize,
    width: usize,
};

/// One run of rows whose leftmost occupied column is `column`: the rows
/// after the previous step's `last_row`, through `last_row`.
const FrontierStep = struct {
    last_row: usize,
    column: usize,
};

/// Give each placement the first row, counted down from the line, where its
/// text fits: it may not touch the text or the connector of a placement to
/// its right. `placements` are in increasing column order with distinct
/// columns; `rows[i]` receives the row of `placements[i]`. Returns the
/// number of rows used.
///
/// Placements are taken right to left. Placing one at row `r` occupies its
/// column in every row through `r`, so the leftmost occupied column never
/// decreases going down the rows. `steps` holds that staircase with the
/// lowest rows last. A placement skips, and thereby covers, every step it
/// does not fit in, so each step is pushed and popped once.
pub fn assignRows(
    allocator: Allocator,
    placements: []const Placement,
    rows: []usize,
) Allocator.Error!usize {
    std.debug.assert(placements.len == rows.len);
    var steps = try std.ArrayList(FrontierStep).initCapacity(allocator, placements.len);
    defer steps.deinit(allocator);

    var row_count: usize = 0;
    var index = placements.len;
    while (index > 0) {
        index -= 1;
        const placement = placements[index];
        if (index + 1 < placements.len) std.debug.assert(placement.column < placements[index + 1].column);
        const needed = placement.column + placement.width + 1;

        var row: usize = 0;
        while (steps.items.len != 0) {
            const step = steps.items[steps.items.len - 1];
            if (step.column >= needed) {
                if (step.last_row == row) _ = steps.pop();
                break;
            }
            row = step.last_row + 1;
            _ = steps.pop();
        }
        steps.appendAssumeCapacity(.{ .last_row = row, .column = placement.column });
        rows[index] = row;
        row_count = @max(row_count, row + 1);
    }
    return row_count;
}

/// A document annotation for each token class the diagram colors.
fn annotationFor(category: tokenize.Token.Tag.HighlightCategory) ?reporting.Annotation {
    return switch (category) {
        .keyword => .keyword,
        .type => .type_variable,
        .field => .record_field,
        .tag => .tag_name,
        .number, .string => .literal,
        .operator => .binary_operator,
        .variable, .bracket, .punctuation, .default => null,
    };
}

/// One colored run of Roc source.
const Highlight = struct {
    start: usize,
    end: usize,
    annotation: reporting.Annotation,
};

/// The colored runs of `text`, read as Roc source, in order. Text between
/// runs is uncolored, except that a `#` there begins a comment.
fn highlight(allocator: Allocator, text: []const u8) Allocator.Error![]Highlight {
    var runs = std.ArrayList(Highlight).empty;
    errdefer runs.deinit(allocator);

    var env = try base.CommonEnv.init(allocator, text);
    defer env.deinit(allocator);
    var messages: [0]tokenize.Diagnostic = .{};
    var tokenizer = try tokenize.Tokenizer.init(&env, allocator, text, &messages);
    defer tokenizer.deinit(allocator);
    try tokenizer.tokenize(allocator);

    const tags = tokenizer.output.tokens.items(.tag);
    var covered: usize = 0;
    for (tags, 0..) |tag, token_index| {
        const region = tokenizer.output.resolve(token_index);
        const start: usize = @min(region.start.offset, text.len);
        const end: usize = @min(region.end.offset, text.len);
        if (start < covered or end <= start) continue;
        try appendCommentRuns(allocator, &runs, text, covered, start);
        if (annotationFor(tag.highlightCategory())) |annotation| {
            try runs.append(allocator, .{ .start = start, .end = end, .annotation = annotation });
        }
        covered = end;
    }
    try appendCommentRuns(allocator, &runs, text, covered, text.len);
    return try runs.toOwnedSlice(allocator);
}

/// Color the comments in `text[start..end]`, which holds no tokens.
fn appendCommentRuns(allocator: Allocator, runs: *std.ArrayList(Highlight), text: []const u8, start: usize, end: usize) Allocator.Error!void {
    var index = start;
    while (std.mem.findScalarPos(u8, text[0..end], index, '#')) |hash| {
        const line_end = std.mem.findScalarPos(u8, text[0..end], hash, '\n') orelse end;
        try runs.append(allocator, .{ .start = hash, .end = line_end, .annotation = .comment });
        index = line_end;
    }
}

/// Writes one output line, tracking the column reached.
const LineWriter = struct {
    document: *reporting.Document,
    column: usize = 0,

    fn padTo(self: *LineWriter, column: usize) Allocator.Error!void {
        if (column > self.column) {
            try self.document.addSpace(@intCast(column - self.column));
            self.column = column;
        }
    }

    fn write(self: *LineWriter, text: []const u8, annotation: ?reporting.Annotation) Allocator.Error!void {
        if (text.len == 0) return;
        if (annotation) |known| try self.document.addAnnotated(text, known) else try self.document.addText(text);
        self.column += displayWidth(text);
    }

    /// Write `text[start..end]` colored by `runs`, whose offsets index
    /// `text`. Tabs are written as the columns they occupy.
    fn writeHighlighted(self: *LineWriter, allocator: Allocator, text: []const u8, runs: []const Highlight, start: usize, end: usize) Allocator.Error!void {
        var expanded = std.ArrayList(u8).empty;
        defer expanded.deinit(allocator);

        var index = start;
        for (runs) |run| {
            if (run.end <= index) continue;
            if (run.start >= end) break;
            const run_start = @max(run.start, index);
            const run_end = @min(run.end, end);
            try self.writeExpanded(allocator, &expanded, text[index..run_start], null);
            try self.writeExpanded(allocator, &expanded, text[run_start..run_end], run.annotation);
            index = run_end;
        }
        try self.writeExpanded(allocator, &expanded, text[index..end], null);
    }

    fn writeExpanded(self: *LineWriter, allocator: Allocator, expanded: *std.ArrayList(u8), text: []const u8, annotation: ?reporting.Annotation) Allocator.Error!void {
        if (std.mem.findScalar(u8, text, '\t') == null) return self.write(text, annotation);
        expanded.clearRetainingCapacity();
        for (text) |byte| {
            if (byte == '\t') try expanded.appendNTimes(allocator, ' ', tab_columns) else try expanded.append(allocator, byte);
        }
        try self.write(expanded.items, annotation);
    }

    fn endLine(self: *LineWriter) Allocator.Error!void {
        try self.document.addLineBreak();
        self.column = 0;
    }
};

/// The columns `text` occupies, with each tab `tab_columns` wide.
fn sourceColumns(text: []const u8) usize {
    const tabs = std.mem.count(u8, text, "\t");
    return displayWidth(text) - tabs + tabs * tab_columns;
}

/// The columns of whitespace `line` begins with.
fn indentColumns(line: []const u8) ?usize {
    var columns: usize = 0;
    for (line) |byte| switch (byte) {
        ' ' => columns += 1,
        '\t' => columns += tab_columns,
        '\r' => {},
        else => return columns,
    };
    return null;
}

/// A place a line too long for the output may be broken: the offset of the
/// token the next piece begins with, and how readily the line breaks there.
/// A line breaks at its lowest `rank`s first.
const Break = struct {
    offset: usize,
    rank: u32,
};

/// The ranks within one bracket depth, loosest binding first.
const BreakClass = enum(u32) {
    comma,
    pipe,
    logical,
    comparison,
    default_value,
    additive,
    multiplicative,
    chain,

    const count: u32 = @intCast(std.enums.values(BreakClass).len);
};

/// How a token changes the bracket depth, and how readily a line breaks
/// before it.
const TokenBreak = struct {
    depth: enum { opens, closes, same },
    class: ?BreakClass,
};

fn tokenBreak(tag: tokenize.Token.Tag) TokenBreak {
    return switch (tag) {
        .OpPizza,
        => .{ .depth = .same, .class = .pipe },
        .OpAnd,
        .OpOr,
        => .{ .depth = .same, .class = .logical },
        .OpNotEquals,
        .OpGreaterThanOrEq,
        .OpGreaterThan,
        .OpLessThanOrEq,
        .OpLessThan,
        .OpEquals,
        => .{ .depth = .same, .class = .comparison },
        .OpDoubleQuestion,
        => .{ .depth = .same, .class = .default_value },
        .OpPlus,
        .OpBinaryMinus,
        => .{ .depth = .same, .class = .additive },
        .OpStar,
        .OpDoubleSlash,
        .OpSlash,
        .OpPercent,
        .OpCaret,
        => .{ .depth = .same, .class = .multiplicative },
        .DotLowerIdent,
        .NoSpaceDotLowerIdent,
        .DotQuestionLowerIdent,
        .NoSpaceDotQuestionLowerIdent,
        => .{ .depth = .same, .class = .chain },
        .OpenRound,
        .NoSpaceOpenRound,
        .OpenSquare,
        .OpenCurly,
        .OpenStringInterpolation,
        => .{ .depth = .opens, .class = null },
        .CloseRound,
        .CloseSquare,
        .CloseCurly,
        .CloseStringInterpolation,
        => .{ .depth = .closes, .class = null },
        .EndOfFile,
        .Float,
        .StringStart,
        .StringEnd,
        .MultilineStringStart,
        .StringPart,
        .MalformedStringPart,
        .SingleQuote,
        .MalformedSingleQuote,
        .Int,
        .MalformedNumberBadSuffix,
        .MalformedNumberUnicodeSuffix,
        .MalformedNumberNoDigits,
        .MalformedNumberNoExponentDigits,
        .MalformedNumberMisplacedSeparator,
        .MalformedInvalidUnicodeEscapeSequence,
        .MalformedInvalidEscapeSequence,
        .UpperIdent,
        .LowerIdent,
        .MalformedUnicodeIdent,
        .Underscore,
        .DotInt,
        .NoSpaceDotInt,
        .DotUpperIdent,
        .NoSpaceDotUpperIdent,
        .MalformedDotUnicodeIdent,
        .MalformedNoSpaceDotUnicodeIdent,
        .MalformedDotQuestionUnicodeIdent,
        .MalformedNoSpaceDotQuestionUnicodeIdent,
        .NamedUnderscore,
        .MalformedNamedUnderscoreUnicode,
        .OpaqueName,
        .MalformedOpaqueNameUnicode,
        .MalformedOpaqueNameWithoutName,
        .OpAssign,
        .OpUnaryMinus,
        .OpBang,
        .OpAmpersand,
        .OpQuestion,
        .OpBar,
        .OpBackArrow,
        .OpDoubleDotLessThan,
        .OpDoubleDotEquals,
        .OpColonEqual,
        .OpDoubleColon,
        .NoSpaceOpQuestion,
        .Comma,
        .Dot,
        .DoubleDot,
        .TripleDot,
        .DotStar,
        .OpColon,
        .OpArrow,
        .OpFatArrow,
        .OpBackslash,
        .KwApp,
        .KwAs,
        .KwCrash,
        .KwDbg,
        .KwElse,
        .KwExpect,
        .KwExpectBang,
        .KwExposes,
        .KwExposing,
        .KwFor,
        .KwForBang,
        .KwGenerates,
        .KwHas,
        .KwHosted,
        .KwIf,
        .KwImplements,
        .KwImport,
        .KwImports,
        .KwIn,
        .KwInterface,
        .KwMatch,
        .KwModule,
        .KwPackage,
        .KwPackages,
        .KwPlatform,
        .KwProvides,
        .KwRequires,
        .KwReturn,
        .KwTargets,
        .KwVar,
        .KwWhere,
        .KwWhile,
        .KwWith,
        .KwBreak,
        .MalformedUnknownToken,
        => .{ .depth = .same, .class = null },
    };
}

/// Every place `text`, read as Roc source, may be broken, in order.
fn findBreaks(allocator: Allocator, text: []const u8) Allocator.Error![]Break {
    var breaks = std.ArrayList(Break).empty;
    errdefer breaks.deinit(allocator);

    var env = try base.CommonEnv.init(allocator, text);
    defer env.deinit(allocator);
    var messages: [0]tokenize.Diagnostic = .{};
    var tokenizer = try tokenize.Tokenizer.init(&env, allocator, text, &messages);
    defer tokenizer.deinit(allocator);
    try tokenizer.tokenize(allocator);

    const tags = tokenizer.output.tokens.items(.tag);
    var depth: u32 = 0;
    var after_comma = false;
    var previous: ?tokenize.Token.Tag = null;
    // Between the bars of a lambda's parameters, which stay on one line.
    var in_params = false;
    var previous_end: usize = 0;
    for (tags, 0..) |tag, token_index| {
        const region = tokenizer.output.resolve(token_index);
        const offset: usize = @min(region.start.offset, text.len);
        // A bar that opens no parameters, like a pattern alternative's,
        // affects only its own line.
        if (std.mem.findScalar(u8, text[@min(previous_end, offset)..offset], '\n') != null) in_params = false;
        previous_end = @min(region.end.offset, text.len);
        if (tag == .OpBar) in_params = !in_params;
        const token = tokenBreak(tag);
        if (token.depth == .closes) depth -|= 1;
        if (after_comma and !in_params) {
            try breaks.append(allocator, .{ .offset = offset, .rank = depth * BreakClass.count + @backingInt(BreakClass.comma) });
        } else if (token.class) |class| {
            // The name after a module's dot stays with the module.
            if (class != .chain or previous != .UpperIdent) {
                try breaks.append(allocator, .{ .offset = offset, .rank = depth * BreakClass.count + @backingInt(class) });
            }
        }
        after_comma = tag == .Comma;
        if (token.depth == .opens) depth += 1;
        previous = tag;
    }
    return try breaks.toOwnedSlice(allocator);
}

/// One output line of source: `text[start..end]`, drawn from `column`.
const Piece = struct {
    start: usize,
    end: usize,
    column: usize,
};

/// Divides source lines too long for the output into pieces that fit.
const Splitter = struct {
    allocator: Allocator,
    text: []const u8,
    breaks: []const Break,
    width: usize,
    /// The column the line's own text begins at.
    indent: usize,
    pieces: *std.ArrayList(Piece),

    fn fits(self: *const Splitter, start: usize, end: usize, column: usize) bool {
        return column + sourceColumns(std.mem.trimEnd(u8, self.text[start..end], " \t\r")) <= self.width;
    }

    /// Append the pieces of `text[start..end]`, drawn from `column`. A piece
    /// that continues it is indented `level + 1` steps past the line.
    ///
    /// Text that does not fit is broken at every one of its loosest breaks,
    /// and each part that still does not fit is broken the same way, so the
    /// pieces show the expression's structure. Text with no break is one
    /// piece however long it is.
    fn split(self: *Splitter, start: usize, end: usize, column: usize, level: usize) Allocator.Error!void {
        if (self.fits(start, end, column)) return self.pieces.append(self.allocator, .{ .start = start, .end = end, .column = column });

        var content = start;
        while (content < end and (self.text[content] == ' ' or self.text[content] == '\t')) content += 1;

        // The breaks strictly inside the text.
        var first_break: usize = std.sort.upperBound(Break, self.breaks, content, struct {
            fn order(offset: usize, item: Break) std.math.Order {
                return std.math.order(offset, item.offset);
            }
        }.order);
        var loosest: u32 = std.math.maxInt(u32);
        var break_end = first_break;
        while (break_end < self.breaks.len and self.breaks[break_end].offset < end) : (break_end += 1) {
            loosest = @min(loosest, self.breaks[break_end].rank);
        }
        if (loosest == std.math.maxInt(u32)) return self.pieces.append(self.allocator, .{ .start = start, .end = end, .column = column });

        const continuation = self.indent + continuation_columns * (level + 1);

        // A chain's first step stays with what it is called on when the two
        // fit together.
        if (loosest % BreakClass.count == @backingInt(BreakClass.chain)) {
            var first_step = first_break;
            while (self.breaks[first_step].rank != loosest) first_step += 1;
            var second_step = first_step + 1;
            while (second_step < break_end and self.breaks[second_step].rank != loosest) second_step += 1;
            if (second_step < break_end and self.fits(start, self.breaks[second_step].offset, column)) first_break = first_step + 1;
        }

        var part_start = start;
        var part_column = column;
        for (self.breaks[first_break..break_end]) |candidate| {
            if (candidate.rank != loosest) continue;
            try self.split(part_start, candidate.offset, part_column, level + 1);
            part_start = candidate.offset;
            part_column = continuation;
        }
        try self.split(part_start, end, part_column, level + 1);
    }
};

/// Draw `diagram` over `source`, the source of the module its expect is in,
/// for output `width` columns wide.
pub fn render(
    allocator: Allocator,
    document: *reporting.Document,
    source: []const u8,
    diagram: Diagram,
    width: usize,
) Allocator.Error!void {
    // The whole lines the statement covers.
    var first = @min(diagram.statement.start.offset, source.len);
    while (first > 0 and source[first - 1] != '\n') first -= 1;
    var last = @min(@max(diagram.statement.end.offset, first), source.len);
    while (last < source.len and source[last] != '\n') last += 1;
    const shown = source[first..last];

    const runs = try highlight(allocator, shown);
    defer allocator.free(runs);

    // Every line loses the indentation they all share.
    var common_indent: usize = std.math.maxInt(usize);
    var lines = std.mem.splitScalar(u8, shown, '\n');
    while (lines.next()) |line| {
        if (indentColumns(line)) |columns| common_indent = @min(common_indent, columns);
    }
    if (common_indent == std.math.maxInt(usize)) common_indent = 0;

    // The breaks are only needed once a line is too long.
    var breaks: ?[]Break = null;
    defer if (breaks) |found| allocator.free(found);

    var pieces = std.ArrayList(Piece).empty;
    defer pieces.deinit(allocator);
    var piece_items = std.ArrayList(Item).empty;
    defer piece_items.deinit(allocator);
    var placements = std.ArrayList(Placement).empty;
    defer placements.deinit(allocator);
    var rows = std.ArrayList(usize).empty;
    defer rows.deinit(allocator);
    var texts = std.ArrayList([]const u8).empty;
    defer {
        for (texts.items) |text| allocator.free(text);
        texts.deinit(allocator);
    }

    var writer = LineWriter{ .document = document };
    var next_item: usize = 0;
    var line_start: usize = 0;
    while (line_start <= shown.len) {
        const line_end = std.mem.findScalarPos(u8, shown, line_start, '\n') orelse shown.len;
        const line = std.mem.trimEnd(u8, shown[line_start..line_end], "\r");
        const line_text_end = line_start + line.len;

        // The source line, without the shared indentation.
        var skipped_columns: usize = 0;
        var text_start = line_start;
        while (text_start < line_text_end and skipped_columns < common_indent) : (text_start += 1) {
            skipped_columns += if (shown[text_start] == '\t') tab_columns else 1;
        }
        const line_column = skipped_columns -| common_indent;

        pieces.clearRetainingCapacity();
        if (line_column + sourceColumns(shown[text_start..line_text_end]) <= width) {
            try pieces.append(allocator, .{ .start = text_start, .end = line_text_end, .column = line_column });
        } else {
            if (breaks == null) breaks = try findBreaks(allocator, shown);
            var splitter = Splitter{
                .allocator = allocator,
                .text = shown,
                .breaks = breaks.?,
                .width = width,
                .indent = (indentColumns(line) orelse common_indent) - common_indent,
                .pieces = &pieces,
            };
            try splitter.split(text_start, line_text_end, line_column, 0);
        }

        // Source that never ran and continues past the piece it began in.
        var unreached_until: usize = 0;
        for (pieces.items, 0..) |piece, piece_index| {
            const is_last_piece = piece_index + 1 == pieces.items.len;
            const piece_text_end = piece.start + std.mem.trimEnd(u8, shown[piece.start..piece.end], " \t\r").len;

            try writer.padTo(piece.column);
            try writer.writeHighlighted(allocator, shown, runs, piece.start, piece_text_end);
            try writer.endLine();

            // The items hanging from this piece.
            piece_items.clearRetainingCapacity();
            if (unreached_until > piece.start) {
                try piece_items.append(allocator, .{
                    .offset = @intCast(piece.start + first),
                    .span_end = @intCast(unreached_until + first),
                    .kind = .unreached,
                    .text = "",
                });
            }
            while (next_item < diagram.items.len) : (next_item += 1) {
                const item = diagram.items[next_item];
                const item_offset = item.offset - first;
                if (if (is_last_piece) item_offset > line_end else item_offset >= piece.end) break;
                try piece_items.append(allocator, item);
            }
            unreached_until = 0;
            for (piece_items.items) |item| {
                if (item.kind == .unreached and item.span_end - first > piece.end and !is_last_piece) unreached_until = item.span_end - first;
            }
            const line_items = piece_items.items;
            if (line_items.len == 0) continue;

            placements.clearRetainingCapacity();
            for (texts.items) |text| allocator.free(text);
            texts.clearRetainingCapacity();
            try rows.resize(allocator, line_items.len);

            // One walk over the piece maps every item's offset to its column.
            var column: usize = piece.column;
            var walked = piece.start;
            for (line_items) |item| {
                const item_offset = @max(walked, @min(item.offset - first, piece_text_end));
                column += sourceColumns(shown[walked..item_offset]);
                walked = item_offset;

                const room = @max(min_value_columns, width -| column);
                const text = if (displayWidth(item.text) > room) truncated: {
                    const kept = prefixWithin(item.text, room - 1);
                    break :truncated try std.mem.concat(allocator, u8, &.{ item.text[0..kept], "…" });
                } else try allocator.dupe(u8, item.text);
                errdefer allocator.free(text);
                try texts.append(allocator, text);
                try placements.append(allocator, .{ .column = column, .width = displayWidth(text) });
            }

            // An item with nothing to write, a later line of a region, takes
            // no row.
            var placed = std.ArrayList(Placement).empty;
            defer placed.deinit(allocator);
            var placed_rows = std.ArrayList(usize).empty;
            defer placed_rows.deinit(allocator);
            for (placements.items, texts.items) |placement, text| {
                if (text.len != 0) try placed.append(allocator, placement);
            }
            try placed_rows.resize(allocator, placed.items.len);
            const row_count = try assignRows(allocator, placed.items, placed_rows.items);
            var placed_index: usize = 0;
            for (texts.items, rows.items) |text, *row| {
                if (text.len == 0) {
                    row.* = 0;
                    continue;
                }
                row.* = placed_rows.items[placed_index];
                placed_index += 1;
            }

            // The connector row, directly under the source.
            for (line_items, placements.items) |item, placement| {
                try writer.padTo(placement.column);
                switch (item.kind) {
                    .value => try writer.write("|", .dimmed),
                    .err_site => try writer.write("^", .error_highlight),
                    .unreached => {
                        const span_start = @min(item.offset - first, piece_text_end);
                        const span_end = @min(item.span_end - first, piece_text_end);
                        const span_columns = @max(1, sourceColumns(shown[span_start..span_end]));
                        var remaining = span_columns;
                        const tildes: [64]u8 = @splat('~');
                        while (remaining > 0) {
                            const chunk = @min(remaining, tildes.len);
                            try writer.write(tildes[0..chunk], .dimmed);
                            remaining -= chunk;
                        }
                    },
                }
            }
            try writer.endLine();

            // The value rows.
            for (0..row_count) |row| {
                for (line_items, placements.items, texts.items, rows.items) |item, placement, text, item_row| {
                    if (text.len == 0 or item_row < row) continue;
                    try writer.padTo(placement.column);
                    if (item_row > row) {
                        try writer.write("|", .dimmed);
                        continue;
                    }
                    switch (item.kind) {
                        .unreached, .err_site => try writer.write(text, .dimmed),
                        .value => {
                            const value_runs = try highlight(allocator, text);
                            defer allocator.free(value_runs);
                            try writer.writeHighlighted(allocator, text, value_runs, 0, text.len);
                        },
                    }
                }
                try writer.endLine();
            }

            // Values are set off from the source that follows them, except
            // from a line that begins by closing what the values are inside.
            if (row_count != 0) {
                const following = if (!is_last_piece)
                    shown[pieces.items[piece_index + 1].start..pieces.items[piece_index + 1].end]
                else if (line_end != shown.len)
                    shown[line_end + 1 .. std.mem.findScalarPos(u8, shown, line_end + 1, '\n') orelse shown.len]
                else
                    "";
                const next = std.mem.trimStart(u8, following, " \t\r");
                if (next.len != 0 and std.mem.findScalar(u8, "})]", next[0]) == null) try writer.endLine();
            }
        }

        if (line_end == shown.len) break;
        line_start = line_end + 1;
    }
}

test "assignRows packs values under their anchors" {
    const allocator = std.testing.allocator;
    // expect (foo.bar().baz() > blah.etc()) != stuff
    const placements = [_]Placement{
        .{ .column = 8, .width = 9 },
        .{ .column = 12, .width = 9 },
        .{ .column = 18, .width = 1 },
        .{ .column = 24, .width = 5 },
        .{ .column = 26, .width = 5 },
        .{ .column = 31, .width = 1 },
        .{ .column = 38, .width = 5 },
        .{ .column = 41, .width = 5 },
    };
    var rows: [placements.len]usize = undefined;
    const row_count = try assignRows(allocator, &placements, &rows);
    try std.testing.expectEqual(@as(usize, 3), row_count);
    try std.testing.expectEqualSlices(usize, &.{ 2, 1, 0, 2, 1, 0, 1, 0 }, &rows);
}

test "assignRows never overlaps and uses the first row that fits" {
    const allocator = std.testing.allocator;
    var prng = std.Random.DefaultPrng.init(0x5eed);
    const random = prng.random();

    var placements = std.ArrayList(Placement).empty;
    defer placements.deinit(allocator);
    var rows = std.ArrayList(usize).empty;
    defer rows.deinit(allocator);

    for (0..2000) |_| {
        placements.clearRetainingCapacity();
        var column: usize = random.uintLessThan(usize, 4);
        const count = random.uintLessThan(usize, 24);
        for (0..count) |_| {
            try placements.append(allocator, .{ .column = column, .width = 1 + random.uintLessThan(usize, 12) });
            column += 1 + random.uintLessThan(usize, 9);
        }
        try rows.resize(allocator, placements.items.len);
        const row_count = try assignRows(allocator, placements.items, rows.items);

        // Whether `row` is free for placement `index`, given every placement
        // to its right.
        for (placements.items, rows.items, 0..) |placement, row, index| {
            try std.testing.expect(row < row_count or placements.items.len == 0);
            var candidate: usize = 0;
            while (true) : (candidate += 1) {
                var fits = true;
                for (placements.items[index + 1 ..], rows.items[index + 1 ..]) |right, right_row| {
                    // `right` occupies its column in every row through its own.
                    if (right_row >= candidate and right.column < placement.column + placement.width + 1) fits = false;
                }
                if (fits) break;
            }
            try std.testing.expectEqual(candidate, row);
        }
    }
}

test "decodeStrList inverts Str.inspect of a List(Str)" {
    const allocator = std.testing.allocator;
    const decoded = (try decodeStrList(allocator, "[\"Ok(\\\"a, b\\\")\", \"Err({})\", \"Ok(\\\\)\"]")).?;
    defer {
        for (decoded) |element| allocator.free(element);
        allocator.free(decoded);
    }
    try std.testing.expectEqual(@as(usize, 3), decoded.len);
    try std.testing.expectEqualStrings("Ok(\"a, b\")", decoded[0]);
    try std.testing.expectEqualStrings("Err({})", decoded[1]);
    try std.testing.expectEqualStrings("Ok(\\)", decoded[2]);

    const empty = (try decodeStrList(allocator, "[]")).?;
    defer allocator.free(empty);
    try std.testing.expectEqual(@as(usize, 0), empty.len);
    try std.testing.expectEqual(@as(?[][]u8, null), try decodeStrList(allocator, "[\"unterminated]"));
}

fn expectRendered(source: []const u8, statement_start: u32, width: usize, items: []const Item, expected: []const u8) (Allocator.Error || error{ WriteFailed, TestUnexpectedResult, TestExpectedEqual })!void {
    const allocator = std.testing.allocator;
    var report = try reporting.Report.init(allocator, "Fail", "", .runtime_error, .build);
    defer report.deinit();
    try report.setFilePosition("Test.roc", .{ .line = 1, .column = 1 });

    const owned_items = try allocator.alloc(Item, items.len);
    defer allocator.free(owned_items);
    @memcpy(owned_items, items);
    try report.document.startAnnotation(.code_block);
    try render(allocator, &report.document, source, .{
        .statement = .{ .start = .{ .offset = statement_start }, .end = .{ .offset = @intCast(source.len) } },
        .items = owned_items,
        .detail = null,
    }, width);
    try report.document.endAnnotation();

    var writer = std.Io.Writer.Allocating.init(allocator);
    defer writer.deinit();
    try reporting.renderReportToPlain(&report, &writer.writer, reporting.ReportingConfig.initMarkdown());
    const written = writer.written();
    const body_start = (std.mem.find(u8, written, "\n\n") orelse return error.TestUnexpectedResult) + 2;
    try std.testing.expectEqualStrings(expected, std.mem.trimEnd(u8, written[body_start..], "\n"));
}

test "render hangs each value under its anchor" {
    const source = "expect foo.len() == count";
    try expectRendered(source, 0, 100, &.{
        .{ .offset = 7, .span_end = 7, .kind = .value, .text = "[3, 1, 2]" },
        .{ .offset = 11, .span_end = 11, .kind = .value, .text = "3" },
        .{ .offset = 17, .span_end = 17, .kind = .value, .text = "False" },
        .{ .offset = 20, .span_end = 20, .kind = .value, .text = "2" },
    },
        \\expect foo.len() == count
        \\       |   |     |  |
        \\       |   3     |  2
        \\       [3, 1, 2] False
    );
}

test "render diagrams each line, dedented, and marks what never ran" {
    const source = "x = 1\n\nexpect\n\t\tfoo\n\t\tand bar(1)\n";
    try expectRendered(source[0 .. source.len - 1], 7, 100, &.{
        .{ .offset = 16, .span_end = 16, .kind = .value, .text = "False" },
        .{ .offset = 22, .span_end = 22, .kind = .value, .text = "False" },
        .{ .offset = 26, .span_end = 32, .kind = .unreached, .text = not_evaluated_label },
    },
        \\expect
        \\        foo
        \\        |
        \\        False
        \\
        \\        and bar(1)
        \\        |   ~~~~~~
        \\        |   (not evaluated)
        \\        False
    );
}

test "render breaks a line too long for the output at its loosest breaks" {
    const source = "expect nums.map(f).concat(other).len() == size(nums, 1) + 2";
    try expectRendered(source, 0, 30, &.{
        .{ .offset = 7, .span_end = 7, .kind = .value, .text = "[1]" },
        .{ .offset = 12, .span_end = 12, .kind = .value, .text = "[2]" },
        .{ .offset = 19, .span_end = 19, .kind = .value, .text = "[2, 3]" },
        .{ .offset = 26, .span_end = 26, .kind = .value, .text = "[3]" },
        .{ .offset = 33, .span_end = 33, .kind = .value, .text = "2" },
        .{ .offset = 39, .span_end = 39, .kind = .value, .text = "False" },
        .{ .offset = 42, .span_end = 42, .kind = .value, .text = "1" },
        .{ .offset = 56, .span_end = 56, .kind = .value, .text = "3" },
    },
        \\expect nums.map(f)
        \\       |    |
        \\       [1]  [2]
        \\
        \\        .concat(other)
        \\         |      |
        \\         [2, 3] [3]
        \\
        \\        .len()
        \\         |
        \\         2
        \\
        \\    == size(nums, 1) + 2
        \\    |  |             |
        \\    |  1             3
        \\    False
    );
}

test "render keeps a lambda's parameters together" {
    const source = "expect items.walk(0, |total, item| total + item) == 10";
    try expectRendered(source, 0, 30, &.{
        .{ .offset = 13, .span_end = 13, .kind = .value, .text = "6" },
        .{ .offset = 49, .span_end = 49, .kind = .value, .text = "False" },
    },
        \\expect items
        \\        .walk(0, |total, item| total
        \\         |
        \\         6
        \\
        \\            + item)
        \\    == 10
        \\    |
        \\    False
    );
}

test "render carries source that never ran across the pieces of a line" {
    const source = "expect first_check(a) and second_check(b) and third_check(c)";
    try expectRendered(source, 0, 30, &.{
        .{ .offset = 7, .span_end = 7, .kind = .value, .text = "False" },
        .{ .offset = 26, .span_end = 60, .kind = .unreached, .text = "(not evaluated)" },
    },
        \\expect first_check(a)
        \\       |
        \\       False
        \\
        \\    and second_check(b)
        \\        ~~~~~~~~~~~~~~~
        \\        (not evaluated)
        \\
        \\    and third_check(c)
        \\    ~~~~~~~~~~~~~~~~~~
    );
}

test "render cuts a long value short and never wraps a row" {
    const source = "expect a == b";
    const long = "012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789";
    try expectRendered(source, 0, 100, &.{
        .{ .offset = 7, .span_end = 7, .kind = .value, .text = long },
        .{ .offset = 9, .span_end = 9, .kind = .value, .text = "False" },
    },
        \\expect a == b
        \\       | |
        \\       | False
        \\       01234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901…
    );
}

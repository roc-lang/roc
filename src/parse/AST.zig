//!
//! This file implements the Intermediate Representation (IR) for Roc's parser.
//!
//! The IR provides a structured, tree-based representation of Roc source code after parsing
//!
//! The design uses an arena-based memory allocation strategy with a "multi-list" approach where nodes
//! are stored in a flat list but cross-referenced via indices rather than pointers. This improves
//! memory locality and efficiency.
//!
//! The implementation includes comprehensive facilities for building, manipulating, and traversing
//! the IR, as well as converting it to S-expressions for debugging and visualization.

const std = @import("std");
const testing = std.testing;
const base = @import("base");
const reporting = @import("reporting");

const NodeStore = @import("NodeStore.zig");
pub const DeclIndex = @import("DeclIndex.zig");
const NumericLiteral = @import("NumericLiteral.zig");
pub const Token = tokenize.Token;
const TokenizedBuffer = tokenize.TokenizedBuffer;
const SExprTree = base.SExprTree;
const Allocator = std.mem.Allocator;
const CommonEnv = base.CommonEnv;
const tokenize = @import("tokenize.zig");

pub const tokensToHtml = @import("HTML.zig").tokensToHtml;

const AST = @This();

/// The allocator used for internal allocations (tokens, nodes, diagnostics).
/// Also used to free the AST struct itself in deinit().
gpa: Allocator,

env: *CommonEnv,
tokens: TokenizedBuffer,
store: NodeStore,
decl_index: DeclIndex,
root_node_idx: u32 = 0,
/// Parser-owned function result context, indexed by AST node.
redundant_returns: std.DynamicBitSetUnmanaged = .{},
tokenize_diagnostics: std.ArrayList(tokenize.Diagnostic),
parse_diagnostics: std.ArrayList(AST.Diagnostic),
/// Tokenization failure independent of stored diagnostic capacity.
tokenize_had_errors: bool = false,
/// Explicit tokenizer fact; carriage-return normalization is the sole migration.
tokenize_has_non_carriage_return_errors: bool = false,
/// Source policy rejection forbids compilation of even independent roots.
source_rejected: bool = false,

/// Calculate whether this region is - or will be - multiline
pub fn regionIsMultiline(self: *AST, region: TokenizedRegion) bool {
    if (region.start >= region.end) return false;

    const start_region = self.tokens.resolve(region.start);
    const end_region = self.tokens.resolve(region.end - 1);

    const source_start = start_region.start.offset;
    const source_end = end_region.end.offset;

    const source = self.env.source[source_start..source_end];
    if (std.mem.findScalar(u8, source, '\n') != null) return true;
    if (std.mem.findScalar(u8, source, '\r') == null) return false;

    // A carriage return outside comments is discarded as whitespace by the
    // formatter, whereas a '#' comment terminated by '\r' emits a newline.
    // Check '\r' only inside inter-token trivia gaps after a '#' opener.
    var tok = region.start;
    while (tok < region.end - 1) : (tok += 1) {
        const gap_start = self.tokens.resolve(tok).end.offset;
        const gap_end = self.tokens.resolve(tok + 1).start.offset;
        if (gap_start > gap_end) base.invariant("tokens in a trivia gap are out of order", .{});

        const gap = self.env.source[gap_start..gap_end];
        for (gap, 0..) |c, i| {
            if (c == '#') {
                if (std.mem.findScalar(u8, gap[i + 1 ..], '\r') != null) {
                    return true;
                }
                break;
            }
        }
    }

    return false;
}

/// Returns whether this AST has any diagnostic errors.
pub fn hasErrors(self: *const AST) bool {
    return self.source_rejected or self.tokenize_had_errors or self.tokenize_diagnostics.items.len > 0 or self.parse_diagnostics.items.len > 0;
}

/// Returns diagnostic position information for the given region.
pub fn calcRegionInfo(self: *AST, region: TokenizedRegion, line_starts: []const u32) base.RegionInfo {
    const start = self.tokens.resolve(region.start);
    const end = self.tokens.resolve(region.end);
    const info = base.RegionInfo.position(self.env.source, line_starts, start.start.offset, end.end.offset) catch {
        // std.debug.panic("failed to calculate position info for region {?}, start: {}, end: {}", .{ region, start, end });
        return .{
            .start_line_idx = 0,
            .start_col_idx = 0,
            .end_line_idx = 0,
            .end_col_idx = 0,
        };
    };

    return info;
}

/// Begin an S-expression node named `name` that carries `region`'s position info.
pub fn beginSexprNodeAt(self: *const AST, env: *const CommonEnv, tree: *SExprTree, name: []const u8, region: TokenizedRegion) std.mem.Allocator.Error!SExprTree.NodeBegin {
    const begin = try tree.beginNamedNode(name);
    try self.appendRegionInfoToSexprTree(env, tree, region);
    return begin;
}

/// Append region information to an S-expression node for diagnostics
pub fn appendRegionInfoToSexprTree(self: *const AST, env: *const CommonEnv, tree: *SExprTree, region: TokenizedRegion) std.mem.Allocator.Error!void {
    const start = self.tokens.resolve(region.start);
    const region_end_idx = if (region.end > 0) region.end - 1 else region.end;
    const end = self.tokens.resolve(region_end_idx);
    const info: base.RegionInfo = base.RegionInfo.position(self.env.source, env.line_starts.items(), start.start.offset, end.end.offset) catch .{
        .start_line_idx = 0,
        .start_col_idx = 0,
        .end_line_idx = 0,
        .end_col_idx = 0,
    };
    try tree.pushBytesRange(start.start.offset, end.end.offset, info);
}

/// Frees all internal allocations AND the AST struct itself.
/// This follows the Zig std pattern (see std/Build/Watch.zig) where
/// deinit() includes gpa.destroy(self) for always-heap-allocated types.
pub fn deinit(self: *AST) void {
    const gpa = self.gpa;

    self.tokens.deinit(gpa);
    self.store.deinit();
    self.decl_index.deinit();
    self.redundant_returns.deinit(gpa);
    self.tokenize_diagnostics.deinit(gpa);
    self.parse_diagnostics.deinit(gpa);

    gpa.destroy(self);
}

/// One parse-stage diagnostic reduced to everything its report renders from:
/// which stage reported it, its tag, the byte region it points at, and—for a
/// parser diagnostic—the tag of the token found there. Every other input a
/// report needs is the module's own `CommonEnv`, so a consumer that holds this
/// record and the env renders the identical report without the AST.
pub const ResolvedDiagnostic = struct {
    stage: Stage,
    /// `@backingInt` of `tokenize.Diagnostic.Tag` or `AST.Diagnostic.Tag`,
    /// selected by `stage`.
    tag: u16,
    /// `@backingInt` of the `Token.Tag` at the diagnostic's first token.
    /// Unused by a tokenizer diagnostic, which records `.EndOfFile`.
    token_tag: u16,
    region: base.Region,
    /// End offset of the diagnostic's first token, which starts at
    /// `region.start`. Equal to `region.start` when the region holds no
    /// token, and for a tokenizer diagnostic.
    token_end: u32,

    /// Which parse stage produced a diagnostic.
    pub const Stage = enum(u8) { tokenize, parse };
};

/// Reduce a tokenizer diagnostic to its rendering inputs.
pub fn resolveTokenizeDiagnostic(_: *AST, diagnostic: tokenize.Diagnostic) ResolvedDiagnostic {
    return .{
        .stage = .tokenize,
        .tag = @backingInt(diagnostic.tag),
        .token_tag = @backingInt(Token.Tag.EndOfFile),
        .region = diagnostic.region,
        .token_end = diagnostic.region.start.offset,
    };
}

/// Reduce a parser diagnostic to its rendering inputs.
pub fn resolveParseDiagnostic(self: *AST, diagnostic: Diagnostic) ResolvedDiagnostic {
    const raw_region = self.tokenizedRegionToRegion(diagnostic.region);
    const source_len = self.env.source.len;
    const has_first_token = diagnostic.region.start < self.tokens.tokens.len;
    const token_tag: Token.Tag = if (has_first_token)
        self.tokens.tokens.items(.tag)[@intCast(diagnostic.region.start)]
    else
        .EndOfFile;
    const region_start = @min(raw_region.start.offset, source_len);
    const region_end = @min(@max(raw_region.end.offset, raw_region.start.offset), source_len);
    const first_token_end = if (has_first_token)
        self.tokens.resolve(@intCast(diagnostic.region.start)).end.offset
    else
        region_start;

    return .{
        .stage = .parse,
        .tag = @backingInt(diagnostic.tag),
        .token_tag = @backingInt(token_tag),
        .region = .{
            .start = .{ .offset = region_start },
            .end = .{ .offset = region_end },
        },
        .token_end = std.math.clamp(first_token_end, region_start, region_end),
    };
}

/// Render a resolved parse-stage diagnostic against the module environment it
/// was produced from.
pub fn resolvedDiagnosticToReport(
    resolved: ResolvedDiagnostic,
    env: *const CommonEnv,
    allocator: std.mem.Allocator,
    filename: []const u8,
) Allocator.Error!reporting.Report {
    return switch (resolved.stage) {
        .tokenize => tokenizeReport(@fromBackingInt(@intCast(resolved.tag)), resolved.region, env, allocator, filename),
        .parse => parseReport(
            .{
                .env = env,
                .tag = @fromBackingInt(@intCast(resolved.tag)),
                .token_tag = @fromBackingInt(@intCast(resolved.token_tag)),
                .allocator = allocator,
                .filename = filename,
                .region = resolved.region,
                .token_end = resolved.token_end,
            },
        ),
    };
}

/// Convert a tokenize diagnostic to a Report for rendering
pub fn tokenizeDiagnosticToReport(self: *const AST, diagnostic: tokenize.Diagnostic, allocator: std.mem.Allocator, filename: ?[]const u8) Allocator.Error!reporting.Report {
    return tokenizeReport(diagnostic.tag, diagnostic.region, self.env, allocator, filename);
}

fn tokenizeReport(
    tag: tokenize.Diagnostic.Tag,
    region: base.Region,
    source_env: *const CommonEnv,
    allocator: std.mem.Allocator,
    filename: ?[]const u8,
) Allocator.Error!reporting.Report {
    const diagnostic = tokenize.Diagnostic{ .tag = tag, .region = region };
    const title = switch (diagnostic.tag) {
        .MisplacedCarriageReturn => "Misplaced Carriage Return",
        .AsciiControl => "ASCII Control Character",
        .LeadingZero => "Leading Zero",
        .UppercaseBase => "Uppercase Base",
        .InvalidUnicodeEscapeSequence => "Invalid Unicode Escape Sequence",
        .InvalidEscapeSequence => "Invalid Escape Sequence",
        .UnclosedString => "Unclosed String",
        .NonPrintableUnicodeInStrLiteral => "Nonprintable Unicode in String Literal",
        .InvalidUtf8InSource => "Invalid UTF-8",
        .BidiControlInSource => "Bidirectional Control in Source",
        .TooManyTokenizationErrors => "Additional Tokenization Errors",
        .Utf8ByteOrderMark => "UTF-8 Byte Order Mark",
        .DollarInMiddleOfIdentifier => "Stray Dollar Sign",
        .SingleQuoteTooLong => "Single Quote Too Long",
        .SingleQuoteEmpty => "Single Quote Empty",
        .SingleQuoteUnclosed => "Unclosed Single Quote",
    };

    var bidi_body: [512]u8 = undefined;
    const body = switch (diagnostic.tag) {
        .BidiControlInSource => blk: {
            const control = base.bidi.at(source_env.source[region.start.offset..]).?;
            break :blk std.fmt.bufPrint(&bidi_body, "Literal U+{X:0>4} ({s}) can make source appear different from what Roc executes. Use \\u({X:0>4}) in a literal, or remove the control from source text.", .{ control.codepoint, control.name, control.codepoint }) catch unreachable; // bidi_body fits the fixed text plus the longest bidi control name (under 30 bytes)
        },
        .TooManyTokenizationErrors => "Additional tokenization errors were omitted because the diagnostic limit was reached.",
        .MisplacedCarriageReturn => "Carriage return characters (\\r) are not allowed in Roc source code.",
        .AsciiControl => "ASCII control characters are not allowed in Roc source code.",
        .LeadingZero => "Numbers cannot have leading zeros.",
        .UppercaseBase => "Number base prefixes must be lowercase (0x, 0o, 0b).",
        .InvalidUnicodeEscapeSequence => "This Unicode escape sequence is not valid.",
        .InvalidEscapeSequence => "This escape sequence is not recognized.",
        .UnclosedString => "This string is missing a closing quote.",
        .NonPrintableUnicodeInStrLiteral => "Non-printable Unicode characters are not allowed in string-like literals.",
        .InvalidUtf8InSource => "Invalid UTF-8 encoding found in source code. Roc source files must be valid UTF-8.",
        .Utf8ByteOrderMark => "This file starts with a UTF-8 byte order mark (BOM), an invisible encoding marker. Roc source files must use UTF-8 without a BOM. Remove the BOM or save the file as UTF-8 without BOM in your editor.",
        .DollarInMiddleOfIdentifier => "Dollar sign ($) is only allowed at the very beginning of a name, not in the middle or at the end.",
        .SingleQuoteTooLong, .SingleQuoteEmpty => "Single-quoted literals must contain exactly one valid UTF-8 codepoint.",
        .SingleQuoteUnclosed => "This single-quoted literal is missing a closing quote.",
    };

    var report = try reporting.Report.init(allocator, title, body, .runtime_error, .source);

    // Add the region information from the diagnostic if valid
    if (diagnostic.region.start.offset < diagnostic.region.end.offset and
        diagnostic.region.end.offset <= source_env.source.len)
    {
        var env = source_env.*;
        const owns_line_starts = env.line_starts.items().len == 0;
        if (owns_line_starts) env.line_starts = try @TypeOf(env.line_starts).initCapacity(allocator, 0);
        defer if (owns_line_starts) env.line_starts.deinit(allocator);
        if (owns_line_starts) {
            try env.calcLineStarts(allocator);
        }

        // Convert region to RegionInfo
        const region_info = base.RegionInfo.position(
            source_env.source,
            env.line_starts.items(),
            diagnostic.region.start.offset,
            diagnostic.region.end.offset,
        ) catch {
            // If we can't calculate region info, just return the report without source context
            return report;
        };

        // Add source region to the report
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            filename,
            source_env.source,
            env.line_starts.items(),
        );
    }

    return report;
}

/// Convert TokenizedRegion to base.Region for error reporting
pub fn tokenizedRegionToRegion(self: *const AST, tokenized_region: TokenizedRegion) base.Region {
    const token_count: u32 = @intCast(self.tokens.tokens.len);

    // Ensure both start and end are within bounds
    const safe_start_idx = if (tokenized_region.start >= token_count)
        token_count - 1
    else
        tokenized_region.start;

    const safe_end_idx = if (tokenized_region.end > token_count)
        token_count
    else
        tokenized_region.end;

    // Ensure end is at least start to prevent invalid regions
    const final_end_idx = if (safe_end_idx < safe_start_idx)
        safe_start_idx + 1
    else
        safe_end_idx;

    const start_region = self.tokens.resolve(safe_start_idx);
    // A span of no tokens, such as a missing expression at the end of the
    // file, is the empty region where its first token would start.
    if (final_end_idx <= safe_start_idx) return .{ .start = start_region.start, .end = start_region.start };
    const end_region = self.tokens.resolve(final_end_idx - 1);
    return .{
        .start = start_region.start,
        .end = end_region.end,
    };
}

const ParseReportContext = struct {
    env: *const CommonEnv,
    tag: Diagnostic.Tag,
    token_tag: Token.Tag,
    allocator: Allocator,
    filename: []const u8,
    region: base.Region,
    /// End offset of the diagnostic's first token; see `ResolvedDiagnostic.token_end`.
    token_end: u32,

    /// The source text of the diagnostic's first token.
    fn tokenText(self: ParseReportContext) []const u8 {
        if (self.region.start.offset < self.token_end and self.token_end <= self.env.source.len) {
            return self.env.source[self.region.start.offset..self.token_end];
        }
        return "";
    }

    fn tokenTag(self: ParseReportContext) Token.Tag {
        return self.token_tag;
    }
};

const ParseReportOptions = struct {
    example: ?[]const u8 = null,
    show_token_note: bool = true,
};

fn finishParseReport(ctx: ParseReportContext, report: *reporting.Report) Allocator.Error!reporting.Report {
    if (ctx.region.start.offset <= ctx.region.end.offset and ctx.region.end.offset <= ctx.env.source.len) {
        const region_info = base.RegionInfo.position(ctx.env.source, ctx.env.line_starts.items(), ctx.region.start.offset, ctx.region.end.offset) catch {
            return report.*;
        };

        try report.document.addLineBreaks(2);

        const owned_filename = try report.addOwnedString(ctx.filename);
        try report.addSourceContext(region_info, owned_filename, ctx.env.source, ctx.env.line_starts.items());
    }

    return report.*;
}

fn addTokenNote(ctx: ParseReportContext, report: *reporting.Report) Allocator.Error!void {
    const token_text = ctx.tokenText();

    if (token_text.len == 0 or ctx.tokenTag() == .EndOfFile) {
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("I reached the end of the file before this construct was complete.");
        return;
    }

    const token_tag = ctx.tokenTag();
    if (token_tag == .UpperIdent or token_tag == .DotUpperIdent or token_tag == .NoSpaceDotUpperIdent) {
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("Names that start with uppercase letters are used for tags, type names, and module names in Roc.");
    } else if (token_tag == .LowerIdent or token_tag == .DotLowerIdent or token_tag == .NoSpaceDotLowerIdent) {
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("Names that start with lowercase letters are value names or record field names, depending on the surrounding syntax.");
    } else if (token_tag == .KwAs or
        token_tag == .KwCrash or
        token_tag == .KwDbg or
        token_tag == .KwElse or
        token_tag == .KwExpect or
        token_tag == .KwExpectBang or
        token_tag == .KwExposing or
        token_tag == .KwFor or
        token_tag == .KwForBang or
        token_tag == .KwIf or
        token_tag == .KwImport or
        token_tag == .KwIn or
        token_tag == .KwMatch or
        token_tag == .KwReturn or
        token_tag == .KwVar or
        token_tag == .KwWhere or
        token_tag == .KwWhile or
        token_tag == .KwBreak or
        token_tag == .KwContinue)
    {
        try report.document.addLineBreaks(2);
        try report.document.addInlineCode(try report.addOwnedString(token_text));
        try report.document.addReflowingText(" is reserved by Roc, so it cannot be used as a name in this position.");
    } else if (token_tag == .Comma) {
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("A comma separates items, but there must be a valid item on both sides of it.");
    } else if (token_tag == .CloseCurly or token_tag == .CloseRound or token_tag == .CloseSquare) {
        try report.document.addLineBreaks(2);
        try report.document.addInlineCode(try report.addOwnedString(token_text));
        try report.document.addReflowingText(" closes the current construct, so the parser was looking for the missing item before it.");
    } else if (token_tag == .MalformedUnicodeIdent or
        token_tag == .MalformedDotUnicodeIdent or
        token_tag == .MalformedNoSpaceDotUnicodeIdent or
        token_tag == .MalformedNamedUnderscoreUnicode or
        token_tag == .MalformedOpaqueNameUnicode or
        token_tag == .MalformedOpaqueNameWithoutName or
        token_tag == .MalformedUnknownToken)
    {
        try report.document.addLineBreaks(2);
        try report.document.addInlineCode(try report.addOwnedString(token_text));
        try report.document.addReflowingText(" is malformed, so it cannot be used as ordinary Roc syntax.");
    }

    if (reporting.CommonMisspellings.getTokenTip(token_text)) |tip| {
        try report.document.addLineBreaks(2);
        try report.document.addText("Tip: ");
        try report.document.addReflowingTextWithBackticks(tip);
    }
}

fn reportParseProblem(
    ctx: ParseReportContext,
    title: []const u8,
    headline: []const u8,
    body: []const u8,
    options: ParseReportOptions,
) Allocator.Error!reporting.Report {
    var report = try reporting.Report.init(ctx.allocator, title, headline, .runtime_error, .source);
    try report.document.addReflowingTextWithBackticks(body);

    if (options.example) |example| {
        try report.document.addLineBreaks(2);
        try report.document.addText("For example:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(example);
    }

    if (options.show_token_note) {
        try addTokenNote(ctx, &report);
    }

    return try finishParseReport(ctx, &report);
}

fn reportDeprecatedNumberSuffix(ctx: ParseReportContext) Allocator.Error!reporting.Report {
    const token_text = ctx.tokenText();
    const split = NumericLiteral.deprecatedSuffixFromSource(token_text);
    const type_name = split.deprecated_suffix.newTypeName() orelse "";
    const suggested = try std.fmt.allocPrint(ctx.allocator, "{s}.{s}", .{ split.number_text, type_name });
    defer ctx.allocator.free(suggested);

    var report = try reporting.Report.init(
        ctx.allocator,
        "Deprecated Number Suffix",
        "This number literal uses an old suffix syntax.",
        .runtime_error,
        .source,
    );

    const owned_suffix = try report.addOwnedString(split.deprecated_suffix_text);
    const owned_suggested = try report.addOwnedString(suggested);
    try report.document.addText("The suffix ");
    try report.document.addInlineCode(owned_suffix);
    try report.document.addText(" is deprecated. Write ");
    try report.document.addInlineCode(owned_suggested);
    try report.document.addText(" instead.");

    return try finishParseReport(ctx, &report);
}

/// Convert a parse diagnostic to a Report for rendering.
pub fn parseDiagnosticToReport(self: *AST, env: *const CommonEnv, diagnostic: Diagnostic, allocator: std.mem.Allocator, filename: []const u8) Allocator.Error!reporting.Report {
    const resolved = self.resolveParseDiagnostic(diagnostic);
    return parseReport(.{
        .env = env,
        .tag = diagnostic.tag,
        .token_tag = @fromBackingInt(@intCast(resolved.token_tag)),
        .allocator = allocator,
        .filename = filename,
        .region = resolved.region,
        .token_end = resolved.token_end,
    });
}

fn parseReport(ctx: ParseReportContext) Allocator.Error!reporting.Report {
    return switch (ctx.tag) {
        .multiple_platforms => reportParseProblem(ctx, "Multiple Platforms", "I was parsing an app or package header, and it names more than one platform.", "An app or package can use at most one `platform` entry. Keep the platform entry you want, and make every other dependency a normal package string.", .{ .example = "package [Api] { pf: platform \"../platform/main.roc\", json: \"../json/main.roc\" }" }),
        .invalid_roc_version => reportParseProblem(ctx, "Invalid Roc Version", "I was parsing the `roc` entry of a header, and I did not recognize this version.", "The `roc` entry pins the version of the Roc compiler this file is written for. It must be a string holding either a nightly tag or a release version.", .{ .example = "roc: \"nightly-2026-08-05-24f0b47\"", .show_token_note = false }),
        .duplicate_roc_version => reportParseProblem(ctx, "Duplicate Roc Version", "I was parsing a header, and it pins the `roc` version more than once.", "A header can pin at most one compiler version. Remove the extra `roc` entries.", .{ .example = "roc: \"nightly-2026-08-05-24f0b47\"", .show_token_note = false }),
        .roc_version_key_is_reserved => reportParseProblem(ctx, "Reserved Dependency Name", "I was parsing a dependency record, and `roc` is used as the name of a platform or package.", "The `roc` name is reserved for pinning the compiler version, so it cannot name a dependency. Pick a different name for this one.", .{ .example = "pf: platform \"../platform/main.roc\"", .show_token_note = false }),
        .dependency_source_not_plain => reportParseProblem(ctx, "Dependency Source Not Plain", "I was parsing a dependency entry, and its path or URL uses string interpolation or an escape sequence.", "Dependency sources are read exactly as they are written, so write the path or URL out in full, without `${...}` or `\\` escapes.", .{ .example = "json: \"../json/main.roc\"", .show_token_note = false }),
        .duplicate_package_shorthand => reportParseProblem(ctx, "Duplicate Package Shorthand", "I was parsing a dependency record, and this name was already given to an earlier dependency in the same record.", "Each name in a dependency record refers to exactly one platform or package, so every entry needs its own name. Remove this entry, or rename one of the two.", .{ .example = "{ json: \"../json/main.roc\", json_old: \"../json_old/main.roc\" }", .show_token_note = false }),
        .missing_arrow => reportParseProblem(ctx, "Missing Arrow", "I was parsing a function type, and I expected an arrow here.", "Function types use `->` between arguments and return values. Add the missing arrow or wrap the surrounding type in parentheses if a different grouping was intended.", .{ .example = "Str -> U64" }),
        .expected_exposes => reportParseProblem(ctx, "Expected Exposes", "I was parsing a platform header, and I expected the `exposes` section.", "A platform header must list the values it exposes before the package and provides sections.", .{ .example = "exposes [main]" }),
        .expected_exposes_close_square => reportParseProblem(ctx, "Expected Closing Bracket", "I was parsing an `exposes` list, and I expected a closing `]`.", "Every exposes list starts with `[` and ends with `]`. Add the closing bracket after the last exposed name.", .{ .example = "exposes [main, helper]" }),
        .expected_exposes_open_square => reportParseProblem(ctx, "Expected Opening Bracket", "I was parsing an `exposes` section, and I expected an opening `[`.", "The exposed names must be written inside square brackets.", .{ .example = "exposes [main]" }),
        .expected_package_or_platform_name => reportParseProblem(ctx, "Expected Dependency Name", "I was parsing an app dependency record, and I expected a lowercase field name.", "Each package or platform entry starts with a lowercase field name, followed by `:` and a string path or `platform` path.", .{ .example = "pf: platform \"../platform/main.roc\"" }),
        .expected_package_or_platform_colon => reportParseProblem(ctx, "Expected Dependency Colon", "I was parsing a dependency entry, and I expected `:` after the field name.", "A dependency entry uses a colon between the local package name and the package path.", .{ .example = "json: \"../json/main.roc\"" }),
        .expected_package_or_platform_string => reportParseProblem(ctx, "Expected Package Path", "I was parsing a dependency entry, and I expected a string path.", "Normal package dependencies use a string path after the colon. Use `platform \"...\"` only for the single platform entry.", .{ .example = "json: \"../json/main.roc\"" }),
        .expected_package_platform_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing an app or package dependency record, and I expected a closing `}`.", "Dependency records must be closed with `}` after the final entry.", .{ .example = "{ pf: platform \"../platform/main.roc\" }" }),
        .expected_app_open_curly => reportParseProblem(ctx, "Expected Opening Brace", "I was parsing an app header, and I expected an opening `{` for dependencies.", "App headers write the platform and package dependencies in a record after the provided names list.", .{ .example = "app [main] { pf: platform \"../platform/main.roc\" }" }),
        .expected_packages => reportParseProblem(ctx, "Expected Packages", "I was parsing a platform header, and I expected the `packages` section.", "A platform header must include a packages record that names package dependencies.", .{ .example = "packages { base: \"../base/main.roc\" }" }),
        .expected_packages_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing a `packages` record, and I expected a closing `}`.", "Close the packages record after the last package entry.", .{ .example = "packages { base: \"../base/main.roc\" }" }),
        .expected_packages_open_curly => reportParseProblem(ctx, "Expected Opening Brace", "I was parsing a `packages` section, and I expected an opening `{`.", "Package dependencies are written as record fields inside braces.", .{ .example = "packages { base: \"../base/main.roc\" }" }),
        .expected_platform_name_end => reportParseProblem(ctx, "Expected Closing Quote", "I was parsing a platform name, and I expected the closing quote.", "Platform headers start with a quoted platform name. Finish the string before writing the `requires` section.", .{ .example = "platform \"basic-cli\"" }),
        .expected_platform_name_start => reportParseProblem(ctx, "Expected Platform Name", "I was parsing a platform header, and I expected a quoted platform name.", "Put the platform name in double quotes immediately after the `platform` keyword.", .{ .example = "platform \"basic-cli\"" }),
        .expected_platform_name_string => reportParseProblem(ctx, "Expected Platform Name Text", "I was parsing a platform name, and I expected text inside the quotes.", "A platform name cannot be empty. Put the platform name between the opening and closing quotes.", .{ .example = "platform \"basic-cli\"" }),
        .expected_platform_string => reportParseProblem(ctx, "Expected Platform Reference", "I was parsing a platform dependency, and I expected a string path or compiler-owned platform after `platform`.", "A platform entry uses the `platform` keyword followed by a string path to the platform file, or by the compiler-owned `glue` platform.", .{ .example = "pf: platform \"../platform/main.roc\"" }),
        .expected_provides => reportParseProblem(ctx, "Expected Provides", "I was parsing a platform header, and I expected the `provides` section.", "A platform header must map host symbols to Roc functions in a `provides` record.", .{ .example = "provides { \"roc_main\": main }" }),
        .expected_provides_open_square => reportParseProblem(ctx, "Expected Provides List", "I was parsing a package or app header, and I expected an opening `[` for the provided names.", "The names provided by this module go in square brackets after the header keyword.", .{ .example = "package [Parser, parse]" }),
        .expected_provides_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing a `provides` symbol map, and I expected a closing `}`.", "Close the provides record after the final host-symbol mapping.", .{ .example = "provides { \"roc_main\": main }" }),
        .expected_provides_open_curly => reportParseProblem(ctx, "Expected Opening Brace", "I was parsing a `provides` section, and I expected an opening `{`.", "Host symbol mappings are written as record-like entries inside braces.", .{ .example = "provides { \"roc_main\": main }" }),
        .expected_symbol_string => reportParseProblem(ctx, "Expected Host Symbol", "I was parsing a host symbol map, and I expected a string symbol name.", "Each host symbol entry starts with the exported symbol name in quotes.", .{ .example = "\"roc_main\": main" }),
        .expected_symbol_map_colon => reportParseProblem(ctx, "Expected Symbol Colon", "I was parsing a host symbol map entry, and I expected `:` after the symbol string.", "Use a colon between the host symbol string and the Roc function that implements it.", .{ .example = "\"roc_main\": main" }),
        .expected_symbol_map_function => reportParseProblem(ctx, "Expected Roc Function", "I was parsing a host symbol map entry, and I expected a Roc function name.", "The right side of a host symbol entry must be a lowercase function name, optionally qualified by a module path.", .{ .example = "\"roc_main\": Platform.main!" }),
        .expected_hosted_open_curly => reportParseProblem(ctx, "Expected Hosted Map", "I was parsing a `hosted` section, and I expected an opening `{`.", "Hosted symbol mappings are written inside braces.", .{ .example = "hosted { \"roc_stdout_line\": Stdout.line! }" }),
        .expected_hosted_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing a `hosted` section, and I expected a closing `}`.", "Close the hosted symbol map after the final host function mapping.", .{ .example = "hosted { \"roc_stdout_line\": Stdout.line! }" }),
        .expected_requires => reportParseProblem(ctx, "Expected Requires", "I was parsing a platform header, and I expected the `requires` section.", "A platform header must state which entrypoints the app must provide.", .{ .example = "requires { main : {} => I32 }" }),
        .expected_requires_rigids_open_curly => reportParseProblem(ctx, "Expected Requires Entries", "I was parsing a `requires` section, and I expected an opening `{`.", "Required entrypoints are written inside braces after `requires`.", .{ .example = "requires { main : {} => I32 }" }),
        .expected_requires_signatures_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing a `requires` section, and I expected a closing `}`.", "Close the requires record after the final entrypoint signature.", .{ .example = "requires { main : {} => I32 }" }),
        .expected_for_clause_close_square => reportParseProblem(ctx, "Expected Closing Bracket", "I was parsing a `for` clause in `requires`, and I expected a closing `]`.", "Type aliases in a `for` clause are written inside square brackets before `for`.", .{ .example = "[Arg : a] for main : a -> I32" }),
        .expected_for_clause_alias_name => reportParseProblem(ctx, "Expected Alias Name", "I was parsing a `for` clause in `requires`, and I expected an uppercase alias name.", "Alias names in a `for` clause start with uppercase letters.", .{ .example = "[Arg : a] for main : a -> I32" }),
        .expected_for_clause_colon => reportParseProblem(ctx, "Expected Alias Colon", "I was parsing a `for` clause alias, and I expected `:` after the alias name.", "Use a colon between the uppercase alias name and the lowercase type variable it stands for.", .{ .example = "[Arg : a] for main : a -> I32" }),
        .expected_for_clause_rigid_name => reportParseProblem(ctx, "Expected Type Variable", "I was parsing a `for` clause alias, and I expected a lowercase type variable.", "The right side of a `for` alias must be a lowercase type variable.", .{ .example = "[Arg : a] for main : a -> I32" }),
        .expected_for_keyword => reportParseProblem(ctx, "Expected For", "I was parsing type aliases in a `requires` entry, and I expected the `for` keyword.", "After the alias list, write `for` before the required entrypoint name.", .{ .example = "[Arg : a] for main : a -> I32" }),
        .expected_for_clause_entrypoint_name => reportParseProblem(ctx, "Expected Entrypoint Name", "I was parsing a `requires` entry, and I expected a lowercase entrypoint name.", "Required entrypoint names are lowercase value names.", .{ .example = "main : {} => I32" }),
        .expected_for_clause_type_colon => reportParseProblem(ctx, "Expected Entrypoint Type", "I was parsing a `requires` entry, and I expected `:` before the type.", "Use a colon between the required entrypoint name and its type annotation.", .{ .example = "main : {} => I32" }),
        .header_expected_open_square => reportParseProblem(ctx, "Expected Exposing List", "I was parsing a package, app, platform, or hosted header, and I expected an opening `[`.", "The names exposed by this header are written in square brackets after the header keyword.", .{ .example = "package [Parser, parse]" }),
        .header_expected_close_square => reportParseProblem(ctx, "Expected Closing Bracket", "I was parsing a header exposing list, and I expected a closing `]`.", "Close the list after the final exposed name.", .{ .example = "package [Parser, parse]" }),
        .pattern_unexpected_token => reportParseProblem(ctx, "Unexpected Pattern Syntax", "I was parsing a pattern, and this token cannot start a pattern here.", "Patterns can be lowercase names, tags, literals, lists, records, tuples, underscores, or nested patterns.", .{ .example = "{ name, age }" }),
        .pattern_list_rest_old_syntax => reportParseProblem(ctx, "Old List Rest Pattern", "I was parsing a list pattern, and this uses the old rest syntax.", "List rest patterns now use `.. as name`. The name is optional, but if it is present it must come after `as`.", .{ .example = "[first, .. as rest]", .show_token_note = false }),
        .pattern_unexpected_eof => reportParseProblem(ctx, "Unfinished Pattern", "I was parsing a pattern, and the file ended before it was complete.", "Complete the pattern or remove the incomplete syntax.", .{ .example = "[first, second]" }),
        .bad_as_pattern_name => reportParseProblem(ctx, "Expected Pattern Name", "I was parsing an `as` pattern, and I expected a lowercase name after `as`.", "The name after `as` binds the whole matched value, so it must be a lowercase value name.", .{ .example = "Some(value) as whole" }),
        .ty_anno_unexpected_token => reportParseProblem(ctx, "Unexpected Type Syntax", "I was parsing a type annotation, and this token cannot start a type here.", "Types can be type variables, uppercase type names, function types, tuples, records, or tag unions.", .{ .example = "List(U64)" }),
        .statement_unexpected_token => reportParseProblem(ctx, "Unexpected Statement", "I was parsing a statement, and this token cannot start a statement here.", "Statements can be declarations, type annotations, imports, expectations, returns, crashes, loops, or expression statements inside a block.", .{ .example = "answer = 42" }),
        .string_unexpected_token => reportParseProblem(ctx, "Unexpected String Syntax", "I was parsing a string literal, and this token is not valid inside the string.", "Strings contain text, escapes, and interpolations. Close the string or fix the interpolation before continuing.", .{ .example = "\"Hello, ${name}!\"" }),
        .string_expected_close_interpolation => reportParseProblem(ctx, "Expected Interpolation End", "I was parsing a string interpolation, and I expected `}` before returning to the string.", "String interpolations start with `${` and must close with `}` after the embedded expression.", .{ .example = "\"Hello, ${name}!\"" }),
        .string_unclosed => reportParseProblem(ctx, "Unclosed String", "I was parsing a string literal, and the file ended before the closing quote.", "Add the closing quote, or use a multiline string if the text should span multiple lines.", .{ .example = "\"hello\"" }),
        .expr_no_space_dot_int => reportParseProblem(ctx, "Invalid Tuple Access", "I was parsing tuple access, and I expected a tuple field number after `.`.", "Tuple access must use a dot immediately followed by a number, such as `.0` or `.1`.", .{ .example = "pair.0" }),
        .import_exposing_no_open => reportParseProblem(ctx, "Expected Exposing List", "I was parsing an import exposing clause, and I expected `[` after `exposing`.", "The imported names go in square brackets after `exposing`.", .{ .example = "import Json exposing [decode, encode]" }),
        .import_exposing_no_close => reportParseProblem(ctx, "Expected Closing Bracket", "I was parsing an import exposing clause, and I expected a closing `]`.", "Close the exposing list after the final imported name.", .{ .example = "import Json exposing [decode, encode]" }),
        .expected_type_field_name => reportParseProblem(ctx, "Expected Type Field", "I was parsing a record type, and I expected a field name.", "Record type fields start with lowercase names, `_`, or named underscores, followed by `:` and the field type.", .{ .example = "{ name : Str, age : U64 }" }),
        .optional_unnamed_record_field => reportParseProblem(ctx, "Optional Padding Field", "I found an optional marker on an unnamed record field.", "Unnamed record fields are fixed layout padding and cannot be accessed, so their presence cannot be optional. Give the field a lowercase name or remove the `?` marker.", .{ .example = "{ value ?: U64, _padding : U32 }" }),
        .expected_colon_after_type_field_name => reportParseProblem(ctx, "Expected Field Type", "I was parsing a record type field, and I expected `:` after the field name.", "Record type fields use a colon between the field name and its type.", .{ .example = "{ name : Str }" }),
        .expected_arrow => reportParseProblem(ctx, "Expected Function Arrow", "I was parsing a function type, and I expected `->` or `=>` before the return type.", "Function types list argument types first, then an arrow, then the return type.", .{ .example = "Str, U64 -> Bool" }),
        .multi_arrow_needs_parens => reportParseProblem(ctx, "Ambiguous Function Type", "I was parsing a function type, and multiple arrows need parentheses.", "Use parentheses to say whether the function returns another function or takes a function as an argument.", .{ .example = "a -> (b -> c)\n(a -> b) -> c", .show_token_note = false }),
        .expected_ty_close_curly_or_comma => reportParseProblem(ctx, "Expected Record Type Separator", "I was parsing a record type, and I expected `,` or `}`.", "Separate record type fields with commas and close the record type with `}`.", .{ .example = "{ name : Str, age : U64 }" }),
        .expected_ty_close_square_or_comma => reportParseProblem(ctx, "Expected Tag Union Separator", "I was parsing a tag union type, and I expected `,` or `]`.", "Separate tag union alternatives with commas and close the tag union with `]`.", .{ .example = "[Ok(a), Err(Str)]" }),
        .expected_lower_name_after_exposed_item_as => reportParseProblem(ctx, "Expected Lowercase Alias", "I was parsing an exposed value alias, and I expected a lowercase name after `as`.", "Aliases for exposed lowercase values must also be lowercase value names.", .{ .example = "import Json exposing [decode as decode_json]" }),
        .expected_upper_name_after_exposed_item_as => reportParseProblem(ctx, "Expected Uppercase Alias", "I was parsing an exposed type or tag alias, and I expected an uppercase name after `as`.", "Aliases for exposed uppercase names must also start with an uppercase letter.", .{ .example = "package [Result as Outcome]" }),
        .exposed_item_unexpected_token => reportParseProblem(ctx, "Expected Exposed Name", "I was parsing an exposing list, and I expected an exposed name.", "Exposing lists contain lowercase values, uppercase types or tags, and `Type.*` entries.", .{ .example = "package [main, Result, Result.*]" }),
        .expected_upper_name_after_import_as => reportParseProblem(ctx, "Expected Import Alias", "I was parsing an import alias, and I expected an uppercase name after `as`.", "Import aliases must start with an uppercase letter.", .{ .example = "import Json/Decode as Decode" }),
        .expected_colon_after_type_annotation => reportParseProblem(ctx, "Type Application Needs Parentheses", "I was parsing a type annotation, and I found a type argument without parentheses.", "Roc type applications use parentheses around their arguments. Write `List(U8)`, not `List U8`.", .{ .example = "List(U8)" }),
        .expected_lower_ident_pat_field_name => reportParseProblem(ctx, "Expected Pattern Field", "I was parsing a record pattern, and I expected a lowercase field name.", "Record pattern fields start with lowercase names. You can bind the field directly or write `name: pattern`.", .{ .example = "{ name, age: years }" }),
        .expected_colon_after_pat_field_name => reportParseProblem(ctx, "Expected Pattern Field Colon", "I was parsing a record pattern field, and I expected `:` after the field name.", "Use a colon when a record pattern field has a nested pattern instead of just punning the field name.", .{ .example = "{ point: { x, y } }" }),
        .expected_expr_bar => reportParseProblem(ctx, "Expected Lambda Bar", "I was parsing a lambda expression, and I expected the closing `|` after its arguments.", "Lambda arguments go between two `|` characters before the body expression.", .{ .example = "|x, y| x + y" }),
        .expected_expr_close_curly_or_comma => reportParseProblem(ctx, "Expected Record Separator", "I was parsing a record expression, and I expected `,` or `}`.", "Separate record fields with commas and close the record with `}`.", .{ .example = "{ name: \"Ada\", age: 36 }" }),
        .expected_expr_close_round_or_comma => reportParseProblem(ctx, "Expected Tuple Separator", "I was parsing a parenthesized expression or tuple, and I expected `,` or `)`.", "Separate tuple elements with commas and close the tuple or parenthesized expression with `)`.", .{ .example = "(x, y)" }),
        .expected_expr_close_square_or_comma => reportParseProblem(ctx, "Expected List Separator", "I was parsing a list expression, and I expected `,` or `]`.", "Separate list elements with commas and close the list with `]`.", .{ .example = "[1, 2, 3]" }),
        .expected_close_curly_at_end_of_match => reportParseProblem(ctx, "Unclosed Match", "I was parsing a match expression, and the file ended before the closing `}`.", "Add a closing brace after the final match branch.", .{ .example = "match value {\n    Ok(x) => x\n}" }),
        .expected_open_curly_after_match => reportParseProblem(ctx, "Expected Match Body", "I was parsing a match expression, and I expected `{` after the matched value.", "Match branches are written inside braces after the expression being matched.", .{ .example = "match result {\n    Ok(x) => x\n    Err(_) => 0\n}" }),
        .expr_unexpected_token => reportParseProblem(ctx, "Unexpected Expression Syntax", "I was parsing an expression, and this token cannot start an expression here.", "Expressions can be names, literals, tags, records, lists, tuples, lambdas, blocks, conditionals, matches, or function calls.", .{ .example = "add(1, 2)" }),
        .return_outside_function => reportParseProblem(ctx, "Return Outside Function", "I was parsing a statement, and `return` appeared outside a function body.", "`return` exits from the current function. Move it inside a function body, or remove it if this code is already the final expression.", .{ .example = "foo = |x| {\n    if x < 0 { return Err(Negative) }\n    Ok(x)\n}" }),
        .record_field_assignment => reportParseProblem(ctx, "Record Field Uses Assignment", "I found `=` where a record field needs `:`.", "Use a colon between a record field name and its value. Run `roc fmt` to correct this separator.", .{ .example = "{ name: \"Ada\", age: 36 }" }),
        .expected_expr_record_field_name => reportParseProblem(ctx, "Expected Record Field", "I was parsing a record expression, and I expected a lowercase field name.", "Record fields start with lowercase names. After the name, either write `: value` or omit the value to use field punning.", .{ .example = "{ name: \"Ada\", age }" }),
        .package_name_cannot_be_var => reportParseProblem(ctx, "Invalid Package Name", "Package shorthands cannot start with `$` or `_$`.", "Give this package a shorthand that starts with a lowercase letter instead.", .{ .show_token_note = false }),
        .pattern_var_field_shorthand_has_value => reportParseProblem(ctx, "Unexpected Pattern After Var Field", "I was parsing a record pattern field written as `var name`, and I expected `,` or `}` after it.", "A record pattern field written as `var name` binds the field to a new `var` of the same name, so it cannot be followed by a pattern. To bind the field to a different pattern, write the field name, a colon, and then the pattern.", .{ .example = "{ var $count, total: var $sum }" }),
        .dot_name_cannot_be_var => reportParseProblem(ctx, "Invalid Name After Dot", "Method and module member names cannot start with `$` or `_$`.", "Only record fields can have these prefixes after a `.`. To call a function stored in a field, put parentheses around the field access.", .{ .example = "(record.$callback)(arg)", .show_token_note = false }),
        .optional_field_mark_after_colon => reportParseProblem(ctx, "Invalid Optional Field Syntax", "I was parsing a record type, and this optional field puts the `?` after the `:`.", "Optional fields are written with the `?` before the `:`: `?:` declares the field optional.", .{ .example = "{ name ?: Str }", .show_token_note = false }),
        .expected_ty_apply_close_round => reportParseProblem(ctx, "Expected Type Argument End", "I was parsing type arguments, and I expected `)`.", "Type applications put their arguments inside parentheses.", .{ .example = "Dict(Str, U64)" }),
        .expected_expr_apply_close_round => reportParseProblem(ctx, "Expected Call Argument End", "I was parsing function or method call arguments, and I expected `,` or `)`.", "Function call arguments go inside parentheses and are separated with commas.", .{ .example = "add(1, 2)" }),
        .optional_field_access_cannot_be_called_directly => reportParseProblem(ctx, "Optional Field Query Cannot Be Called Directly", "I found call arguments immediately after an optional field query.", "The `.?` operator queries a runtime-optional field and produces a `Try`, not the field value itself. Handle or propagate the query result first, then call the extracted function.", .{ .example = "call = |record, arg| record.?function?(arg)" }),
        .where_expected_open_bracket => reportParseProblem(ctx, "Expected Where Clause List", "I was parsing a `where` clause, and I expected `[`.", "Where constraints are written in a square-bracketed list after `where`.", .{ .example = "where [a.hash : a -> U64]" }),
        .where_expected_close_bracket => reportParseProblem(ctx, "Expected Where Clause End", "I was parsing a `where` clause, and I expected `]`.", "Close the where constraint list after the final constraint.", .{ .example = "where [a.hash : a -> U64]" }),
        .where_expected_var => reportParseProblem(ctx, "Expected Type Variable", "I was parsing a `where` constraint, and I expected a lowercase type variable.", "A where constraint starts with the type variable being constrained.", .{ .example = "where [a.hash : a -> U64]" }),
        .where_expected_method_or_alias_name => reportParseProblem(ctx, "Expected Method Or Alias", "I was parsing a `where` constraint, and I expected a method or alias name after `.`.", "Use a lowercase method name for method constraints, or an uppercase alias name for alias constraints.", .{ .example = "where [a.hash : a -> U64]" }),
        .where_expected_colon => reportParseProblem(ctx, "Expected Constraint Type", "I was parsing a `where` method constraint, and I expected `:` before the method type.", "Method constraints use a colon between the method name and its type.", .{ .example = "where [a.hash : a -> U64]" }),
        .where_expected_constraints => reportParseProblem(ctx, "Expected Where Constraint", "I was parsing a `where` clause, and I expected at least one constraint.", "Remove the empty `where` clause or add a constraint inside the brackets.", .{ .example = "where [a.hash : a -> U64]" }),
        .import_must_be_top_level => reportParseProblem(ctx, "Import Must Be Top Level", "I was parsing an import, but imports are only allowed at the top level.", "Move this import after the module header and before declarations or executable statements.", .{ .example = "import Json\n\nmain = 1" }),
        .invalid_type_arg => reportParseProblem(ctx, "Expected Type Argument", "I was parsing type parameters, and I expected a lowercase type variable or `_`.", "Type declaration parameters are lowercase names, named underscores, or `_`.", .{ .example = "Result(ok, err)" }),
        .expr_var_update_call_expects_method => reportParseProblem(ctx, "Expected Method Call After `->`", "I was parsing a var update call, and I expected a method call after `->`.", "`$x->f(args)` calls the method `f` on the `var` binding `$x` and stores the result back in `$x`. The right side of `->` must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use `|>` instead.", .{ .example = "$items->append(item)\nvalue |> next" }),
        .expr_var_update_call_suffix => reportParseProblem(ctx, "Var Update Call Cannot Be Continued", "I was parsing a var update call, and I found more syntax attached after its method call.", "A var update call covers exactly one method call, optionally followed by `?`. Give its result a name first, and then continue from that name.", .{ .example = "byte = $seed->u8()\nbyte.to_str()", .show_token_note = false }),
        .expr_pipe_expects_ident => reportParseProblem(ctx, "Expected Pipe Target", "I was parsing a pipe expression, and I expected a name or parenthesized expression after `|>`.", "The right side of a pipe must start with a value name, tag name, or parenthesized expression.", .{ .example = "value |> next" }),
        .expr_double_dot_is_not_range => reportParseProblem(ctx, "Not A Range Operator", "I was parsing an expression, and `..` is not a range operator.", "Use `..<` for an exclusive range or `..=` for an inclusive range.", .{ .example = "1..<10\n1..=10", .show_token_note = false }),
        .var_only_allowed_in_a_body => reportParseProblem(ctx, "Var Outside Body", "I was parsing a statement, and `var` appeared outside a function or block body.", "Mutable variables are local body statements. Move this `var` into a body, or use an ordinary top-level declaration.", .{ .example = "main = {\n    var $count = 0\n    $count\n}" }),
        .var_must_have_ident => reportParseProblem(ctx, "Expected Var Name", "I was parsing a `var` statement, and I expected a lowercase name.", "A mutable variable declaration starts with `var`, followed by the variable name.", .{ .example = "var $count = 0" }),
        .var_expected_equals => reportParseProblem(ctx, "Expected Var Initializer", "I was parsing a `var` statement, and I expected `=` before the initial value.", "Mutable variables must be initialized when they are declared.", .{ .example = "var $count = 0" }),
        .for_expected_in => reportParseProblem(ctx, "Expected In", "I was parsing a `for` expression or statement, and I expected `in` after the pattern.", "A `for` loop writes the pattern first, then `in`, then the collection being iterated.", .{ .example = "for item in items {\n    item\n}" }),
        .match_branch_wrong_arrow => reportParseProblem(ctx, "Wrong Match Arrow", "I was parsing a match branch, and I found `->` where Roc uses `=>`.", "Match branches use a fat arrow between the pattern and the branch body.", .{ .example = "Ok(value) => value", .show_token_note = false }),
        .match_branch_missing_arrow => reportParseProblem(ctx, "Missing Match Arrow", "I was parsing a match branch, and I expected `=>` before the branch body.", "Add `=>` after the pattern or guard.", .{ .example = "Err(msg) => crash msg" }),
        .match_has_no_branches => reportParseProblem(ctx, "Empty Match", "I was parsing a match expression, but it has no branches.", "A match expression needs at least one branch inside the braces.", .{ .example = "match result {\n    Ok(value) => value\n}" }),
        .expected_ty_anno_close_round => reportParseProblem(ctx, "Expected Closing Parenthesis", "I was parsing a parenthesized type, and I expected `)`.", "Close the parenthesized type after the final type expression.", .{ .example = "(Str -> U64)" }),
        .expected_ty_anno_close_round_or_comma => reportParseProblem(ctx, "Expected Type Separator", "I was parsing type parameters, and I expected `,` or `)`.", "Separate type parameters with commas and close the parameter list with `)`.", .{ .example = "Result(ok, err)" }),
        .expected_expr_comma => reportParseProblem(ctx, "Expected Comma", "I was parsing a record update, and I expected `,` before the fields.", "A record update writes the base record after `..`, then a comma, then the updated fields.", .{ .example = "{ ..person, name: \"Ada\" }" }),
        .expected_expr_close_curly => reportParseProblem(ctx, "Expected Closing Brace", "I was parsing a block expression, and I expected `}` before the file ended.", "Close the block after its final statement or expression.", .{ .example = "{\n    answer = 42\n    answer\n}" }),
        .expr_dot_suffix_not_allowed => reportParseProblem(ctx, "Expected Record Accessor", "I was parsing access after `.`, and I expected a field name or tuple index.", "Required record access uses `.name`, optional record access uses `.?name`, and tuple access uses `.0`. Accessor names must be lowercase and adjacent to their punctuation.", .{ .example = "person.name\nmaybe_person.?name\npair.0" }),
        .expr_type_suffix_on_parenthesized_literal => reportParseProblem(ctx, "Parenthesized Type Suffix", "I was parsing access after `.`, and I found a type suffix after parentheses.", "A type suffix like `.U64` is part of the literal it gives a type to, so it goes directly after the number or string, inside any parentheses around it.", .{ .example = "1.U64\n-12.34.Dec\n(1.U64)", .show_token_note = false }),
        .incomplete_import => reportParseProblem(ctx, "Incomplete Import", "I was parsing an import, and the module path is incomplete.", "Imports must name a module, optionally with a qualifier and exposing list.", .{ .example = "import Json/Decode exposing [decode]" }),
        .file_import_expected_as => reportParseProblem(ctx, "Expected File Import Name", "I was parsing a file import, and I expected `as` after the path.", "File imports give the file contents a local name using `as`.", .{ .example = "import \"data.txt\" as data : Str" }),
        .file_import_expected_name => reportParseProblem(ctx, "Expected File Import Binding", "I was parsing a file import, and I expected a lowercase binding name.", "The name after `as` is the local value that will contain the imported file contents.", .{ .example = "import \"data.txt\" as data : Str" }),
        .file_import_expected_type => reportParseProblem(ctx, "Expected File Import Type", "I was parsing a file import, and I expected a type annotation.", "File imports must say whether the imported contents are `Str` or `List(U8)`.", .{ .example = "import \"data.bin\" as bytes : List(U8)" }),
        .file_import_invalid_type => reportParseProblem(ctx, "Invalid File Import Type", "I was parsing a file import type, and only `Str` or `List(U8)` is allowed.", "Use `Str` for text files and `List(U8)` for raw bytes.", .{ .example = "import \"data.txt\" as data : Str" }),
        .associated_block_cannot_have_expression => reportParseProblem(ctx, "Unexpected Associated Expression", "I was parsing associated items for a nominal type, and I found a plain expression.", "Associated item blocks can contain associated types and values. Remove this expression or turn it into a named associated value.", .{ .example = "Id := [Id(U64)].{\n    zero = Id(0)\n}" }),
        .type_alias_cannot_have_associated => reportParseProblem(ctx, "Type Alias With Associated Items", "I was parsing a type alias, but only nominal types can have associated items.", "Use `:=` to define a nominal type with associated items, or remove the associated item block from this alias.", .{ .example = "Id := [Id(U64)].{\n    zero = Id(0)\n}" }),
        .where_alias_cannot_have_associated => reportParseProblem(ctx, "Where Alias With Associated Items", "I was parsing a where alias, but only nominal types can have associated items.", "A where alias names a set of method constraints, so it has no associated items. Remove the associated item block.", .{ .example = "a.Sortable : where [a.order_relative_to : a -> [Before, Same, After]]" }),
        .where_alias_expected_colon => reportParseProblem(ctx, "Expected Where Alias Colon", "I was parsing a where alias declaration, and I expected `:` after its name.", "A where alias separates its name from its `where` clause with a colon.", .{ .example = "a.Sortable : where [a.order_relative_to : a -> [Before, Same, After]]" }),
        .where_alias_expected_where => reportParseProblem(ctx, "Expected Where Clause", "I was parsing a where alias declaration, and I expected `where` after the `:`.", "A where alias is declared by naming a type variable and giving it a set of method constraints.", .{ .example = "a.Sortable : where [a.order_relative_to : a -> [Before, Same, After]]" }),
        .deprecated_number_suffix => reportDeprecatedNumberSuffix(ctx),
        .expected_targets_colon => reportParseProblem(ctx, "Expected Targets Colon", "I was parsing a `targets` section, and I expected `:` after `targets`.", "The targets section starts with `targets:` followed by a configuration record.", .{ .example = "targets: { arm64mac: { inputs: [app] } }" }),
        .expected_targets_open_curly => reportParseProblem(ctx, "Expected Targets Record", "I was parsing a `targets` section, and I expected `{`.", "Targets are configured with fields inside a record.", .{ .example = "targets: { arm64mac: { inputs: [app] } }" }),
        .expected_targets_close_curly => reportParseProblem(ctx, "Expected Targets End", "I was parsing a `targets` section, and I expected `}`.", "Close the targets record after the final target entry.", .{ .example = "targets: { arm64mac: { inputs: [app] } }" }),
        .expected_targets_field_name => reportParseProblem(ctx, "Expected Targets Field", "I was parsing a target configuration, and I expected a lowercase field name.", "Target entries and target options start with lowercase field names.", .{ .example = "arm64mac: { inputs: [app] }" }),
        .expected_targets_field_colon => reportParseProblem(ctx, "Expected Targets Field Value", "I was parsing a target field, and I expected `:` before the value.", "Use a colon between a target field name and its value.", .{ .example = "inputs: [app]" }),
        .expected_target_name => reportParseProblem(ctx, "Expected Target Name", "I was parsing a target entry, and I expected a lowercase target name.", "Target names are lowercase field names inside the targets record.", .{ .example = "arm64mac: { inputs: [app] }" }),
        .expected_target_colon => reportParseProblem(ctx, "Expected Target Config", "I was parsing a target entry, and I expected `:` before the target configuration.", "Use a colon between the target name and its configuration record.", .{ .example = "arm64mac: { inputs: [app] }" }),
        .expected_target_files_open_square => reportParseProblem(ctx, "Expected Input List", "I was parsing target inputs, and I expected `[`.", "The `inputs` field must contain a list of input files or special input names.", .{ .example = "inputs: [\"host.o\", app]" }),
        .expected_target_files_close_square => reportParseProblem(ctx, "Expected Input List End", "I was parsing target inputs, and I expected `]`.", "Close the input list after the final file or input name.", .{ .example = "inputs: [\"host.o\", app]" }),
        .expected_target_file => reportParseProblem(ctx, "Expected Target File", "I was parsing a target input list, and I expected a file string or special input name.", "Each input is a file path string, `app` for the compiled application, or `win_gui`.", .{ .example = "inputs: [\"host.o\", app]" }),
        .expected_target_file_string_end => reportParseProblem(ctx, "Unclosed Target File", "I was parsing a target file string, and I expected the closing quote.", "Finish the file path string before continuing the target configuration.", .{ .example = "\"host.o\"" }),
    };
}

/// Diagnostics related to parsing
pub const Diagnostic = struct {
    tag: Tag,
    region: TokenizedRegion,

    /// different types of diagnostic errors
    pub const Tag = enum {
        multiple_platforms,
        invalid_roc_version,
        duplicate_roc_version,
        roc_version_key_is_reserved,
        duplicate_package_shorthand,
        dependency_source_not_plain,
        missing_arrow,
        expected_exposes,
        expected_exposes_close_square,
        expected_exposes_open_square,
        expected_package_or_platform_name,
        expected_package_or_platform_colon,
        expected_package_or_platform_string,
        expected_package_platform_close_curly,
        expected_app_open_curly,
        expected_packages,
        expected_packages_close_curly,
        expected_packages_open_curly,
        expected_platform_name_end,
        expected_platform_name_start,
        expected_platform_name_string,
        expected_platform_string,
        expected_provides,
        expected_provides_open_square,
        expected_provides_close_curly,
        expected_provides_open_curly,
        expected_symbol_string,
        expected_symbol_map_colon,
        expected_symbol_map_function,
        expected_hosted_open_curly,
        expected_hosted_close_curly,
        expected_requires,
        expected_requires_rigids_open_curly,
        expected_requires_signatures_close_curly,
        expected_for_clause_close_square,
        expected_for_clause_alias_name,
        expected_for_clause_colon,
        expected_for_clause_rigid_name,
        expected_for_keyword,
        expected_for_clause_entrypoint_name,
        expected_for_clause_type_colon,
        header_expected_open_square,
        header_expected_close_square,
        pattern_unexpected_token,
        pattern_list_rest_old_syntax,
        pattern_unexpected_eof,
        bad_as_pattern_name,
        ty_anno_unexpected_token,
        statement_unexpected_token,
        string_unexpected_token,
        string_expected_close_interpolation,
        string_unclosed,
        expr_no_space_dot_int,
        import_exposing_no_open,
        import_exposing_no_close,
        expected_type_field_name,
        /// Optional fields must be named; `_` fields are fixed layout padding.
        optional_unnamed_record_field,
        expected_colon_after_type_field_name,
        expected_arrow,
        multi_arrow_needs_parens,
        expected_ty_close_curly_or_comma,
        expected_ty_close_square_or_comma,
        expected_lower_name_after_exposed_item_as,
        expected_upper_name_after_exposed_item_as,
        exposed_item_unexpected_token,
        expected_upper_name_after_import_as,
        expected_colon_after_type_annotation,
        expected_lower_ident_pat_field_name,
        expected_colon_after_pat_field_name,
        expected_expr_bar,
        expected_expr_close_curly_or_comma,
        expected_expr_close_round_or_comma,
        expected_expr_close_square_or_comma,
        expected_close_curly_at_end_of_match,
        expected_open_curly_after_match,
        expr_unexpected_token,
        return_outside_function,
        expected_expr_record_field_name,
        /// A package shorthand named like a `var`: `$name` or `_$name`
        package_name_cannot_be_var,
        /// A `var name` record pattern field followed by something other than `,` or `}`
        pattern_var_field_shorthand_has_value,
        /// A method or module member name after `.` spelled like a `var`: `.$name` or `._$name`
        dot_name_cannot_be_var,
        record_field_assignment,
        optional_field_mark_after_colon,
        expected_ty_apply_close_round,
        expected_expr_apply_close_round,
        /// `record.?field(args)` attempts to call the `Try` produced by an optional field query.
        optional_field_access_cannot_be_called_directly,
        where_expected_open_bracket,
        where_expected_close_bracket,
        where_expected_var,
        where_expected_method_or_alias_name,
        where_expected_colon,
        where_expected_constraints,
        import_must_be_top_level,
        invalid_type_arg,
        /// The right side of `->` in an expression is not a method call.
        expr_var_update_call_expects_method,
        /// Postfix syntax written directly after a var update call, as in
        /// `$x->f(a).g()`, which the call does not cover.
        expr_var_update_call_suffix,
        expr_pipe_expects_ident,
        /// `a..b` is not range syntax—ranges are `a..<b` (exclusive) or `a..=b` (inclusive)
        expr_double_dot_is_not_range,
        var_only_allowed_in_a_body,
        var_must_have_ident,
        var_expected_equals,
        for_expected_in,
        match_branch_wrong_arrow,
        match_branch_missing_arrow,
        match_has_no_branches,
        expected_ty_anno_close_round,
        expected_ty_anno_close_round_or_comma,
        expected_expr_comma,
        expected_expr_close_curly,
        expr_dot_suffix_not_allowed,
        expr_type_suffix_on_parenthesized_literal,
        incomplete_import,
        file_import_expected_as,
        file_import_expected_name,
        file_import_expected_type,
        file_import_invalid_type,
        associated_block_cannot_have_expression,
        type_alias_cannot_have_associated,
        where_alias_cannot_have_associated,
        where_alias_expected_colon,
        where_alias_expected_where,
        deprecated_number_suffix,

        // Targets section parse errors
        expected_targets_colon,
        expected_targets_open_curly,
        expected_targets_close_curly,
        expected_targets_field_name,
        expected_targets_field_colon,

        // Target entry parse errors
        expected_target_name,
        expected_target_colon,
        expected_target_files_open_square,
        expected_target_files_close_square,
        expected_target_file,
        expected_target_file_string_end,
    };
};

/// The first and last token consumed by a Node
pub const TokenizedRegion = struct {
    start: Token.Idx,
    end: Token.Idx,

    pub fn empty() TokenizedRegion {
        return .{ .start = 0, .end = 0 };
    }
};

/// Check whether the parsed file has a top-level `main!` declaration.
/// Used to distinguish default_app modules (headerless files that provide
/// a main! entry point) from plain type modules.
pub fn hasMainBangDecl(self: *const AST) bool {
    const ident = self.env.findIdent("main!") orelse return false;
    var decls = self.decl_index.scopeValueDecls(self.store.getFile().scope, ident).iter();
    while (decls.next()) |decl_idx| {
        const decl = self.decl_index.decls.items[@backingInt(decl_idx)];
        if (decl.kind != .value) continue;
        const pattern = self.store.getPattern(@fromBackingInt(@intCast(decl.pattern.get().?)));
        if (pattern == .ident) return true;
    }
    return false;
}

/// The platform wiring requested by a parsed entry module. This is syntactic:
/// checking still validates the entrypoint's implementation and type. Imported
/// modules do not acquire a platform through this classification.
pub const RootAppKind = enum { explicit_platform, default_platform, non_app };

/// Classify entry-module wiring from the header and parser declaration index.
/// Callers report parse errors before using this to reject an execution request.
pub fn rootAppKind(self: *const AST) RootAppKind {
    return switch (self.store.getHeader(self.store.getFile().header)) {
        .app => |app| if (app.platform_idx == null) .default_platform else .explicit_platform,
        .type_module => if (self.hasMainBangDecl()) .default_platform else .non_app,
        .default_app => .default_platform,
        .module, .package, .platform, .hosted, .malformed => .non_app,
    };
}

/// The source offset just past `header`'s last token, or zero for a file
/// without a header.
pub fn headerEndOffset(self: *const AST, header: Header) u32 {
    const region = header.to_tokenized_region();
    if (region.end <= region.start) return 0;

    const token_count: u32 = @intCast(self.tokens.tokens.len);
    if (token_count == 0) return 0;

    const last_token = @min(region.end - 1, token_count - 1);
    return self.tokens.resolve(last_token).end.offset;
}

/// Whether the tokenizer reported a problem inside `header`.
///
/// The tokenizer reports problems in source order, except that a byte order
/// mark and source-policy rejections (see `source_rejected`) come first, and it
/// drops the latest ones past its limit. Short of a source-policy rejection,
/// the limit marker therefore never stands for a header problem that is not
/// also reported individually.
pub fn headerHasTokenizeErrors(self: *const AST, header: Header) bool {
    const header_end_offset = self.headerEndOffset(header);
    for (self.tokenize_diagnostics.items) |diagnostic| {
        if (diagnostic.tag == .TooManyTokenizationErrors) continue;
        if (diagnostic.region.start.offset < header_end_offset) return true;
    }
    return false;
}

/// Resolve a token index to a string slice from the source code.
pub fn resolve(self: *const AST, token: Token.Idx) []const u8 {
    const range = self.tokens.resolve(token);
    return self.env.source[@intCast(range.start.offset)..@intCast(range.end.offset)];
}

/// The compiler version a header pins, exactly as written in the source.
///
/// `field_idx` is a header's `roc_version` field. Returns null when its value
/// is not a plain string literal—the parser has already reported that as
/// `invalid_roc_version`, and every later phase treats an unreadable pin as no
/// pin at all rather than guessing at what was meant.
pub fn rocVersionText(self: *const AST, field_idx: RecordField.Idx) ?[]const u8 {
    const field = self.store.getRecordField(field_idx);
    if (field.value != .supplied) return null;
    const token = self.store.singleStringPartToken(field.value.supplied) orelse return null;
    return self.resolve(token);
}

/// Push a qualified name assembled from its interned identifier tokens, as a
/// `key`-tagged pair when `key` is given and as a bare atom otherwise.
///
/// Assembling from interned segments is what makes the name correct: a
/// dotted-identifier token interns as `Bar` but spans the leading `.`, and the
/// parser accepts whitespace between segments, so neither a source slice nor a
/// single token's text spells the name.
fn pushQualifiedName(
    self: *const AST,
    env: *const CommonEnv,
    tree: *SExprTree,
    key: ?[]const u8,
    qualifiers: Token.Span,
    final_token: Token.Idx,
) std.mem.Allocator.Error!void {
    const qualifier_tokens = self.store.tokenSlice(qualifiers);
    const final_ident = self.tokens.resolveIdentifier(final_token) orelse
        base.invariant("AST invariant violated: qualified name token {d} is not an identifier", .{final_token});

    var byte_count = env.getIdent(final_ident).len;
    for (qualifier_tokens) |raw_token| {
        const segment = self.tokens.resolveIdentifier(@intCast(raw_token)) orelse
            base.invariant("AST invariant violated: qualifier token {d} is not an identifier", .{raw_token});
        byte_count += env.getIdent(segment).len + 1;
    }

    const begin = try tree.reserveStringBuffer(byte_count);
    const buffer = tree.reservedStringBuffer(begin);
    var offset: usize = 0;
    for (qualifier_tokens) |raw_token| {
        const segment = self.tokens.resolveIdentifier(@intCast(raw_token)) orelse
            base.invariant("AST invariant violated: qualifier token {d} is not an identifier", .{raw_token});
        const text = env.getIdent(segment);
        std.mem.copyForwards(u8, buffer[offset..][0..text.len], text);
        offset += text.len;
        buffer[offset] = '.';
        offset += 1;
    }
    const final_text = env.getIdent(final_ident);
    std.mem.copyForwards(u8, buffer[offset..][0..final_text.len], final_text);
    offset += final_text.len;
    std.debug.assert(offset == buffer.len);
    if (key) |pair_key| {
        try tree.pushReservedStringPair(pair_key, begin, buffer);
    } else {
        try tree.pushReservedString(begin, buffer);
    }
}

fn pushLiteralTypeSuffix(
    self: *const AST,
    env: *const CommonEnv,
    tree: *SExprTree,
    suffix: LiteralTypeSuffix,
) std.mem.Allocator.Error!void {
    switch (suffix) {
        .path => |path| try self.pushQualifiedName(env, tree, "type", path.qualifiers, path.final_token),
        .deprecated_builtin => |type_name| try tree.pushStringPair("type", env.getIdent(type_name)),
    }
}

/// The explicit type suffix of a literal, such as the `.U64` of `123.U64` or
/// the `.Gui.Color` of `0x05080a.Gui.Color`.
pub const LiteralTypeSuffix = union(enum) {
    /// A suffix written as adjacent `.Upper` segments. `qualifiers` holds every
    /// segment before `final_token`, and is empty for an unqualified suffix.
    path: struct {
        qualifiers: Token.Span,
        final_token: Token.Idx,
    },
    /// The builtin number type named by a deprecated suffix spelled inside the
    /// literal token itself, such as the `u64` of `123u64`.
    deprecated_builtin: base.Ident.Idx,
};

/// Resolves the complete target spelling selected by import parsing.
pub fn resolveImportTarget(self: *const AST, target: ImportTarget) []const u8 {
    const start_offset: usize = self.tokens.resolve(target.start_tok).start.offset;
    const end_offset: usize = self.tokens.resolve(target.lastToken()).end.offset;
    return self.env.source[start_offset..end_offset];
}

/// Identifies whether an import resolves within the current package or through
/// a declared package qualifier.
pub const ImportOrigin = enum(u1) {
    local,
    package,
};

/// The explicit anchor from which a local import path is resolved.
pub const LocalImportBase = enum(u2) {
    importer,
    package_root,
    parent,
};

/// The two import hierarchies are explicit parser output. `module_name_tok`
/// ends the source-module path; `nested_start_tok` and `nested_len` describe
/// only the nested type path after that file boundary.
pub const ImportTarget = struct {
    origin: ImportOrigin,
    base: LocalImportBase,
    parent_count: u16,
    start_tok: Token.Idx,
    path_start_tok: Token.Idx,
    module_name_tok: Token.Idx,
    qualifier_tok: ?Token.Idx,
    nested_start_tok: ?Token.Idx,
    nested_len: u16,

    pub fn hasNestedTypes(self: ImportTarget) bool {
        return self.nested_len != 0;
    }

    pub fn lastToken(self: ImportTarget) Token.Idx {
        if (self.nested_start_tok) |start| {
            return start + self.nested_len - 1;
        }
        return self.module_name_tok;
    }
};

/// Contains properties of the thing to the right of the `import` keyword.
pub const ImportRhs = packed struct {
    /// e.g. 1 in case we use import `as`: `import Module as Mod`
    aliased: u1,
    /// 1 in case the import is qualified, e.g. `pf` in `import pf.Stdout ...`
    qualified: u1,
    has_nested: u1,
    origin: u1,
    base: u2,
    reserved: u26 = 0,
};

// Check that all packed structs are 4 bytes size as they as cast to
// and from a u32
comptime {
    std.debug.assert(@sizeOf(Header.AppHeaderRhs) == 4);
    std.debug.assert(@sizeOf(ImportRhs) == 4);
}

test {
    _ = std.testing.refAllDecls(@This());
}

/// The S-expression node name for a variant: `prefix`, a dash, and the
/// variant's tag name with underscores replaced by dashes.
fn sexprName(comptime prefix: []const u8, comptime tag: anytype) []const u8 {
    comptime {
        var name: [@tagName(tag).len]u8 = @tagName(tag)[0..@tagName(tag).len].*;
        std.mem.replaceScalar(u8, &name, '_', '-');
        const final = name;
        return prefix ++ "-" ++ &final;
    }
}

/// Helper function to convert the AST to a human friendly representation in S-expression format
pub fn toSExprStr(ast: *@This(), gpa: std.mem.Allocator, env: *const CommonEnv, writer: anytype) (Allocator.Error || error{WriteFailed})!void {
    const file = ast.store.getFile();

    var tree = SExprTree.init(gpa);
    defer tree.deinit();

    try file.pushToSExprTree(gpa, env, ast, &tree);

    try tree.toStringPretty(writer, .include_linecol);
}

/// The kind of the type declaration represented:
/// 1. An alias of the form `Foo = (Bar, Baz)`
/// 2. A nominal type of the form `Foo := [Bar, Baz]`
/// 3. An opaque type of the form `Foo :: [Bar, Baz]`
/// 4. A where alias of the form `a.Foo : where [a.method : a -> Str]`, which
///    names a reusable set of method constraints rather than a type.
pub const TypeDeclKind = enum {
    alias,
    nominal,
    @"opaque",
    where_alias,
};

/// Whether an `expect` may run effects.
pub const ExpectKind = enum(u8) {
    /// `expect`: a pure condition, run wherever its statement runs.
    pure,
    /// `expect!`: an effectful condition, written only at the top level and
    /// run only by `roc test` through the platform's isolated-effects host.
    effectful,
};

/// Which iteration protocol a `for` loop uses.
pub const ForKind = enum(u8) {
    /// `for`: calls `iter` on the operand and pulls items with the pure `next`.
    iter,
    /// `for!`: calls `stream` on the operand and pulls items with the effectful `next!`.
    stream,
};

/// Represents a statement.  Not all statements are valid in all positions.
pub const Statement = union(enum) {
    decl: Decl,
    @"var": struct {
        name: Token.Idx,
        body: ?Expr.Idx,
        region: TokenizedRegion,
    },
    expr: struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    crash: struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    dbg: struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },

    expect: struct {
        kind: ExpectKind,
        body: Expr.Idx,
        region: TokenizedRegion,
    },
    @"for": struct {
        kind: ForKind,
        patt: Pattern.Idx,
        expr: Expr.Idx,
        body: Expr.Idx,
        region: TokenizedRegion,
    },
    @"while": struct {
        cond: Expr.Idx,
        body: Expr.Idx,
        region: TokenizedRegion,
    },
    @"return": struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    @"break": struct {
        region: TokenizedRegion,
    },
    @"continue": struct {
        region: TokenizedRegion,
    },
    import: struct {
        target: ImportTarget,
        alias_tok: ?Token.Idx,
        exposes: ExposedItem.Span,
        region: TokenizedRegion,
    },
    /// File import: `import "path" as name : Type`
    /// Embeds file contents as Str or List(U8).
    file_import: struct {
        path_tok: Token.Idx,
        name_tok: Token.Idx,
        type_tok: Token.Idx,
        is_bytes: bool,
        region: TokenizedRegion,
    },
    type_decl: struct {
        header: TypeHeader.Idx,
        /// The declared type. For `.where_alias` declarations this is the
        /// receiver type variable the constraints apply to (the `a` in
        /// `a.Foo : where [...]`).
        anno: TypeAnno.Idx,
        kind: TypeDeclKind,
        /// The constraint set for `.where_alias` declarations. For every other
        /// kind a where clause is invalid, and is preserved only for error
        /// recovery and formatting.
        where: ?Collection.Idx,
        /// Associated items block for .nominal types
        /// (e.g. the curly braces in `Foo := [A, B].{ x = 5 }`)
        associated: ?Associated,
        region: TokenizedRegion,
    },
    type_anno: struct {
        name: Token.Idx,
        anno: TypeAnno.Idx,
        where: ?Collection.Idx,
        is_var: bool,
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub const Decl = struct {
        pattern: Pattern.Idx,
        body: Expr.Idx,
        region: TokenizedRegion,
    };

    /// Push this Statement to the SExprTree stack
    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushStatementToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }

    /// Extract the region from any Statement variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        return switch (self) {
            inline .decl, .@"var", .expr, .import, .type_decl, .crash, .dbg, .expect, .@"for", .@"while", .@"return", .@"break", .@"continue", .type_anno, .malformed, .file_import => |v| v.region,
        };
    }
};

/// Represents a block of statements.
pub const Block = struct {
    /// The statements that constitute the block
    statements: Statement.Span,
    scope: DeclIndex.ScopeIdx,
    region: TokenizedRegion,

    /// Push this Block to the SExprTree stack
    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushBlockToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// Represents associated items for nominal type declarations.
/// Associated items are the statements in the `.{ }` block after a nominal type,
/// e.g., `Foo := [A, B].{ x = 5 }`
pub const Associated = struct {
    /// The statements in the associated items block
    statements: Statement.Span,
    scope: DeclIndex.ScopeIdx,
    region: TokenizedRegion,
};

/// Represents a Pattern used in pattern matching.
pub const Pattern = union(enum) {
    ident: struct {
        ident_tok: Token.Idx,
        region: TokenizedRegion,
    },
    /// A mutable variable binding in a pattern, e.g., `var $x` in `|var $x, y|`
    var_ident: struct {
        ident_tok: Token.Idx,
        region: TokenizedRegion,
    },
    tag: struct {
        tag_tok: Token.Idx,
        args: Pattern.Span,
        qualifiers: Token.Span,
        /// True when the tag was written with an argument list, including an
        /// empty argument list such as `Tag()`.
        has_args: bool = false,
        /// True when written as `Type.(pattern)`—a nominal-value destructure
        /// (the inverse of `Type.(value)` construction), where `tag_tok` is the
        /// nominal type and `args` is the backing pattern. False for ordinary
        /// tag patterns like `Tag(args)` / `Module.Tag`.
        backing_value: bool = false,
        /// True when a nominal record destructure uses the record shorthand
        /// `Type.{ fields }` instead of the general `Type.({ fields })` form.
        /// This implies `backing_value` and exactly one record pattern in `args`.
        record_shorthand: bool = false,
        region: TokenizedRegion,
    },
    int: struct {
        number_tok: Token.Idx,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    frac: struct {
        number_tok: Token.Idx,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    typed_int: struct {
        number_tok: Token.Idx,
        type_suffix: LiteralTypeSuffix,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    typed_frac: struct {
        number_tok: Token.Idx,
        type_suffix: LiteralTypeSuffix,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    string: struct {
        string_tok: Token.Idx,
        region: TokenizedRegion,
        parts: PatternStringPart.Span,
    },
    single_quote: struct {
        token: Token.Idx,
        type_suffix: ?LiteralTypeSuffix = null,
        region: TokenizedRegion,
    },
    record: struct {
        fields: PatternRecordField.Span,
        region: TokenizedRegion,
    },
    list: struct {
        patterns: Pattern.Span,
        region: TokenizedRegion,
    },
    list_rest: struct {
        name: ?Token.Idx,
        region: TokenizedRegion,
    },
    tuple: struct {
        patterns: Pattern.Span,
        region: TokenizedRegion,
    },
    underscore: struct {
        region: TokenizedRegion,
    },
    alternatives: struct {
        patterns: Pattern.Span,
        region: TokenizedRegion,
    },
    as: struct {
        pattern: Pattern.Idx,
        name: Token.Idx,
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    /// Extract the region from any Pattern variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        return switch (self) {
            inline .ident, .var_ident, .tag, .int, .frac, .typed_int, .typed_frac, .string, .single_quote, .record, .list, .list_rest, .tuple, .underscore, .alternatives, .as, .malformed => |v| v.region,
        };
    }

    /// Push this Pattern to the SExprTree stack
    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushPatternToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// A part of a string pattern. Unlike expression strings, interpolation holes
/// in patterns are pattern binders or discards, never expressions.
pub const PatternStringPart = union(enum) {
    text: struct {
        token: Token.Idx,
        region: TokenizedRegion,
    },
    capture: struct {
        name: ?Token.Idx,
        region: TokenizedRegion,
        /// Whether another capture comes before this one with no text between
        /// them. The earlier capture takes all the text, so this one never
        /// matches anything and binds no name.
        unreachable_after_capture: bool,
    },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub fn pushToSExprTree(self: @This(), env: *const CommonEnv, ast: *const AST, tree: *SExprTree) Allocator.Error!void {
        switch (self) {
            .text => |text| {
                const begin = try ast.beginSexprNodeAt(env, tree, "p-string-text", text.region);
                try tree.pushStringPair("raw", ast.resolve(text.token));
                try tree.endNodeWithoutChildren(begin);
            },
            .capture => |capture| {
                const begin = try ast.beginSexprNodeAt(env, tree, "p-string-capture", capture.region);
                if (capture.name) |name| {
                    try tree.pushStringPair("name", ast.resolve(name));
                } else {
                    try tree.pushBoolPair("discard", true);
                }
                try tree.endNodeWithoutChildren(begin);
            },
        }
    }
};

/// TODO
pub const BinOp = struct {
    left: Expr.Idx,
    right: Expr.Idx,
    operator: Token.Idx,
    region: TokenizedRegion,

    /// (binop <op> <left> <right>) e.g. (binop '+' 1 2)
    pub fn pushToSExprTree(self: *const @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushBinOpToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// Records the syntactic interpretation of a pipe target. This distinction is
/// intentionally made by the parser: canonicalization must not infer pipe
/// semantics from the shape of the right-hand expression.
pub const PipeTargetKind = enum {
    ordinary,
    method_call,
};

/// A var update call, `$x->method(args)`. The `->` token is always the token
/// directly before `method_token`.
pub const VarUpdateCall = struct {
    /// The left side of `->`, which canonicalization requires to be a `var`
    /// binding.
    target: Expr.Idx,
    /// The method name after `->`.
    method_token: Token.Idx,
    args: Expr.Span,
    region: TokenizedRegion,

    /// The `->` token.
    pub fn operator(self: VarUpdateCall) Token.Idx {
        return self.method_token - 1;
    }
};

/// A pipe expression and the parser's final syntactic interpretation of its
/// target.
pub const ArrowCall = struct {
    left: Expr.Idx,
    right: Expr.Idx,
    operator: Token.Idx,
    region: TokenizedRegion,
    target_kind: PipeTargetKind = .ordinary,
};

/// Whether a record-field access segment requires the field to be present or
/// queries a runtime-optional field.
pub const FieldAccessMode = enum(u8) {
    required,
    optional,
};

/// One source-ordered segment in a contiguous record-field access path.
///
/// `field_token` is the composite dotted token (`.field` or `.?field`), so it
/// carries the exact source region and spelling of this segment without a
/// synthetic identifier expression.
pub const FieldAccessSegment = struct {
    field_token: Token.Idx,
    mode: FieldAccessMode,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// A maximal contiguous record-field access path.
///
/// Parentheses and non-field suffixes form path boundaries. For example,
/// `a.?b.c.?d` is one node whose receiver is `a` and whose segments are
/// `[b optional, c required, d optional]`, while `(a.?b).c` is two nodes.
pub const FieldAccess = struct {
    receiver: Expr.Idx,
    segments: FieldAccessSegment.Span,
    region: TokenizedRegion,
};

/// TODO
pub const Unary = struct {
    operator: Token.Idx,
    expr: Expr.Idx,
    region: TokenizedRegion,

    /// Push this Unary to the SExprTree stack
    pub fn pushToSExprTree(self: *const @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushUnaryToSExprWork(&work_stack, gpa, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// Represents a delimited collection of other nodes
/// Records the source-requested layout of a comma-separated construct.
pub const CollectionLayout = enum(u8) {
    compact,
    expanded,
};

/// A delimited span of AST nodes and its explicitly requested layout.
pub const Collection = struct {
    span: base.DataSpan,
    region: TokenizedRegion,
    layout: CollectionLayout = .compact,

    pub const Idx = enum(u32) { _ };
};

/// Represents a Roc file.
pub const File = struct {
    header: Header.Idx,
    statements: Statement.Span,
    scope: DeclIndex.ScopeIdx,
    region: TokenizedRegion,

    /// Push this File to the SExprTree stack
    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushFileToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// Represents a module header.
pub const Header = union(enum) {
    app: struct {
        provides: Collection.Idx,
        /// The `pf: platform "..."` entry of `packages`, or null when the
        /// header names no platform. An app that names no platform gets the
        /// built-in Echo platform, exactly as a headerless app does.
        platform_idx: ?RecordField.Idx,
        packages: Collection.Idx,
        /// The optional `roc: "<version>"` entry of `packages`. Like
        /// `platform_idx`, this still appears in `packages` too.
        roc_version: ?RecordField.Idx,
        region: TokenizedRegion,
    },
    module: struct {
        exposes: Collection.Idx,
        region: TokenizedRegion,
    },
    package: struct {
        exposes: Collection.Idx,
        /// The `pf: platform "..."` entry of `packages`, or null when the
        /// package does not directly depend on a platform. The entry remains
        /// in `packages` so formatting and comments preserve source order.
        platform_idx: ?RecordField.Idx,
        packages: Collection.Idx,
        /// The optional `roc: "<version>"` entry of `packages`, which still
        /// appears in `packages` too.
        roc_version: ?RecordField.Idx,
        region: TokenizedRegion,
    },
    platform: struct {
        name: Token.Idx,
        requires_entries: RequiresEntry.Span, // [Model : model] for main : () -> { ... }
        exposes: Collection.Idx,
        packages: Collection.Idx,
        /// The optional `roc: "<version>"` entry of `packages`, which still
        /// appears in `packages` too.
        roc_version: ?RecordField.Idx,
        provides: SymbolMapEntry.Span, // provides { "roc_main": main_for_host! }
        hosted: SymbolMapEntry.Span, // hosted { "roc_stdout_line": Stdout.line! }
        targets: ?TargetsSection.Idx, // Required for new platforms, optional during migration
        region: TokenizedRegion,
    },
    hosted: struct {
        exposes: Collection.Idx,
        region: TokenizedRegion,
    },
    type_module: struct {
        region: TokenizedRegion,
    },
    default_app: struct {
        // Stores reference to the main! function
        // This will be filled in during canonicalization when main! is found
        main_fn_idx: u32, // Will store CIR Def.Idx
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const Idx = enum(u32) { _ };

    pub const AppHeaderRhs = packed struct { num_packages: u10, num_provides: u22 };

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushHeaderToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }

    /// Extract the region from any Header variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        return switch (self) {
            inline .app, .module, .package, .platform, .hosted, .type_module, .default_app, .malformed => |v| v.region,
        };
    }
};

/// TODO
pub const ExposedItem = union(enum) {
    lower_ident: struct {
        as: ?Token.Idx,
        ident: Token.Idx,
        qualifiers: Token.Span,
        region: TokenizedRegion,
    },
    upper_ident: struct {
        as: ?Token.Idx,
        ident: Token.Idx,
        qualifiers: Token.Span,
        region: TokenizedRegion,
    },
    upper_ident_star: struct {
        ident: Token.Idx,
        qualifiers: Token.Span,
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub fn pushToSExprTree(self: @This(), env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        switch (self) {
            .lower_ident => |i| {
                const begin = try ast.beginSexprNodeAt(env, tree, "exposed-lower-ident", i.region);

                const attrs = tree.beginNode();

                const text_begin = try tree.beginNamedNode("text");
                const ident_idx = ast.tokens.resolveIdentifier(i.ident) orelse {
                    // Fallback for malformed tokens
                    try tree.pushString("MALFORMED");
                    try tree.endNodeWithoutChildren(text_begin);
                    try tree.endNode(begin, attrs);
                    return;
                };
                const text = env.getIdent(ident_idx);
                try tree.pushString(text);
                try tree.endNodeWithoutChildren(text_begin);

                // as attribute if present
                if (i.as) |a| {
                    const as_ident = ast.tokens.resolveIdentifier(a) orelse {
                        try tree.pushStringPair("as", "MALFORMED");
                        try tree.endNode(begin, attrs);
                        return;
                    };
                    const as_text = env.getIdent(as_ident);
                    try tree.pushStringPair("as", as_text);
                }

                try tree.endNode(begin, attrs);
            },
            .upper_ident => |i| {
                const begin = try ast.beginSexprNodeAt(env, tree, "exposed-upper-ident", i.region);

                // text attribute
                const token = ast.tokens.tokens.get(i.ident);
                const text = env.getIdent(token.extra.interned);
                try tree.pushStringPair("text", text);

                // as attribute if present
                if (i.as) |a| {
                    const as_tok = ast.tokens.tokens.get(a);
                    const as_text = env.getIdent(as_tok.extra.interned);
                    try tree.pushStringPair("as", as_text);
                }

                const attrs = tree.beginNode();

                try tree.endNode(begin, attrs);
            },
            .upper_ident_star => |i| {
                const begin = try ast.beginSexprNodeAt(env, tree, "exposed-upper-ident-star", i.region);

                // text attribute
                try ast.pushQualifiedName(env, tree, "text", i.qualifiers, i.ident);
                try tree.endNodeWithoutChildren(begin);
            },
            .malformed => |m| {
                const begin = try ast.beginSexprNodeAt(env, tree, "exposed-malformed", m.region);

                // reason attribute
                const reason_begin = try tree.beginNamedNode("reason");
                try tree.pushString(@tagName(m.reason));
                try tree.endNodeWithoutChildren(reason_begin);

                // region info
                try ast.appendRegionInfoToSexprTree(env, tree, m.region);

                try tree.endNodeWithoutChildren(begin);
            },
        }
    }

    /// Extract the region from any ExposedItem variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        return switch (self) {
            inline .lower_ident, .upper_ident, .upper_ident_star, .malformed => |v| v.region,
        };
    }
};

/// A targets section in a platform header
pub const TargetsSection = struct {
    inputs_dir: ?Token.Idx, // "inputs_dir:" directive string literal
    /// Per-target entries, and the section's `isolated` entry if it has one.
    entries: TargetEntry.Span,
    region: TokenizedRegion,

    /// The name of the entry that is not a target: its record maps each
    /// input file an isolated-effects link replaces to the file replacing
    /// it. The entries of that record are named by string content tokens.
    pub const isolated_entry_name = "isolated";

    pub const Idx = enum(u32) { _ };
};

/// An entry mapping a linker symbol string to a platform function:
/// `"roc_main": main_for_host!` (provides) or `"roc_stdout_line": Stdout.line!` (hosted)
pub const SymbolMapEntry = struct {
    symbol: Token.Idx, // StringPart token holding the linker symbol text
    module: ?Token.Idx, // UpperIdent for qualified functions (e.g. Stdout); null for bare ones
    func: Token.Idx, // LowerIdent (or NoSpaceDotLowerIdent when qualified) naming the function
    region: TokenizedRegion,

    /// The identifier path below the module qualifier (e.g. `Idx.get!`).
    /// Discovery and canonicalization must name the same exposed declaration.
    pub fn functionPath(entry: SymbolMapEntry, ast: *const AST, gpa: std.mem.Allocator, buf: *std.ArrayList(u8)) std.mem.Allocator.Error!?[]const u8 {
        const first = if (entry.module) |module| module + 1 else entry.func;
        if (first == entry.func) {
            const ident = ast.tokens.resolveIdentifier(first) orelse return null;
            return ast.env.getIdent(ident);
        }
        buf.clearRetainingCapacity();
        var token = first;
        while (token <= entry.func) : (token += 1) {
            const ident = ast.tokens.resolveIdentifier(token) orelse return null;
            if (buf.items.len != 0) try buf.append(gpa, '.');
            try buf.appendSlice(gpa, ast.env.getIdent(ident));
        }
        return buf.items;
    }

    pub const Idx = enum(u32) { _ };
    pub const Span = struct {
        span: base.DataSpan,
        region: TokenizedRegion = TokenizedRegion.empty(),
        layout: CollectionLayout = .compact,
    };
};

/// Single target entry: x64musl: { inputs: ["crt1.o", "host.o", app], output: Exe }
pub const TargetEntry = struct {
    target: Token.Idx, // LowerIdent token (e.g., x64musl, arm64mac)
    config: TargetConfig.Idx,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// File item in target list
pub const TargetFile = union(enum) {
    string_literal: ?Token.Idx, // Content token for "crt1.o"; null for ""
    special_ident: Token.Idx, // app, win_gui
    malformed: struct { reason: Diagnostic.Tag, region: TokenizedRegion },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// Per-target configuration inside a target entry record.
pub const TargetConfig = struct {
    entries: TargetConfigEntry.Span,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
};

/// A single field in a target configuration record.
pub const TargetConfigEntry = struct {
    name: Token.Idx,
    value: TargetConfigValue.Idx,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// Literal or top-level identifier syntax accepted in target configuration.
pub const TargetConfigValue = union(enum) {
    int_literal: Token.Idx,
    string_literal: ?Token.Idx,
    tag_literal: Token.Idx,
    ident: Token.Idx,
    list: TargetConfigValue.Span,
    files: TargetFile.Span,
    malformed: struct { reason: Diagnostic.Tag, region: TokenizedRegion },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// A type alias mapping in a for-clause: Model : model
/// Maps an uppercase alias (Model) to a lowercase rigid variable (model)
pub const ForClauseTypeAlias = struct {
    /// The alias name token (e.g., "Model") - UpperIdent
    alias_name: Token.Idx,
    /// The rigid variable name token (e.g., "model") - LowerIdent
    rigid_name: Token.Idx,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// A requires entry with for-clause: [Model : model] for main : () -> { ... }
pub const RequiresEntry = struct {
    /// Type aliases: [Model : model, Foo : foo]
    type_aliases: ForClauseTypeAlias.Span,
    /// The entrypoint name token (e.g., "main") - LowerIdent
    entrypoint_name: Token.Idx,
    /// The type annotation for this entrypoint
    type_anno: TypeAnno.Idx,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan, region: TokenizedRegion = TokenizedRegion.empty() };
};

/// TODO
pub const TypeHeader = struct {
    name: Token.Idx,
    args: TypeAnno.Span,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
};

/// TODO
pub const TypeAnno = union(enum) {
    apply: struct {
        args: TypeAnno.Span,
        region: TokenizedRegion,
    },
    ty_var: struct {
        tok: Token.Idx,
        region: TokenizedRegion,
    },
    underscore_type_var: struct {
        tok: Token.Idx,
        region: TokenizedRegion,
    },
    underscore: struct {
        region: TokenizedRegion,
    },
    ty: struct {
        token: Token.Idx,
        qualifiers: Token.Span,
        region: TokenizedRegion,
    },
    tag_union: struct {
        tags: TypeAnno.Span,
        /// Extension for open tag unions
        ext: Ext,
        region: TokenizedRegion,
    },
    tuple: struct {
        annos: TypeAnno.Span,
        region: TokenizedRegion,
    },
    record: struct {
        fields: AnnoRecordField.Span,
        ext: Ext,
        region: TokenizedRegion,
    },
    @"fn": struct {
        args: TypeAnno.Span,
        ret: TypeAnno.Idx,
        effectful: bool,
        region: TokenizedRegion,
    },
    parens: struct {
        anno: TypeAnno.Idx,
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    /// Extension of a tag union or record type annotation
    pub const Ext = union(enum) {
        /// Closed: `[A, B, C]` or `{ name: Str }`
        closed,
        /// Anonymous open: `[A, B, ..]` or `{ name: Str, .. }` - stores the DoubleDot token index
        open: Token.Idx,
        /// Named open: `[A, B, ..ext]` or `{ name: Str, ..ext }`
        named: struct { anno: TypeAnno.Idx, region: TokenizedRegion },
    };

    /// Node `rhs` word of a tag union or record type annotation.
    pub const ExtRhs = packed struct {
        /// 0 = closed, 1 = anonymous open, 2 = named open
        ext_kind: u2,
        _padding: u30 = 0,
    };

    pub const TypeAnnoFnRhs = packed struct { effectful: u1, args_len: u31 };

    /// Extract the region from any TypeAnno variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        switch (self) {
            inline .apply, .ty_var, .underscore_type_var, .underscore, .ty, .tag_union, .tuple, .record, .@"fn", .parens, .malformed => |a| return a.region,
        }
    }

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushTypeAnnoToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// TODO
pub const AnnoRecordField = struct {
    name: Token.Idx,
    /// The `?` token when this field is optional, or `null` for a required field.
    optional_mark: ?Token.Idx,
    ty: TypeAnno.Idx,
    /// The default value expression for a defaulted field (`a : U8 ?? 10`),
    /// or `null` for a field with no default.
    default_value: ?Expr.Idx = null,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushAnnoRecordFieldToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// The clause of a `where` constraint
///
/// Where clauses specify constraints on type variables that must be satisfied
/// for a function or type to be valid. They enable generic programming with
/// compile-time guarantees about available capabilities.
pub const WhereClause = union(enum) {
    /// Module method constraint specifying a method must exist in the module containing a type.
    ///
    /// This is the most common form of where clause constraint. It specifies that
    /// a type variable must come from a module that provides a specific method.
    ///
    /// Examples:
    /// ```roc
    /// convert : a -> b where [a.to_b : a -> b]
    /// decode : List(U8) -> a where [a.decode : List(U8) -> a]
    /// hash : a -> U64 where [a.hash : a -> U64]
    /// ```
    mod_method: struct {
        var_tok: Token.Idx,
        name_tok: Token.Idx,
        anno: TypeAnno.Idx,
        region: TokenizedRegion,
    },

    /// Where alias constraint.
    ///
    /// Specifies that a type variable must satisfy every constraint named by a
    /// where alias. This avoids writing the same constraints out repeatedly,
    /// which is cumbersome and error prone.
    ///
    /// `alias` names the where alias being applied, and is a `ty` (or an
    /// `apply` over one) so that module qualification and arguments resolve
    /// exactly the way they do for any other type name.
    ///
    /// Example:
    /// ```roc
    /// elem.Sort : where [elem.order : elem -> [Before, Same, After]]
    ///
    /// sort : List(elem) -> List(elem) where [elem.Sort]
    /// ```
    mod_alias: struct {
        var_tok: Token.Idx,
        alias: TypeAnno.Idx,
        region: TokenizedRegion,
    },

    /// Malformed where clause that failed to parse correctly.
    ///
    /// Contains diagnostic information about what went wrong during parsing.
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },
    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushWhereClauseToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }

    /// Extract the region from any WhereClause variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        switch (self) {
            inline .mod_method, .mod_alias, .malformed => |m| return m.region,
        }
    }

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };
};

/// Represents an expression.
pub const Expr = union(enum) {
    int: struct {
        token: Token.Idx,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    frac: struct {
        token: Token.Idx,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    /// An integer with an explicit type annotation: `123.U64`
    /// Deprecated suffix syntax such as `123u64` is desugared to this form during parsing.
    typed_int: struct {
        token: Token.Idx,
        type_suffix: LiteralTypeSuffix,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    /// A fractional number with an explicit type annotation: `3.14.Dec`
    /// Deprecated suffix syntax such as `3.14dec` is desugared to this form during parsing.
    typed_frac: struct {
        token: Token.Idx,
        type_suffix: LiteralTypeSuffix,
        literal: NumericLiteral.Idx,
        region: TokenizedRegion,
    },
    single_quote: struct {
        token: Token.Idx,
        type_suffix: ?LiteralTypeSuffix = null,
        region: TokenizedRegion,
    },
    string_part: struct { // TODO: this should be more properly represented in its own union enum
        token: Token.Idx,
        region: TokenizedRegion,
    },
    string: StringLike,
    multiline_string: StringLike,
    typed_string: TypedStringLike,
    typed_multiline_string: TypedStringLike,
    list: struct {
        items: Expr.Span,
        region: TokenizedRegion,
    },
    tuple: struct {
        items: Expr.Span,
        region: TokenizedRegion,
    },
    record: struct {
        fields: RecordField.Span,
        /// Record extension: { ..person, field: value }
        ext: ?Expr.Idx,
        region: TokenizedRegion,
    },
    tag: TagExpr,
    lambda: struct {
        args: Pattern.Span,
        body: Expr.Idx,
        region: TokenizedRegion,
    },
    apply: struct {
        args: Expr.Span,
        @"fn": Expr.Idx,
        region: TokenizedRegion,
    },
    record_updater: struct {
        token: Token.Idx,
        region: TokenizedRegion,
    },
    /// A maximal contiguous record-field access path. Each segment explicitly
    /// records required (`.field`) or optional (`.?field`) access.
    field_access: FieldAccess,
    /// Attached method call, written `receiver.method(args)`.
    method_call: struct {
        receiver: Expr.Idx,
        method_token: Token.Idx,
        args: Expr.Span,
        region: TokenizedRegion,
    },
    /// Tuple element access: `tuple.0`, `tuple.1`, etc.
    tuple_access: struct {
        /// The tuple expression being accessed
        expr: Expr.Idx,
        /// The token containing the element index (NoSpaceDotInt or DotInt)
        elem_token: Token.Idx,
        region: TokenizedRegion,
    },
    /// An access with nothing after its dot: `value.` or `f(x).`. It is a
    /// syntax error, reported when it is parsed, that keeps its receiver.
    incomplete_access: struct {
        /// The expression before the dot
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    arrow_call: ArrowCall,
    /// Var update call, written `$x->method(args)`.
    var_update_call: VarUpdateCall,
    bin_op: BinOp,
    suffix_single_question: Unary,
    unary_op: Unary,
    if_then_else: struct {
        condition: Expr.Idx,
        then: Expr.Idx,
        @"else": Expr.Idx,
        region: TokenizedRegion,
    },
    if_without_else: struct {
        condition: Expr.Idx,
        then: Expr.Idx,
        region: TokenizedRegion,
    },
    match: struct {
        expr: Expr.Idx,
        branches: MatchBranch.Span,
        region: TokenizedRegion,
    },
    ident: struct {
        token: Token.Idx,
        qualifiers: Token.Span,
        region: TokenizedRegion,
    },
    dbg: struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    crash: struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    record_builder: struct {
        mapper: Expr.Idx,
        fields: RecordField.Span,
        region: TokenizedRegion,
    },
    nominal_record: struct {
        mapper: Expr.Idx,
        backing: Expr.Idx,
        region: TokenizedRegion,
    },
    nominal_apply: struct {
        mapper: Expr.Idx,
        args: Expr.Span,
        region: TokenizedRegion,
    },
    ellipsis: struct {
        region: TokenizedRegion,
    },
    @"break": struct {
        region: TokenizedRegion,
    },
    @"continue": struct {
        region: TokenizedRegion,
    },
    @"return": struct {
        expr: Expr.Idx,
        region: TokenizedRegion,
    },
    block: Block,
    for_expr: struct {
        kind: ForKind,
        patt: Pattern.Idx,
        expr: Expr.Idx,
        body: Expr.Idx,
        region: TokenizedRegion,
    },
    malformed: struct {
        reason: Diagnostic.Tag,
        region: TokenizedRegion,
    },

    pub const StringLike = struct {
        token: Token.Idx,
        region: TokenizedRegion,
        parts: Expr.Span,
    };

    /// A string literal with an explicit type suffix, e.g. `"foo".MyType`.
    pub const TypedStringLike = struct {
        token: Token.Idx,
        type_suffix: LiteralTypeSuffix,
        region: TokenizedRegion,
        parts: Expr.Span,
    };

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    /// Extract the region from any Expr variant
    pub fn to_tokenized_region(self: @This()) TokenizedRegion {
        return switch (self) {
            inline .ident, .int, .frac, .typed_int, .typed_frac, .string, .multiline_string, .typed_string, .typed_multiline_string, .tag, .list, .record, .tuple, .field_access, .method_call, .tuple_access, .incomplete_access, .arrow_call, .var_update_call, .lambda, .record_updater, .bin_op, .unary_op, .suffix_single_question, .apply, .if_then_else, .if_without_else, .match, .dbg, .crash, .block, .record_builder, .nominal_record, .nominal_apply, .ellipsis, .@"break", .@"continue", .@"return", .for_expr, .malformed, .string_part, .single_quote => |v| v.region,
        };
    }

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushExprToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// TODO
pub const PatternRecordField = struct {
    /// The field name, or `null` for a bare rest pattern (`..`), which has no name.
    name: ?Token.Idx,
    value: ?Pattern.Idx,
    rest: bool,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    /// In `var $x` the label and binder share a token; in `$x: var $x` they don't.
    pub fn isVarShorthand(field: PatternRecordField, store: *const NodeStore) bool {
        return switch (store.getPattern(field.value orelse return false)) {
            .var_ident => |binder| binder.ident_tok == field.name,
            else => false,
        };
    }
};

/// One field in an expression record. A field's value is exactly one of:
/// supplied (`x: expr`), punned (`x` alone), or unset (`x: _`)—unset marks
/// the field Missing in a construction or update rather than carrying a
/// value expression.
pub const RecordField = struct {
    name: Token.Idx,
    value: Value,
    region: TokenizedRegion,

    pub const Value = union(enum) {
        supplied: Expr.Idx,
        punned,
        unset,

        pub fn asSupplied(self: Value) ?Expr.Idx {
            return switch (self) {
                .supplied => |idx| idx,
                .punned, .unset => null,
            };
        }
    };

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushHeaderRecordFieldToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

/// A tag expr
pub const TagExpr = struct {
    token: Token.Idx,
    qualifiers: Token.Span,
    region: TokenizedRegion,
};

/// A match branch
pub const MatchBranch = struct {
    pattern: Pattern.Idx,
    body: Expr.Idx,
    guard: ?Expr.Idx,
    region: TokenizedRegion,

    pub const Idx = enum(u32) { _ };
    pub const Span = struct { span: base.DataSpan };

    pub fn pushToSExprTree(self: @This(), gpa: std.mem.Allocator, env: *const CommonEnv, ast: *const AST, tree: *SExprTree) std.mem.Allocator.Error!void {
        var work_stack: std.ArrayList(SExprWorkItem) = .empty;
        defer work_stack.deinit(gpa);
        try pushMatchBranchToSExprWork(&work_stack, gpa, env, ast, tree, self);
        try drainSExprWorkStack(&work_stack, gpa, env, ast, tree);
    }
};

const SExprWorkItem = union(enum) {
    end_node: struct {
        begin: SExprTree.NodeBegin,
        attrs: SExprTree.NodeBegin,
    },
    end_node_without_children: SExprTree.NodeBegin,
    header_idx: Header.Idx,
    statement_idx: Statement.Idx,
    pattern_idx: Pattern.Idx,
    pattern_record_field_idx: PatternRecordField.Idx,
    expr_idx: Expr.Idx,
    expr_record_field_idx: RecordField.Idx,
    header_record_field_idx: RecordField.Idx,
    type_anno_idx: TypeAnno.Idx,
    anno_record_field_idx: AnnoRecordField.Idx,
    where_clause_idx: WhereClause.Idx,
    match_branch_idx: MatchBranch.Idx,
    statements_wrapper: Statement.Span,
    where_wrapper: Collection.Idx,
    associated_wrapper: Associated,
    tags_wrapper: TypeAnno.Span,
    ty_record_ext_named: TypeAnno.Idx,
    ty_record_ext_open,
    default_wrapper: Expr.Idx,
    match_branches_wrapper: MatchBranch.Span,
    guard_wrapper: Expr.Idx,
    backing_wrapper: Expr.Idx,
    expr_args_wrapper: Expr.Span,
    field_access_segments: FieldAccessSegment.Span,
    push_static_atom: []const u8,
    push_token_string: Token.Idx,
    exposes_wrapper: Collection.Idx,
    provides_wrapper: Collection.Idx,
    packages_wrapper: Collection.Idx,
    platform_requires: RequiresEntry.Span,
    platform_requires_entry: RequiresEntry.Idx,
    platform_provides: SymbolMapEntry.Span,
    platform_hosted: SymbolMapEntry.Span,
};

fn makeStatementWorkItem(idx: Statement.Idx) SExprWorkItem {
    return .{ .statement_idx = idx };
}

fn makePatternWorkItem(idx: Pattern.Idx) SExprWorkItem {
    return .{ .pattern_idx = idx };
}

fn makePatternRecordFieldWorkItem(idx: PatternRecordField.Idx) SExprWorkItem {
    return .{ .pattern_record_field_idx = idx };
}

fn makeExprWorkItem(idx: Expr.Idx) SExprWorkItem {
    return .{ .expr_idx = idx };
}

fn makeExprRecordFieldWorkItem(idx: RecordField.Idx) SExprWorkItem {
    return .{ .expr_record_field_idx = idx };
}

fn makeHeaderRecordFieldWorkItem(idx: RecordField.Idx) SExprWorkItem {
    return .{ .header_record_field_idx = idx };
}

fn makeTypeAnnoWorkItem(idx: TypeAnno.Idx) SExprWorkItem {
    return .{ .type_anno_idx = idx };
}

fn makeAnnoRecordFieldWorkItem(idx: AnnoRecordField.Idx) SExprWorkItem {
    return .{ .anno_record_field_idx = idx };
}

fn makeWhereClauseWorkItem(idx: WhereClause.Idx) SExprWorkItem {
    return .{ .where_clause_idx = idx };
}

fn makeMatchBranchWorkItem(idx: MatchBranch.Idx) SExprWorkItem {
    return .{ .match_branch_idx = idx };
}

fn makeRequiresEntryWorkItem(idx: RequiresEntry.Idx) SExprWorkItem {
    return .{ .platform_requires_entry = idx };
}

fn appendReversedSlice(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    comptime IdxType: type,
    slice: []const IdxType,
    comptime makeItem: fn (IdxType) SExprWorkItem,
) std.mem.Allocator.Error!void {
    try work_stack.ensureUnusedCapacity(gpa, slice.len);
    var i = slice.len;
    while (i > 0) {
        i -= 1;
        work_stack.appendAssumeCapacity(makeItem(slice[i]));
    }
}

fn pushFileToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    file: File,
) std.mem.Allocator.Error!void {
    const begin = try ast.beginSexprNodeAt(env, tree, "file", file.region);
    const attrs = tree.beginNode();
    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    try work_stack.append(gpa, .{ .statements_wrapper = file.statements });
    try work_stack.append(gpa, .{ .header_idx = file.header });
}

/// Record which dependency-record entry pins the compiler version. The
/// entry also appears under `packages`; this says it was recognized as the
/// pin rather than as a dependency named `roc`.
fn pushRocVersionToSExprTree(
    roc_version: ?RecordField.Idx,
    ast: *const AST,
    tree: *SExprTree,
) std.mem.Allocator.Error!void {
    const field_idx = roc_version orelse return;
    try tree.pushStringPair("roc-version", ast.rocVersionText(field_idx) orelse "");
}

fn pushHeaderToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    header: Header,
) std.mem.Allocator.Error!void {
    switch (header) {
        .app => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "app", a.region);
            try pushRocVersionToSExprTree(a.roc_version, ast, tree);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .packages_wrapper = a.packages });
            if (a.platform_idx) |platform_idx| {
                try work_stack.append(gpa, .{ .header_record_field_idx = platform_idx });
            }
            try work_stack.append(gpa, .{ .provides_wrapper = a.provides });
        },
        .module => |module| {
            const begin = try ast.beginSexprNodeAt(env, tree, "module", module.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .exposes_wrapper = module.exposes });
        },
        .package => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "package", a.region);
            try pushRocVersionToSExprTree(a.roc_version, ast, tree);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .packages_wrapper = a.packages });
            try work_stack.append(gpa, .{ .exposes_wrapper = a.exposes });
        },
        .platform => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "platform", a.region);
            try tree.pushStringPair("name", ast.resolve(a.name));
            try pushRocVersionToSExprTree(a.roc_version, ast, tree);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });

            if (a.hosted.span.len > 0) {
                try work_stack.append(gpa, .{ .platform_hosted = a.hosted });
            }
            try work_stack.append(gpa, .{ .platform_provides = a.provides });
            try work_stack.append(gpa, .{ .packages_wrapper = a.packages });
            try work_stack.append(gpa, .{ .exposes_wrapper = a.exposes });
            try work_stack.append(gpa, .{ .platform_requires = a.requires_entries });
        },
        .hosted => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "hosted", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .exposes_wrapper = a.exposes });
        },
        .type_module => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "type-mod", a.region);
            try tree.endNodeWithoutChildren(begin);
        },
        .default_app => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "default-app", a.region);
            const attrs = tree.beginNode();
            try tree.pushStringPairFmt("main-fn-idx", "{d}", .{a.main_fn_idx});
            try tree.endNode(begin, attrs);
        },
        .malformed => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "malformed-header", a.region);
            try tree.pushStringPair("tag", @tagName(a.reason));
            try tree.endNodeWithoutChildren(begin);
        },
    }
}

fn pushStatementToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    stmt: Statement,
) std.mem.Allocator.Error!void {
    switch (stmt) {
        .decl => |decl| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-decl", decl.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = decl.body });
            try work_stack.append(gpa, .{ .pattern_idx = decl.pattern });
        },
        .@"var" => |v| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-var", v.region);
            const name_str = ast.resolve(v.name);
            try tree.pushStringPair("name", name_str);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            if (v.body) |body| {
                try work_stack.append(gpa, .{ .expr_idx = body });
            }
        },
        .expr => |expr| {
            try work_stack.append(gpa, .{ .expr_idx = expr.expr });
        },
        .import => |import| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-import", import.region);

            // The target's tokens without the whitespace and comments
            // the source may hold between them.
            var full_module_name: std.ArrayList(u8) = .empty;
            defer full_module_name.deinit(gpa);
            var target_tok = import.target.start_tok;
            while (target_tok <= import.target.lastToken()) : (target_tok += 1) {
                try full_module_name.appendSlice(gpa, ast.resolve(target_tok));
            }
            try tree.pushStringPair("raw", full_module_name.items);

            // alias e.g. `OUT` in `import pf.Stdout as OUT`
            if (import.alias_tok) |tok| {
                const alias_str = ast.resolve(tok);
                try tree.pushStringPair("alias", alias_str);
            }

            const attrs = tree.beginNode();

            // exposed identifiers e.g. [foo, bar] in `import pf.Stdout exposing [foo, bar]`
            const exposed_slice = ast.store.exposedItemSlice(import.exposes);
            if (exposed_slice.len > 0) {
                const exposed = try tree.beginNamedNode("exposing");
                const attrs2 = tree.beginNode();
                for (exposed_slice) |e| {
                    try ast.store.getExposedItem(e).pushToSExprTree(env, ast, tree);
                }
                try tree.endNode(exposed, attrs2);
            }
            try tree.endNode(begin, attrs);
        },
        .file_import => |fi| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-file-import", fi.region);
            const attrs = tree.beginNode();

            try tree.pushStringPair("path", ast.resolve(fi.path_tok));
            try tree.pushStringPair("name", ast.resolve(fi.name_tok));
            try tree.pushStringPair("type", if (fi.is_bytes) "List(U8)" else "Str");

            try tree.endNode(begin, attrs);
        },
        .type_decl => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-type-decl", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });

            if (a.associated) |assoc| {
                try work_stack.append(gpa, .{ .associated_wrapper = assoc });
            }
            if (a.where) |where_coll| {
                try work_stack.append(gpa, .{ .where_wrapper = where_coll });
            }
            try work_stack.append(gpa, .{ .type_anno_idx = a.anno });

            // Emit header first (before anno, where, associated).
            const header = try tree.beginNamedNode("header");
            const header_node = ast.store.nodes.get(@fromBackingInt(@intCast(@backingInt(a.header))));
            if (header_node.tag == .malformed) {
                try ast.appendRegionInfoToSexprTree(env, tree, header_node.region);
                try tree.pushStringPair("name", "<malformed>");
                const attrs2 = tree.beginNode();
                const args_begin = try tree.beginNamedNode("args");
                try tree.endNodeWithoutChildren(args_begin);
                try tree.endNode(header, attrs2);
            } else {
                const ty_header = ast.store.getTypeHeader(a.header) catch unreachable; // Malformed handled above
                try ast.appendRegionInfoToSexprTree(env, tree, ty_header.region);
                try tree.pushStringPair("name", ast.resolve(ty_header.name));
                const attrs2 = tree.beginNode();

                const args_begin = try tree.beginNamedNode("args");
                const args_node = tree.beginNode();

                try work_stack.append(gpa, .{ .end_node = .{ .begin = header, .attrs = attrs2 } });
                try work_stack.append(gpa, .{ .end_node = .{ .begin = args_begin, .attrs = args_node } });
                try appendReversedSlice(work_stack, gpa, TypeAnno.Idx, ast.store.typeAnnoSlice(ty_header.args), makeTypeAnnoWorkItem);
            }
        },
        inline .crash, .dbg, .@"return" => |a, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("s", tag), a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .expect => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, switch (a.kind) {
                .pure => "s-expect",
                .effectful => "s-expect-effectful",
            }, a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.body });
        },
        .@"for" => |a| {
            const begin = tree.beginNode();
            try tree.pushStaticAtom(switch (a.kind) {
                .iter => "s-for",
                .stream => "s-for-bang",
            });
            try ast.appendRegionInfoToSexprTree(env, tree, a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.body });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
            try work_stack.append(gpa, .{ .pattern_idx = a.patt });
        },
        .@"while" => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-while", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.body });
            try work_stack.append(gpa, .{ .expr_idx = a.cond });
        },
        .@"break" => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-break", a.region);
            try tree.endNodeWithoutChildren(begin);
        },
        .@"continue" => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-continue", a.region);
            try tree.endNodeWithoutChildren(begin);
        },
        .type_anno => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-type-anno", a.region);
            try tree.pushStringPair("name", ast.resolve(a.name));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            if (a.where) |where_coll| {
                try work_stack.append(gpa, .{ .where_wrapper = where_coll });
            }
            try work_stack.append(gpa, .{ .type_anno_idx = a.anno });
        },
        .malformed => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "s-malformed", a.region);
            try tree.pushStringPair("tag", @tagName(a.reason));
            try tree.endNodeWithoutChildren(begin);
        },
    }
}

fn pushBlockToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    block: Block,
) std.mem.Allocator.Error!void {
    const begin = try ast.beginSexprNodeAt(env, tree, "e-block", block.region);
    const attrs = tree.beginNode();

    const statements = try tree.beginNamedNode("statements");
    const attrs2 = tree.beginNode();
    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    try work_stack.append(gpa, .{ .end_node = .{ .begin = statements, .attrs = attrs2 } });
    try appendReversedSlice(work_stack, gpa, Statement.Idx, ast.store.statementSlice(block.statements), makeStatementWorkItem);
}

fn pushPatternToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    pattern: Pattern,
) std.mem.Allocator.Error!void {
    switch (pattern) {
        inline .ident, .var_ident => |ident, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("p", tag), ident.region);

            const raw_begin = try tree.beginNamedNode("raw");
            try tree.pushString(ast.resolve(ident.ident_tok));
            try tree.endNodeWithoutChildren(raw_begin);
            const attrs = tree.beginNode();

            try tree.endNode(begin, attrs);
        },
        .tag => |tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-tag", tag.region);
            try tree.pushStringPair("raw", ast.resolve(tag.tag_tok));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Pattern.Idx, ast.store.patternSlice(tag.args), makePatternWorkItem);
        },
        inline .int, .frac => |num, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("p", tag), num.region);
            try tree.pushStringPair("raw", ast.resolve(num.number_tok));
            try tree.endNodeWithoutChildren(begin);
        },
        inline .typed_int, .typed_frac => |num, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("p", tag), num.region);
            try tree.pushStringPair("raw", ast.resolve(num.number_tok));
            try ast.pushLiteralTypeSuffix(env, tree, num.type_suffix);
            try tree.endNodeWithoutChildren(begin);
        },
        .string => |str| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-string", str.region);
            try tree.pushStringPair("raw", ast.resolve(str.string_tok));
            const attrs = tree.beginNode();
            for (ast.store.patternStringPartSlice(str.parts)) |part_idx| {
                try ast.store.getPatternStringPart(part_idx).pushToSExprTree(env, ast, tree);
            }
            try tree.endNode(begin, attrs);
        },
        .single_quote => |sq| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-single-quote", sq.region);
            try tree.pushStringPair("raw", ast.resolve(sq.token));
            if (sq.type_suffix) |type_suffix| {
                try ast.pushLiteralTypeSuffix(env, tree, type_suffix);
            }
            try tree.endNodeWithoutChildren(begin);
        },
        .record => |rec| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-record", rec.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, PatternRecordField.Idx, ast.store.patternRecordFieldSlice(rec.fields), makePatternRecordFieldWorkItem);
        },
        inline .list, .tuple => |list, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("p", tag), list.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Pattern.Idx, ast.store.patternSlice(list.patterns), makePatternWorkItem);
        },
        .list_rest => |rest| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-list-rest", rest.region);

            if (rest.name) |name_tok| {
                try tree.pushStringPair("name", ast.resolve(name_tok));
            }
            const attrs = tree.beginNode();

            try tree.endNode(begin, attrs);
        },
        .underscore => {
            const begin = try tree.beginNamedNode("p-underscore");
            try tree.endNodeWithoutChildren(begin);
        },
        .alternatives => |a| {
            const begin = try tree.beginNamedNode("p-alternatives");
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Pattern.Idx, ast.store.patternSlice(a.patterns), makePatternWorkItem);
        },
        .as => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-as", a.region);
            try tree.pushStringPair("name", ast.resolve(a.name));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .pattern_idx = a.pattern });
        },
        .malformed => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "p-malformed", a.region);
            try tree.pushStringPair("tag", @tagName(a.reason));
            try tree.endNodeWithoutChildren(begin);
        },
    }
}

fn pushBinOpToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    bin_op: *const BinOp,
) std.mem.Allocator.Error!void {
    const begin = tree.beginNode();

    try tree.pushStaticAtom("e-binop");
    try ast.appendRegionInfoToSexprTree(env, tree, bin_op.region);

    const op_begin = try tree.beginNamedNode("op");
    try tree.pushString(ast.resolve(bin_op.operator));
    try tree.endNodeWithoutChildren(op_begin);
    const attrs = tree.beginNode();

    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    try work_stack.append(gpa, .{ .expr_idx = bin_op.right });
    try work_stack.append(gpa, .{ .expr_idx = bin_op.left });
}

fn pushUnaryToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    ast: *const AST,
    tree: *SExprTree,
    unary: *const Unary,
) std.mem.Allocator.Error!void {
    const begin = try tree.beginNamedNode("unary");
    try tree.pushString(ast.resolve(unary.operator));
    const attrs = tree.beginNode();

    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    try work_stack.append(gpa, .{ .expr_idx = unary.expr });
}

fn pushTypeAnnoToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    anno: TypeAnno,
) std.mem.Allocator.Error!void {
    switch (anno) {
        .apply => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-apply", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, TypeAnno.Idx, ast.store.typeAnnoSlice(a.args), makeTypeAnnoWorkItem);
        },
        .ty_var => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-var", a.region);
            try tree.pushStringPair("raw", ast.resolve(a.tok));
            try tree.endNodeWithoutChildren(begin);
        },
        .underscore_type_var => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "underscore-ty-var", a.region);
            try tree.pushStringPair("raw", ast.resolve(a.tok));
            try tree.endNodeWithoutChildren(begin);
        },
        .underscore => {
            const begin = try tree.beginNamedNode("_");
            try tree.endNodeWithoutChildren(begin);
        },
        .ty => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty", a.region);
            try ast.pushQualifiedName(env, tree, "name", a.qualifiers, a.token);
            const attrs = tree.beginNode();
            try tree.endNode(begin, attrs);
        },
        .tag_union => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-tag-union", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });

            switch (a.ext) {
                .named => |named| {
                    try work_stack.append(gpa, .{ .type_anno_idx = named.anno });
                },
                .open => {
                    try work_stack.append(gpa, .{ .push_static_atom = ".." });
                },
                .closed => {},
            }

            try work_stack.append(gpa, .{ .tags_wrapper = a.tags });
        },
        .tuple => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-tuple", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, TypeAnno.Idx, ast.store.typeAnnoSlice(a.annos), makeTypeAnnoWorkItem);
        },
        .record => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-record", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });

            switch (a.ext) {
                .named => |named| {
                    try work_stack.append(gpa, .{ .ty_record_ext_named = named.anno });
                },
                .open => {
                    try work_stack.append(gpa, .ty_record_ext_open);
                },
                .closed => {},
            }

            try appendReversedSlice(work_stack, gpa, AnnoRecordField.Idx, ast.store.annoRecordFieldSlice(a.fields), makeAnnoRecordFieldWorkItem);
        },
        .@"fn" => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-fn", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .type_anno_idx = a.ret });
            try appendReversedSlice(work_stack, gpa, TypeAnno.Idx, ast.store.typeAnnoSlice(a.args), makeTypeAnnoWorkItem);
        },
        .parens => |a| {
            try work_stack.append(gpa, .{ .type_anno_idx = a.anno });
        },
        .malformed => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "ty-malformed", a.region);
            try tree.pushStringPair("tag", @tagName(a.reason));
            try tree.endNodeWithoutChildren(begin);
        },
    }
}

fn pushAnnoRecordFieldToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    field: AnnoRecordField,
) std.mem.Allocator.Error!void {
    const begin = try ast.beginSexprNodeAt(env, tree, "anno-record-field", field.region);
    try tree.pushStringPair("name", ast.resolve(field.name));
    if (field.optional_mark != null) try tree.pushBoolPair("optional", true);
    const attrs = tree.beginNode();
    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    if (field.default_value) |default_idx| {
        try work_stack.append(gpa, .{ .default_wrapper = default_idx });
    }
    try work_stack.append(gpa, .{ .type_anno_idx = field.ty });
}

fn pushWhereClauseToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    clause: WhereClause,
) std.mem.Allocator.Error!void {
    switch (clause) {
        .mod_method => |m| {
            const begin = try ast.beginSexprNodeAt(env, tree, "method", m.region);
            try tree.pushStringPair("module-of", ast.resolve(m.var_tok));
            const method_name = ast.resolve(m.name_tok)[1..];
            try tree.pushStringPair("name", method_name);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .type_anno_idx = m.anno });
        },
        .mod_alias => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "alias", a.region);
            try tree.pushStringPair("module-of", ast.resolve(a.var_tok));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .type_anno_idx = a.alias });
        },
        .malformed => |m| {
            const begin = try ast.beginSexprNodeAt(env, tree, "malformed", m.region);
            try tree.pushStringPair("reason", @tagName(m.reason));
            try tree.endNodeWithoutChildren(begin);
        },
    }
}

fn pushExprToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    expr: Expr,
) std.mem.Allocator.Error!void {
    switch (expr) {
        .int => |int| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-int", int.region);
            const raw_begin = try tree.beginNamedNode("raw");
            try tree.pushString(ast.resolve(int.token));
            try tree.endNodeWithoutChildren(raw_begin);
            const attrs = tree.beginNode();
            try tree.endNode(begin, attrs);
        },
        .frac => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-frac", a.region);
            try tree.pushStringPair("raw", ast.resolve(a.token));
            try tree.endNodeWithoutChildren(begin);
        },
        inline .typed_int, .typed_frac => |a, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("e", tag), a.region);
            try tree.pushStringPair("raw", ast.resolve(a.token));
            try ast.pushLiteralTypeSuffix(env, tree, a.type_suffix);
            try tree.endNodeWithoutChildren(begin);
        },
        .single_quote => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-single-quote", a.region);
            try tree.pushStringPair("raw", ast.resolve(a.token));
            if (a.type_suffix) |type_suffix| {
                try ast.pushLiteralTypeSuffix(env, tree, type_suffix);
            }
            try tree.endNodeWithoutChildren(begin);
        },
        .string_part => |sp| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-string-part", sp.region);
            const raw = try tree.beginNamedNode("raw");
            try tree.pushString(ast.resolve(sp.token));
            try tree.endNodeWithoutChildren(raw);
            try tree.endNodeWithoutChildren(begin);
        },
        inline .string, .multiline_string => |str, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("e", tag), str.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(str.parts), makeExprWorkItem);
        },
        inline .typed_string, .typed_multiline_string => |str, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("e", tag), str.region);
            try ast.pushLiteralTypeSuffix(env, tree, str.type_suffix);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(str.parts), makeExprWorkItem);
        },
        inline .list, .tuple => |a, tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, comptime sexprName("e", tag), a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(a.items), makeExprWorkItem);
        },
        .record => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-record", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, RecordField.Idx, ast.store.recordFieldSlice(a.fields), makeExprRecordFieldWorkItem);
            if (a.ext) |ext_idx| {
                const ext_wrapper = try tree.beginNamedNode("ext");
                try work_stack.append(gpa, .{ .end_node = .{ .begin = ext_wrapper, .attrs = attrs } });
                try work_stack.append(gpa, .{ .expr_idx = ext_idx });
            }
        },
        .tag => |tag| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-tag", tag.region);
            const raw_begin = try tree.beginNamedNode("raw");
            try ast.pushQualifiedName(env, tree, null, tag.qualifiers, tag.token);
            try tree.endNodeWithoutChildren(raw_begin);
            const attrs = tree.beginNode();
            try tree.endNode(begin, attrs);
        },
        .lambda => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-lambda", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.body });

            const args = try tree.beginNamedNode("args");
            const attrs2 = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = args, .attrs = attrs2 } });
            try appendReversedSlice(work_stack, gpa, Pattern.Idx, ast.store.patternSlice(a.args), makePatternWorkItem);
        },
        .apply => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-apply", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(a.args), makeExprWorkItem);
            try work_stack.append(gpa, .{ .expr_idx = a.@"fn" });
        },
        .record_updater => |a| {
            const begin = try tree.beginNamedNode("e-record-updater");
            try tree.pushString(ast.resolve(a.token));
            try tree.endNodeWithoutChildren(begin);
        },
        .if_then_else => |stmt| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-if-then-else", stmt.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = stmt.@"else" });
            try work_stack.append(gpa, .{ .expr_idx = stmt.then });
            try work_stack.append(gpa, .{ .expr_idx = stmt.condition });
        },
        .if_without_else => |stmt| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-if-without-else", stmt.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = stmt.then });
            try work_stack.append(gpa, .{ .expr_idx = stmt.condition });
        },
        .match => |a| {
            const begin = try tree.beginNamedNode("e-match");
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .match_branches_wrapper = a.branches });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .ident => |ident| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-ident", ident.region);
            const raw_begin = try tree.beginNamedNode("raw");
            try ast.pushQualifiedName(env, tree, null, ident.qualifiers, ident.token);
            try tree.endNodeWithoutChildren(raw_begin);
            const attrs = tree.beginNode();
            try tree.endNode(begin, attrs);
        },
        .dbg => |a| {
            const begin = try tree.beginNamedNode("e-dbg");
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .crash => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-crash", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .record_builder => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-record-builder", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, RecordField.Idx, ast.store.recordFieldSlice(a.fields), makeExprRecordFieldWorkItem);

            const mapper_wrapper = try tree.beginNamedNode("mapper");
            try work_stack.append(gpa, .{ .end_node_without_children = mapper_wrapper });
            try work_stack.append(gpa, .{ .expr_idx = a.mapper });
        },
        .nominal_record => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-nominal-record", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .backing_wrapper = a.backing });

            const mapper_wrapper = try tree.beginNamedNode("mapper");
            try work_stack.append(gpa, .{ .end_node_without_children = mapper_wrapper });
            try work_stack.append(gpa, .{ .expr_idx = a.mapper });
        },
        .nominal_apply => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-nominal-apply", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(a.args), makeExprWorkItem);

            const mapper_wrapper = try tree.beginNamedNode("mapper");
            try work_stack.append(gpa, .{ .end_node_without_children = mapper_wrapper });
            try work_stack.append(gpa, .{ .expr_idx = a.mapper });
        },
        .ellipsis => {
            const begin = try tree.beginNamedNode("e-ellipsis");
            try tree.endNodeWithoutChildren(begin);
        },
        .@"break" => |b| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-break", b.region);
            try tree.endNodeWithoutChildren(begin);
        },
        .@"continue" => |b| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-continue", b.region);
            try tree.endNodeWithoutChildren(begin);
        },
        .@"return" => |ret| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-return", ret.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = ret.expr });
        },
        .block => |block| {
            try pushBlockToSExprWork(work_stack, gpa, env, ast, tree, block);
        },
        .bin_op => |a| {
            try pushBinOpToSExprWork(work_stack, gpa, env, ast, tree, &a);
        },
        .field_access => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-field-access", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .field_access_segments = a.segments });

            const receiver = try tree.beginNamedNode("receiver");
            const receiver_attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = receiver, .attrs = receiver_attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.receiver });
        },
        .method_call => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-method-call", a.region);
            try tree.pushStringPair("method", ast.resolve(a.method_token));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_args_wrapper = a.args });

            const receiver = try tree.beginNamedNode("receiver");
            const receiver_attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = receiver, .attrs = receiver_attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.receiver });
        },
        .var_update_call => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-var-update-call", a.region);
            try tree.pushStringPair("method", ast.resolve(a.method_token));
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_args_wrapper = a.args });

            const target = try tree.beginNamedNode("target");
            const target_attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = target, .attrs = target_attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.target });
        },
        .tuple_access => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-tuple-access", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .push_token_string = a.elem_token });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .arrow_call => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-arrow-call", a.region);
            if (a.target_kind == .method_call) try tree.pushStringPair("target", "method-call");
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.right });
            try work_stack.append(gpa, .{ .expr_idx = a.left });
        },
        .unary_op => |a| {
            try pushUnaryToSExprWork(work_stack, gpa, ast, tree, &a);
        },
        .malformed => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-malformed", a.region);
            try tree.pushStringPair("reason", @tagName(a.reason));
            try tree.endNodeWithoutChildren(begin);
        },
        .incomplete_access => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-incomplete-access", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .suffix_single_question => |a| {
            const begin = try ast.beginSexprNodeAt(env, tree, "e-question-suffix", a.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = a.expr });
        },
        .for_expr => |f| {
            const begin = tree.beginNode();
            try tree.pushStaticAtom(switch (f.kind) {
                .iter => "e-for",
                .stream => "e-for-bang",
            });
            try ast.appendRegionInfoToSexprTree(env, tree, f.region);
            const attrs = tree.beginNode();
            try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
            try work_stack.append(gpa, .{ .expr_idx = f.body });
            try work_stack.append(gpa, .{ .expr_idx = f.expr });
            try work_stack.append(gpa, .{ .pattern_idx = f.patt });
        },
    }
}

fn pushHeaderRecordFieldToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    field: RecordField,
) std.mem.Allocator.Error!void {
    const begin = try ast.beginSexprNodeAt(env, tree, "record-field", field.region);
    const name = try tree.beginNamedNode("name");
    try tree.pushString(ast.resolve(field.name));
    try tree.endNodeWithoutChildren(name);
    // No unset rendering here: only header paths (an app header's
    // platform entry and package lists) call this method, and header
    // record fields are always `name: value`—never unset. Expression
    // records render their own field shape inline (the `.record` and
    // `.record_builder` arms of Expr.pushToSExprTree), including the
    // unset flag.
    const attrs = tree.beginNode();
    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    if (field.value == .supplied) {
        try work_stack.append(gpa, .{ .expr_idx = field.value.supplied });
    }
}

fn pushMatchBranchToSExprWork(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
    branch: MatchBranch,
) std.mem.Allocator.Error!void {
    const begin = try ast.beginSexprNodeAt(env, tree, "branch", branch.region);
    const attrs = tree.beginNode();
    try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
    try work_stack.append(gpa, .{ .expr_idx = branch.body });
    if (branch.guard) |guard| {
        try work_stack.append(gpa, .{ .guard_wrapper = guard });
    }
    try work_stack.append(gpa, .{ .pattern_idx = branch.pattern });
}

fn drainSExprWorkStack(
    work_stack: *std.ArrayList(SExprWorkItem),
    gpa: std.mem.Allocator,
    env: *const CommonEnv,
    ast: *const AST,
    tree: *SExprTree,
) std.mem.Allocator.Error!void {
    while (work_stack.pop()) |item| {
        switch (item) {
            .end_node => |node| {
                try tree.endNode(node.begin, node.attrs);
            },
            .end_node_without_children => |begin| {
                try tree.endNodeWithoutChildren(begin);
            },
            .header_idx => |idx| {
                try pushHeaderToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getHeader(idx));
            },
            .statement_idx => |idx| {
                try pushStatementToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getStatement(idx));
            },
            .pattern_idx => |idx| {
                try pushPatternToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getPattern(idx));
            },
            .pattern_record_field_idx => |field_idx| {
                const field = ast.store.getPatternRecordField(field_idx);
                const field_begin = try ast.beginSexprNodeAt(env, tree, "field", field.region);
                if (field.name) |name_tok| {
                    try tree.pushStringPair("name", ast.resolve(name_tok));
                }
                try tree.pushBoolPair("rest", field.rest);
                const attrs2 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = field_begin, .attrs = attrs2 } });
                if (field.value) |value| {
                    try work_stack.append(gpa, .{ .pattern_idx = value });
                }
            },
            .expr_idx => |idx| {
                try pushExprToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getExpr(idx));
            },
            .expr_record_field_idx => |field_idx| {
                const record_field = ast.store.getRecordField(field_idx);
                const field_node = try tree.beginNamedNode("field");
                try tree.pushStringPair("field", ast.resolve(record_field.name));
                if (record_field.value == .unset) try tree.pushBoolPair("unset", true);
                const attrs2 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = field_node, .attrs = attrs2 } });
                if (record_field.value == .supplied) {
                    try work_stack.append(gpa, .{ .expr_idx = record_field.value.supplied });
                }
            },
            .header_record_field_idx => |field_idx| {
                try pushHeaderRecordFieldToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getRecordField(field_idx));
            },
            .type_anno_idx => |idx| {
                try pushTypeAnnoToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getTypeAnno(idx));
            },
            .anno_record_field_idx => |f_idx| {
                const field = ast.store.getAnnoRecordField(f_idx) catch |err| switch (err) {
                    error.MalformedNode => {
                        const malformed_begin = try tree.beginNamedNode("malformed-field");
                        try tree.endNodeWithoutChildren(malformed_begin);
                        continue;
                    },
                };
                try pushAnnoRecordFieldToSExprWork(work_stack, gpa, env, ast, tree, field);
            },
            .where_clause_idx => |idx| {
                try pushWhereClauseToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getWhereClause(idx));
            },
            .match_branch_idx => |idx| {
                try pushMatchBranchToSExprWork(work_stack, gpa, env, ast, tree, ast.store.getBranch(idx));
            },
            .statements_wrapper => |statements_span| {
                const begin = try tree.beginNamedNode("statements");
                const attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = begin, .attrs = attrs } });
                try appendReversedSlice(work_stack, gpa, Statement.Idx, ast.store.statementSlice(statements_span), makeStatementWorkItem);
            },
            .where_wrapper => |where_coll| {
                const where_node = try tree.beginNamedNode("where");
                const where_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = where_node, .attrs = where_attrs } });
                try appendReversedSlice(work_stack, gpa, WhereClause.Idx, ast.store.whereClauseSlice(.{ .span = ast.store.getCollection(where_coll).span }), makeWhereClauseWorkItem);
            },
            .associated_wrapper => |assoc| {
                const assoc_begin = try ast.beginSexprNodeAt(env, tree, "associated", assoc.region);
                const assoc_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = assoc_begin, .attrs = assoc_attrs } });
                try appendReversedSlice(work_stack, gpa, Statement.Idx, ast.store.statementSlice(assoc.statements), makeStatementWorkItem);
            },
            .tags_wrapper => |tags_span| {
                const tags_begin = try tree.beginNamedNode("tags");
                const attrs2 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = tags_begin, .attrs = attrs2 } });
                try appendReversedSlice(work_stack, gpa, TypeAnno.Idx, ast.store.typeAnnoSlice(tags_span), makeTypeAnnoWorkItem);
            },
            .ty_record_ext_named => |anno_idx| {
                const ext_begin = try tree.beginNamedNode("ty-record-ext");
                const ext_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = ext_begin, .attrs = ext_attrs } });
                try work_stack.append(gpa, .{ .type_anno_idx = anno_idx });
            },
            .ty_record_ext_open => {
                const ext_begin = try tree.beginNamedNode("ty-record-ext");
                const ext_attrs = try tree.beginNamedNode("..");
                try tree.endNode(ext_begin, ext_attrs);
            },
            .default_wrapper => |default_idx| {
                const default_begin = try tree.beginNamedNode("default");
                const default_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = default_begin, .attrs = default_attrs } });
                try work_stack.append(gpa, .{ .expr_idx = default_idx });
            },
            .match_branches_wrapper => |branches_span| {
                const branches = try tree.beginNamedNode("branches");
                const attrs2 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = branches, .attrs = attrs2 } });
                try appendReversedSlice(work_stack, gpa, MatchBranch.Idx, ast.store.matchBranchSlice(branches_span), makeMatchBranchWorkItem);
            },
            .guard_wrapper => |guard| {
                const guard_begin = try tree.beginNamedNode("guard");
                const guard_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = guard_begin, .attrs = guard_attrs } });
                try work_stack.append(gpa, .{ .expr_idx = guard });
            },
            .backing_wrapper => |backing| {
                const backing_wrapper = try tree.beginNamedNode("backing");
                try work_stack.append(gpa, .{ .end_node_without_children = backing_wrapper });
                try work_stack.append(gpa, .{ .expr_idx = backing });
            },
            .expr_args_wrapper => |args_span| {
                const args = try tree.beginNamedNode("args");
                const args_attrs = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = args, .attrs = args_attrs } });
                try appendReversedSlice(work_stack, gpa, Expr.Idx, ast.store.exprSlice(args_span), makeExprWorkItem);
            },
            .field_access_segments => |segments_span| {
                for (ast.store.fieldAccessSegmentSlice(segments_span)) |segment| {
                    const segment_node = try tree.beginNamedNode("segment");
                    try tree.pushStringPair("mode", @tagName(segment.mode));
                    const field_ident = ast.tokens.resolveIdentifier(segment.field_token) orelse
                        base.invariant("AST invariant violated: field access token {d} is not an identifier", .{segment.field_token});
                    try tree.pushStringPair("field", env.getIdent(field_ident));
                    try tree.endNodeWithoutChildren(segment_node);
                }
            },
            .push_static_atom => |atom| {
                try tree.pushStaticAtom(atom);
            },
            .push_token_string => |tok| {
                try tree.pushString(ast.resolve(tok));
            },
            .exposes_wrapper => |coll_idx| {
                const exposes = ast.store.getCollection(coll_idx);
                const exposes_begin = try ast.beginSexprNodeAt(env, tree, "exposes", exposes.region);
                const attrs2 = tree.beginNode();
                for (ast.store.exposedItemSlice(.{ .span = exposes.span })) |exposed| {
                    try ast.store.getExposedItem(exposed).pushToSExprTree(env, ast, tree);
                }
                try tree.endNode(exposes_begin, attrs2);
            },
            .provides_wrapper => |coll_idx| {
                const provides_coll = ast.store.getCollection(coll_idx);
                const provides_items = ast.store.exposedItemSlice(.{ .span = provides_coll.span });
                const provides_begin = try ast.beginSexprNodeAt(env, tree, "provides", provides_coll.region);
                const attrs2 = tree.beginNode();
                for (provides_items) |item_idx| {
                    try ast.store.getExposedItem(item_idx).pushToSExprTree(env, ast, tree);
                }
                try tree.endNode(provides_begin, attrs2);
            },
            .packages_wrapper => |coll_idx| {
                const packages_coll = ast.store.getCollection(coll_idx);
                const packages_items = ast.store.recordFieldSlice(.{ .span = packages_coll.span });
                const packages_begin = try ast.beginSexprNodeAt(env, tree, "packages", packages_coll.region);
                const attrs3 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = packages_begin, .attrs = attrs3 } });
                try appendReversedSlice(work_stack, gpa, RecordField.Idx, packages_items, makeHeaderRecordFieldWorkItem);
            },
            .platform_requires => |entries| {
                const requires_begin = try tree.beginNamedNode("requires");
                const attrs3 = tree.beginNode();
                try work_stack.append(gpa, .{ .end_node = .{ .begin = requires_begin, .attrs = attrs3 } });
                try appendReversedSlice(work_stack, gpa, RequiresEntry.Idx, ast.store.requiresEntrySlice(entries), makeRequiresEntryWorkItem);
            },
            .platform_requires_entry => |entry_idx| {
                const entry = ast.store.getRequiresEntry(entry_idx);
                const entry_begin = try ast.beginSexprNodeAt(env, tree, "requires-entry", entry.region);
                const entry_attrs = tree.beginNode();

                const aliases_begin = try tree.beginNamedNode("type-aliases");
                const aliases_attrs = tree.beginNode();
                for (ast.store.forClauseTypeAliasSlice(entry.type_aliases)) |alias_idx| {
                    const alias = ast.store.getForClauseTypeAlias(alias_idx);
                    const alias_begin = try tree.beginNamedNode("alias");
                    try tree.pushStringPair("name", ast.resolve(alias.alias_name));
                    try tree.pushStringPair("rigid", ast.resolve(alias.rigid_name));
                    try tree.endNodeWithoutChildren(alias_begin);
                }
                try tree.endNode(aliases_begin, aliases_attrs);

                try tree.pushStringPair("entrypoint", ast.resolve(entry.entrypoint_name));

                try work_stack.append(gpa, .{ .end_node = .{ .begin = entry_begin, .attrs = entry_attrs } });
                try work_stack.append(gpa, .{ .type_anno_idx = entry.type_anno });
            },
            .platform_provides => |provides_span| {
                const provides_begin = try tree.beginNamedNode("provides");
                const attrs6 = tree.beginNode();
                for (ast.store.symbolMapEntrySlice(provides_span)) |entry_idx| {
                    const entry = ast.store.getSymbolMapEntry(entry_idx);
                    const entry_begin = try tree.beginNamedNode("symbol-map-entry");
                    try tree.pushStringPair("symbol", ast.resolve(entry.symbol));
                    if (entry.module) |module_tok| {
                        try tree.pushStringPair("module", ast.resolve(module_tok));
                    }
                    try tree.pushStringPair("func", ast.resolve(entry.func));
                    try tree.endNodeWithoutChildren(entry_begin);
                }
                try tree.endNode(provides_begin, attrs6);
            },
            .platform_hosted => |hosted_span| {
                const hosted_begin = try tree.beginNamedNode("hosted");
                const attrs7 = tree.beginNode();
                for (ast.store.symbolMapEntrySlice(hosted_span)) |entry_idx| {
                    const entry = ast.store.getSymbolMapEntry(entry_idx);
                    const entry_begin = try tree.beginNamedNode("symbol-map-entry");
                    try tree.pushStringPair("symbol", ast.resolve(entry.symbol));
                    if (entry.module) |module_tok| {
                        try tree.pushStringPair("module", ast.resolve(module_tok));
                    }
                    // Functions on nested type modules span several
                    // tokens (Foo.Idx.get!); cover everything after the
                    // module, stripping the leading dot.
                    const func_text = blk: {
                        const module_tok = entry.module orelse break :blk ast.resolve(entry.func);
                        if (entry.func == module_tok + 1) break :blk ast.resolve(entry.func);
                        const first = ast.tokens.resolve(module_tok + 1);
                        const last = ast.tokens.resolve(entry.func);
                        break :blk ast.env.source[first.start.offset + 1 .. last.end.offset];
                    };
                    try tree.pushStringPair("func", func_text);
                    try tree.endNodeWithoutChildren(entry_begin);
                }
                try tree.endNode(hosted_begin, attrs7);
            },
        }
    }
}

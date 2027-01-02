//! Report system for formatted warning and error reports.
//!
//! This module provides the Report struct and related functionality for creating
//! structured error reports that can be rendered to different output formats.
//!
//! Reports combine a title, severity level, and formatted document content.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");

const Allocator = std.mem.Allocator;
const Severity = @import("severity.zig").Severity;
const Document = @import("document.zig").Document;
const RenderTarget = @import("renderer.zig").RenderTarget;
const RegionInfo = base.RegionInfo;
const renderReport = @import("renderer.zig").renderReport;
const validateUtf8 = @import("config.zig").validateUtf8;
const truncateUtf8 = @import("config.zig").truncateUtf8;

/// Default maximum message size in bytes for truncation
const DEFAULT_MAX_MESSAGE_BYTES: usize = 4096;

/// True if `title` contains `needle` (which must be lowercase) as a substring,
/// compared case-insensitively.
fn titleContainsIgnoreCase(title: []const u8, needle: []const u8) bool {
    if (needle.len == 0 or title.len < needle.len) return false;
    var i: usize = 0;
    while (i + needle.len <= title.len) : (i += 1) {
        var matches = true;
        for (needle, 0..) |nc, j| {
            const tc = title[i + j];
            const lowered = if (tc >= 'A' and tc <= 'Z') tc + ('a' - 'A') else tc;
            if (lowered != nc) {
                matches = false;
                break;
            }
        }
        if (matches) return true;
    }
    return false;
}

/// In debug builds, enforce the house style for error-report title/description
/// text. These are compiled out of release builds.
///
/// A title must be:
///   - all ASCII;
///   - trimmed, with no newlines or consecutive spaces;
///   - title case outside backticks: every non-minor word begins with a capital
///     letter (or a digit), every word contains only alphanumeric characters,
///     except for `UTF-` prefixed words such as `UTF-8`, and the title has at
///     least one lowercase letter (so source code reads as `Title Case`, not
///     `ALL CAPS`; diagnostic renderers display it in lowercase);
///   - allowed to contain backticked inline code spans, whose contents must be
///     non-empty and trimmed, but are not title-cased;
///   - free of the word "comptime", which is a Zig term, not a Roc one, and so
///     must never reach user-facing text;
///   - free of any pairing of "annotation" with "need" or "miss"—Roc never
///     tells users they must annotate their types (see the panic below).
fn isTrimmed(text: []const u8) bool {
    return std.mem.eql(u8, text, std.mem.trim(u8, text, " \t\r\n"));
}

fn isAsciiLower(c: u8) bool {
    return c >= 'a' and c <= 'z';
}

fn isAsciiUpper(c: u8) bool {
    return c >= 'A' and c <= 'Z';
}

fn isAsciiDigit(c: u8) bool {
    return c >= '0' and c <= '9';
}

fn isAsciiAlphaNum(c: u8) bool {
    return isAsciiLower(c) or isAsciiUpper(c) or isAsciiDigit(c);
}

fn isUtfPrefixedTitleWord(word: []const u8) bool {
    const prefix = "UTF-";
    if (!std.mem.startsWith(u8, word, prefix)) return false;
    if (word.len == prefix.len) return false;

    for (word[prefix.len..]) |c| {
        if (!isAsciiAlphaNum(c)) return false;
    }

    return true;
}

fn containsNewline(text: []const u8) bool {
    return std.mem.findScalar(u8, text, '\n') != null or
        std.mem.findScalar(u8, text, '\r') != null;
}

fn isLowercaseTitleParticle(word: []const u8) bool {
    const particles = [_][]const u8{
        "a",   "an",   "and",    "as",      "at",      "but", "by",
        "for", "from", "in",     "into",    "nor",     "of",  "on",
        "or",  "over", "per",    "the",     "through", "to",  "via",
        "vs",  "with", "within", "without",
    };
    for (particles) |particle| {
        if (std.mem.eql(u8, word, particle)) return true;
    }
    return false;
}

fn isValidTitleWord(word: []const u8, is_first: bool, is_last: bool, has_lower: *bool) bool {
    if (word.len == 0) return false;

    const utf_prefixed = isUtfPrefixedTitleWord(word);
    for (word) |c| {
        if (!isAsciiAlphaNum(c) and !(utf_prefixed and c == '-')) return false;
        if (isAsciiLower(c)) has_lower.* = true;
    }

    if (isAsciiLower(word[0])) {
        return !is_first and !is_last and isLowercaseTitleParticle(word);
    }

    return true;
}

fn countTitleTokens(title: []const u8) ?usize {
    var count: usize = 0;
    var i: usize = 0;
    while (i < title.len) {
        if (title[i] == ' ') {
            i += 1;
            continue;
        }

        if (title[i] == '`') {
            const start = i + 1;
            i = start;
            while (i < title.len and title[i] != '`') : (i += 1) {}
            if (i == title.len) return null;

            const code = title[start..i];
            if (code.len == 0 or !isTrimmed(code)) return null;

            count += 1;
            i += 1;
        } else {
            const start = i;
            while (i < title.len and title[i] != ' ' and title[i] != '`') : (i += 1) {}
            if (start == i) return null;

            count += 1;
        }

        if (i < title.len and title[i] != ' ') return null;
    }

    return count;
}

fn validateTitleTokens(title: []const u8, token_count: usize) bool {
    var token_index: usize = 0;
    var has_lower = false;
    var i: usize = 0;
    while (i < title.len) {
        if (title[i] == ' ') {
            i += 1;
            continue;
        }

        if (title[i] == '`') {
            i += 1;
            while (i < title.len and title[i] != '`') : (i += 1) {}
            if (i == title.len) return false;
            i += 1;
            token_index += 1;
            continue;
        }

        const start = i;
        while (i < title.len and title[i] != ' ' and title[i] != '`') : (i += 1) {}
        if (!isValidTitleWord(title[start..i], token_index == 0, token_index + 1 == token_count, &has_lower)) {
            return false;
        }
        token_index += 1;
    }

    return token_index == token_count and has_lower;
}

fn isValidReportTitle(title: []const u8) bool {
    if (title.len == 0 or !isTrimmed(title) or containsNewline(title)) return false;
    if (std.mem.find(u8, title, "  ") != null) return false;

    for (title) |c| {
        if (c >= 0x80) return false;
    }

    const token_count = countTitleTokens(title) orelse return false;
    if (token_count == 0) return false;

    return validateTitleTokens(title, token_count);
}

fn isValidReportDescription(description: []const u8) bool {
    return isTrimmed(description);
}

fn assertValidTitleAndDescription(title: []const u8, description: []const u8) void {
    if (builtin.mode != .debug) return;

    std.debug.assert(isValidReportTitle(title));
    std.debug.assert(isValidReportDescription(description));
    std.debug.assert(!titleContainsIgnoreCase(title, "comptime"));

    if (titleContainsIgnoreCase(title, "annotation") and
        (titleContainsIgnoreCase(title, "need") or titleContainsIgnoreCase(title, "miss")))
    {
        base.invariant("{s}", .{"Error-report title pairs \"annotation\" with \"need\"/\"miss\". Roc never tells " ++
            "users they NEED to annotate their types: unlike many languages, type annotations " ++
            "are never required as a matter of course, so no part of a diagnostic report should " ++
            "say a type needs, or is missing, an annotation. When a type is ambiguous, explain " ++
            "the ambiguity itself; at most, note that one way to make it unambiguous is to " ++
            "introduce a type annotation somewhere. Reword this report's title, headline, and " ++
            "body to describe the ambiguity rather than to demand an annotation."});
    }
}

/// A structured report containing error information and formatted content.
pub const Report = struct {
    /// What a report is about, set where the report is created. Commands that
    /// draw conclusions from a failed compilation read this rather than a
    /// report's title or text.
    pub const Cause = enum {
        /// The compiler rejected a module's source text: a syntax, naming,
        /// import, type or compile-time evaluation problem.
        source,
        /// Anything other than a rejection of source text: a missing or
        /// unreadable file, a package that could not be resolved or fetched,
        /// an invalid invocation or configuration, a feature the compiler
        /// does not implement yet, or an internal failure.
        build,
    };

    title: []const u8,
    /// One-sentence summary shown below the terminal header, below the title
    /// in markdown/HTML, or first in LSP. Rich content preserves inline code,
    /// type names, and operators. Builders with a plain headline pass it to `init`; builders
    /// that need inline styling pass `""` and add to this document directly.
    headline: Document,
    severity: Severity,
    cause: Cause,
    document: Document,
    /// The file a report is about as a whole, for a report that has no source
    /// region because nothing in the file's text is the problem (for example,
    /// a definition the file lacks). Renderers name it in place of a position.
    /// Owned by `owned_strings`.
    file: ?[]const u8,
    /// The 1-based position in `file` the report is about, for a report that
    /// shows the source there itself instead of through a source region.
    file_position: ?FilePosition = null,
    /// Whether the report says that a top-level `expect` performs effects.
    /// Set where the report is created. `roc repl` holds each input in an
    /// `expect` and runs the input in an `expect!` instead when this is all
    /// that checking found wrong with it.
    expect_performs_effects: bool = false,
    /// Set when the report says that an `expect!` cannot run because its
    /// platform has no isolated-effects host. Set where the report is
    /// created; `roc repl` says the same of the input it held in that
    /// `expect!`.
    lacks_isolated_effects_host: ?IsolatedEffectsHostLack = null,
    allocator: Allocator,

    /// What `lacks_isolated_effects_host` records.
    pub const IsolatedEffectsHostLack = struct {
        /// The platform's root file. Owned by `owned_strings`.
        platform_path: []const u8,
        /// Where in its module's source the `expect!` begins.
        expect_offset: u32,
    };

    pub const FilePosition = struct { line: u32, column: u32 };

    pub fn init(allocator: Allocator, title: []const u8, headline: []const u8, severity: Severity, cause: Cause) Allocator.Error!Report {
        assertValidTitleAndDescription(title, headline);
        var report = Report{
            .title = title,
            .headline = Document.init(allocator),
            .severity = severity,
            .cause = cause,
            .document = Document.init(allocator),
            .file = null,
            .allocator = allocator,
        };
        if (headline.len > 0) {
            try report.headline.addReflowingText(headline);
        }
        return report;
    }

    /// A report whose headline names a file: `before`, then `path`, then
    /// `after`. Renderers show the path relative to the working directory.
    pub fn initWithPath(
        allocator: Allocator,
        title: []const u8,
        before: []const u8,
        path: []const u8,
        after: []const u8,
        severity: Severity,
        cause: Cause,
    ) Allocator.Error!Report {
        var report = try init(allocator, title, "", severity, cause);
        errdefer report.deinit();
        try report.headline.addReflowingText(before);
        try report.headline.addAnnotated(path, .path);
        try report.headline.addReflowingText(after);
        return report;
    }

    pub fn deinit(self: *Report) void {
        self.headline.deinit();
        self.document.deinit();
    }

    /// Add a string that the report will take ownership of.
    /// Returns the owned copy of the string, which lives in the report's
    /// document content and can be safely used in either document.
    pub fn addOwnedString(self: *Report, string: []const u8) Allocator.Error![]const u8 {
        return self.document.ownString(string);
    }

    /// Mark the report as being about `path` as a whole. A report with a
    /// source region already names its file there, so it never has one.
    pub fn setFile(self: *Report, path: []const u8) Allocator.Error!void {
        self.file = try self.addOwnedString(path);
    }

    /// Mark the report as being about one position in `path`, whose source
    /// the report's own content shows.
    pub fn setFilePosition(self: *Report, path: []const u8, position: FilePosition) Allocator.Error!void {
        try self.setFile(path);
        self.file_position = position;
    }

    /// Render the report to the specified writer and target format.
    pub fn render(self: *const Report, writer: *std.Io.Writer, target: RenderTarget) (Allocator.Error || error{WriteFailed})!void {
        try renderReport(self, writer, target);
    }

    /// Add a section header to the report.
    pub fn addHeader(self: *Report, header: []const u8) Allocator.Error!void {
        try self.document.addLineBreak();
        try self.document.addAnnotated(header, .emphasized);
        try self.document.addLineBreak();
    }

    /// Add source context using RegionInfo for better accuracy and simplicity.
    pub fn addSourceContext(self: *Report, region: RegionInfo, filename: ?[]const u8, source: []const u8, line_starts: []const u32) Allocator.Error!void {
        validateUtf8(region.calculateLineText(source, line_starts)) catch |err| switch (err) {
            error.InvalidUtf8 => {
                try self.document.addError("[Invalid UTF-8 in source context]");
                try self.document.addLineBreak();
                return;
            },
        };

        // Use proper source region API for consistent formatting
        // addSourceRegion now expects 0-based coordinates and handles conversion internally
        try self.document.addSourceRegion(
            region,
            .error_highlight,
            filename,
            source,
            line_starts,
        );
    }

    /// Add a suggestion with proper formatting and UTF-8 validation.
    pub fn addSuggestion(self: *Report, suggestion: []const u8) Allocator.Error!void {
        validateUtf8(suggestion) catch |err| switch (err) {
            error.InvalidUtf8 => {
                try self.document.addError("[Invalid UTF-8 in suggestion]");
                try self.document.addLineBreak();
                return;
            },
        };

        const truncated_suggestion = if (suggestion.len > DEFAULT_MAX_MESSAGE_BYTES) blk: {
            const truncated = truncateUtf8(self.allocator, suggestion, DEFAULT_MAX_MESSAGE_BYTES) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.InvalidUtf8, error.CannotTruncate => unreachable, // `suggestion` was validated as UTF-8 above, and the limit always leaves a truncation point
            };
            break :blk truncated;
        } else suggestion;
        defer if (truncated_suggestion.ptr != suggestion.ptr) self.allocator.free(truncated_suggestion);

        try self.document.addLineBreak();
        try self.document.addAnnotated("Hint: ", .suggestion);
        try self.document.addText(truncated_suggestion);
        try self.document.addLineBreak();
    }

    /// Add a note with dimmed styling.
    pub fn addNote(self: *Report, note: []const u8) Allocator.Error!void {
        try self.document.addLineBreak();
        try self.document.addAnnotated("Note: ", .dimmed);
        try self.document.addText(note);
        try self.document.addLineBreak();
    }

    /// Add an error message with proper styling.
    pub fn addErrorMessage(self: *Report, message: []const u8) Allocator.Error!void {
        try self.document.addError(message);
        try self.document.addLineBreak();
    }

    /// Add a warning message with proper styling.
    pub fn addWarningMessage(self: *Report, message: []const u8) Allocator.Error!void {
        try self.document.addWarning(message);
        try self.document.addLineBreak();
    }

    /// Where a report's diagnostic location is.
    pub const Location = struct {
        /// The highlighted region, in 1-based display coordinates.
        region: RegionInfo,
        /// The file the region is in, or null for source that has no name.
        filename: ?[]const u8,
    };

    /// Extract region information from the document elements.
    /// Returns the first highlighted region in 1-based display coordinates,
    /// or null if none exists. Context surrounding an underline is not part
    /// of the diagnostic location.
    pub fn getRegionInfo(self: *const Report) ?RegionInfo {
        const location = self.getLocation() orelse return null;
        return location.region;
    }

    /// The region `getRegionInfo` returns, and the file it is in: a report
    /// about one module can highlight the source of another.
    pub fn getLocation(self: *const Report) ?Location {
        for (self.document.elements.items) |element| {
            switch (element) {
                .source_code_region => |region_data| {
                    return .{ .filename = region_data.filename, .region = .{
                        .start_line_idx = region_data.start_line,
                        .start_col_idx = region_data.start_column,
                        .end_line_idx = region_data.end_line,
                        .end_col_idx = region_data.end_column,
                    } };
                },
                .source_code_with_underlines => |underlines_data| {
                    if (underlines_data.underline_regions.len == 0) continue;
                    const region = underlines_data.underline_regions[0];
                    return .{ .filename = underlines_data.display_region.filename, .region = .{
                        .start_line_idx = region.start_line,
                        .start_col_idx = region.start_column,
                        .end_line_idx = region.end_line,
                        .end_col_idx = region.end_column,
                    } };
                },
                .source_code_multi_region => |multi| {
                    if (multi.regions.len == 0) continue;
                    const region = multi.regions[0];
                    return .{ .filename = multi.filename, .region = .{
                        .start_line_idx = region.start_line,
                        .start_col_idx = region.start_column,
                        .end_line_idx = region.end_line,
                        .end_col_idx = region.end_column,
                    } };
                },
                .text,
                .annotated,
                .line_break,
                .indent,
                .space,
                .horizontal_rule,
                .annotation_start,
                .annotation_end,
                .raw,
                .reflowing_text,
                .link,
                .vertical_stack,
                .horizontal_concat,
                .source_location,
                => {},
            }
        }
        return null;
    }

    /// Check if the report is empty (has no content).
    pub fn isEmpty(self: *const Report) bool {
        return self.document.isEmpty();
    }
};

// Tests
const testing = std.testing;

test "Report title validation allows backticked code" {
    try testing.expect(isValidReportTitle("`dbg` in Optimized Build"));
    try testing.expect(isValidReportTitle("Type `main!` Should Take 1 Argument"));
    try testing.expect(isValidReportTitle("Try Operator Outside Function"));
    try testing.expect(isValidReportTitle("Invalid UTF-8"));
}

test "Report title validation rejects malformed titles" {
    try testing.expect(!isValidReportTitle(" Debug Error"));
    try testing.expect(!isValidReportTitle("Debug Error "));
    try testing.expect(!isValidReportTitle("Debug\nError"));
    try testing.expect(!isValidReportTitle("Debug  Error"));
    try testing.expect(!isValidReportTitle("Debug-Error"));
    try testing.expect(!isValidReportTitle("debug Error"));
    try testing.expect(!isValidReportTitle("Debug in"));
    try testing.expect(!isValidReportTitle("Debug ` dbg` Error"));
    try testing.expect(!isValidReportTitle("Debug `dbg ` Error"));
    try testing.expect(!isValidReportTitle("Debug `` Error"));
    try testing.expect(!isValidReportTitle("Debug `dbg Error"));
    try testing.expect(!isValidReportTitle("Debug UTF- Error"));
    try testing.expect(!isValidReportTitle("Debug UTF-8-16 Error"));
}

test "Report description validation checks trimming" {
    try testing.expect(isValidReportDescription(""));
    try testing.expect(isValidReportDescription("Something went wrong."));
    try testing.expect(!isValidReportDescription(" Something went wrong."));
    try testing.expect(!isValidReportDescription("Something went wrong. "));
}

test "Report basic functionality" {
    var report = try Report.init(testing.allocator, "Test Error", "Something went wrong in the test.", .runtime_error, .source);
    defer report.deinit();

    try report.document.addText("This is a test error message.");
    try report.addSuggestion("Try fixing the issue.");

    try testing.expect(!report.isEmpty());
}

test "Report diagnostic location uses the underline rather than its context" {
    var report = try Report.init(testing.allocator, "Type Mismatch", "", .runtime_error, .source);
    defer report.deinit();
    try report.document.addSourceCodeWithUnderlines(.{
        .line_text = "match value {\n    A(_) => 1\n}",
        .start_line = 3,
        .start_column = 1,
        .end_line = 5,
        .end_column = 2,
        .region_annotation = .dimmed,
        .filename = "test.roc",
    }, &.{.{
        .start_line = 4,
        .start_column = 5,
        .end_line = 4,
        .end_column = 9,
        .annotation = .error_highlight,
    }});
    const region = report.getRegionInfo().?;
    try testing.expectEqual(@as(u32, 4), region.start_line_idx);
    try testing.expectEqual(@as(u32, 5), region.start_col_idx);
    try testing.expectEqual(@as(u32, 4), region.end_line_idx);
    try testing.expectEqual(@as(u32, 9), region.end_col_idx);
}

//! Keeps `src/parse/roc.dict`, the AFL++ dictionary for the raw-byte fuzz
//! targets, in step with the tokenizer: every keyword and every fixed-spelling
//! operator or punctuation token must have an entry, so a token added to
//! `tokenize.zig` fails here until the dictionary spells it.

const std = @import("std");
const base = @import("base");
const tokenize = @import("../tokenize.zig");

const Token = tokenize.Token;
const Tokenizer = tokenize.Tokenizer;
const Diagnostic = tokenize.Diagnostic;
const CommonEnv = base.CommonEnv;

const dict_source = @embedFile("../roc.dict");

/// Token tags that no dictionary entry can produce on its own, because the
/// tokenizer picks them from the surrounding bytes rather than the spelling.
/// Each one has a sibling tag with the same spelling that an entry does cover.
const contextual_tags = [_]Token.Tag{
    // `-` followed by whitespace; a lone `-` is `OpUnaryMinus`.
    .OpBinaryMinus,
    // `?` directly after an expression; a lone `?` is `OpQuestion`.
    .NoSpaceOpQuestion,
    // `(` directly after an expression; a lone `(` is `OpenRound`.
    .NoSpaceOpenRound,
};

/// Punctuation tags with a fixed spelling whose names do not start with `Op`.
const punctuation_tags = [_]Token.Tag{
    .OpenRound,
    .CloseRound,
    .OpenSquare,
    .CloseSquare,
    .OpenCurly,
    .CloseCurly,
    .NoSpaceOpenRound,
    .Comma,
    .Dot,
    .DoubleDot,
    .TripleDot,
    .DotStar,
};

const DecodeError = std.mem.Allocator.Error || std.fmt.ParseIntError || error{ DanglingEscape, ShortHexEscape, UnknownEscape };

/// Decodes one AFL++ dictionary value (the text between the quotes), which
/// may escape `\\`, `\"` and `\xNN`.
fn decodeValue(gpa: std.mem.Allocator, quoted: []const u8) DecodeError![]u8 {
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(gpa);
    var i: usize = 0;
    while (i < quoted.len) : (i += 1) {
        if (quoted[i] != '\\') {
            try out.append(gpa, quoted[i]);
            continue;
        }
        i += 1;
        if (i >= quoted.len) return error.DanglingEscape;
        switch (quoted[i]) {
            '\\', '"' => try out.append(gpa, quoted[i]),
            'x' => {
                if (i + 2 >= quoted.len) return error.ShortHexEscape;
                try out.append(gpa, try std.fmt.parseInt(u8, quoted[i + 1 .. i + 3], 16));
                i += 2;
            },
            else => return error.UnknownEscape,
        }
    }
    return out.toOwnedSlice(gpa);
}

/// The decoded values of every entry, in file order.
fn readEntries(gpa: std.mem.Allocator) (DecodeError || error{ MissingEquals, BadEntryName, UnquotedValue })!std.ArrayList([]u8) {
    var entries: std.ArrayList([]u8) = .empty;
    errdefer {
        for (entries.items) |entry| gpa.free(entry);
        entries.deinit(gpa);
    }
    var lines = std.mem.splitScalar(u8, dict_source, '\n');
    while (lines.next()) |line| {
        if (line.len == 0 or line[0] == '#') continue;
        const eq = std.mem.findScalar(u8, line, '=') orelse return error.MissingEquals;
        const name = line[0..eq];
        for (name) |c| {
            if (!(std.ascii.isAlphanumeric(c) or c == '_')) return error.BadEntryName;
        }
        const rest = line[eq + 1 ..];
        if (rest.len < 3 or rest[0] != '"' or rest[rest.len - 1] != '"') return error.UnquotedValue;
        try entries.append(gpa, try decodeValue(gpa, rest[1 .. rest.len - 1]));
    }
    return entries;
}

fn freeEntries(gpa: std.mem.Allocator, entries: *std.ArrayList([]u8)) void {
    for (entries.items) |entry| gpa.free(entry);
    entries.deinit(gpa);
}

/// The tag of the single token `text` tokenizes to, or null when it tokenizes
/// to zero or several tokens.
fn singleTokenTag(gpa: std.mem.Allocator, text: []const u8) std.mem.Allocator.Error!?Token.Tag {
    var messages: [8]Diagnostic = undefined;
    var env = try CommonEnv.init(gpa, try gpa.dupe(u8, ""));
    defer env.deinit(gpa);
    var tokenizer = try Tokenizer.init(&env, gpa, text, &messages);
    defer tokenizer.deinit(gpa);
    try tokenizer.tokenize(gpa);
    const tags = tokenizer.output.tokens.items(.tag);
    std.debug.assert(tags[tags.len - 1] == .EndOfFile);
    return if (tags.len == 2) tags[0] else null;
}

/// Every keyword, operator and punctuation tag the tokenizer produces: each has
/// one spelling. Header keyword tags are left out because only the header
/// parser assigns them; "fuzz dictionary spells every keyword" covers their
/// spellings.
const fixed_spelling_tags = blk: {
    @setEvalBranchQuota(100_000);
    var tags: []const Token.Tag = &.{};
    for (std.meta.fieldNames(Token.Tag)) |name| {
        const tag = @field(Token.Tag, name);
        const punctuation = for (punctuation_tags) |p| {
            if (p == tag) break true;
        } else false;
        // `OpPlus`, `KwIf`, ...: not `OpenRound` or `OpaqueName`.
        const operator_or_keyword = name.len > 2 and std.ascii.isUpper(name[2]) and
            (std.mem.startsWith(u8, name, "Op") or std.mem.startsWith(u8, name, "Kw"));
        const header_keyword = for (Token.header_keywords.values()) |h| {
            if (h == tag) break true;
        } else false;
        if ((operator_or_keyword and !header_keyword) or punctuation) {
            tags = tags ++ .{tag};
        }
    }
    break :blk tags;
};

fn isContextual(tag: Token.Tag) bool {
    for (contextual_tags) |contextual| {
        if (contextual == tag) return true;
    }
    return false;
}

test "fuzz dictionary entries are distinct and non-empty" {
    const gpa = std.testing.allocator;
    var entries = try readEntries(gpa);
    defer freeEntries(gpa, &entries);

    try std.testing.expect(entries.items.len > 0);
    for (entries.items, 0..) |entry, index| {
        try std.testing.expect(entry.len > 0);
        for (entries.items[index + 1 ..]) |later| {
            if (std.mem.eql(u8, entry, later)) {
                std.debug.print("roc.dict spells \"{s}\" twice\n", .{entry});
                return error.DuplicateEntry;
            }
        }
    }
}

test "fuzz dictionary spells every keyword" {
    const gpa = std.testing.allocator;
    var entries = try readEntries(gpa);
    defer freeEntries(gpa, &entries);

    const keyword_tables = [_][]const []const u8{ Token.keywords.keys(), Token.header_keywords.keys() };
    for (keyword_tables) |keywords| {
        for (keywords) |keyword| {
            const found = for (entries.items) |entry| {
                if (std.mem.eql(u8, entry, keyword)) break true;
            } else false;
            if (!found) {
                std.debug.print("roc.dict has no entry for the keyword \"{s}\"\n", .{keyword});
                return error.MissingKeyword;
            }
        }
    }
}

test "fuzz dictionary spells every operator and punctuation token" {
    const gpa = std.testing.allocator;
    var entries = try readEntries(gpa);
    defer freeEntries(gpa, &entries);

    var covered: std.EnumSet(Token.Tag) = .empty;
    for (entries.items) |entry| {
        if (try singleTokenTag(gpa, entry)) |tag| covered.insert(tag);
    }

    var missing: usize = 0;
    for (fixed_spelling_tags) |tag| {
        if (!isContextual(tag) and !covered.contains(tag)) {
            std.debug.print("roc.dict has no entry that tokenizes to {s}\n", .{@tagName(tag)});
            missing += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 0), missing);
}

test "fuzz dictionary contextual tags are exactly the uncoverable ones" {
    const gpa = std.testing.allocator;
    var entries = try readEntries(gpa);
    defer freeEntries(gpa, &entries);

    // A contextual tag that some entry produces on its own is not contextual,
    // and listing it would hide a missing entry.
    for (entries.items) |entry| {
        if (try singleTokenTag(gpa, entry)) |tag| {
            try std.testing.expect(!isContextual(tag));
        }
    }
}

//! The name a REPL gives the top-level definition it synthesizes around an
//! input. The REPL composes that definition into the same module as the
//! user's own definitions, so its name must be one the user's source never
//! mentions: otherwise it would shadow a user definition, or an input would
//! refer to the synthesized definition instead of the user's.

const std = @import("std");

const Self = @This();

buf: [base_name.len + 1 + max_suffix_digits]u8,
len: usize,

const base_name = "main";
const max_suffix_digits = 20;

/// The name, as it is written in source.
pub fn slice(self: *const Self) []const u8 {
    return self.buf[0..self.len];
}

/// The first of `main`, `main_1`, `main_2`, ... that occurs as a whole
/// word in none of `sources`, where a word is bounded by bytes other than
/// ASCII letters, digits and underscores. Every such byte can continue an
/// identifier, so wherever a candidate appears as an identifier it also
/// appears as a word, and a candidate absent as a word is never written
/// as an identifier.
pub fn fresh(sources: []const []const u8) Self {
    var name: Self = .{ .buf = undefined, .len = base_name.len };
    @memcpy(name.buf[0..base_name.len], base_name);
    var suffix: u64 = 0;
    while (anyMentions(sources, name.slice())) {
        suffix += 1;
        const written = std.fmt.bufPrint(&name.buf, base_name ++ "_{d}", .{suffix}) catch
            unreachable; // buf holds base_name, an underscore and every u64 in decimal
        name.len = written.len;
    }
    return name;
}

fn anyMentions(sources: []const []const u8, word: []const u8) bool {
    for (sources) |source| {
        if (mentionsWord(source, word)) return true;
    }
    return false;
}

fn mentionsWord(source: []const u8, word: []const u8) bool {
    var start: usize = 0;
    while (std.mem.findPos(u8, source, start, word)) |at| {
        const end = at + word.len;
        const starts_word = at == 0 or !isWordByte(source[at - 1]);
        const ends_word = end == source.len or !isWordByte(source[end]);
        if (starts_word and ends_word) return true;
        start = at + 1;
    }
    return false;
}

fn isWordByte(byte: u8) bool {
    return std.ascii.isAlphanumeric(byte) or byte == '_';
}

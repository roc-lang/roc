//! Finds direct comparisons of type classes (design.md "Class Comparisons"),
//! which the type-checker-patterns lint rejects.

const std = @import("std");

/// The comparisons the named helpers in the type store are made of.
const helpers = [_][]const u8{
    "return self.var_ == root;",
    "return self.desc_idx == other.desc_idx;",
    "return self.resolveVarWord(var_).var_ == root;",
};

/// How many `==` and `!=` in `line` have an operand that is a resolved
/// class: a path ending in `.var_` or `.desc_idx`. A comparison with
/// `null` or an enum literal is no comparison of two classes. The type
/// store's union-find names its own roots `storage_var` and `checked_var`,
/// so its internals are not affected.
pub fn violations(full_path: []const u8, _: usize, line: []const u8, trimmed: []const u8) usize {
    if (std.mem.endsWith(u8, full_path, "types/store.zig")) {
        for (helpers) |helper| if (std.mem.eql(u8, trimmed, helper)) return 0;
    }
    const code = if (std.mem.find(u8, line, " // ")) |comment| line[0..comment] else line;
    var count: usize = 0;
    var index: usize = 0;
    while (index + 1 < code.len) : (index += 1) {
        if (code[index + 1] != '=' or (code[index] != '=' and code[index] != '!')) continue;
        const left = std.mem.trim(u8, code[0..index], " \t");
        const right = std.mem.trim(u8, code[index + 2 ..], " \t");
        index += 1;
        if (std.mem.startsWith(u8, right, "null") or (std.mem.startsWith(u8, right, ".") and !std.mem.startsWith(u8, right, ".{"))) continue;
        if (namesClass(left) or namesClass(leadingOperand(right))) count += 1;
    }
    return count;
}

fn namesClass(operand: []const u8) bool {
    return std.mem.endsWith(u8, operand, ".var_") or std.mem.endsWith(u8, operand, ".desc_idx");
}

/// The path `text` starts with: names, field accesses, and calls or
/// indexes with their arguments.
fn leadingOperand(text: []const u8) []const u8 {
    var depth: usize = 0;
    for (text, 0..) |char, index| switch (char) {
        '(', '[' => depth += 1,
        ')', ']' => if (depth == 0) return text[0..index] else {
            depth -= 1;
        },
        'a'...'z', 'A'...'Z', '0'...'9', '_', '.', '@', '*', '?' => {},
        else => if (depth == 0) return text[0..index],
    };
    return text;
}

test "a direct class comparison is found on either side of the operator" {
    const flagged = [_][]const u8{
        "if (self.types.resolveVar(a).var_ == self.types.resolveVar(b).var_) return;",
        "if (root != self.types.resolveVar(f(x, y)).var_) return;",
        "const same = resolved.var_ == root;",
        "    if (resolved.var_ !=",
        "return a.desc_idx == b.desc_idx;",
    };
    for (flagged) |line| try std.testing.expectEqual(@as(usize, 1), violations("src/check/x.zig", 1, line, line));
    const allowed = [_][]const u8{
        "if (self.varLiteralKind(resolved.var_) == null) continue;",
        "if (count == tags.len) return self.redirect(resolved.var_, ext);",
        "if (entry.var_ == null) continue;",
        "if (self.types.sameClass(a, b)) return;",
        "x == y // resolved.var_ == root",
    };
    for (allowed) |line| try std.testing.expectEqual(@as(usize, 0), violations("src/check/x.zig", 1, line, line));
    try std.testing.expectEqual(@as(usize, 0), violations("src/types/store.zig", 1, "return self.var_ == root;", "return self.var_ == root;"));
}

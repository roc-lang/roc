//! Compile-time inventory of public associated functions in Builtin.roc.
//!
//! The typecheck fuzzer still needs typed adapters to call these functions, but
//! this keeps those adapters grounded in the actual builtin source instead of a
//! hand-maintained copy of method names.

const std = @import("std");
const compiled_builtins = @import("compiled_builtins");

pub const source = compiled_builtins.builtin_source;

pub const Function = struct {
    owner: []const u8,
    name: []const u8,
    signature: []const u8,
    line: u32,
    has_where: bool,
};

pub const max_sig_nodes = 32;
pub const max_sig_extra = 32;
pub const max_sig_params = 6;
pub const max_sig_type_vars = 6;

pub const SigNode = union(enum) {
    bool,
    str,
    u8,
    i8,
    u16,
    i16,
    u32,
    i32,
    u64,
    i64,
    u128,
    i128,
    f32,
    f64,
    dec,
    empty_record,
    list: u16,
    box_type: u16,
    set: u16,
    try_type: struct { ok: u16, err: u16 },
    dict: struct { key: u16, value: u16 },
    tuple: struct { start: u16, len: u8 },
    func: struct { param_start: u16, param_len: u8, result: u16, effectful: bool },
    type_var: u8,
};

pub const ParsedSignature = struct {
    owner: []const u8,
    name: []const u8,
    nodes: [max_sig_nodes]SigNode,
    node_len: u16,
    extra: [max_sig_extra]u16,
    extra_len: u16,
    params: [max_sig_params]u16,
    param_len: u8,
    result: u16,
    effectful: bool,
    type_var_count: u8,
    has_where: bool,
};

const Owner = struct {
    name: []const u8,
    indent: usize,
};

const max_functions = 4096;
const max_owner_depth = 64;

const Parsed = struct {
    items: [max_functions]Function,
    len: usize,
};

const parsed = parseFunctions();

pub const functions: []const Function = parsed.items[0..parsed.len];

pub fn count() usize {
    return functions.len;
}

pub fn find(comptime owner: []const u8, comptime name: []const u8) ?Function {
    @setEvalBranchQuota(20_000_000);

    inline for (functions) |function| {
        if (std.mem.eql(u8, function.owner, owner) and std.mem.eql(u8, function.name, name)) {
            return function;
        }
    }
    return null;
}

pub fn has(comptime owner: []const u8, comptime name: []const u8) bool {
    return find(owner, name) != null;
}

pub fn require(comptime owner: []const u8, comptime name: []const u8) void {
    if (!has(owner, name)) {
        @compileError("Builtin.roc no longer exposes " ++ owner ++ "." ++ name);
    }
}

pub fn signatureOf(comptime owner: []const u8, comptime name: []const u8) []const u8 {
    const func = find(owner, name) orelse @compileError("Builtin.roc no longer exposes " ++ owner ++ "." ++ name);
    return func.signature;
}

pub fn parseSignature(comptime owner: []const u8, comptime name: []const u8) ParsedSignature {
    @setEvalBranchQuota(20_000_000);
    const func = find(owner, name) orelse @compileError("Builtin.roc no longer exposes " ++ owner ++ "." ++ name);
    return parseSignatureText(owner, name, func.signature, func.has_where);
}

fn parseFunctions() Parsed {
    @setEvalBranchQuota(20_000_000);

    var result: Parsed = .{ .items = undefined, .len = 0 };
    var owners: [max_owner_depth]Owner = undefined;
    var owner_count: usize = 0;
    var pending_owner: ?Owner = null;
    var last_fn_index: ?usize = null;

    var lines = std.mem.splitScalar(u8, source, '\n');
    var line_number: u32 = 1;
    while (lines.next()) |line| : (line_number += 1) {
        const trimmed = trimLine(line);
        if (trimmed.len == 0 or std.mem.startsWith(u8, trimmed, "##")) continue;

        if (last_fn_index) |fn_idx| {
            if (std.mem.startsWith(u8, trimmed, "where ") or std.mem.startsWith(u8, trimmed, "where[") or std.mem.eql(u8, trimmed, "where")) {
                result.items[fn_idx].has_where = true;
            }
            last_fn_index = null;
        }

        const indent = leadingIndent(line);

        while (owner_count > 0 and std.mem.eql(u8, trimmed, "}") and indent <= owners[owner_count - 1].indent) {
            owner_count -= 1;
        }
        if (pending_owner) |owner| {
            if (std.mem.startsWith(u8, trimmed, "].{") or std.mem.startsWith(u8, trimmed, "}.{")) {
                if (owner_count >= owners.len) @compileError("Builtin.roc associated block nesting exceeded parser capacity");
                owners[owner_count] = owner;
                owner_count += 1;
                pending_owner = null;
                continue;
            }
            if (std.mem.eql(u8, trimmed, "}") and indent <= owner.indent) {
                pending_owner = null;
                continue;
            }
            if (indent <= owner.indent and associatedOwnerStart(trimmed) != null) {
                pending_owner = null;
            } else {
                continue;
            }
        }

        if (std.mem.eql(u8, trimmed, "}")) continue;

        if (associatedOwnerStart(trimmed)) |name| {
            const owner: Owner = .{ .name = name, .indent = indent };
            if (std.mem.find(u8, trimmed, ".{") != null) {
                if (owner_count >= owners.len) @compileError("Builtin.roc associated block nesting exceeded parser capacity");
                owners[owner_count] = owner;
                owner_count += 1;
            } else {
                pending_owner = owner;
            }
            continue;
        }

        if (owner_count == 0) continue;
        if (functionName(trimmed)) |name| {
            if (result.len >= result.items.len) @compileError("Builtin.roc associated function count exceeded parser capacity");
            const inline_where = std.mem.find(u8, trimmed, " where ") != null or std.mem.find(u8, trimmed, " where[") != null;
            result.items[result.len] = .{
                .owner = owners[owner_count - 1].name,
                .name = name,
                .signature = trimmed,
                .line = line_number,
                .has_where = inline_where,
            };
            last_fn_index = result.len;
            result.len += 1;
        }
    }

    return result;
}

const SigParser = struct {
    text: []const u8,
    pos: usize,
    nodes: [max_sig_nodes]SigNode = undefined,
    node_len: u16 = 0,
    extra: [max_sig_extra]u16 = undefined,
    extra_len: u16 = 0,
    var_names: [max_sig_type_vars][]const u8 = undefined,
    var_count: u8 = 0,

    fn skipWs(self: *SigParser) void {
        while (self.pos < self.text.len and isTrimByte(self.text[self.pos])) : (self.pos += 1) {}
    }

    fn peek(self: *SigParser) ?u8 {
        self.skipWs();
        if (self.pos >= self.text.len) return null;
        return self.text[self.pos];
    }

    fn startsWith(self: *SigParser, prefix: []const u8) bool {
        self.skipWs();
        return std.mem.startsWith(u8, self.text[self.pos..], prefix);
    }

    fn expectByte(self: *SigParser, byte: u8) void {
        self.skipWs();
        if (self.pos >= self.text.len or self.text[self.pos] != byte) {
            @compileError("unexpected character while parsing Builtin.roc signature: " ++ self.text);
        }
        self.pos += 1;
    }

    fn addNode(self: *SigParser, node: SigNode) u16 {
        if (self.node_len >= max_sig_nodes) @compileError("Builtin.roc signature exceeded max_sig_nodes");
        const idx = self.node_len;
        self.nodes[idx] = node;
        self.node_len += 1;
        return idx;
    }

    fn internVar(self: *SigParser, name: []const u8) u8 {
        for (self.var_names[0..self.var_count], 0..) |existing, idx| {
            if (std.mem.eql(u8, existing, name)) return @intCast(idx);
        }
        if (self.var_count >= max_sig_type_vars) @compileError("Builtin.roc signature exceeded max_sig_type_vars");
        const idx = self.var_count;
        self.var_names[idx] = name;
        self.var_count += 1;
        return idx;
    }

    fn parseIdent(self: *SigParser) []const u8 {
        self.skipWs();
        const start = self.pos;
        while (self.pos < self.text.len and isIdentifierChar(self.text[self.pos])) : (self.pos += 1) {}
        if (self.pos == start) @compileError("expected identifier in Builtin.roc signature: " ++ self.text);
        return self.text[start..self.pos];
    }

    fn parseTypeAtom(self: *SigParser) u16 {
        const ch = self.peek() orelse @compileError("unexpected end of Builtin.roc signature: " ++ self.text);
        if (ch == '{') {
            self.pos += 1;
            self.expectByte('}');
            return self.addNode(.empty_record);
        }
        if (ch == '(') {
            return self.parseParenType();
        }
        if (isUpper(ch)) {
            const name = self.parseIdent();
            if (std.mem.eql(u8, name, "Bool")) return self.addNode(.bool);
            if (std.mem.eql(u8, name, "Str")) return self.addNode(.str);
            if (std.mem.eql(u8, name, "U8")) return self.addNode(.u8);
            if (std.mem.eql(u8, name, "I8")) return self.addNode(.i8);
            if (std.mem.eql(u8, name, "U16")) return self.addNode(.u16);
            if (std.mem.eql(u8, name, "I16")) return self.addNode(.i16);
            if (std.mem.eql(u8, name, "U32")) return self.addNode(.u32);
            if (std.mem.eql(u8, name, "I32")) return self.addNode(.i32);
            if (std.mem.eql(u8, name, "U64")) return self.addNode(.u64);
            if (std.mem.eql(u8, name, "I64")) return self.addNode(.i64);
            if (std.mem.eql(u8, name, "U128")) return self.addNode(.u128);
            if (std.mem.eql(u8, name, "I128")) return self.addNode(.i128);
            if (std.mem.eql(u8, name, "F32")) return self.addNode(.f32);
            if (std.mem.eql(u8, name, "F64")) return self.addNode(.f64);
            if (std.mem.eql(u8, name, "Dec")) return self.addNode(.dec);
            if (std.mem.eql(u8, name, "List")) {
                self.expectByte('(');
                const elem = self.parseTypeAtom();
                self.expectByte(')');
                return self.addNode(.{ .list = elem });
            }
            if (std.mem.eql(u8, name, "Box")) {
                self.expectByte('(');
                const elem = self.parseTypeAtom();
                self.expectByte(')');
                return self.addNode(.{ .box_type = elem });
            }
            if (std.mem.eql(u8, name, "Set")) {
                self.expectByte('(');
                const elem = self.parseTypeAtom();
                self.expectByte(')');
                return self.addNode(.{ .set = elem });
            }
            if (std.mem.eql(u8, name, "Try")) {
                self.expectByte('(');
                const ok = self.parseTypeAtom();
                self.expectByte(',');
                const err = self.parseTypeAtom();
                self.expectByte(')');
                return self.addNode(.{ .try_type = .{ .ok = ok, .err = err } });
            }
            if (std.mem.eql(u8, name, "Dict")) {
                self.expectByte('(');
                const key = self.parseTypeAtom();
                self.expectByte(',');
                const val = self.parseTypeAtom();
                self.expectByte(')');
                return self.addNode(.{ .dict = .{ .key = key, .value = val } });
            }
            @compileError("unsupported builtin type name '" ++ name ++ "' in signature: " ++ self.text);
        }
        if (isLower(ch) or ch == '_') {
            const name = self.parseIdent();
            return self.addNode(.{ .type_var = self.internVar(name) });
        }
        @compileError("unexpected token in Builtin.roc signature: " ++ self.text);
    }

    fn parseParenType(self: *SigParser) u16 {
        self.expectByte('(');
        // Zero-arg function `(() -> R)` or `(() => R)`
        if (self.peek() == ')') {
            self.pos += 1;
            const effectful = self.parseArrow();
            const res = self.parseTypeAtom();
            self.expectByte(')');
            return self.addNode(.{ .func = .{ .param_start = self.extra_len, .param_len = 0, .result = res, .effectful = effectful } });
        }

        var items: [max_sig_params]u16 = undefined;
        var item_count: u8 = 0;
        while (true) {
            if (item_count >= max_sig_params) @compileError("too many items in parenthesized type");
            items[item_count] = self.parseTypeAtom();
            item_count += 1;
            if (self.peek() == ',') {
                self.pos += 1;
                continue;
            }
            break;
        }

        if (self.startsWith("->") or self.startsWith("=>")) {
            const effectful = self.parseArrow();
            const res = self.parseTypeAtom();
            self.expectByte(')');
            const start = self.extra_len;
            if (self.extra_len + item_count > max_sig_extra) @compileError("Builtin.roc signature exceeded max_sig_extra");
            for (items[0..item_count]) |item| {
                self.extra[self.extra_len] = item;
                self.extra_len += 1;
            }
            return self.addNode(.{ .func = .{ .param_start = start, .param_len = item_count, .result = res, .effectful = effectful } });
        }

        self.expectByte(')');
        if (item_count == 1) return items[0];
        const start = self.extra_len;
        if (self.extra_len + item_count > max_sig_extra) @compileError("Builtin.roc signature exceeded max_sig_extra");
        for (items[0..item_count]) |item| {
            self.extra[self.extra_len] = item;
            self.extra_len += 1;
        }
        return self.addNode(.{ .tuple = .{ .start = start, .len = item_count } });
    }

    fn parseArrow(self: *SigParser) bool {
        self.skipWs();
        if (std.mem.startsWith(u8, self.text[self.pos..], "->")) {
            self.pos += 2;
            return false;
        }
        if (std.mem.startsWith(u8, self.text[self.pos..], "=>")) {
            self.pos += 2;
            return true;
        }
        @compileError("expected '->' or '=>' in Builtin.roc signature: " ++ self.text);
    }
};

fn parseSignatureText(comptime owner: []const u8, comptime name: []const u8, comptime signature: []const u8, comptime has_where: bool) ParsedSignature {
    const colon = std.mem.findScalar(u8, signature, ':') orelse @compileError("missing ':' in Builtin.roc signature: " ++ signature);
    var rhs = trimLine(signature[colon + 1 ..]);
    if (std.mem.find(u8, rhs, " where ")) |where_idx| {
        rhs = trimLine(rhs[0..where_idx]);
    } else if (std.mem.find(u8, rhs, " where[")) |where_idx| {
        rhs = trimLine(rhs[0..where_idx]);
    }

    var parser: SigParser = .{ .text = rhs, .pos = 0 };
    var params: [max_sig_params]u16 = undefined;
    var param_len: u8 = 0;

    if (parser.startsWith("()")) {
        parser.pos += 2;
    } else {
        while (true) {
            if (param_len >= max_sig_params) @compileError("too many params in Builtin.roc signature: " ++ signature);
            params[param_len] = parser.parseTypeAtom();
            param_len += 1;
            if (parser.peek() == ',') {
                parser.pos += 1;
                continue;
            }
            break;
        }
    }

    const effectful = parser.parseArrow();
    const result = parser.parseTypeAtom();

    return .{
        .owner = owner,
        .name = name,
        .nodes = parser.nodes,
        .node_len = parser.node_len,
        .extra = parser.extra,
        .extra_len = parser.extra_len,
        .params = params,
        .param_len = param_len,
        .result = result,
        .effectful = effectful,
        .type_var_count = parser.var_count,
        .has_where = has_where,
    };
}

fn associatedOwnerStart(line: []const u8) ?[]const u8 {
    if (line.len == 0 or !isUpper(line[0])) return null;
    const name_end = identifierEnd(line, 0);
    const after_name = trimLeft(skipTypeParams(line[name_end..]));
    if (!(std.mem.startsWith(u8, after_name, "::") or std.mem.startsWith(u8, after_name, ":="))) return null;
    return line[0..name_end];
}

fn functionName(line: []const u8) ?[]const u8 {
    if (line.len == 0 or !isLower(line[0])) return null;
    if (std.mem.find(u8, line, "->") == null and std.mem.find(u8, line, "=>") == null) return null;

    const name_end = functionIdentifierEnd(line, 0);
    const after_name = trimLeft(line[name_end..]);
    if (!std.mem.startsWith(u8, after_name, ":")) return null;
    return line[0..name_end];
}

fn leadingIndent(line: []const u8) usize {
    var indent: usize = 0;
    while (indent < line.len and (line[indent] == ' ' or line[indent] == '\t')) : (indent += 1) {}
    return indent;
}

fn trimLeft(line: []const u8) []const u8 {
    var index: usize = 0;
    while (index < line.len and (line[index] == ' ' or line[index] == '\t')) : (index += 1) {}
    return line[index..];
}

fn skipTypeParams(line: []const u8) []const u8 {
    var rest = trimLeft(line);
    if (rest.len == 0 or rest[0] != '(') return rest;

    var depth: usize = 0;
    for (rest, 0..) |byte, index| {
        if (byte == '(') {
            depth += 1;
        } else if (byte == ')') {
            depth -= 1;
            if (depth == 0) {
                rest = rest[index + 1 ..];
                return rest;
            }
        }
    }
    return rest;
}

fn trimLine(line: []const u8) []const u8 {
    var start: usize = 0;
    while (start < line.len and isTrimByte(line[start])) : (start += 1) {}

    var end = line.len;
    while (end > start and isTrimByte(line[end - 1])) : (end -= 1) {}

    return line[start..end];
}

fn isTrimByte(byte: u8) bool {
    return byte == ' ' or byte == '\t' or byte == '\r';
}

fn identifierEnd(line: []const u8, start: usize) usize {
    var index = start;
    while (index < line.len and isIdentifierChar(line[index])) : (index += 1) {}
    return index;
}

fn functionIdentifierEnd(line: []const u8, start: usize) usize {
    var index = start;
    while (index < line.len and (isIdentifierChar(line[index]) or line[index] == '!')) : (index += 1) {}
    return index;
}

fn isIdentifierChar(byte: u8) bool {
    return isLower(byte) or isUpper(byte) or std.ascii.isDigit(byte) or byte == '_';
}

fn isLower(byte: u8) bool {
    return byte >= 'a' and byte <= 'z';
}

fn isUpper(byte: u8) bool {
    return byte >= 'A' and byte <= 'Z';
}

//! Roc Code Emitter
//!
//! Converts the Canonical IR (CIR) to valid Roc source code.
//! This is primarily used for testing the monomorphization pipeline -
//! we can emit monomorphic Roc code and verify it produces the same results
//! as the original polymorphic code.
//!
//! The emitter walks the CIR expression tree and writes corresponding Roc syntax.

const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const builtins = @import("builtins");
const parse = @import("parse");

const i128h = builtins.compiler_rt_128;
const RocDec = builtins.dec.RocDec;

const ModuleEnv = @import("ModuleEnv.zig");
const CIR = @import("CIR.zig");
const PatternMod = @import("Pattern.zig");
const Expr = CIR.Expr;
const Pattern = PatternMod.Pattern;

const Self = @This();

/// The allocator used for intermediate allocations
allocator: std.mem.Allocator,

/// The module environment containing the CIR
module_env: *const ModuleEnv,

/// The output buffer where Roc code is written
output: std.ArrayList(u8),

/// Scratch buffer for short-lived formatting.
scratch: std.ArrayList(u8),

/// Current indentation level
indent_level: u32,

/// Names currently in scope (to detect shadowing)
names_in_scope: std.StringHashMap(void),

/// Renames for captures that would shadow (pattern_idx -> renamed string)
capture_renames: std.AutoHashMap(PatternMod.Pattern.Idx, []const u8),

/// Counter for generating unique names
rename_counter: u32,

/// Record-field order used while emitting expressions.
record_field_order: RecordFieldOrder,

const RecordFieldOrder = enum {
    source,
    lexicographic,
};

/// Initialize a new Emitter
pub fn init(allocator: std.mem.Allocator, module_env: *const ModuleEnv) Self {
    return .{
        .allocator = allocator,
        .module_env = module_env,
        .output = std.ArrayList(u8).empty,
        .scratch = std.ArrayList(u8).empty,
        .indent_level = 0,
        .names_in_scope = std.StringHashMap(void).init(allocator),
        .capture_renames = std.AutoHashMap(PatternMod.Pattern.Idx, []const u8).init(allocator),
        .rename_counter = 0,
        .record_field_order = .source,
    };
}

/// Free resources used by the emitter
pub fn deinit(self: *Self) void {
    self.output.deinit(self.allocator);
    self.scratch.deinit(self.allocator);
    self.names_in_scope.deinit();
    // Free the allocated rename strings
    var iter = self.capture_renames.valueIterator();
    while (iter.next()) |rename| {
        self.allocator.free(rename.*);
    }
    self.capture_renames.deinit();
}

/// Get the emitted Roc source code
pub fn getOutput(self: *const Self) []const u8 {
    return self.output.items;
}

/// Reset the emitter for reuse
pub fn reset(self: *Self) void {
    self.output.clearRetainingCapacity();
    self.scratch.clearRetainingCapacity();
    self.indent_level = 0;
    self.names_in_scope.clearRetainingCapacity();
    // Free the allocated rename strings
    var iter = self.capture_renames.valueIterator();
    while (iter.next()) |rename| {
        self.allocator.free(rename.*);
    }
    self.capture_renames.clearRetainingCapacity();
    self.rename_counter = 0;
}

/// Emit an expression as Roc source code
pub fn emitExpr(self: *Self, expr_idx: Expr.Idx) EmitError!void {
    try self.emitFromFrame(.{ .expr = expr_idx });
}

/// Emit an expression with record fields ordered lexicographically at every
/// nesting level. This is used when source-equivalent record literals need one
/// deterministic textual identity rather than source-preserving output.
pub fn emitExprWithLexicographicRecords(self: *Self, expr_idx: Expr.Idx) EmitError!void {
    const previous_order = self.record_field_order;
    self.record_field_order = .lexicographic;
    defer self.record_field_order = previous_order;
    try self.emitFromFrame(.{ .expr = expr_idx });
}

/// Emit a pattern as Roc source code
pub fn emitPattern(self: *Self, pattern_idx: CIR.Pattern.Idx) EmitError!void {
    try self.emitFromFrame(.{ .pattern = pattern_idx });
}

const EmitFrame = union(enum) {
    expr: Expr.Idx,
    pattern: CIR.Pattern.Idx,
    statement: CIR.Statement.Idx,
    binop_operand: struct { expr_idx: Expr.Idx, outer_op: Expr.Binop.Op, side: BinopSide },
    field_access_suffix: Expr.FieldAccessSegment.Span,
    write: []const u8,
    indent,
    inc_indent,
    dec_indent,
    pattern_record_field: struct { destruct_idx: CIR.Pattern.RecordDestruct.Idx, index: usize },
};

fn emitFromFrame(self: *Self, first: EmitFrame) EmitError!void {
    var stack_allocator_state_buffer: [8192]u8 align(@alignOf(usize)) = undefined;
    var stack_allocator_state = std.heap.BufferFirstAllocator.init(&stack_allocator_state_buffer, self.allocator);
    const stack_allocator = stack_allocator_state.allocator();
    var frames: std.ArrayList(EmitFrame) = .empty;
    defer frames.deinit(stack_allocator);

    try frames.append(stack_allocator, first);
    while (frames.pop()) |frame| {
        switch (frame) {
            .write => |text| try self.write(text),
            .indent => try self.emitIndent(),
            .inc_indent => self.indent_level += 1,
            .dec_indent => self.indent_level -= 1,
            .expr => |idx| try self.emitExprFrame(idx, &frames, stack_allocator),
            .pattern => |idx| try self.emitPatternFrame(idx, &frames, stack_allocator),
            .statement => |idx| try self.emitStatementFrame(idx, &frames, stack_allocator),
            .binop_operand => |operand| try self.emitBinopOperandFrame(operand.expr_idx, operand.outer_op, operand.side, &frames, stack_allocator),
            .field_access_suffix => |segments| try self.emitFieldAccessSuffix(segments),
            .pattern_record_field => |field| try self.emitPatternRecordFieldFrame(field.destruct_idx, field.index, &frames, stack_allocator),
        }
    }
}

fn pushExprList(
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
    exprs: []const Expr.Idx,
    close: []const u8,
    separator: []const u8,
) std.mem.Allocator.Error!void {
    try frames.append(allocator, .{ .write = close });
    var i = exprs.len;
    while (i > 0) {
        i -= 1;
        try frames.append(allocator, .{ .expr = exprs[i] });
        if (i > 0) try frames.append(allocator, .{ .write = separator });
    }
}

fn pushPatternList(
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
    patterns: []const CIR.Pattern.Idx,
    close: []const u8,
    separator: []const u8,
) std.mem.Allocator.Error!void {
    try frames.append(allocator, .{ .write = close });
    var i = patterns.len;
    while (i > 0) {
        i -= 1;
        try frames.append(allocator, .{ .pattern = patterns[i] });
        if (i > 0) try frames.append(allocator, .{ .write = separator });
    }
}

/// One record item to render: a supplied field (`name: value`) or an unset
/// field (`name: _`).
const RecordItem = union(enum) {
    field: CIR.RecordField.Idx,
    unset: CIR.UnsetField.Idx,
};

fn recordItemName(module_env: *const ModuleEnv, item: RecordItem) base.Ident.Idx {
    return switch (item) {
        .field => |idx| module_env.store.getRecordField(idx).name,
        .unset => |idx| module_env.store.getUnsetField(idx).name,
    };
}

fn recordItemLessThan(module_env: *const ModuleEnv, lhs: RecordItem, rhs: RecordItem) bool {
    return module_env.getIdentStoreConst().idxTextLessThan(
        recordItemName(module_env, lhs),
        recordItemName(module_env, rhs),
    );
}

fn pushRecordFieldsAndUnsets(
    self: *Self,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
    fields: []const CIR.RecordField.Idx,
    unsets: []const CIR.UnsetField.Idx,
) EmitError!void {
    const total = fields.len + unsets.len;
    if (total == 0) return;

    const items = try allocator.alloc(RecordItem, total);
    defer allocator.free(items);
    for (fields, items[0..fields.len]) |field_idx, *item| item.* = .{ .field = field_idx };
    for (unsets, items[fields.len..]) |unset_idx, *item| item.* = .{ .unset = unset_idx };

    switch (self.record_field_order) {
        // CIR stores supplied fields and unset fields in separate spans, so
        // the source interleaving of unsets among fields is not preserved:
        // source order renders all supplied fields (in CIR order) and then
        // all unsets (in CIR order).
        .source => {},
        // Supplied fields and unsets merge into a single name-sorted
        // sequence, so any CIR ordering of the same field set renders one
        // canonical text.
        .lexicographic => std.mem.sort(RecordItem, items, self.module_env, recordItemLessThan),
    }

    var i = items.len;
    while (i > 0) {
        i -= 1;
        switch (items[i]) {
            .field => |field_idx| {
                const field = self.module_env.store.getRecordField(field_idx);
                try frames.append(allocator, .{ .expr = field.value });
                try frames.append(allocator, .{ .write = ": " });
                try frames.append(allocator, .{ .write = self.module_env.getIdent(field.name) });
            },
            .unset => |unset_idx| {
                const unset = self.module_env.store.getUnsetField(unset_idx);
                try frames.append(allocator, .{ .write = ": _" });
                try frames.append(allocator, .{ .write = self.module_env.getIdent(unset.name) });
            },
        }
        if (i > 0) try frames.append(allocator, .{ .write = ", " });
    }
}

/// The binary operator this expression prints as, if any: a still-sugared
/// `e_binop`, a checked `e_dispatch_call` desugared from one, or a checked
/// equality node (printed as `==`/`!=`).
fn surfaceBinopOp(expr: Expr) ?Expr.Binop.Op {
    const tag = std.meta.activeTag(expr);
    if (tag == .e_binop) return expr.e_binop.op;
    if (tag == .e_dispatch_call and expr.e_dispatch_call.surface_origin == .binop) {
        return expr.e_dispatch_call.surface_origin.binop;
    }
    if (tag == .e_structural_eq) return if (expr.e_structural_eq.negated) .ne else .eq;
    if (tag == .e_method_eq) return if (expr.e_method_eq.negated) .ne else .eq;
    return null;
}

/// Which side of a binary operator an operand sits on. The two sides have
/// different parenthesization rules: e.g. left-associative operators need
/// parens around an equal-precedence RIGHT operand (`1 - (2 - 3)`) but not
/// around an equal-precedence left one (`(1 - 2) - 3` reparses unchanged).
const BinopSide = enum { left, right };

fn emitBinopOperandFrame(
    self: *Self,
    expr_idx: Expr.Idx,
    outer_op: Expr.Binop.Op,
    side: BinopSide,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    const expr = self.module_env.store.getExpr(expr_idx);
    const needs_parens = if (surfaceBinopOp(expr)) |inner_op| switch (side) {
        // The left operand's text is parsed first; the inner expression then
        // keeps its operands iff the outer operator does NOT bind into the
        // inner operator's right operand, i.e. the outer operator's left
        // binding power is below the inner operator's right binding power.
        .left => binopBp(outer_op).left >= binopBp(inner_op).right,
        // The right operand's text is parsed with the outer operator's right
        // binding power as the minimum; the inner operator only binds its
        // operands together if its left binding power reaches that minimum.
        .right => binopBp(inner_op).left < binopBp(outer_op).right,
    } else false;
    if (needs_parens) {
        try frames.append(allocator, .{ .write = ")" });
        try frames.append(allocator, .{ .expr = expr_idx });
        try frames.append(allocator, .{ .write = "(" });
    } else {
        try frames.append(allocator, .{ .expr = expr_idx });
    }
}

/// Whether a unary operator's receiver must be parenthesized to reparse as
/// written: operator expressions (unary binds tighter than any binop), other
/// unary applications, and negative literals. The latter two print a leading
/// `-` or `!`, which would fuse with the unary operator into different
/// tokens: `--x` tokenizes as binary minus, not as two negations.
fn unaryReceiverNeedsParens(self: *Self, receiver_idx: Expr.Idx) bool {
    const receiver = self.module_env.store.getExpr(receiver_idx);
    if (surfaceBinopOp(receiver) != null) return true;
    const tag = std.meta.activeTag(receiver);
    if (tag == .e_unary_minus) return true;
    if (tag == .e_call and receiver.e_call.called_via == .unary_op) return true;
    if (tag == .e_dispatch_call) {
        const origin = std.meta.activeTag(receiver.e_dispatch_call.surface_origin);
        return origin == .unary_minus;
    }
    if (tag == .e_num) return receiver.e_num.value.kind == .i128 and receiver.e_num.value.toI128() < 0;
    if (tag == .e_frac_f32) return std.math.signbit(receiver.e_frac_f32.value);
    if (tag == .e_frac_f64) return std.math.signbit(receiver.e_frac_f64.value);
    if (tag == .e_dec) return receiver.e_dec.value.num < 0;
    if (tag == .e_dec_small) return receiver.e_dec_small.value.numerator < 0;
    if (tag == .e_num_from_numeral or tag == .e_typed_num_from_numeral) {
        const literal = self.module_env.numeralLiteralForNode(ModuleEnv.nodeIdxFrom(receiver_idx)) orelse {
            base.invariant("missing recorded numeral for expression {}", .{@backingInt(receiver_idx)});
        };
        return literal.isNegative();
    }
    if (tag == .e_typed_int) return receiver.e_typed_int.value.kind == .i128 and receiver.e_typed_int.value.toI128() < 0;
    if (tag == .e_typed_frac) return receiver.e_typed_frac.value.toI128() < 0;
    return false;
}

/// Push frames emitting a unary operator's receiver, parenthesized when
/// required to reparse as the same expression.
fn pushUnaryReceiverFrames(
    self: *Self,
    receiver_idx: Expr.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    if (self.unaryReceiverNeedsParens(receiver_idx)) {
        try frames.append(allocator, .{ .write = ")" });
        try frames.append(allocator, .{ .expr = receiver_idx });
        try frames.append(allocator, .{ .write = "(" });
    } else {
        try frames.append(allocator, .{ .expr = receiver_idx });
    }
}

/// Whether a field-access path receiver needs parentheses to reparse as the
/// same CIR expression.
///
/// Field access is a postfix operator, so prefix and lower-precedence
/// expressions need parentheses. Numeric literals need them independently of
/// precedence so their trailing text cannot fuse with the accessor's leading
/// dot. A nested field-access node also needs parentheses: it denotes a source
/// path boundary which would otherwise flatten into one canonical path.
fn fieldAccessPathReceiverNeedsParens(self: *Self, receiver_idx: Expr.Idx) bool {
    var current_idx = receiver_idx;
    while (true) {
        switch (self.module_env.store.exprKind(current_idx)) {
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            => return true,

            .e_if,
            .e_match,
            .e_closure,
            .e_lambda,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_structural_eq,
            .e_method_eq,
            .e_crash,
            .e_dbg,
            .e_expect,
            .e_return,
            .e_for,
            => return true,

            .e_dispatch_call => return switch (self.module_env.store.exprView(current_idx).e_dispatch_call.get(.surface_origin)) {
                .binop, .unary_minus => true,
                .method_call => false,
            },
            .e_call => return self.module_env.store.exprView(current_idx).e_call.get(.called_via) == .unary_op,

            // Nominal nodes emit only their transparent backing expression,
            // so iteratively peel them before classifying surface precedence.
            .e_nominal => current_idx = self.module_env.store.exprView(current_idx).e_nominal.get(.backing_expr),
            .e_nominal_external => current_idx = self.module_env.store.exprView(current_idx).e_nominal_external.get(.backing_expr),
            .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached Roc source emission", .{}),

            .e_str_segment,
            .e_str,
            .e_bytes_literal,
            .e_lookup_local,
            .e_lookup_external,
            .e_lookup_required,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_list,
            .e_empty_list,
            .e_tuple,
            .e_record,
            .e_empty_record,
            .e_block,
            .e_tag,
            .e_zero_argument_tag,
            .e_method_call,
            .e_interpolation,
            .e_structural_hash,
            .e_type_method_call,
            .e_type_dispatch_call,
            .e_tuple_access,
            .e_runtime_error,
            .e_expect_err,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_break,
            .e_hosted_lambda,
            .e_run_low_level,
            => return false,
        }
    }
}

/// Push a field-access path receiver with the parentheses required by
/// `fieldAccessPathReceiverNeedsParens`.
fn pushFieldAccessPathReceiverFrames(
    self: *Self,
    receiver_idx: Expr.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    if (self.fieldAccessPathReceiverNeedsParens(receiver_idx)) {
        try frames.append(allocator, .{ .write = ")" });
        try frames.append(allocator, .{ .expr = receiver_idx });
        try frames.append(allocator, .{ .write = "(" });
    } else {
        try frames.append(allocator, .{ .expr = receiver_idx });
    }
}

/// Whether emitting a call callee without parentheses would select different
/// source syntax.
///
/// A record-field path followed immediately by an argument list is method-call
/// syntax. Ordinary application of a function stored in a record field must
/// therefore retain the source boundary as `(value.field)(arg)`. Nominal CIR
/// nodes emit only their transparent backing expression, so inspect through
/// them before deciding.
fn callCalleeNeedsParens(self: *Self, callee_idx: Expr.Idx) bool {
    var current_idx = callee_idx;
    while (true) {
        const expr = self.module_env.store.getExpr(current_idx);
        if (expr == .e_field_access) return true;
        if (expr == .e_call and expr.e_call.called_via == .unary_op) return true;
        if (expr == .e_nominal) {
            current_idx = expr.e_nominal.backing_expr;
            continue;
        }
        if (expr == .e_nominal_external) {
            current_idx = expr.e_nominal_external.backing_expr;
            continue;
        }
        return false;
    }
}

/// Push a call callee while preserving any field-path boundary required to
/// keep ordinary application distinct from method dispatch.
fn pushCallCalleeFrames(
    self: *Self,
    callee_idx: Expr.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    if (self.callCalleeNeedsParens(callee_idx)) {
        try frames.append(allocator, .{ .write = ")" });
        try frames.append(allocator, .{ .expr = callee_idx });
        try frames.append(allocator, .{ .write = "(" });
    } else {
        try frames.append(allocator, .{ .expr = callee_idx });
    }
}

/// Emit every segment of one flattened field-access path.
/// Keeping the span in one frame makes emitter stack usage independent of path
/// length.
fn emitFieldAccessSuffix(self: *Self, segments: Expr.FieldAccessSegment.Span) EmitError!void {
    const segment_count = segments.len;
    for (0..segment_count) |position| {
        const segment_idx = self.module_env.store.fieldAccessSegmentAt(segments, @intCast(position));
        const segment = self.module_env.store.getFieldAccessSegment(segment_idx);
        try self.write(switch (segment.mode) {
            .required => ".",
            .optional => ".?",
        });
        try self.write(self.module_env.getIdent(segment.name));
    }
}

/// Emit decoded string bytes as one valid, unambiguous Roc string literal.
/// Canonical CIR stores literal contents after escape processing, so the
/// emitter must restore every syntactically significant byte rather than
/// writing the decoded contents verbatim.
fn emitStringBytes(self: *Self, bytes: []const u8) EmitError!void {
    for (bytes) |byte| {
        switch (byte) {
            '\n' => try self.write("\\n"),
            '\r' => try self.write("\\r"),
            '\t' => try self.write("\\t"),
            '\\' => try self.write("\\\\"),
            '"' => try self.write("\\\""),
            '$' => try self.write("\\$"),
            else => if (byte < 0x20 or byte == 0x7f) {
                try self.output.print(self.allocator, "\\u({x})", .{byte});
            } else {
                try self.output.append(self.allocator, byte);
            },
        }
    }
}

fn emitStringLiteral(self: *Self, bytes: []const u8) EmitError!void {
    try self.write("\"");
    try self.emitStringBytes(bytes);
    try self.write("\"");
}

/// Emit a small decimal from its exact base-10 representation. Using integer
/// division here loses leading fractional zeroes (and overflows for powers
/// larger than the numerator's integer width), so place the decimal point in
/// the numerator's digit string instead.
fn emitSmallDec(self: *Self, value: CIR.SmallDecValue) EmitError!void {
    const magnitude: u16 = @abs(value.numerator);
    var digit_buffer: [5]u8 = undefined;
    const digits = std.fmt.bufPrint(&digit_buffer, "{d}", .{magnitude}) catch unreachable; // a u16 has at most 5 decimal digits
    const power: usize = value.denominator_power_of_ten;

    if (value.numerator < 0) try self.write("-");
    if (power == 0) {
        try self.write(digits);
    } else if (power >= digits.len) {
        try self.write("0.");
        var padding = power - digits.len;
        while (padding > 0) : (padding -= 1) try self.write("0");
        try self.write(digits);
    } else {
        const decimal_point = digits.len - power;
        try self.write(digits[0..decimal_point]);
        try self.write(".");
        try self.write(digits[decimal_point..]);
    }
}

/// Emit an i128 fixed-point decimal while preserving the sign of values whose
/// integer part truncates to zero. Typed fractional literals must retain a
/// fractional component so they cannot be reparsed as typed integers.
fn emitScaledDec(self: *Self, value: i128, force_fraction: bool) EmitError!void {
    const scale: i128 = RocDec.one_point_zero_i128;
    const whole = i128h.divTrunc_i128(value, scale);
    const frac_part = i128h.rem_u128(@abs(value), @as(u128, @intCast(scale)));

    if (value < 0 and whole == 0) try self.write("-");
    try self.write(try self.formatI128(whole));

    if (frac_part != 0) {
        try self.write(".");
        const frac_str = try self.formatU128(frac_part);
        var pad: usize = @as(usize, RocDec.decimal_places) - frac_str.len;
        while (pad > 0) : (pad -= 1) try self.write("0");
        try self.write(frac_str);
    } else if (force_fraction) {
        try self.write(".0");
    }
}

fn emitExprFrame(
    self: *Self,
    expr_idx: Expr.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    switch (self.module_env.store.exprKind(expr_idx)) {
        .e_num => try self.emitIntValue(self.module_env.store.exprView(expr_idx).e_num.get(.value)),
        .e_frac_f32 => try self.output.print(self.allocator, "{d}f32", .{self.module_env.store.exprView(expr_idx).e_frac_f32.get(.value)}),
        .e_frac_f64 => try self.output.print(self.allocator, "{d}f64", .{self.module_env.store.exprView(expr_idx).e_frac_f64.get(.value)}),
        .e_dec => try self.emitScaledDec(self.module_env.store.exprView(expr_idx).e_dec.get(.value).num, false),
        .e_dec_small => try self.emitSmallDec(self.module_env.store.exprView(expr_idx).e_dec_small.get(.value)),
        .e_num_from_numeral => try self.emitRecordedNumeral(ModuleEnv.nodeIdxFrom(expr_idx), null),
        .e_typed_int => {
            const typed = self.module_env.store.exprView(expr_idx).e_typed_int.decode();
            try self.emitIntValue(typed.value);
            try self.output.print(self.allocator, ".{s}", .{self.module_env.getIdent(typed.type_name)});
        },
        .e_typed_frac => {
            const typed = self.module_env.store.exprView(expr_idx).e_typed_frac.decode();
            try self.emitScaledDec(typed.value.toI128(), true);
            try self.output.print(self.allocator, ".{s}", .{self.module_env.getIdent(typed.type_name)});
        },
        .e_typed_num_from_numeral => try self.emitRecordedNumeral(ModuleEnv.nodeIdxFrom(expr_idx), self.module_env.store.exprView(expr_idx).e_typed_num_from_numeral.get(.type_name)),
        .e_str_segment => try self.emitStringLiteral(self.module_env.common.getString(self.module_env.store.exprView(expr_idx).e_str_segment.get(.literal))),
        .e_bytes_literal => bytes_blk: {
            const bytes = self.module_env.store.exprView(expr_idx).e_bytes_literal.decode();
            break :bytes_blk try self.output.print(self.allocator, "<bytes:{d}>", .{self.module_env.common.getString(bytes.literal).len});
        },
        .e_str => {
            const str = self.module_env.store.exprView(expr_idx).e_str.decode();
            const segments = self.module_env.store.sliceExpr(str.span);
            try self.write("\"");
            for (segments) |segment_idx| {
                const segment = self.module_env.store.exprAs(segment_idx, .e_str_segment);
                std.debug.assert(segment != null);
                try self.emitStringBytes(self.module_env.common.getString(segment.?.literal));
            }
            try self.write("\"");
        },
        .e_lookup_local => {
            const lookup = self.module_env.store.exprView(expr_idx).e_lookup_local.decode();
            if (self.capture_renames.get(lookup.pattern_idx)) |renamed| {
                try self.emitIdent(renamed);
            } else {
                try frames.append(allocator, .{ .pattern = lookup.pattern_idx });
            }
        },
        .e_lookup_external => try self.emitIdent(self.module_env.getIdent(self.module_env.store.exprView(expr_idx).e_lookup_external.get(.ident_idx))),
        .e_lookup_associated_local => lookup_blk: {
            const lookup = self.module_env.store.exprView(expr_idx).e_lookup_associated_local.decode();
            break :lookup_blk try self.output.print(
                self.allocator,
                "{s}.{s}",
                .{ self.module_env.getIdent(lookup.type_ident), self.module_env.getIdent(lookup.item_ident) },
            );
        },
        .e_lookup_associated => lookup_blk: {
            const lookup = self.module_env.store.exprView(expr_idx).e_lookup_associated.decode();
            break :lookup_blk try self.output.print(
                self.allocator,
                "{s}.{s}",
                .{ self.module_env.getIdent(lookup.type_ident), self.module_env.getIdent(lookup.item_ident) },
            );
        },
        .e_lookup_associated_resolved => try self.emitIdent(self.module_env.getIdent(self.module_env.store.exprView(expr_idx).e_lookup_associated_resolved.get(.source_ident))),
        .e_list => {
            const list = self.module_env.store.exprView(expr_idx).e_list.decode();
            try self.write("[");
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(list.elems), "]", ", ");
        },
        .e_empty_list => try self.write("[]"),
        .e_tuple => {
            const tuple = self.module_env.store.exprView(expr_idx).e_tuple.decode();
            try self.write("(");
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(tuple.elems), ")", ", ");
        },
        .e_tuple_access => {
            const tuple_access = self.module_env.store.exprView(expr_idx).e_tuple_access.decode();
            try frames.append(allocator, .{ .write = try std.fmt.allocPrint(allocator, ".{d}", .{tuple_access.elem_index}) });
            try frames.append(allocator, .{ .expr = tuple_access.tuple });
        },
        .e_if => {
            const if_expr = self.module_env.store.exprView(expr_idx).e_if.decode();
            try frames.append(allocator, .{ .expr = if_expr.final_else });
            try frames.append(allocator, .{ .write = " else " });
            const branches = self.module_env.store.sliceIfBranches(if_expr.branches);
            var i = branches.len;
            while (i > 0) {
                i -= 1;
                const branch = self.module_env.store.getIfBranch(branches[i]);
                try frames.append(allocator, .{ .expr = branch.body });
                try frames.append(allocator, .{ .write = ") " });
                try frames.append(allocator, .{ .expr = branch.cond });
                try frames.append(allocator, .{ .write = if (i > 0) " else if (" else "if (" });
            }
        },
        .e_call => {
            const call = self.module_env.store.exprView(expr_idx).e_call.decode();
            if (call.called_via == .unary_op) {
                const args = self.module_env.store.sliceExpr(call.args);
                std.debug.assert(args.len == 1);
                try self.pushUnaryReceiverFrames(args[0], frames, allocator);
                try frames.append(allocator, .{ .write = "!" });
                return;
            }
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(call.args), ")", ", ");
            try frames.append(allocator, .{ .write = "(" });
            try self.pushCallCalleeFrames(call.func, frames, allocator);
        },
        .e_record => {
            const record = self.module_env.store.exprView(expr_idx).e_record.decode();
            try self.write("{ ");
            try frames.append(allocator, .{ .write = " }" });
            const fields = self.module_env.store.sliceRecordFields(record.fields);
            const unsets = self.module_env.store.sliceUnsetFields(record.unsets);
            try self.pushRecordFieldsAndUnsets(frames, allocator, fields, unsets);
            if (record.ext) |ext_idx| {
                // The extension must render FIRST (frames pop last-pushed
                // first): the parser only accepts `..ext` immediately after
                // `{`, so `{ ..base, f: 1 }` re-parses while
                // `{ f: 1, ..base }` does not. This matches fmt's ordering.
                if (fields.len > 0 or unsets.len > 0) try frames.append(allocator, .{ .write = ", " });
                try frames.append(allocator, .{ .expr = ext_idx });
                try frames.append(allocator, .{ .write = ".." });
            }
        },
        .e_empty_record => try self.write("{}"),
        .e_block => {
            const block = self.module_env.store.exprView(expr_idx).e_block.decode();
            try self.write("{\n");
            self.indent_level += 1;
            try frames.append(allocator, .{ .write = "}" });
            try frames.append(allocator, .indent);
            try frames.append(allocator, .dec_indent);
            try frames.append(allocator, .{ .write = "\n" });
            try frames.append(allocator, .{ .expr = block.final_expr });
            try frames.append(allocator, .indent);
            const stmts = self.module_env.store.sliceStatements(block.stmts);
            var i = stmts.len;
            while (i > 0) {
                i -= 1;
                try frames.append(allocator, .{ .write = "\n" });
                try frames.append(allocator, .{ .statement = stmts[i] });
                try frames.append(allocator, .indent);
            }
        },
        .e_tag => {
            const tag = self.module_env.store.exprView(expr_idx).e_tag.decode();
            try self.emitTagName(self.module_env.getIdent(tag.name));
            const args = self.module_env.store.sliceExpr(tag.args);
            if (args.len > 0) {
                try self.write("(");
                try pushExprList(frames, allocator, args, ")", ", ");
            }
        },
        .e_zero_argument_tag => try self.emitTagName(self.module_env.getIdent(self.module_env.store.exprView(expr_idx).e_zero_argument_tag.get(.name))),
        .e_closure => try frames.append(allocator, .{ .expr = self.module_env.store.exprView(expr_idx).e_closure.get(.lambda_idx) }),
        .e_lambda => {
            const lambda = self.module_env.store.exprView(expr_idx).e_lambda.decode();
            try self.write("|");
            const args = self.module_env.store.slicePatterns(lambda.args);
            try frames.append(allocator, .{ .expr = lambda.body });
            try frames.append(allocator, .{ .write = "| " });
            var i = args.len;
            while (i > 0) {
                i -= 1;
                try frames.append(allocator, .{ .pattern = args[i] });
                if (i > 0) try frames.append(allocator, .{ .write = ", " });
            }
        },
        .e_binop => {
            const binop = self.module_env.store.exprView(expr_idx).e_binop.decode();
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = binop.rhs, .outer_op = binop.op, .side = .right } });
            try frames.append(allocator, .{ .write = " " });
            try frames.append(allocator, .{ .write = binopToStr(binop.op) });
            try frames.append(allocator, .{ .write = " " });
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = binop.lhs, .outer_op = binop.op, .side = .left } });
        },
        .e_unary_minus => {
            const unary = self.module_env.store.exprView(expr_idx).e_unary_minus.decode();
            try self.pushUnaryReceiverFrames(unary.expr, frames, allocator);
            try frames.append(allocator, .{ .write = "-" });
        },
        .e_field_access => {
            const field_access = self.module_env.store.exprView(expr_idx).e_field_access.decode();
            try frames.append(allocator, .{ .field_access_suffix = field_access.segments });
            try self.pushFieldAccessPathReceiverFrames(field_access.receiver, frames, allocator);
        },
        .e_method_call => {
            const method_call = self.module_env.store.exprView(expr_idx).e_method_call.decode();
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(method_call.args), ")", ", ");
            try frames.append(allocator, .{ .write = "(" });
            try frames.append(allocator, .{ .write = self.module_env.getIdent(method_call.method_name) });
            try frames.append(allocator, .{ .write = "." });
            try frames.append(allocator, .{ .expr = method_call.receiver });
        },
        .e_dispatch_call => {
            const method_call = self.module_env.store.exprView(expr_idx).e_dispatch_call.decode();
            // Re-emit in the surface form the dispatch was desugared from
            // (see `SurfaceOrigin`): printing a desugared `+` back as
            // `.plus()` would weaken the re-checked program.
            switch (method_call.surface_origin) {
                .binop => |op| {
                    const args = self.module_env.store.sliceExpr(method_call.args);
                    std.debug.assert(args.len == 1);
                    try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = args[0], .outer_op = op, .side = .right } });
                    try frames.append(allocator, .{ .write = " " });
                    try frames.append(allocator, .{ .write = binopToStr(op) });
                    try frames.append(allocator, .{ .write = " " });
                    try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = method_call.receiver, .outer_op = op, .side = .left } });
                },
                .unary_minus => {
                    try self.pushUnaryReceiverFrames(method_call.receiver, frames, allocator);
                    try frames.append(allocator, .{ .write = "-" });
                },
                .method_call => {
                    try pushExprList(frames, allocator, self.module_env.store.sliceExpr(method_call.args), ")", ", ");
                    try frames.append(allocator, .{ .write = "(" });
                    try frames.append(allocator, .{ .write = self.module_env.getIdent(method_call.method_name) });
                    try frames.append(allocator, .{ .write = "." });
                    try frames.append(allocator, .{ .expr = method_call.receiver });
                },
            }
        },
        .e_interpolation => {
            const interpolation = self.module_env.store.exprView(expr_idx).e_interpolation.decode();
            try frames.append(allocator, .{ .write = ")" });
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(interpolation.parts), "]", ", ");
            try frames.append(allocator, .{ .write = ", [" });
            try frames.append(allocator, .{ .expr = interpolation.first });
            try frames.append(allocator, .{ .write = "<interpolation>(" });
        },
        .e_structural_eq => {
            const eq = self.module_env.store.exprView(expr_idx).e_structural_eq.decode();
            const op: Expr.Binop.Op = if (eq.negated) .ne else .eq;
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = eq.rhs, .outer_op = op, .side = .right } });
            try frames.append(allocator, .{ .write = if (eq.negated) " != " else " == " });
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = eq.lhs, .outer_op = op, .side = .left } });
        },
        .e_structural_hash => {
            const h = self.module_env.store.exprView(expr_idx).e_structural_hash.decode();
            try frames.append(allocator, .{ .write = ")" });
            try frames.append(allocator, .{ .expr = h.hasher });
            try frames.append(allocator, .{ .write = ".to_hash(" });
            try frames.append(allocator, .{ .expr = h.value });
        },
        .e_method_eq => {
            const eq = self.module_env.store.exprView(expr_idx).e_method_eq.decode();
            const op: Expr.Binop.Op = if (eq.negated) .ne else .eq;
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = eq.rhs, .outer_op = op, .side = .right } });
            try frames.append(allocator, .{ .write = if (eq.negated) " != " else " == " });
            try frames.append(allocator, .{ .binop_operand = .{ .expr_idx = eq.lhs, .outer_op = op, .side = .left } });
        },
        .e_type_method_call => {
            const method_call = self.module_env.store.exprView(expr_idx).e_type_method_call.decode();
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(method_call.args), ")", ", ");
            try frames.append(allocator, .{ .write = "(" });
            try frames.append(allocator, .{ .write = self.module_env.getIdent(method_call.method_name) });
            try frames.append(allocator, .{ .write = "." });
            const alias_str = try std.fmt.allocPrint(allocator, "__type_dispatch_{d}__", .{@backingInt(method_call.type_dispatch_stmt)});
            try frames.append(allocator, .{ .write = alias_str });
        },
        .e_type_dispatch_call => {
            const method_call = self.module_env.store.exprView(expr_idx).e_type_dispatch_call.decode();
            try pushExprList(frames, allocator, self.module_env.store.sliceExpr(method_call.args), ")", ", ");
            try frames.append(allocator, .{ .write = "(" });
            try frames.append(allocator, .{ .write = self.module_env.getIdent(method_call.method_name) });
            try frames.append(allocator, .{ .write = "." });
            const alias_str = switch (method_call.owner) {
                .statement => |stmt| try std.fmt.allocPrint(allocator, "__type_dispatch_{d}__", .{@backingInt(stmt)}),
                .dispatcher => |dispatcher| try std.fmt.allocPrint(allocator, "__type_dispatch_var_{d}__", .{@backingInt(dispatcher)}),
            };
            try frames.append(allocator, .{ .write = alias_str });
        },
        .e_runtime_error => try self.write("<runtime_error>"),
        .e_crash => crash_blk: {
            const crash = self.module_env.store.exprView(expr_idx).e_crash.decode();
            break :crash_blk try self.output.print(self.allocator, "crash \"{s}\"", .{self.module_env.common.getString(crash.msg)});
        },
        .e_dbg => {
            const dbg = self.module_env.store.exprView(expr_idx).e_dbg.decode();
            try frames.append(allocator, .{ .expr = dbg.expr });
            try frames.append(allocator, .{ .write = "dbg " });
        },
        .e_expect_err => try self.write("<expect_err>"),
        .e_expect => {
            const expect = self.module_env.store.exprView(expr_idx).e_expect.decode();
            try frames.append(allocator, .{ .expr = expect.body });
            try frames.append(allocator, .{ .write = "expect " });
        },
        .e_ellipsis => try self.write("..."),
        .e_anno_only => try self.write("<anno_only>"),
        .e_derived_method => try self.write("<derived_method>"),
        .e_return => {
            const ret = self.module_env.store.exprView(expr_idx).e_return.decode();
            try frames.append(allocator, .{ .expr = ret.expr });
            try frames.append(allocator, .{ .write = "return " });
        },
        .e_break => try self.write("break"),
        .e_match => {
            const match = self.module_env.store.exprView(expr_idx).e_match.decode();
            try self.write("match ");
            try frames.append(allocator, .{ .write = "}" });
            try frames.append(allocator, .indent);
            try frames.append(allocator, .dec_indent);
            const branches = self.module_env.store.sliceMatchBranches(match.branches);
            var i = branches.len;
            while (i > 0) {
                i -= 1;
                const branch = self.module_env.store.getMatchBranch(branches[i]);
                try frames.append(allocator, .{ .write = "\n" });
                try frames.append(allocator, .{ .expr = branch.value });
                try frames.append(allocator, .{ .write = " => " });
                if (branch.guard) |guard_idx| {
                    try frames.append(allocator, .{ .expr = guard_idx });
                    try frames.append(allocator, .{ .write = " if " });
                }
                const patterns = self.module_env.store.sliceMatchBranchPatterns(branch.patterns);
                var j = patterns.len;
                while (j > 0) {
                    j -= 1;
                    try frames.append(allocator, .{ .pattern = self.module_env.store.getMatchBranchPattern(patterns[j]).pattern });
                    if (j > 0) try frames.append(allocator, .{ .write = " | " });
                }
                try frames.append(allocator, .indent);
            }
            try frames.append(allocator, .inc_indent);
            try frames.append(allocator, .{ .write = " {\n" });
            try frames.append(allocator, .{ .expr = match.cond });
        },
        .e_nominal => try frames.append(allocator, .{ .expr = self.module_env.store.exprView(expr_idx).e_nominal.get(.backing_expr) }),
        .e_nominal_external => try frames.append(allocator, .{ .expr = self.module_env.store.exprView(expr_idx).e_nominal_external.get(.backing_expr) }),
        .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached Roc source emission", .{}),
        .e_lookup_required => try self.write("<required>"),
        .e_for => {
            const for_expr = self.module_env.store.exprView(expr_idx).e_for.decode();
            try frames.append(allocator, .{ .expr = for_expr.body });
            try frames.append(allocator, .{ .write = " " });
            try frames.append(allocator, .{ .expr = for_expr.expr });
            try frames.append(allocator, .{ .write = " in " });
            try frames.append(allocator, .{ .pattern = for_expr.patt });
            try frames.append(allocator, .{ .write = switch (for_expr.kind) {
                .iter => "for ",
                .stream => "for! ",
            } });
        },
        .e_hosted_lambda => try self.write("<hosted_lambda>"),
        .e_run_low_level => try self.output.print(self.allocator, "<run_low_level: {s}>", .{@tagName(self.module_env.store.exprView(expr_idx).e_run_low_level.get(.op))}),
    }
}

fn emitPatternFrame(
    self: *Self,
    pattern_idx: CIR.Pattern.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    const pattern = self.module_env.store.getPattern(pattern_idx);
    switch (pattern) {
        .assign => |ident| try self.emitIdent(self.module_env.getIdent(ident.ident)),
        .var_assign => |ident| {
            try self.write("var ");
            try self.emitIdent(self.module_env.getIdent(ident.ident));
        },
        .underscore => try self.write("_"),
        .num_literal => |num| try self.emitIntValue(num.value),
        .num_from_numeral_literal => try self.emitRecordedNumeral(ModuleEnv.nodeIdxFrom(pattern_idx), null),
        .str_literal => |str| try self.output.print(self.allocator, "\"{s}\"", .{self.module_env.common.getString(str.literal)}),
        .str_interpolation => |str| {
            try self.write("\"");
            try self.write(self.module_env.common.getString(str.prefix));
            var step_offset: u32 = 0;
            while (step_offset < str.steps.span.len) : (step_offset += 1) {
                const step = self.module_env.store.getStrPatternStep(str.steps, step_offset);
                try self.write("${");
                if (step.capture) |capture_idx| {
                    const capture = self.module_env.store.getPattern(capture_idx);
                    if (std.meta.activeTag(capture) == .assign) {
                        try self.emitIdent(self.module_env.getIdent(capture.assign.ident));
                    } else {
                        try self.write("<capture>");
                    }
                } else {
                    try self.write("_");
                }
                try self.write("}");
                try self.write(self.module_env.common.getString(step.delimiter));
            }
            try self.write("\"");
        },
        .applied_tag => |tag| {
            try self.emitTagName(self.module_env.getIdent(tag.name));
            const args = self.module_env.store.slicePatterns(tag.args);
            if (args.len > 0) {
                try self.write("(");
                try pushPatternList(frames, allocator, args, ")", ", ");
            }
        },
        .record_destructure => |record| {
            const destructs = self.module_env.store.sliceRecordDestructs(record.destructs);
            if (destructs.len == 0) {
                try self.write("{}");
            } else {
                try self.write("{ ");
                try frames.append(allocator, .{ .write = " }" });
                var i = destructs.len;
                while (i > 0) {
                    i -= 1;
                    try frames.append(allocator, .{ .pattern_record_field = .{ .destruct_idx = destructs[i], .index = i } });
                    if (i > 0) try frames.append(allocator, .{ .write = ", " });
                }
            }
        },
        .tuple => |t| {
            try self.write("(");
            try pushPatternList(frames, allocator, self.module_env.store.slicePatterns(t.patterns), ")", ", ");
        },
        .list => |l| {
            try self.write("[");
            try frames.append(allocator, .{ .write = "]" });
            if (l.rest_info) |rest| {
                if (rest.pattern) |rest_pat| {
                    try frames.append(allocator, .{ .pattern = rest_pat });
                }
                try frames.append(allocator, .{ .write = ".." });
                if (self.module_env.store.slicePatterns(l.patterns).len > 0) try frames.append(allocator, .{ .write = ", " });
            }
            const elems = self.module_env.store.slicePatterns(l.patterns);
            var i = elems.len;
            while (i > 0) {
                i -= 1;
                try frames.append(allocator, .{ .pattern = elems[i] });
                if (i > 0) try frames.append(allocator, .{ .write = ", " });
            }
        },
        .as => |as_pat| {
            try frames.append(allocator, .{ .write = self.module_env.getIdent(as_pat.ident) });
            try frames.append(allocator, .{ .write = " as " });
            try frames.append(allocator, .{ .pattern = as_pat.pattern });
        },
        .runtime_error => try self.write("<pattern_error>"),
        .nominal => |nom| try frames.append(allocator, .{ .pattern = nom.backing_pattern }),
        .nominal_external => |nom| try frames.append(allocator, .{ .pattern = nom.backing_pattern }),
        .deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference pattern reached Roc source emission", .{}),
        .small_dec_literal => |dec| try self.emitSmallDec(dec.value),
        .dec_literal => |dec| try self.emitScaledDec(dec.value.num, false),
        .frac_f32_literal => |frac| {
            try self.write(try self.formatF32(frac.value));
            try self.write("f32");
        },
        .frac_f64_literal => |frac| {
            try self.write(try self.formatF64(frac.value));
            try self.write("f64");
        },
    }
}

fn emitPatternRecordFieldFrame(
    self: *Self,
    destruct_idx: CIR.Pattern.RecordDestruct.Idx,
    _: usize,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    const destruct = self.module_env.store.getRecordDestruct(destruct_idx);
    const name = self.module_env.getIdent(destruct.label);
    try self.write(name);
    switch (destruct.kind) {
        .Required => |pat_idx| {
            const inner_pat = self.module_env.store.patternAs(pat_idx, .assign);
            const shorthand = if (inner_pat != null)
                std.mem.eql(u8, name, self.module_env.getIdent(inner_pat.?.ident))
            else
                false;
            if (!shorthand) {
                try frames.append(allocator, .{ .pattern = pat_idx });
                try frames.append(allocator, .{ .write = ": " });
            }
        },
        .SubPattern => |pat_idx| {
            try frames.append(allocator, .{ .pattern = pat_idx });
            try frames.append(allocator, .{ .write = ": " });
        },
        .Rest => |pat_idx| {
            try frames.append(allocator, .{ .pattern = pat_idx });
            try frames.append(allocator, .{ .write = ".." });
        },
    }
}

fn emitStatementFrame(
    self: *Self,
    stmt_idx: CIR.Statement.Idx,
    frames: *std.ArrayList(EmitFrame),
    allocator: std.mem.Allocator,
) EmitError!void {
    // A local function's snapshot of a `var` has the `var`'s name, so the
    // function's own reads name it without a statement.
    if (self.module_env.store.isVarSnapshotStatement(stmt_idx)) return;
    const stmt = self.module_env.store.getStatement(stmt_idx);
    if (std.meta.activeTag(stmt) != .s_decl) return;
    const decl = stmt.s_decl;
    try self.addPatternToScope(decl.pattern);
    try frames.append(allocator, .{ .expr = decl.expr });
    try frames.append(allocator, .{ .write = " = " });
    try frames.append(allocator, .{ .pattern = decl.pattern });
}

fn binopOpToToken(op: Expr.Binop.Op) parse.tokenize.Token.Tag {
    return switch (op) {
        .add => .OpPlus,
        .sub => .OpBinaryMinus,
        .mul => .OpStar,
        .div => .OpSlash,
        .rem => .OpPercent,
        .lt => .OpLessThan,
        .gt => .OpGreaterThan,
        .le => .OpLessThanOrEq,
        .ge => .OpGreaterThanOrEq,
        .eq => .OpEquals,
        .ne => .OpNotEquals,
        .div_trunc => .OpDoubleSlash,
        .@"and" => .OpAnd,
        .@"or" => .OpOr,
        .range_exclusive => .OpDoubleDotLessThan,
        .range_inclusive => .OpDoubleDotEquals,
    };
}

/// Binding powers for re-emission parenthesization come straight from the
/// parser's single binding-power table, so a re-emitted operator expression
/// always reparses to the same tree. (Every `Binop.Op` maps to an in-range
/// operator token with non-zero binding power, so the lookup never returns null.)
fn binopBp(op: Expr.Binop.Op) parse.Parser.BinOpBp {
    return parse.Parser.getTokenBP(binopOpToToken(op)).?;
}

comptime {
    // Enforce the invariant `binopBp`'s doc comment states: every `Binop.Op` maps
    // to an operator token with a defined binding power, so the `.?` above can
    // never panic. A future `binopOpToToken` mapping onto a non-operator (or
    // zero-binding-power) token becomes a compile error here instead of a runtime
    // crash during re-emission.
    for (@typeInfo(Expr.Binop.Op).@"enum".field_values) |field_value| {
        const op: Expr.Binop.Op = @fromBackingInt(@intCast(field_value));
        std.debug.assert(parse.Parser.getTokenBP(binopOpToToken(op)) != null);
    }
}

const EmitError = std.mem.Allocator.Error || std.fmt.BufPrintError;

fn emitRecordedNumeral(self: *Self, node_idx: CIR.Node.Idx, maybe_type_name: ?base.Ident.Idx) EmitError!void {
    const literal = self.module_env.numeralLiteralForNode(node_idx) orelse {
        base.invariant("missing recorded numeral for node {}", .{@backingInt(node_idx)});
    };
    if (!literal.isMaterialized()) {
        base.invariant("cannot emit an unmaterialized numeral for node {}", .{@backingInt(node_idx)});
    }

    if (literal.isNegative()) {
        try self.write("-");
    }

    const before = self.module_env.numeralDigitsBefore(literal);
    const before_digits = try self.base256ToDecimalDigits(before);
    defer self.allocator.free(before_digits);
    try self.write(before_digits);

    if (literal.isFractional()) {
        try self.write(".");
        const after = self.module_env.numeralDigitsAfter(literal);
        const after_digits = try self.base256ToDecimalDigits(after);
        defer self.allocator.free(after_digits);

        const after_count = std.math.cast(usize, literal.after_decimal_digit_count) orelse {
            base.invariant("recorded numeral decimal digit count exceeded host usize", .{});
        };
        if (after_count <= after_digits.len) {
            try self.write(after_digits);
        } else {
            var pad = after_count - after_digits.len;
            while (pad > 0) : (pad -= 1) {
                try self.write("0");
            }
            try self.write(after_digits);
        }
    }

    if (maybe_type_name) |type_name| {
        try self.output.print(self.allocator, ".{s}", .{self.module_env.getIdent(type_name)});
    }
}

fn base256ToDecimalDigits(self: *Self, bytes_be: []const u8) std.mem.Allocator.Error![]u8 {
    var start: usize = 0;
    while (start < bytes_be.len and bytes_be[start] == 0) : (start += 1) {}
    if (start == bytes_be.len) {
        return try self.allocator.dupe(u8, "0");
    }

    const value = try self.allocator.dupe(u8, bytes_be[start..]);
    defer self.allocator.free(value);

    var digits = std.ArrayList(u8).empty;
    defer digits.deinit(self.allocator);

    var active = value;
    while (active.len > 0) {
        var remainder: u16 = 0;
        for (active) |*byte| {
            const next = remainder * 256 + byte.*;
            byte.* = @intCast(next / 10);
            remainder = next % 10;
        }
        try digits.append(self.allocator, @as(u8, @intCast(remainder)) + '0');

        var trim: usize = 0;
        while (trim < active.len and active[trim] == 0) : (trim += 1) {}
        active = active[trim..];
    }

    const out = try self.allocator.alloc(u8, digits.items.len);
    for (out, 0..) |*digit, i| {
        digit.* = digits.items[digits.items.len - 1 - i];
    }
    return out;
}

fn addPatternToScope(self: *Self, pattern_idx: CIR.Pattern.Idx) Allocator.Error!void {
    const pattern = self.module_env.store.getPattern(pattern_idx);
    if (pattern == .assign or pattern == .var_assign) {
        const ident = if (pattern == .assign) pattern.assign.ident else pattern.var_assign.ident;
        const name = self.module_env.getIdent(ident);
        try self.names_in_scope.put(name, {});
    }
    // For other pattern types (destructuring, etc.), we could recursively add names
    // but for now just handling simple assigns
}

fn emitIntValue(self: *Self, value: CIR.IntValue) Allocator.Error!void {
    const str = try value.bufPrint(try self.scratchBuffer(40));
    try self.write(str);
}

fn emitIndent(self: *Self) Allocator.Error!void {
    for (0..self.indent_level) |_| {
        try self.write("\t");
    }
}

fn write(self: *Self, str: []const u8) Allocator.Error!void {
    try self.output.appendSlice(self.allocator, str);
}

fn scratchBuffer(self: *Self, len: usize) std.mem.Allocator.Error![]u8 {
    try self.scratch.resize(self.allocator, len);
    return self.scratch.items;
}

fn formatI128(self: *Self, value: i128) std.mem.Allocator.Error![]const u8 {
    const buf = try self.scratchBuffer(40);
    return i128h.i128_to_str(buf, value).str;
}

fn formatU128(self: *Self, value: u128) std.mem.Allocator.Error![]const u8 {
    const buf = try self.scratchBuffer(40);
    return i128h.u128_to_str(buf, value).str;
}

fn formatF32(self: *Self, value: f32) std.mem.Allocator.Error![]const u8 {
    const buf = try self.scratchBuffer(400);
    return i128h.f32_to_str(buf, value);
}

fn formatF64(self: *Self, value: f64) std.mem.Allocator.Error![]const u8 {
    const buf = try self.scratchBuffer(400);
    return i128h.f64_to_str(buf, value);
}

/// Emit a tag name, transforming compiler-generated `#` prefix to `C`.
/// This handles closure tag names like "#1_foo" which become "C1_foo" in output.
/// The `#` prefix is used internally because it's reserved for comments in Roc
/// source code, ensuring no collision with user-defined tag names.
fn emitTagName(self: *Self, name: []const u8) Allocator.Error!void {
    if (name.len > 0 and name[0] == '#') {
        // Compiler-generated tag: replace # with C (uppercase for tags)
        try self.output.append(self.allocator, 'C');
        try self.output.appendSlice(self.allocator, name[1..]);
    } else {
        // Regular user tag: emit as-is
        try self.output.appendSlice(self.allocator, name);
    }
}

/// Emit an identifier, transforming compiler-generated `#` prefix to `c`.
/// This handles lifted function names like "#1_foo" which become "c1_foo" in output.
/// The `#` prefix is used internally because it's reserved for comments in Roc
/// source code, ensuring no collision with user-defined identifiers.
fn emitIdent(self: *Self, name: []const u8) Allocator.Error!void {
    if (name.len > 0 and name[0] == '#') {
        // Compiler-generated ident: replace # with c (lowercase for functions)
        try self.output.append(self.allocator, 'c');
        try self.output.appendSlice(self.allocator, name[1..]);
    } else {
        // Regular user identifier: emit as-is
        try self.output.appendSlice(self.allocator, name);
    }
}

fn binopToStr(op: Expr.Binop.Op) []const u8 {
    return switch (op) {
        .add => "+",
        .sub => "-",
        .mul => "*",
        .div => "/",
        .div_trunc => "//",
        .rem => "%",
        .lt => "<",
        .gt => ">",
        .le => "<=",
        .ge => ">=",
        .eq => "==",
        .ne => "!=",
        .@"and" => "and",
        .@"or" => "or",
        .range_exclusive => "..<",
        .range_inclusive => "..=",
    };
}

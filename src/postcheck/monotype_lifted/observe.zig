//! Thin structural observation context for Monotype Lifted IR (`Lifted.ProgramView`).
//!
//! Zero per-variant switches over `Mono.ExprData` (40+ variants), `Mono.PatData`
//! (13 variants), `Mono.Stmt` (8 variants), or `Type.Content` (11 variants).
//! Because `Lifted.ProgramView` uses untyped `Mono.Span` / `Type.Span` pairs
//! across several tables, this adapter emits the relational tables directly and
//! resolves only string/name IDs (`NameStore`, `StringLiteralId`) and
//! `Type.StoredNode` -> `Type.Content`.

const std = @import("std");
const base = @import("base");
const check = @import("check");

const Mono = @import("../monotype/ast.zig");
const Type = @import("../monotype/type.zig");
const Lifted = @import("ast.zig");
const names = check.CheckedNames;

const observe = base.structural_observe;
const Allocator = std.mem.Allocator;

/// Resolved type-store view (with `StoredNode` decoded inline to `Type.Content`).
pub const TypeTableSnapshot = struct {
    types: []const Type.Content,
    type_ids: []const Type.TypeId,
    fields: []const Type.Field,
    tags: []const Type.Tag,
    declared_fields: []const Type.DeclaredField,
};

/// Complete relational observation payload for `lifted.lowered` / `lifted.spec_constr`.
pub const LiftedProgramSnapshot = struct {
    stage: observe.Str,
    types: TypeTableSnapshot,
    locals: []const Lifted.Local,
    fns: []const Lifted.Fn,
    exprs: []const Lifted.Expr,
    pats: []const Lifted.Pat,
    stmts: []const Lifted.Stmt,
    expr_ids: []const Lifted.ExprId,
    pat_ids: []const Lifted.PatId,
    typed_locals: []const Mono.TypedLocal,
    stmt_ids: []const Lifted.StmtId,
    field_exprs: []const Lifted.FieldExpr,
    field_access_segments: []const Mono.FieldAccessSegment,
    fn_def_captures: []const Mono.FnDefCapture,
    capture_operands: []const Mono.CaptureOperand,
    record_destructs: []const Mono.RecordDestruct,
    str_pattern_steps: []const Mono.StrPatternStep,
    branches: []const Lifted.Branch,
    if_branches: []const Lifted.IfBranch,
    roots: []const Lifted.Root,
};

/// Clean view of `Mono.LocalIdentity` without exposing its internal bitflags.
pub const LocalIdentityView = struct {
    binder: ?check.CheckedBodies.BinderId,
    capture: ?check.CheckedModule.CaptureId,
    checked_capture: ?check.CheckedModule.CaptureId,
};

/// Storage resolver for `Lifted.ProgramView`.
/// Resolves ONLY interned name/string/module handles and `LocalIdentity`—zero IR variant switches.
pub const LiftedContext = struct {
    view: Lifted.ProgramView,

    pub fn MappedType(comptime T: type) ?type {
        if (T == Mono.StringLiteralId) return observe.Str;
        if (T == names.RecordFieldNameId) return observe.Str;
        if (T == names.TagNameId) return observe.Str;
        if (T == names.TypeNameId) return observe.Str;
        if (T == names.ExportNameId) return observe.Str;
        if (T == names.ModuleIdentityId) return observe.Bytes;
        if (T == Mono.LocalIdentity) return LocalIdentityView;
        return null;
    }

    pub fn emitMapped(self: *const LiftedContext, comptime T: type, value: T, emitter: anytype) Allocator.Error!void {
        if (comptime T == Mono.StringLiteralId) {
            return emitter.emitStr(self.view.string_literals[@backingInt(value)].text());
        }
        if (comptime T == names.RecordFieldNameId) {
            return emitter.emitStr(self.view.names.recordFieldLabelText(value));
        }
        if (comptime T == names.TagNameId) {
            return emitter.emitStr(self.view.names.tagLabelText(value));
        }
        if (comptime T == names.TypeNameId) {
            return emitter.emitStr(self.view.names.typeNameText(value));
        }
        if (comptime T == names.ExportNameId) {
            return emitter.emitStr(self.view.names.exportNameText(value));
        }
        if (comptime T == names.ModuleIdentityId) {
            const mod_bytes = self.view.names.moduleIdentityBytes(value);
            return emitter.emitBytes(mod_bytes);
        }
        if (comptime T == Mono.LocalIdentity) {
            return emitter.emit(LocalIdentityView, .{
                .binder = value.binder(),
                .capture = value.captureId(),
                .checked_capture = value.checkedCaptureId(),
            });
        }
        @compileError("LiftedContext.emitMapped: unhandled type " ++ @typeName(T));
    }
};

fn buildSnapshot(
    allocator: Allocator,
    stage: []const u8,
    view: Lifted.ProgramView,
    decoded_types_out: *[]Type.Content,
) Allocator.Error!LiftedProgramSnapshot {
    const type_count = view.types.types.len;
    const decoded_types = try allocator.alloc(Type.Content, type_count);
    for (0..type_count) |idx| {
        const tid: Type.TypeId = @fromBackingInt(@as(u32, @intCast(idx)));
        decoded_types[idx] = view.types.get(tid);
    }
    decoded_types_out.* = decoded_types;
    return .{
        .stage = .{ .bytes = stage },
        .types = .{
            .types = decoded_types,
            .type_ids = view.types.spans,
            .fields = view.types.fields,
            .tags = view.types.tags,
            .declared_fields = view.types.declared_fields,
        },
        .locals = view.locals,
        .fns = view.fns,
        .exprs = view.exprs,
        .pats = view.pats,
        .stmts = view.stmts,
        .expr_ids = view.expr_ids,
        .pat_ids = view.pat_ids,
        .typed_locals = view.typed_locals,
        .stmt_ids = view.stmt_ids,
        .field_exprs = view.field_exprs,
        .field_access_segments = view.field_access_segments,
        .fn_def_captures = view.fn_def_captures,
        .capture_operands = view.capture_operands,
        .record_destructs = view.record_destructs,
        .str_pattern_steps = view.str_pattern_steps,
        .branches = view.branches,
        .if_branches = view.if_branches,
        .roots = view.roots,
    };
}

/// Emit a complete standalone observation frame for a `Lifted.ProgramView`.
pub fn emitProgramView(
    allocator: Allocator,
    point: []const u8,
    stage: []const u8,
    view: Lifted.ProgramView,
    out: *std.ArrayList(u8),
) Allocator.Error!void {
    var decoded_types: []Type.Content = &.{};
    const snapshot = try buildSnapshot(allocator, stage, view, &decoded_types);
    defer allocator.free(decoded_types);
    const ctx: LiftedContext = .{ .view = view };
    try observe.emitFrame(allocator, point, &ctx, LiftedProgramSnapshot, snapshot, out);
}

/// Emit a `Lifted.ProgramView` observation into a deduplicating `Stream`.
pub fn emitProgramViewToStream(
    stream: *observe.Stream,
    point: []const u8,
    stage: []const u8,
    view: Lifted.ProgramView,
) Allocator.Error!void {
    var decoded_types: []Type.Content = &.{};
    const snapshot = try buildSnapshot(stream.allocator, stage, view, &decoded_types);
    defer stream.allocator.free(decoded_types);
    const ctx: LiftedContext = .{ .view = view };
    try stream.emit(point, &ctx, LiftedProgramSnapshot, snapshot);
}

/// Append a `Lifted.ProgramView` observation to the `ROC_OBSERVE` file sink if enabled.
pub fn emitProgramViewToFileSink(
    allocator: Allocator,
    point: []const u8,
    stage: []const u8,
    view: Lifted.ProgramView,
) Allocator.Error!void {
    if (!observe.fileSinkEnabled()) return;
    var decoded_types: []Type.Content = &.{};
    const snapshot = try buildSnapshot(allocator, stage, view, &decoded_types);
    defer allocator.free(decoded_types);
    const ctx: LiftedContext = .{ .view = view };
    try observe.emitToFileSink(allocator, point, &ctx, LiftedProgramSnapshot, snapshot);
}

test "observe.emitProgramView reflects full Mono.ExprData, PatData, Stmt, and Type.Content schemas" {
    const allocator = std.testing.allocator;
    var schema: std.ArrayList(u8) = .empty;
    defer schema.deinit(allocator);

    try observe.writeSchemaDefs(allocator, *const LiftedContext, LiftedProgramSnapshot, &schema);
    const text = schema.items;

    // All four major Lifted IR union types appear automatically in the schema.
    try std.testing.expect(std.mem.find(u8, text, "ExprData") != null);
    try std.testing.expect(std.mem.find(u8, text, "PatData") != null);
    try std.testing.expect(std.mem.find(u8, text, "Stmt") != null);
    try std.testing.expect(std.mem.find(u8, text, "Content") != null);
    try std.testing.expect(std.mem.find(u8, text, "Root") != null);
}

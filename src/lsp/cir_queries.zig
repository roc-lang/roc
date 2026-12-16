//! CIR-based query functions for LSP operations.
//!
//! This module provides offset-based query functions that use the CirVisitor pattern
//! to find types, definitions, lookups, and references at specific positions in
//! the canonicalized intermediate representation (CIR).
//!
//! These functions are designed to be used by LSP handlers for:
//! - Hover (findTypeAtOffset)
//! - Go-to-definition (findLookupAtOffset, findDefinitionAtOffset)
//! - Find-references (collectReferences)
//! - Document highlights (resolveSymbolAtOffset, findPatternAtOffset)
//! - Completions (findFieldAccessReceiverTypeVar)

const std = @import("std");
const can = @import("can");
const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const NodeStore = can.NodeStore;
const CirVisitor = @import("cir_visitor.zig").CirVisitor;
const VisitAction = @import("cir_visitor.zig").VisitAction;
const types = @import("types");
const base = @import("base");
const Region = base.Region;
const pos = @import("position.zig");
const module_lookup = @import("module_lookup.zig");

fn statementAnnotation(statement: CIR.Statement) ?CIR.Annotation.Idx {
    return switch (statement) {
        inline .s_decl, .s_var, .s_var_uninitialized => |decl| decl.anno,
        .s_reassign,
        .s_crash,
        .s_dbg,
        .s_expr,
        .s_expect,
        .s_for,
        .s_while,
        .s_infinite_loop,
        .s_breakable_loop,
        .s_break,
        .s_return,
        .s_import,
        .s_alias_decl,
        .s_nominal_decl,
        .s_where_alias_decl,
        .s_type_anno,
        .s_type_var_alias,
        .s_runtime_error,
        => null,
    };
}

// Result Types

/// Result of finding a type at an offset.
pub const TypeAtOffsetResult = struct {
    type_var: types.Var,
    region: Region,
};

/// LSP position (0-based line and character).
pub const LspPosition = struct {
    line: u32,
    character: u32,
};

/// LSP range with start and end positions.
pub const LspRange = struct {
    start_line: u32,
    start_col: u32,
    end_line: u32,
    end_col: u32,
};

/// One field-name lookup inside a flattened record-access path.
pub const FieldAccessLookup = struct {
    /// The enclosing path expression.
    expr_idx: CIR.Expr.Idx,
    /// The exact segment selected by the source offset.
    segment_idx: CIR.Expr.FieldAccessSegment.Idx,
};

/// Result of finding a lookup at an offset.
///
/// Field-access segments are auxiliary CIR nodes rather than expressions, so
/// their identity must remain explicit instead of being replaced with the
/// enclosing path expression.
pub const LookupResult = union(enum) {
    expr: CIR.Expr.Idx,
    field_access: FieldAccessLookup,

    /// Return the type variable owned by the selected lookup site.
    pub fn typeVar(self: LookupResult) types.Var {
        return switch (self) {
            .expr => |expr_idx| ModuleEnv.varFrom(expr_idx),
            .field_access => |field_access| ModuleEnv.varFrom(field_access.segment_idx),
        };
    }

    /// Return the source region of the selected lookup site.
    pub fn region(self: LookupResult, store: *const NodeStore) Region {
        return switch (self) {
            .expr => |expr_idx| store.getExprRegion(expr_idx),
            .field_access => |field_access| store.getFieldAccessSegmentRegion(field_access.segment_idx),
        };
    }
};

// Helper Functions

/// Check if a region contains a given byte offset.
/// Returns true if start <= offset <= end.
pub fn regionContainsOffset(region: Region, offset: u32) bool {
    return offset >= region.start.offset and offset <= region.end.offset;
}

/// Calculate the size (span) of a region in bytes.
pub fn regionSize(region: Region) u32 {
    return region.end.offset - region.start.offset;
}

const FieldAccessSegmentMatch = struct {
    idx: CIR.Expr.FieldAccessSegment.Idx,
    position: u32,
    region: Region,
};

/// Find the source-ordered field-name segment containing an offset.
fn findFieldAccessSegmentAtOffset(
    store: *const NodeStore,
    segments: CIR.Expr.FieldAccessSegment.Span,
    target_offset: u32,
) ?FieldAccessSegmentMatch {
    // Find the rightmost segment whose start is at or before the target. Field
    // access regions are source-adjacent, so one segment's exclusive end is
    // the next segment's inclusive start. Preferring the latter makes shared
    // boundaries deterministic while retaining the final segment's inclusive
    // end for cursor queries.
    var lower: u32 = 0;
    var upper = segments.len;
    while (lower < upper) {
        const position = lower + (upper - lower) / 2;
        const segment_idx = store.fieldAccessSegmentAt(segments, position);
        const region = store.getFieldAccessSegmentRegion(segment_idx);
        if (target_offset < region.start.offset) {
            upper = position;
        } else {
            lower = position + 1;
        }
    }

    if (lower == 0) return null;
    const position = lower - 1;
    const segment_idx = store.fieldAccessSegmentAt(segments, position);
    const region = store.getFieldAccessSegmentRegion(segment_idx);
    if (target_offset > region.end.offset) return null;

    return .{
        .idx = segment_idx,
        .position = position,
        .region = region,
    };
}

/// Return the receiver type variable for one source-ordered path segment.
fn fieldAccessSegmentReceiverVar(
    store: *const NodeStore,
    receiver: CIR.Expr.Idx,
    segments: CIR.Expr.FieldAccessSegment.Span,
    segment_position: u32,
) types.Var {
    std.debug.assert(segment_position < segments.len);
    if (segment_position == 0) {
        return ModuleEnv.varFrom(receiver);
    }
    return ModuleEnv.varFrom(store.fieldAccessSegmentAt(segments, segment_position - 1));
}

/// Convert a Region to an LspRange using line starts from ModuleEnv.
///
/// This counts the UTF-16 columns of the region's lines up to its ends; a
/// caller converting many regions builds a `pos.LineOffsets` once and uses
/// `regionToRangeIn`.
pub fn regionToRange(module_env: *const ModuleEnv, region: Region) ?LspRange {
    const line_starts = module_env.getLineStartsAll();
    if (line_starts.len == 0) return null;

    const start_offset = region.start.offset;
    const end_offset = region.end.offset;
    const start_line = pos.lineContaining(line_starts, start_offset);
    const end_line = pos.lineContaining(line_starts, end_offset);

    // LSP columns are UTF-16 code units, not bytes. The two agree until a line
    // holds a character outside ASCII, after which every column to its right
    // differs; see issue #10948.
    const source = module_env.common.source;
    const start_text = pos.lineText(source, line_starts, start_line) orelse return null;
    const end_text = pos.lineText(source, line_starts, end_line) orelse return null;
    const start_col = pos.byteOffsetToUtf16Column(start_text, start_offset - line_starts[start_line]);
    const end_col = pos.byteOffsetToUtf16Column(end_text, end_offset - line_starts[end_line]);

    return .{
        .start_line = start_line,
        .start_col = start_col,
        .end_line = end_line,
        .end_col = end_col,
    };
}

/// Convert a Region to an LspRange against a table of the module's source,
/// for a caller converting many regions of one module.
pub fn regionToRangeIn(line_offsets: *const pos.LineOffsets, region: Region) ?LspRange {
    if (line_offsets.offsets.len == 0) return null;
    const start = pos.offsetToPosition(region.start.offset, line_offsets);
    const end = pos.offsetToPosition(region.end.offset, line_offsets);
    return .{
        .start_line = start.line,
        .start_col = start.character,
        .end_line = end.line,
        .end_col = end.character,
    };
}

// Query Context Types

/// Context for finding the type at a specific offset.
/// Tracks the narrowest (smallest) expression or pattern containing the target offset.
const FindTypeContext = struct {
    store: *const NodeStore,
    target_offset: u32,
    best_size: u32 = std.math.maxInt(u32),
    result: ?TypeAtOffsetResult = null,

    /// Check if a region contains the target and is smaller than current best.
    /// If so, update best_size and return true.
    fn checkAndUpdate(self: *FindTypeContext, region: Region) bool {
        if (!regionContainsOffset(region, self.target_offset)) return false;
        const size = regionSize(region);
        if (size >= self.best_size) return false;
        self.best_size = size;
        return true;
    }

    /// Pre-visit callback for expressions.
    fn visitExprPre(ctx: *FindTypeContext, expr_idx: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        const region = ctx.store.getExprRegion(expr_idx);

        // Early exit if region doesn't contain target
        if (!regionContainsOffset(region, ctx.target_offset)) {
            return .skip_children;
        }

        // Check if this is a better match
        if (ctx.checkAndUpdate(region)) {
            ctx.result = .{
                .type_var = ModuleEnv.varFrom(expr_idx),
                .region = region,
            };
        }

        // Field-access paths are flattened into one expression, but every
        // source segment has its own node, region, and type variable.
        if (expr == .e_field_access) {
            const field_access = expr.e_field_access;
            if (findFieldAccessSegmentAtOffset(ctx.store, field_access.segments, ctx.target_offset)) |segment| {
                if (ctx.checkAndUpdate(segment.region)) {
                    ctx.result = .{
                        .type_var = ModuleEnv.varFrom(segment.idx),
                        .region = segment.region,
                    };
                }
            }
        }

        return .continue_traversal;
    }

    /// Pre-visit callback for patterns.
    fn visitPatternPre(ctx: *FindTypeContext, pattern_idx: CIR.Pattern.Idx, _: CIR.Pattern) VisitAction {
        const region = ctx.store.getPatternRegion(pattern_idx);

        // Early exit if region doesn't contain target
        if (!regionContainsOffset(region, ctx.target_offset)) {
            return .skip_children;
        }

        // Check if this is a better match
        if (ctx.checkAndUpdate(region)) {
            ctx.result = .{
                .type_var = ModuleEnv.varFrom(pattern_idx),
                .region = region,
            };
        }

        return .continue_traversal;
    }

    /// Pre-visit callback for statements (to check annotations).
    fn visitStmtPre(ctx: *FindTypeContext, _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
        // Check if cursor is in a type annotation
        const anno_idx = statementAnnotation(stmt);

        if (anno_idx) |anno| {
            const annotation = ctx.store.getAnnotation(anno);
            const type_anno_region = ctx.store.getTypeAnnoRegion(annotation.anno);
            if (ctx.checkAndUpdate(type_anno_region)) {
                // Get the pattern for this statement to get the type var
                const pattern_idx = module_lookup.getDeclarationPattern(stmt);
                if (pattern_idx) |pat| {
                    ctx.result = .{
                        .type_var = ModuleEnv.varFrom(pat),
                        .region = type_anno_region,
                    };
                }
            }

            // Also check the annotation identifier region
            const anno_region = ctx.store.getAnnotationRegion(anno);
            if (ctx.checkAndUpdate(anno_region)) {
                const pattern_idx = module_lookup.getDeclarationPattern(stmt);
                if (pattern_idx) |pat| {
                    ctx.result = .{
                        .type_var = ModuleEnv.varFrom(pat),
                        .region = anno_region,
                    };
                }
            }
        }

        return .continue_traversal;
    }
};

/// Context for finding a lookup expression at a specific offset.
const FindLookupContext = struct {
    store: *const NodeStore,
    target_offset: u32,
    best_size: u32 = std.math.maxInt(u32),
    result: ?LookupResult = null,

    /// Pre-visit callback for expressions.
    fn visitExprPre(ctx: *FindLookupContext, expr_idx: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        const region = ctx.store.getExprRegion(expr_idx);

        // Early exit if region doesn't contain target
        if (!regionContainsOffset(region, ctx.target_offset)) {
            return .skip_children;
        }

        // Check if this expression is a lookup or relevant field access.
        if (expr == .e_lookup_local or expr == .e_lookup_external or expr == .e_lookup_associated_resolved or
            expr == .e_method_call or expr == .e_dispatch_call or expr == .e_type_method_call or
            expr == .e_type_dispatch_call or expr == .e_structural_eq or expr == .e_structural_hash or
            expr == .e_method_eq)
        {
            const size = regionSize(region);
            if (size < ctx.best_size) {
                ctx.best_size = size;
                ctx.result = .{ .expr = expr_idx };
            }
        } else if (expr == .e_field_access) {
            const field_access = expr.e_field_access;
            const segment = findFieldAccessSegmentAtOffset(ctx.store, field_access.segments, ctx.target_offset) orelse
                return .continue_traversal;
            const size = regionSize(segment.region);
            if (size < ctx.best_size) {
                ctx.best_size = size;
                ctx.result = .{ .field_access = .{
                    .expr_idx = expr_idx,
                    .segment_idx = segment.idx,
                } };
            }
        }

        return .continue_traversal;
    }
};

/// Context for collecting all references to a specific pattern.
const CollectReferencesContext = struct {
    store: *const NodeStore,
    line_offsets: *const pos.LineOffsets,
    target_pattern: CIR.Pattern.Idx,
    allocator: std.mem.Allocator,
    results: *std.ArrayList(LspRange),

    /// Records an OOM that occurred inside a visit callback. The CirVisitor
    /// callback signature returns `VisitAction` (no error channel), so OOM is
    /// stashed here and re-raised by the lsp-level entry point after the walk.
    oom: ?std.mem.Allocator.Error = null,

    /// Pre-visit callback for expressions.
    fn visitExprPre(ctx: *CollectReferencesContext, expr_idx: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        if (std.meta.activeTag(expr) == .e_lookup_local and @backingInt(expr.e_lookup_local.pattern_idx) == @backingInt(ctx.target_pattern)) {
            const region = ctx.store.getExprRegion(expr_idx);
            if (regionToRangeIn(ctx.line_offsets, region)) |range| {
                ctx.results.append(ctx.allocator, range) catch |err| {
                    ctx.oom = err;
                    return .stop;
                };
            }
        }
        return .continue_traversal;
    }
};

/// Context for collecting the places that declare a specific pattern.
const CollectDeclarationsContext = struct {
    store: *const NodeStore,
    module_env: *const ModuleEnv,
    target_pattern: CIR.Pattern.Idx,
    allocator: std.mem.Allocator,
    results: *std.ArrayList(LspRange),

    /// Records an OOM that occurred inside a visit callback, for the same
    /// reason as `CollectReferencesContext.oom`.
    oom: ?std.mem.Allocator.Error = null,

    /// Pre-visit callback for statements, picking up the name written on a
    /// block-level annotation that binds the target pattern.
    fn visitStmtPre(ctx: *CollectDeclarationsContext, _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
        const pattern_idx = module_lookup.getDeclarationPattern(stmt) orelse return .continue_traversal;
        if (@backingInt(pattern_idx) != @backingInt(ctx.target_pattern)) return .continue_traversal;

        const anno_idx = statementAnnotation(stmt) orelse return .continue_traversal;
        ctx.appendAnnotationName(anno_idx) catch |err| {
            ctx.oom = err;
            return .stop;
        };
        return .continue_traversal;
    }

    /// Append the source range of an annotation's name, if it has one.
    ///
    /// A named annotation is merged into the def it annotates, so its name
    /// token is reachable only through `Annotation.name_region`.
    fn appendAnnotationName(ctx: *CollectDeclarationsContext, anno_idx: CIR.Annotation.Idx) std.mem.Allocator.Error!void {
        const annotation = ctx.store.getAnnotation(anno_idx);
        const name_region = annotation.name_region orelse return;
        const range = regionToRange(ctx.module_env, name_region) orelse return;
        try ctx.results.append(ctx.allocator, range);
    }
};

/// Context for finding a pattern at a specific offset.
const FindPatternContext = struct {
    store: *const NodeStore,
    target_offset: u32,
    best_size: u32 = std.math.maxInt(u32),
    result: ?CIR.Pattern.Idx = null,

    /// Pre-visit callback for patterns.
    fn visitPatternPre(ctx: *FindPatternContext, pattern_idx: CIR.Pattern.Idx, _: CIR.Pattern) VisitAction {
        const region = ctx.store.getPatternRegion(pattern_idx);

        // Early exit if region doesn't contain target
        if (!regionContainsOffset(region, ctx.target_offset)) {
            return .skip_children;
        }

        // Check if this is a better match
        const size = regionSize(region);
        if (size < ctx.best_size) {
            ctx.best_size = size;
            ctx.result = pattern_idx;
        }

        return .continue_traversal;
    }
};

/// Context for finding the type variable of a field access receiver.
const FindFieldAccessReceiverContext = struct {
    store: *const NodeStore,
    target_offset: u32,
    best_size: u32 = std.math.maxInt(u32),
    result: ?types.Var = null,

    /// Pre-visit callback for expressions.
    fn visitExprPre(ctx: *FindFieldAccessReceiverContext, _: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        if (expr == .e_field_access) {
            const field_access = expr.e_field_access;
            const segment = findFieldAccessSegmentAtOffset(ctx.store, field_access.segments, ctx.target_offset) orelse
                return .continue_traversal;
            const size = regionSize(segment.region);
            if (size < ctx.best_size) {
                ctx.best_size = size;
                ctx.result = fieldAccessSegmentReceiverVar(
                    ctx.store,
                    field_access.receiver,
                    field_access.segments,
                    segment.position,
                );
            }
        }

        return .continue_traversal;
    }
};

/// Context for finding the receiver of the access whose dot is at a given
/// offset. The access is the node the document's build produced for that dot.
const FindAccessReceiverContext = struct {
    store: *const NodeStore,
    dot_offset: u32,
    result: ?types.Var = null,

    /// Pre-visit callback for expressions.
    fn visitExprPre(ctx: *FindAccessReceiverContext, expr_idx: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        switch (expr) {
            // An access with nothing after its dot: a runtime error written
            // in source that ends with the dot and evaluates its receiver.
            .e_runtime_error => |runtime_error| {
                const operands = ctx.store.sliceExpr(runtime_error.evaluated);
                if (operands.len != 1) return .continue_traversal;
                if (ctx.store.getExprRegion(expr_idx).end.offset != ctx.dot_offset + 1) return .continue_traversal;
                ctx.result = ModuleEnv.varFrom(operands[0]);
                return .stop;
            },
            // A segment's region starts at its dot.
            .e_field_access => |field_access| {
                var position: u32 = 0;
                while (position < field_access.segments.len) : (position += 1) {
                    const segment_idx = ctx.store.fieldAccessSegmentAt(field_access.segments, position);
                    if (ctx.store.getFieldAccessSegmentRegion(segment_idx).start.offset != ctx.dot_offset) continue;
                    ctx.result = fieldAccessSegmentReceiverVar(ctx.store, field_access.receiver, field_access.segments, position);
                    return .stop;
                }
            },
            // A method name's region starts right after its dot.
            inline .e_method_call, .e_dispatch_call => |call| {
                if (call.method_name_region.start.offset == ctx.dot_offset + 1) {
                    ctx.result = ModuleEnv.varFrom(call.receiver);
                    return .stop;
                }
            },
            .e_tuple_access => |tuple_access| {
                const tuple_region = ctx.store.getExprRegion(tuple_access.tuple);
                if (tuple_region.end.offset == ctx.dot_offset and ctx.store.getExprRegion(expr_idx).start.offset == tuple_region.start.offset) {
                    ctx.result = ModuleEnv.varFrom(tuple_access.tuple);
                    return .stop;
                }
            },
            .e_num, .e_frac_f32, .e_frac_f64, .e_dec, .e_dec_small, .e_num_from_numeral, .e_typed_int, .e_typed_frac, .e_typed_num_from_numeral, .e_str_segment, .e_str, .e_bytes_literal, .e_lookup_local, .e_lookup_external, .e_deferred_import_ref, .e_lookup_associated_local, .e_lookup_associated, .e_lookup_associated_resolved, .e_lookup_required, .e_list, .e_empty_list, .e_tuple, .e_match, .e_if, .e_call, .e_record, .e_empty_record, .e_block, .e_tag, .e_nominal, .e_nominal_external, .e_zero_argument_tag, .e_closure, .e_lambda, .e_binop, .e_unary_minus, .e_interpolation, .e_structural_eq, .e_structural_hash, .e_method_eq, .e_type_method_call, .e_type_dispatch_call, .e_crash, .e_dbg, .e_expect_err, .e_expect, .e_ellipsis, .e_anno_only, .e_derived_method, .e_return, .e_break, .e_for, .e_hosted_lambda, .e_run_low_level => {},
        }
        return .continue_traversal;
    }
};

// Main Query Functions

/// Find the type of the narrowest expression or pattern containing the target offset.
///
/// This walks all expressions and patterns in the module, tracking the smallest
/// region that contains the target offset. Returns the type variable and region
/// of the best match, or null if no match is found.
pub fn findTypeAtOffset(module_env: *ModuleEnv, offset: u32) ?TypeAtOffsetResult {
    var ctx = FindTypeContext{
        .store = &module_env.store,
        .target_offset = offset,
    };

    var visitor = CirVisitor(FindTypeContext).init(&ctx, .{
        .visit_expr_pre = FindTypeContext.visitExprPre,
        .visit_pattern_pre = FindTypeContext.visitPatternPre,
        .visit_stmt_pre = FindTypeContext.visitStmtPre,
    });

    // Walk all top-level definitions
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);

        // Check the definition's expression
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;

        // Check the definition's pattern
        visitor.walkPattern(&module_env.store, def.pattern);
        if (visitor.stopped) break;

        // Check annotation if present
        if (def.annotation) |anno_idx| {
            const annotation = module_env.store.getAnnotation(anno_idx);
            const type_anno_region = module_env.store.getTypeAnnoRegion(annotation.anno);
            if (ctx.checkAndUpdate(type_anno_region)) {
                ctx.result = .{
                    .type_var = ModuleEnv.varFrom(def.pattern),
                    .region = type_anno_region,
                };
            }

            const anno_region = module_env.store.getAnnotationRegion(anno_idx);
            if (ctx.checkAndUpdate(anno_region)) {
                ctx.result = .{
                    .type_var = ModuleEnv.varFrom(def.pattern),
                    .region = anno_region,
                };
            }
        }
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

/// Find a variable, dispatch, or record-field lookup at the given offset.
///
/// Expression-backed lookups retain their expression identity. Record-field
/// lookups retain both their enclosing path and exact segment identity.
pub fn findLookupAtOffset(module_env: *ModuleEnv, offset: u32) ?LookupResult {
    var ctx = FindLookupContext{
        .store = &module_env.store,
        .target_offset = offset,
    };

    var visitor = CirVisitor(FindLookupContext).init(&ctx, .{
        .visit_expr_pre = FindLookupContext.visitExprPre,
    });

    // Walk all top-level definitions
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

/// Find the lookup at `offset`, unless a narrower node than the lookup holds it.
///
/// Operators and method calls count as lookups, so `findLookupAtOffset` also
/// returns them for offsets in their operands and arguments. `narrowest` is the
/// region of the smallest node at the offset: a lookup larger than that merely
/// encloses the node, and doesn't describe it.
pub fn findLookupNoWiderThan(module_env: *ModuleEnv, offset: u32, narrowest: Region) ?LookupResult {
    const lookup = findLookupAtOffset(module_env, offset) orelse return null;
    if (regionSize(lookup.region(&module_env.store)) > regionSize(narrowest)) return null;
    return lookup;
}

/// External nominal reference information for a tag.
pub const TagNominalExternal = struct {
    module: CIR.Expr.NominalExternalModule,
    target_node_idx: u32,
};

/// A tag reference found at a source offset, pairing the tag name with its type variable and declaration context.
pub const TagRef = struct {
    name: []const u8,
    type_var: types.Var,
    match_cond_type_var: ?types.Var = null,
    nominal_decl: ?CIR.Statement.Idx = null,
    nominal_external: ?TagNominalExternal = null,
};

const FindTagAtOffsetContext = struct {
    store: *const NodeStore,
    common: *const base.CommonEnv,
    target_offset: u32,
    result: ?TagRef = null,

    fn tagRef(ctx: *const FindTagAtOffsetContext, name: base.Ident.Idx, type_var: types.Var) TagRef {
        return .{ .name = ctx.common.idents.getText(name), .type_var = type_var };
    }

    fn visitExpr(ctx: *FindTagAtOffsetContext, expr_idx: CIR.Expr.Idx, expr: CIR.Expr) VisitAction {
        if (!regionContainsOffset(ctx.store.getExprRegion(expr_idx), ctx.target_offset)) return .skip_children;
        switch (expr) {
            .e_tag => |tag| ctx.result = ctx.tagRef(tag.name, ModuleEnv.varFrom(expr_idx)),
            .e_nominal => |nom| ctx.findNominalBackingTag(nom.backing_expr, nom.nominal_type_decl, null),
            .e_nominal_external => |nom| ctx.findNominalBackingTag(nom.backing_expr, null, .{ .module = nom.module, .target_node_idx = nom.target_node_idx }),
            .e_match => |match_expr| {
                // A tag that a match branch pattern matches carries the match condition's type.
                const cond_var = ModuleEnv.varFrom(match_expr.cond);
                for (ctx.store.sliceMatchBranches(match_expr.branches)) |branch_idx| {
                    const branch = ctx.store.getMatchBranch(branch_idx);
                    for (ctx.store.sliceMatchBranchPatterns(branch.patterns)) |bp_idx| {
                        ctx.findPatternTag(ctx.store.getMatchBranchPattern(bp_idx).pattern, cond_var);
                        if (ctx.result != null) return .stop;
                    }
                }
            },
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str_segment,
            .e_str,
            .e_bytes_literal,
            .e_lookup_local,
            .e_lookup_external,
            .e_deferred_import_ref,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_list,
            .e_empty_list,
            .e_tuple,
            .e_if,
            .e_call,
            .e_record,
            .e_empty_record,
            .e_block,
            .e_zero_argument_tag,
            .e_closure,
            .e_lambda,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_method_call,
            .e_dispatch_call,
            .e_interpolation,
            .e_structural_eq,
            .e_structural_hash,
            .e_method_eq,
            .e_type_method_call,
            .e_type_dispatch_call,
            .e_tuple_access,
            .e_runtime_error,
            .e_crash,
            .e_dbg,
            .e_expect_err,
            .e_expect,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_return,
            .e_break,
            .e_for,
            .e_hosted_lambda,
            .e_run_low_level,
            => {},
        }
        return if (ctx.result != null) .stop else .continue_traversal;
    }

    /// A nominal wrapper attributes the tag it directly wraps to its declaration.
    fn findNominalBackingTag(
        ctx: *FindTagAtOffsetContext,
        backing_expr: CIR.Expr.Idx,
        nominal_decl: ?CIR.Statement.Idx,
        nominal_external: ?TagNominalExternal,
    ) void {
        const tag = switch (ctx.store.getSourceExpr(backing_expr)) {
            .e_tag => |tag| tag,
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str_segment,
            .e_str,
            .e_bytes_literal,
            .e_lookup_local,
            .e_lookup_external,
            .e_deferred_import_ref,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_list,
            .e_empty_list,
            .e_tuple,
            .e_match,
            .e_if,
            .e_call,
            .e_record,
            .e_empty_record,
            .e_block,
            .e_nominal,
            .e_nominal_external,
            .e_zero_argument_tag,
            .e_closure,
            .e_lambda,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_method_call,
            .e_dispatch_call,
            .e_interpolation,
            .e_structural_eq,
            .e_structural_hash,
            .e_method_eq,
            .e_type_method_call,
            .e_type_dispatch_call,
            .e_tuple_access,
            .e_runtime_error,
            .e_crash,
            .e_dbg,
            .e_expect_err,
            .e_expect,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_return,
            .e_break,
            .e_for,
            .e_hosted_lambda,
            .e_run_low_level,
            => return,
        };
        if (!regionContainsOffset(ctx.store.getExprRegion(backing_expr), ctx.target_offset)) return;
        var found = ctx.tagRef(tag.name, ModuleEnv.varFrom(backing_expr));
        found.nominal_decl = nominal_decl;
        found.nominal_external = nominal_external;
        ctx.result = found;
    }

    fn visitPattern(ctx: *FindTagAtOffsetContext, pattern_idx: CIR.Pattern.Idx, _: CIR.Pattern) VisitAction {
        if (!regionContainsOffset(ctx.store.getPatternRegion(pattern_idx), ctx.target_offset)) return .skip_children;
        ctx.findPatternTag(pattern_idx, null);
        return if (ctx.result != null) .stop else .continue_traversal;
    }

    fn visitStmt(ctx: *FindTagAtOffsetContext, stmt_idx: CIR.Statement.Idx, _: CIR.Statement) VisitAction {
        return if (regionContainsOffset(ctx.store.getStatementRegion(stmt_idx), ctx.target_offset)) .continue_traversal else .skip_children;
    }

    /// Follows `pattern_idx` through `as` and nominal wrappers containing the
    /// offset, recording the tag it reaches along with the wrappers' context.
    fn findPatternTag(ctx: *FindTagAtOffsetContext, pattern_idx: CIR.Pattern.Idx, match_cond_type_var: ?types.Var) void {
        var current = pattern_idx;
        var nominal_decl: ?CIR.Statement.Idx = null;
        var nominal_external: ?TagNominalExternal = null;
        while (regionContainsOffset(ctx.store.getPatternRegion(current), ctx.target_offset)) {
            switch (ctx.store.getSourcePattern(current)) {
                .applied_tag => |tag| {
                    var found = ctx.tagRef(tag.name, ModuleEnv.varFrom(current));
                    found.match_cond_type_var = match_cond_type_var;
                    found.nominal_decl = nominal_decl;
                    found.nominal_external = nominal_external;
                    ctx.result = found;
                    return;
                },
                .nominal => |nom| {
                    nominal_decl = nom.nominal_type_decl;
                    nominal_external = null;
                    current = nom.backing_pattern;
                },
                .nominal_external => |nom| {
                    nominal_decl = null;
                    nominal_external = .{ .module = nom.module, .target_node_idx = nom.target_node_idx };
                    current = nom.backing_pattern;
                },
                .as => |as_pat| current = as_pat.pattern,
                .record_destructure,
                .tuple,
                .list,
                .str_interpolation,
                .assign,
                .var_assign,
                .num_literal,
                .num_from_numeral_literal,
                .small_dec_literal,
                .dec_literal,
                .frac_f32_literal,
                .frac_f64_literal,
                .str_literal,
                .underscore,
                .runtime_error,
                => return,
                .deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference pattern reached a stage that runs after import resolution", .{}),
            }
        }
    }
};

/// Find a tag reference (name and type var) in an expression or pattern at the given offset.
pub fn findTagAtOffset(module_env: *ModuleEnv, offset: u32) ?TagRef {
    var ctx = FindTagAtOffsetContext{
        .store = &module_env.store,
        .common = &module_env.common,
        .target_offset = offset,
    };
    var visitor = CirVisitor(FindTagAtOffsetContext).init(&ctx, .{
        .visit_expr_pre = FindTagAtOffsetContext.visitExpr,
        .visit_pattern_pre = FindTagAtOffsetContext.visitPattern,
        .visit_stmt_pre = FindTagAtOffsetContext.visitStmt,
    });

    for (module_env.store.sliceDefs(module_env.all_defs)) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        visitor.walkExpr(&module_env.store, def.expr);
        visitor.walkPattern(&module_env.store, def.pattern);
        if (visitor.stopped) return ctx.result;
    }
    visitor.walkModule(&module_env.store, module_env.all_statements);
    return ctx.result;
}

/// Collect all references to a specific pattern (variable binding).
///
/// Includes both local reads and canonicalization's explicit write occurrences.
/// Writes are references even when the caller excludes declarations.
pub fn collectReferences(
    module_env: *ModuleEnv,
    target_pattern: CIR.Pattern.Idx,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!std.ArrayList(LspRange) {
    var results: std.ArrayList(LspRange) = .empty;
    errdefer results.deinit(allocator);
    const line_offsets = try pos.LineOffsets.init(allocator, module_env.common.source);
    defer line_offsets.deinit();

    for (module_env.store.write_occurrences.items()) |write| {
        if (write.pattern_idx == target_pattern) {
            if (regionToRangeIn(&line_offsets, write.region())) |range| {
                try results.append(allocator, range);
            }
        }
    }

    var ctx = CollectReferencesContext{
        .store = &module_env.store,
        .line_offsets = &line_offsets,
        .target_pattern = target_pattern,
        .allocator = allocator,
        .results = &results,
    };

    var visitor = CirVisitor(CollectReferencesContext).init(&ctx, .{
        .visit_expr_pre = CollectReferencesContext.visitExprPre,
    });

    // Walk all top-level definitions
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    // Re-raise any OOM that was stashed by a visit callback.
    if (ctx.oom) |err| return err;

    return results;
}

/// The source range of the name a pattern binds, or null when it cannot be
/// pinned down exactly.
///
/// A pattern's region is not always just its name. Canonicalization gives an
/// annotation without a matching declaration a synthetic `assign` pattern whose
/// region spans the whole `name : Type` statement, so using it as the
/// declaration would make rename replace the annotation with the bare new name
/// and delete the type.
///
/// The region is therefore accepted only when the source there spells exactly
/// the bound name. Callers that rewrite text must treat null as "do not touch
/// this", not as "nothing to do".
pub fn declarationNameRegion(module_env: *ModuleEnv, target_pattern: CIR.Pattern.Idx) ?LspRange {
    const pattern = module_env.store.getSourcePattern(target_pattern);
    const ident = if (pattern == .assign)
        pattern.assign.ident
    else if (pattern == .var_assign)
        pattern.var_assign.ident
    else
        return null;

    const name = module_env.common.idents.getText(ident);
    const pattern_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(target_pattern)));
    const region = module_env.store.getRegionAt(pattern_node_idx);

    const source = module_env.common.source;
    if (region.end.offset <= source.len and
        region.start.offset <= region.end.offset and
        std.mem.eql(u8, source[region.start.offset..region.end.offset], name))
    {
        return regionToRange(module_env, region);
    }

    // The pattern covers more than the name. An annotation that names this
    // binding records where the name itself is written.
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        if (@backingInt(def.pattern) != @backingInt(target_pattern)) continue;
        const anno_idx = def.annotation orelse continue;
        const name_region = module_env.store.getAnnotation(anno_idx).name_region orelse continue;
        return regionToRange(module_env, name_region);
    }

    return null;
}

/// A binding whose type is inferred rather than written down.
pub const UnannotatedBinding = struct {
    pattern: CIR.Pattern.Idx,
    /// Where the bound name is written. An inlay hint is drawn just past its
    /// end; a generated annotation goes above the line its start names.
    range: LspRange,
    /// The same span in bytes, so a caller can read the source around it.
    region: Region,
    /// Whether a definition or a statement declares this binding, rather than
    /// a lambda parameter or a destructured field binding it.
    ///
    /// A type annotation is a line of its own written above the binding it
    /// names, so only a declaration can take one. Parameters and destructured
    /// fields are `assign` patterns like any other, and a Roc lambda may
    /// spread its parameters over several lines, so a parameter can open a
    /// line of its own - which is why the two are told apart by what declares
    /// them rather than by the source around them.
    is_declaration: bool = false,
};

/// A set of patterns, for the membership questions asked about every binding.
/// A pattern index is a node index, so the set is one bit per store node.
const PatternSet = struct {
    bits: std.DynamicBitSetUnmanaged,

    fn init(allocator: std.mem.Allocator, store: *const NodeStore) std.mem.Allocator.Error!PatternSet {
        return .{ .bits = try std.DynamicBitSetUnmanaged.initEmpty(allocator, store.nodes.len()) };
    }

    fn deinit(self: *PatternSet, allocator: std.mem.Allocator) void {
        self.bits.deinit(allocator);
    }

    fn insert(self: *PatternSet, pattern: CIR.Pattern.Idx) void {
        self.bits.set(@backingInt(pattern));
    }

    fn contains(self: *const PatternSet, pattern: CIR.Pattern.Idx) bool {
        return self.bits.isSet(@backingInt(pattern));
    }
};

/// Context for collecting `assign` patterns inside a byte range, along with
/// what the module says about the bindings it declares.
///
/// The three questions - which patterns a range holds, which of them already
/// carry an annotation, and which a definition or a statement declares - are
/// answered on one traversal. Each of them covers the whole module, and
/// `textDocument/inlayHint` asks all three on every viewport change.
const CollectBindingsContext = struct {
    store: *const NodeStore,
    module_env: *const ModuleEnv,
    line_offsets: *const pos.LineOffsets,
    start_offset: u32,
    end_offset: u32,
    allocator: std.mem.Allocator,
    results: *std.ArrayList(UnannotatedBinding),
    /// The patterns that carry a written type annotation.
    annotated: *PatternSet,
    /// The patterns a definition or a statement declares.
    declared: *PatternSet,
    /// The patterns the walk has already reached. A reassignment points back
    /// at its var's pattern, so the walk reaches that pattern again for every
    /// write to it.
    visited: *PatternSet,
    oom: ?std.mem.Allocator.Error = null,

    fn visitStmtPre(ctx: *CollectBindingsContext, _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
        const pattern_idx = module_lookup.getDeclarationPattern(stmt) orelse return .continue_traversal;
        ctx.declared.insert(pattern_idx);
        if (statementAnnotation(stmt) == null) return .continue_traversal;
        ctx.annotated.insert(pattern_idx);
        return .continue_traversal;
    }

    fn visitPatternPre(ctx: *CollectBindingsContext, pattern_idx: CIR.Pattern.Idx, pattern: CIR.Pattern) VisitAction {
        const ident = if (pattern == .assign)
            pattern.assign.ident
        else if (pattern == .var_assign)
            pattern.var_assign.ident
        else
            return .continue_traversal;

        if (ctx.visited.contains(pattern_idx)) return .continue_traversal;
        ctx.visited.insert(pattern_idx);

        // A leading `_` marks a binding the author deliberately ignores.
        // Annotating what someone said they do not care about is noise.
        const name = ctx.module_env.common.idents.getText(ident);
        if (base.Ident.Attributes.fromString(name).ignored) return .continue_traversal;

        const region = ctx.store.getPatternRegion(pattern_idx);

        // The hint is drawn just past the pattern, so it only reads correctly
        // where the source spells exactly the name and nothing else. Two kinds
        // of pattern fail that: bindings the compiler synthesizes, which have
        // no name in the source at all, and forms like `import … as name : Str`
        // whose pattern spans a type the author already wrote.
        const source = ctx.module_env.common.source;
        if (region.end.offset > source.len or region.start.offset > region.end.offset) {
            return .continue_traversal;
        }
        if (!std.mem.eql(u8, source[region.start.offset..region.end.offset], name)) {
            return .continue_traversal;
        }
        if (region.end.offset < ctx.start_offset or region.start.offset > ctx.end_offset) {
            return .continue_traversal;
        }

        const range = regionToRangeIn(ctx.line_offsets, region) orelse return .continue_traversal;
        ctx.results.append(ctx.allocator, .{
            .pattern = pattern_idx,
            .range = range,
            .region = region,
        }) catch |err| {
            ctx.oom = err;
            return .stop;
        };
        return .continue_traversal;
    }
};

/// Collect the bindings between two byte offsets whose type is inferred.
///
/// Only plain `assign` patterns qualify: they bind exactly one name, so an
/// inferred type can be shown against that name. Bindings that already carry a
/// written annotation are skipped—their type is on screen already. Each of the
/// rest says whether a definition or a statement declares it, which is what
/// decides whether an annotation can be written for it.
///
/// Caller owns the returned list.
pub fn collectUnannotatedBindings(
    module_env: *ModuleEnv,
    start_offset: u32,
    end_offset: u32,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!std.ArrayList(UnannotatedBinding) {
    // Which patterns already say their type, and which ones a definition or a
    // statement declares. Both are asked once per binding in the range, so
    // they are keyed rather than scanned.
    var annotated = try PatternSet.init(allocator, &module_env.store);
    defer annotated.deinit(allocator);
    var declared = try PatternSet.init(allocator, &module_env.store);
    defer declared.deinit(allocator);
    var visited = try PatternSet.init(allocator, &module_env.store);
    defer visited.deinit(allocator);

    var results: std.ArrayList(UnannotatedBinding) = .empty;
    errdefer results.deinit(allocator);
    const line_offsets = try pos.LineOffsets.init(allocator, module_env.common.source);
    defer line_offsets.deinit();

    var ctx = CollectBindingsContext{
        .store = &module_env.store,
        .module_env = module_env,
        .line_offsets = &line_offsets,
        .start_offset = start_offset,
        .end_offset = end_offset,
        .allocator = allocator,
        .results = &results,
        .annotated = &annotated,
        .declared = &declared,
        .visited = &visited,
    };
    var visitor = CirVisitor(CollectBindingsContext).init(&ctx, .{
        .visit_stmt_pre = CollectBindingsContext.visitStmtPre,
        .visit_pattern_pre = CollectBindingsContext.visitPatternPre,
    });

    // A top-level definition is not a statement, so what it declares and
    // whether it is annotated are read off the definition itself; the ones
    // inside blocks are reached by the walk.
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        declared.insert(def.pattern);
        if (def.annotation != null) annotated.insert(def.pattern);
        visitor.walkPattern(&module_env.store, def.pattern);
        if (visitor.stopped) break;
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }
    if (ctx.oom) |err| return err;

    // Both answers are complete only once the walk is, so the annotated
    // bindings are dropped and the rest marked here rather than as they were
    // found.
    var kept: usize = 0;
    for (results.items) |binding| {
        if (annotated.contains(binding.pattern)) continue;
        results.items[kept] = binding;
        results.items[kept].is_declaration = declared.contains(binding.pattern);
        kept += 1;
    }
    results.shrinkRetainingCapacity(kept);

    return results;
}

/// Where the line holding `offset` ends, before its line break.
///
/// Generated source is inserted here so that whatever the author wrote after a
/// value on the same line -- in practice a comment -- keeps the line it was
/// written on.
///
/// Only `\n` is looked for. The compiler rewrites CRLF as it loads a file, so
/// a module's source holds no `\r` to stop in front of; what the document the
/// client holds is written with is a separate question, answered where the
/// generated text is built.
fn lineEndAfter(source: []const u8, offset: u32) u32 {
    if (offset >= source.len) return @intCast(source.len);
    return @intCast(std.mem.findScalarPos(u8, source, offset, '\n') orelse source.len);
}

/// A top-level definition the requested range falls inside.
pub const TopLevelDefinition = struct {
    pattern: CIR.Pattern.Idx,
    /// The bound name, borrowed from the module's ident store.
    name: []const u8,
    /// Where the definition's value ends, so generated source can follow it.
    end: LspPosition,
};

/// Find every top-level definition whose source covers part of a byte range,
/// in source order.
///
/// Only plain `assign` bindings whose source spells exactly the bound name
/// qualify. The name is what generated code calls the definition by, so a
/// pattern spelling anything else would produce a call to something that is
/// not there.
///
/// Definitions nested inside a block are not searched. A generated `expect`
/// sits at the top level of the module, where a name bound inside a block
/// cannot be reached.
pub fn collectTopLevelDefinitionsInRange(
    module_env: *ModuleEnv,
    start_offset: u32,
    end_offset: u32,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!std.ArrayList(TopLevelDefinition) {
    var results: std.ArrayList(TopLevelDefinition) = .empty;
    errdefer results.deinit(allocator);

    const source = module_env.common.source;
    const line_offsets = try pos.LineOffsets.init(allocator, source);
    defer line_offsets.deinit();
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        const pattern = module_env.store.getSourcePattern(def.pattern);
        if (std.meta.activeTag(pattern) != .assign) continue;

        const name = module_env.common.idents.getText(pattern.assign.ident);
        const name_region = module_env.store.getPatternRegion(def.pattern);
        if (name_region.end.offset > source.len or name_region.start.offset > name_region.end.offset) continue;
        if (!std.mem.eql(u8, source[name_region.start.offset..name_region.end.offset], name)) continue;

        // The whole definition counts, name and value alike, so the cursor can
        // sit anywhere inside the function it asks about.
        const body_region = module_env.store.getExprRegion(def.expr);
        const extent_end = @max(name_region.end.offset, body_region.end.offset);
        if (extent_end < start_offset or name_region.start.offset > end_offset) continue;

        // Past anything else written on that line, not at the value's own end.
        // A comment after the value would otherwise be pushed down onto the
        // generated `expect` and read as a remark about it.
        var insertion_region = body_region;
        insertion_region.end.offset = lineEndAfter(source, body_region.end.offset);
        const body_range = regionToRangeIn(&line_offsets, insertion_region) orelse continue;
        try results.append(allocator, .{
            .pattern = def.pattern,
            .name = name,
            .end = .{ .line = body_range.end_line, .character = body_range.end_col },
        });
    }
    return results;
}

/// Collect the places that declare `target_pattern`.
///
/// That is the binding itself and, when it is annotated, the name written on
/// its type annotation. The annotation name has no CIR node of its own—
/// canonicalization merges a matching annotation into the def it annotates—
/// so it is read from `Annotation.name_region`.
///
/// Kept separate from `collectReferences` because LSP asks for the two
/// separately: `textDocument/references` can be told to leave the declaration
/// out.
pub fn collectDeclarationRegions(
    module_env: *ModuleEnv,
    target_pattern: CIR.Pattern.Idx,
    allocator: std.mem.Allocator,
) std.mem.Allocator.Error!std.ArrayList(LspRange) {
    var results: std.ArrayList(LspRange) = .empty;
    errdefer results.deinit(allocator);

    // The binding site itself, but only where it is exactly the name.
    if (declarationNameRegion(module_env, target_pattern)) |range| {
        try results.append(allocator, range);
    }

    var ctx = CollectDeclarationsContext{
        .store = &module_env.store,
        .module_env = module_env,
        .target_pattern = target_pattern,
        .allocator = allocator,
        .results = &results,
    };

    var visitor = CirVisitor(CollectDeclarationsContext).init(&ctx, .{
        .visit_stmt_pre = CollectDeclarationsContext.visitStmtPre,
    });

    // A top-level annotation is merged into its def, so its name is reachable
    // only from the def; annotations inside blocks are reached by the walk.
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);

        if (@backingInt(def.pattern) == @backingInt(target_pattern)) {
            if (def.annotation) |anno_idx| {
                try ctx.appendAnnotationName(anno_idx);
            }
        }

        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    if (ctx.oom) |err| return err;

    return results;
}

/// Whether an annotation's name token covers the given offset.
fn annotationNameContains(store: *const NodeStore, anno_idx: CIR.Annotation.Idx, offset: u32) bool {
    const name_region = store.getAnnotation(anno_idx).name_region orelse return false;
    return regionContainsOffset(name_region, offset);
}

/// Context for finding the binding whose block-level annotation names an offset.
const FindAnnotationNameContext = struct {
    store: *const NodeStore,
    target_offset: u32,
    result: ?CIR.Pattern.Idx = null,

    fn visitStmtPre(ctx: *FindAnnotationNameContext, _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
        const pattern_idx = module_lookup.getDeclarationPattern(stmt) orelse return .continue_traversal;
        const anno_idx = statementAnnotation(stmt) orelse return .continue_traversal;
        if (annotationNameContains(ctx.store, anno_idx, ctx.target_offset)) {
            ctx.result = pattern_idx;
            return .stop;
        }
        return .continue_traversal;
    }
};

/// Find the binding whose type annotation writes its name at the given offset.
///
/// The name on a merged annotation is not a CIR node, only a region recorded on
/// `Annotation`, so neither the pattern walk nor the lookup walk can reach it.
/// Without this the token can be rewritten by a rename but cannot start one.
fn findPatternByAnnotationName(module_env: *ModuleEnv, offset: u32) ?CIR.Pattern.Idx {
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        const anno_idx = def.annotation orelse continue;
        if (annotationNameContains(&module_env.store, anno_idx, offset)) return def.pattern;
    }

    var ctx = FindAnnotationNameContext{
        .store = &module_env.store,
        .target_offset = offset,
    };
    var visitor = CirVisitor(FindAnnotationNameContext).init(&ctx, .{
        .visit_stmt_pre = FindAnnotationNameContext.visitStmtPre,
    });

    for (defs_slice) |def_idx| {
        visitor.walkExpr(&module_env.store, module_env.store.getDef(def_idx).expr);
        if (visitor.stopped) break;
    }
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

/// Find the exact source occurrence that writes an existing local binding.
/// A structural reassignment's surrounding pattern is not the written name.
pub fn findWriteAtOffset(module_env: *const ModuleEnv, offset: u32) ?NodeStore.WriteOccurrence {
    for (module_env.store.write_occurrences.items()) |write| {
        if (regionContainsOffset(write.region(), offset)) return write;
    }
    return null;
}

/// Resolve the symbol at the given offset to the pattern that defines it.
///
/// The cursor can sit on any occurrence of a binding: the defining pattern,
/// the name written on its type annotation, a local read, or a reassignment
/// target. All resolve to the same `Pattern.Idx`, which is the
/// identity `collectReferences` expects, so callers that need every
/// occurrence of a symbol must go through here rather than through
/// `findPatternAtOffset` alone.
///
/// Returns null when the offset names something other than a local binding
/// (an external lookup, a record field, a keyword). Callers must treat that as
/// "no symbol here" and must not widen the query by matching identifier text.
pub fn resolveSymbolAtOffset(module_env: *ModuleEnv, offset: u32) ?CIR.Pattern.Idx {
    if (findWriteAtOffset(module_env, offset)) |write| return write.pattern_idx;
    if (findPatternAtOffset(module_env, offset)) |pattern_idx| return pattern_idx;
    if (findPatternByAnnotationName(module_env, offset)) |pattern_idx| return pattern_idx;

    const lookup = findLookupAtOffset(module_env, offset) orelse return null;
    return switch (lookup) {
        .expr => |expr_idx| switch (module_env.store.getSourceExpr(expr_idx)) {
            .e_lookup_local => |local| local.pattern_idx,
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str_segment,
            .e_str,
            .e_bytes_literal,
            .e_lookup_external,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_associated_resolved,
            .e_lookup_required,
            .e_list,
            .e_empty_list,
            .e_tuple,
            .e_match,
            .e_if,
            .e_call,
            .e_record,
            .e_empty_record,
            .e_block,
            .e_tag,
            .e_nominal,
            .e_nominal_external,
            .e_zero_argument_tag,
            .e_closure,
            .e_lambda,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_method_call,
            .e_dispatch_call,
            .e_interpolation,
            .e_structural_eq,
            .e_structural_hash,
            .e_method_eq,
            .e_type_method_call,
            .e_type_dispatch_call,
            .e_tuple_access,
            .e_runtime_error,
            .e_crash,
            .e_dbg,
            .e_expect_err,
            .e_expect,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_return,
            .e_break,
            .e_for,
            .e_hosted_lambda,
            .e_run_low_level,
            => null,
            .e_deferred_import_ref => base.invariant("compiler invariant violated: deferred import reference reached a stage that runs after import resolution", .{}),
        },
        .field_access => null,
    };
}

/// Find a pattern at the given offset.
///
/// Returns the pattern index of the narrowest pattern containing the offset,
/// which is useful for document highlights (to find the definition of a variable).
pub fn findPatternAtOffset(module_env: *ModuleEnv, offset: u32) ?CIR.Pattern.Idx {
    var ctx = FindPatternContext{
        .store = &module_env.store,
        .target_offset = offset,
    };

    var visitor = CirVisitor(FindPatternContext).init(&ctx, .{
        .visit_pattern_pre = FindPatternContext.visitPatternPre,
    });

    // Walk all top-level definitions (patterns are in defs)
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);

        // Check the definition's pattern
        visitor.walkPattern(&module_env.store, def.pattern);
        if (visitor.stopped) break;

        // Also walk the expression (contains nested patterns in lambdas, matches, etc.)
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

/// Find the type variable of a field access receiver at the given offset.
///
/// When the cursor is on a field name in a field access (e.g., `foo.bar`),
/// this returns the type variable of the receiver (`foo`), which is useful
/// for providing field completions.
pub fn findFieldAccessReceiverTypeVar(module_env: *ModuleEnv, offset: u32) ?types.Var {
    var ctx = FindFieldAccessReceiverContext{
        .store = &module_env.store,
        .target_offset = offset,
    };

    var visitor = CirVisitor(FindFieldAccessReceiverContext).init(&ctx, .{
        .visit_expr_pre = FindFieldAccessReceiverContext.visitExprPre,
    });

    // Walk all top-level definitions
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

/// The type of the receiver of the access whose dot is at `dot_offset`, as
/// the build of this module checked it.
///
/// The access is whichever node the build produced for that dot: an access
/// with nothing after the dot (`value.`), a record field path segment
/// (`value.na`), a method call (`value.na()`), or a tuple access (`pair.0`).
/// Null when the build has no access at that dot.
pub fn findAccessReceiverTypeVar(module_env: *ModuleEnv, dot_offset: u32) ?types.Var {
    var ctx = FindAccessReceiverContext{
        .store = &module_env.store,
        .dot_offset = dot_offset,
    };

    var visitor = CirVisitor(FindAccessReceiverContext).init(&ctx, .{
        .visit_expr_pre = FindAccessReceiverContext.visitExprPre,
    });

    // Walk all top-level definitions
    const defs_slice = module_env.store.sliceDefs(module_env.all_defs);
    for (defs_slice) |def_idx| {
        const def = module_env.store.getDef(def_idx);
        visitor.walkExpr(&module_env.store, def.expr);
        if (visitor.stopped) break;
    }

    // Also walk all top-level statements
    if (!visitor.stopped) {
        visitor.walkModule(&module_env.store, module_env.all_statements);
    }

    return ctx.result;
}

// Tests

test "regionContainsOffset basic" {
    const region = Region{
        .start = .{ .offset = 10 },
        .end = .{ .offset = 20 },
    };

    try std.testing.expect(regionContainsOffset(region, 10)); // Start is inclusive
    try std.testing.expect(regionContainsOffset(region, 15)); // Middle
    try std.testing.expect(regionContainsOffset(region, 20)); // End is inclusive
    try std.testing.expect(!regionContainsOffset(region, 9)); // Before
    try std.testing.expect(!regionContainsOffset(region, 21)); // After
}

test "regionSize calculation" {
    const region = Region{
        .start = .{ .offset = 10 },
        .end = .{ .offset = 25 },
    };

    try std.testing.expectEqual(@as(u32, 15), regionSize(region));
}

test "field access query segments preserve ordered type, receiver, and lookup identities" {
    const gpa = std.testing.allocator;
    var store = try NodeStore.init(gpa);
    defer store.deinit();

    const receiver_idx = try store.addExpr(
        .{ .e_empty_record = .{} },
        .{ .start = .{ .offset = 0 }, .end = .{ .offset = 4 } },
    );
    const segment_regions = [_]Region{
        .{ .start = .{ .offset = 2 }, .end = .{ .offset = 5 } },
        .{ .start = .{ .offset = 5 }, .end = .{ .offset = 7 } },
        .{ .start = .{ .offset = 7 }, .end = .{ .offset = 10 } },
    };

    const builder = try store.startFieldAccessPath(segment_regions.len);
    for (segment_regions, 0..) |segment_region, position| {
        _ = store.appendFieldAccessPathSegmentAssumeCapacity(builder, .{
            .name = @bitCast(@as(u32, @intCast(position + 1))),
            .mode = if (position == 1) .optional else .required,
        }, segment_region);
    }
    const segments = store.finishFieldAccessPath(builder);
    const access_idx = try store.addExpr(.{ .e_field_access = .{
        .receiver = receiver_idx,
        .segments = segments,
    } }, .{ .start = .{ .offset = 0 }, .end = .{ .offset = 10 } });
    const access_expr = store.getSourceExpr(access_idx);

    for (segment_regions, 0..) |segment_region, segment_position_usize| {
        const segment_position: u32 = @intCast(segment_position_usize);
        const segment_idx = store.fieldAccessSegmentAt(segments, segment_position);
        const target_offset = segment_region.start.offset + 1;

        var type_ctx = FindTypeContext{
            .store = &store,
            .target_offset = target_offset,
        };
        _ = FindTypeContext.visitExprPre(&type_ctx, access_idx, access_expr);
        const type_result = type_ctx.result.?;
        try std.testing.expectEqual(ModuleEnv.varFrom(segment_idx), type_result.type_var);
        try std.testing.expectEqualDeep(segment_region, type_result.region);

        var receiver_ctx = FindFieldAccessReceiverContext{
            .store = &store,
            .target_offset = target_offset,
        };
        _ = FindFieldAccessReceiverContext.visitExprPre(&receiver_ctx, access_idx, access_expr);
        try std.testing.expectEqual(
            fieldAccessSegmentReceiverVar(&store, receiver_idx, segments, segment_position),
            receiver_ctx.result.?,
        );

        var lookup_ctx = FindLookupContext{
            .store = &store,
            .target_offset = target_offset,
        };
        _ = FindLookupContext.visitExprPre(&lookup_ctx, access_idx, access_expr);
        const lookup = lookup_ctx.result.?;
        try std.testing.expectEqualDeep(LookupResult{ .field_access = .{
            .expr_idx = access_idx,
            .segment_idx = segment_idx,
        } }, lookup);
        try std.testing.expectEqual(ModuleEnv.varFrom(segment_idx), lookup.typeVar());
    }

    for (segment_regions[1..], 1..) |segment_region, segment_position_usize| {
        const segment_position: u32 = @intCast(segment_position_usize);
        const segment = findFieldAccessSegmentAtOffset(
            &store,
            segments,
            segment_region.start.offset,
        ).?;
        try std.testing.expectEqual(segment_position, segment.position);
        try std.testing.expectEqual(
            store.fieldAccessSegmentAt(segments, segment_position),
            segment.idx,
        );
    }

    const required_region = Region{
        .start = .{ .offset = 29 },
        .end = .{ .offset = 34 },
    };
    const required_builder = try store.startFieldAccessPath(1);
    const required_segment = store.appendFieldAccessPathSegmentAssumeCapacity(required_builder, .{
        .name = @bitCast(@as(u32, 99)),
        .mode = .required,
    }, required_region);
    const required_idx = try store.addExpr(.{ .e_field_access = .{
        .receiver = receiver_idx,
        .segments = store.finishFieldAccessPath(required_builder),
    } }, .{ .start = .{ .offset = 0 }, .end = .{ .offset = 34 } });
    const required_expr = store.getSourceExpr(required_idx);

    var required_receiver_ctx = FindFieldAccessReceiverContext{
        .store = &store,
        .target_offset = 30,
    };
    _ = FindFieldAccessReceiverContext.visitExprPre(&required_receiver_ctx, required_idx, required_expr);
    try std.testing.expectEqual(ModuleEnv.varFrom(receiver_idx), required_receiver_ctx.result.?);

    var required_lookup_ctx = FindLookupContext{
        .store = &store,
        .target_offset = 30,
    };
    _ = FindLookupContext.visitExprPre(&required_lookup_ctx, required_idx, required_expr);
    try std.testing.expectEqualDeep(LookupResult{ .field_access = .{
        .expr_idx = required_idx,
        .segment_idx = required_segment,
    } }, required_lookup_ctx.result.?);
}

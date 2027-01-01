//! Generate Reports for type checking errors
//!
//! This module provides ReportBuilder for rendering type errors to user-friendly
//! messages. Problem data types are defined in problem/types.zig and re-exported here.

const std = @import("std");
const base = @import("base");
const tracy = @import("tracy");
const types_mod = @import("types");
const can = @import("can");
const reporting = @import("reporting");
const tokenize = @import("parse").tokenize;

const snapshot = @import("snapshot.zig");
const diff = @import("snapshot/diff.zig");

// Import problem types from the problem/ submodule
const problem_mod = @import("problem.zig");
const var_uses = @import("var_uses.zig");

const Region = base.Region;

const Allocator = std.mem.Allocator;

const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;

const Report = reporting.Report;
const Document = reporting.Document;
const UnderlineRegion = reporting.UnderlineRegion;
const SourceCodeDisplayRegion = reporting.SourceCodeDisplayRegion;

const Ident = base.Ident;

const SnapshotContentIdx = snapshot.SnapshotContentIdx;
const SnapshotRecordFieldSafeList = snapshot.SnapshotRecordFieldSafeList;
const SnapshotRecordField = snapshot.SnapshotRecordField;
const SnapshotTagSafeList = snapshot.SnapshotTagSafeList;

const Var = types_mod.Var;

const Problem = problem_mod.Problem;
const Store = problem_mod.Store;

// Type mismatch types
const TypePair = problem_mod.TypePair;
const MethodConflict = problem_mod.MethodConflict;
const CopiedRequirement = problem_mod.CopiedRequirement;

// Static dispatch errors
const DispatcherNotNominal = problem_mod.DispatcherNotNominal;
const DispatcherDoesNotImplMethod = problem_mod.DispatcherDoesNotImplMethod;
const TypeDoesNotSupportEquality = problem_mod.TypeDoesNotSupportEquality;
const DeriveBlocker = problem_mod.DeriveBlocker;
const TypeDoesNotSupportMap = problem_mod.TypeDoesNotSupportMap;
const UndeterminedCodecType = problem_mod.UndeterminedCodecType;
const UndeterminedType = problem_mod.UndeterminedType;
const UnresolvedDispatcher = problem_mod.UnresolvedDispatcher;
const RecursiveDispatch = problem_mod.RecursiveDispatch;
const LocalValueMethod = problem_mod.LocalValueMethod;

// Match/exhaustiveness errors
const NonExhaustiveMatch = problem_mod.NonExhaustiveMatch;
const NonExhaustiveDestructure = problem_mod.NonExhaustiveDestructure;
const RedundantPattern = problem_mod.RedundantPattern;
const UnmatchablePattern = problem_mod.UnmatchablePattern;
const MatchAltBinderMissing = problem_mod.MatchAltBinderMissing;
const DiscardedVarUpdate = problem_mod.DiscardedVarUpdate;
const ComptimeCondition = problem_mod.ComptimeCondition;
const GeneralizationNestingTooDeep = problem_mod.GeneralizationNestingTooDeep;

// Type declaration errors
const TypeApplyArityMismatch = problem_mod.TypeApplyArityMismatch;
const RecursiveAlias = problem_mod.RecursiveAlias;
const NotAWhereAlias = problem_mod.NotAWhereAlias;
const WhereAliasInTypePosition = problem_mod.WhereAliasInTypePosition;
const RecursiveWhereAlias = problem_mod.RecursiveWhereAlias;
const WhereClauseReceiverNotIntroduced = problem_mod.WhereClauseReceiverNotIntroduced;
const WhereRequirementNotFunction = problem_mod.WhereRequirementNotFunction;
const InvalidNominalDeclRecursion = problem_mod.InvalidNominalDeclRecursion;

// Nominal type errors
const CannotAccessOpaqueNominal = problem_mod.CannotAccessOpaqueNominal;
const NominalTypeResolutionFailed = problem_mod.NominalTypeResolutionFailed;
const AliasNamesNoNominalType = problem_mod.AliasNamesNoNominalType;

// Platform errors
const PlatformDefNotFound = problem_mod.PlatformDefNotFound;
const PlatformHostedSection = problem_mod.PlatformHostedSection;
const HostedUnboxedFunction = problem_mod.HostedUnboxedFunction;
const PolymorphicRecursion = problem_mod.PolymorphicRecursion;
const HostedFunctionNotEffectful = problem_mod.HostedFunctionNotEffectful;
const HostedTypeVariableNotBoxed = problem_mod.HostedTypeVariableNotBoxed;
const HostedTypeVariableWithoutSource = problem_mod.HostedTypeVariableWithoutSource;
const HostBoundaryOpenRow = problem_mod.HostBoundaryOpenRow;
const HostBoundaryOptionalField = problem_mod.HostBoundaryOptionalField;
const AnnotationOnlyValue = problem_mod.AnnotationOnlyValue;
const AnnotationOnlyValueUse = problem_mod.AnnotationOnlyValueUse;
const HostedWhereRequirement = problem_mod.HostedWhereRequirement;
const DerivedMethodValueUse = problem_mod.DerivedMethodValueUse;
const CapturingMethod = problem_mod.CapturingMethod;
const UnsupportedGeneratedMethod = problem_mod.UnsupportedGeneratedMethod;
const AssociatedItemNotFound = problem_mod.AssociatedItemNotFound;
const PolymorphicVarAnnotation = problem_mod.PolymorphicVarAnnotation;
const PolymorphicValueAnnotation = problem_mod.PolymorphicValueAnnotation;
const EffectfulTopLevel = problem_mod.EffectfulTopLevel;
const EffectfulComptimeExpression = problem_mod.EffectfulComptimeExpression;
const EffectfulExpect = problem_mod.EffectfulExpect;
const EffectfulFunctionName = problem_mod.EffectfulFunctionName;
const EffectCause = problem_mod.EffectCause;
const EffectfulBody = problem_mod.EffectfulBody;
const RedundantOpenTagUnion = problem_mod.RedundantOpenTagUnion;

// Comptime errors
const ComptimeOrigin = problem_mod.ComptimeOrigin;
const ComptimeCrash = problem_mod.ComptimeCrash;
const ComptimeInvalidInterpolation = problem_mod.ComptimeInvalidInterpolation;
const ComptimeExpectFailed = problem_mod.ComptimeExpectFailed;
const ComptimeEvalError = problem_mod.ComptimeEvalError;

// Number errors
const InvalidNumericLiteral = problem_mod.InvalidNumericLiteral;
const TupleAccessNeedsAnnotation = problem_mod.TupleAccessNeedsAnnotation;
const InvalidTupleAccess = problem_mod.InvalidTupleAccess;
const OptionalAccessOfRequiredField = problem_mod.OptionalAccessOfRequiredField;
const DerivedParserErrorRow = problem_mod.DerivedParserErrorRow;
const DerivedCodecOpenRecord = problem_mod.DerivedCodecOpenRecord;
const EffectfulDefaultValue = problem_mod.EffectfulDefaultValue;
const RecursiveDefaultValue = problem_mod.RecursiveDefaultValue;
const CircularValueDefinition = problem_mod.CircularValueDefinition;
const InvalidRecursion = problem_mod.InvalidRecursion;
const RecursiveValue = problem_mod.RecursiveValue;
const LiteralDefaulted = problem_mod.LiteralDefaulted;

// Generic errors
const VarWithSnapshot = problem_mod.VarWithSnapshot;
const LocalTypeEscape = problem_mod.LocalTypeEscape;
const RowLabelConflict = problem_mod.types.RowLabelConflict;
const RestFieldTaken = problem_mod.types.RestFieldTaken;

// Context types for precise error reporting
const Context = problem_mod.Context;
const TypeMismatch = problem_mod.TypeMismatch;
const TypeMismatchEvidence = problem_mod.TypeMismatchEvidence;

/// Returns singular form if count is 1, plural form otherwise.
/// Usage: pluralize(count, "argument", "arguments")
fn pluralize(count: anytype, singular: []const u8, plural: []const u8) []const u8 {
    return if (count == 1) singular else plural;
}

// reporting //

/// Platform source used to render the platform-side region of
/// platform-requirement diagnostics: the platform's checked env and its
/// user-facing filename, always supplied together.
pub const PlatformRequirementSource = struct {
    env: *const ModuleEnv,
    filename: []const u8,
};

/// Build reports for problems
pub const ReportBuilder = struct {
    const Self = @This();

    gpa: Allocator,
    bytes_buf: std.array_list.Managed(u8),
    module_env: *ModuleEnv,
    can_ir: *const ModuleEnv,
    snapshots: ?*const snapshot.Store,
    problems: *const Store,
    source: []const u8,
    filename: []const u8,
    other_modules: []const *const ModuleEnv,
    platform_requirement_source: ?PlatformRequirementSource,
    import_mapping: *const @import("types").import_mapping.ImportMapping,
    diff_fields: SnapshotRecordFieldSafeList,
    diff_tags: SnapshotTagSafeList,
    typo_suggestions: diff.TypoSuggestion.ArrayList,
    /// Interned display text lets mismatch reports recognize identical renderings
    /// without conflating them with semantic type equality.
    type_displays: base.SerialStringInterner = .{},
    /// When the current report is a record-destructure pattern mismatch, holds
    /// the pattern and value type snapshots so `makeMismatchReport` can show the
    /// tailored `field: _` / `..` hint in place of the generic field diff.
    record_pattern_hint: ?struct { pattern: SnapshotContentIdx, value: SnapshotContentIdx } = null,
    /// When the current mismatch required one type to have two different
    /// methods of the same name, holds those methods so `makeMismatchReport`
    /// explains that conflict at the context's region instead of comparing the
    /// operands, whose difference it would not show.
    method_conflict: ?MethodConflict = null,
    /// The row variable whose kind refused the type mismatch being reported.
    row_kind_refusal: ?problem_mod.RowKindRefusal = null,
    /// When the current mismatch refused a use's record a field its function
    /// built it without, the report explains that refusal, so the generic
    /// missing-field hint is left out.
    record_gained_field: bool = false,
    /// The current mismatch's root types and the pair inside them whose
    /// relation failed, so `makeMismatchReport` can describe that pair when
    /// the root types differ only somewhere inside.
    mismatch_leaf: ?struct { root: TypePair, leaf: TypePair } = null,
    /// When the current mismatch's actual value is a lambda with an effectful
    /// body, what makes it effectful, which the effect hint shows.
    effectful_body: ?EffectfulBody = null,

    /// Init report builder
    /// Only owned field is `buf`
    pub fn init(
        gpa: Allocator,
        module_env: *ModuleEnv,
        can_ir: *const ModuleEnv,
        snapshots: ?*const snapshot.Store,
        problems: *const Store,
        filename: []const u8,
        other_modules: []const *const ModuleEnv,
        import_mapping: *const @import("types").import_mapping.ImportMapping,
        platform_requirement_source: ?PlatformRequirementSource,
    ) Allocator.Error!Self {
        return .{
            .gpa = gpa,
            .bytes_buf = try std.array_list.Managed(u8).initCapacity(gpa, 16),
            .module_env = module_env,
            .can_ir = can_ir,
            .snapshots = snapshots,
            .problems = problems,
            .import_mapping = import_mapping,
            .source = module_env.common.source,
            .filename = filename,
            .other_modules = other_modules,
            .platform_requirement_source = platform_requirement_source,
            .diff_fields = try SnapshotRecordFieldSafeList.initCapacity(gpa, 8),
            .diff_tags = try SnapshotTagSafeList.initCapacity(gpa, 8),
            .typo_suggestions = try diff.TypoSuggestion.ArrayList.initCapacity(gpa, 16),
        };
    }

    /// Evaluation consumes checked diagnostic recipes, never solver snapshots.
    pub fn initEvaluation(
        gpa: Allocator,
        module_env: *ModuleEnv,
        problems: *const Store,
        filename: []const u8,
        other_modules: []const *const ModuleEnv,
        import_mapping: *const @import("types").import_mapping.ImportMapping,
    ) Allocator.Error!Self {
        return init(gpa, module_env, module_env, null, problems, filename, other_modules, import_mapping, null);
    }

    /// Deinit report builder, only fields it owns
    pub fn deinit(self: *Self) void {
        self.bytes_buf.deinit();
        self.diff_fields.deinit(self.gpa);
        self.diff_tags.deinit(self.gpa);
        self.typo_suggestions.deinit();
        self.type_displays.deinit(self.gpa);
    }

    /// Reset report builder, only fields it owns
    pub fn reset(self: *Self) void {
        self.bytes_buf.clearRetainingCapacity();
        self.diff_fields.clearRetainingCapacity();
        self.diff_tags.clearRetainingCapacity();
        self.typo_suggestions.clearRetainingCapacity();
        self.record_pattern_hint = null;
        self.method_conflict = null;
        self.row_kind_refusal = null;
        self.record_gained_field = false;
        self.mismatch_leaf = null;
        self.effectful_body = null;
    }

    // Helpers

    /// Add source code highlighting for a region.
    /// The declaration region of a defaulted field's default expression,
    /// when it was declared in THIS module (a foreign default's source is
    /// not reachable from this report; render only the local side).
    fn defaultDeclRegion(self: *Self, id: types_mod.DefaultId) ?Region {
        if (id.origin_module != self.can_ir.selfModuleIdentity()) return null;
        return self.can_ir.store.getExprRegion(@fromBackingInt(@intCast(id.expr_node)));
    }

    /// Point at the construct introducing an expression instead of covering its
    /// body, where independent diagnostics may need their own highlights.
    fn expressionHighlightRegion(self: *Self, region: Region) Allocator.Error!Region {
        const source = self.source[region.start.offset..region.end.offset];
        if (source.len == 0 or (source[0] != 'm' and source[0] != '|')) return region;

        // Use tokens to distinguish the keyword from an identifier and to keep
        // pipes inside strings, comments, or nested patterns out of the header.
        var env = try base.CommonEnv.init(self.gpa, source);
        defer env.deinit(self.gpa);
        var messages: [0]tokenize.Diagnostic = .{};
        var tokenizer = try tokenize.Tokenizer.init(&env, self.gpa, source, &messages);
        defer tokenizer.deinit(self.gpa);
        try tokenizer.tokenize(self.gpa);
        const tags = tokenizer.output.tokens.items(.tag);
        if (tags[0] == .KwMatch)
            return Region.from_raw_offsets(region.start.offset, region.start.offset + tokenizer.output.resolve(0).end.offset);
        if (tags[0] != .OpBar) return region;
        var depth: usize = 0;
        for (tags[1..], 1..) |tag, i| {
            if (tag == .OpenRound or tag == .NoSpaceOpenRound or tag == .OpenSquare or tag == .OpenCurly or tag == .OpenStringInterpolation) {
                depth += 1;
            } else if (tag == .CloseRound or tag == .CloseSquare or tag == .CloseCurly or tag == .CloseStringInterpolation) {
                depth -|= 1;
            } else if (tag == .OpBar and depth == 0) {
                return Region.from_raw_offsets(region.start.offset, region.start.offset + tokenizer.output.resolve(i).end.offset);
            }
        }
        return region;
    }

    /// Appends the checked module's source excerpt for `region_info` to `document`.
    fn addSourceRegionTo(self: *const Self, document: *Document, region_info: base.RegionInfo, annotation: reporting.Annotation) Allocator.Error!void {
        try document.addSourceRegion(region_info, annotation, self.filename, self.source, self.module_env.getLineStarts());
    }

    /// Appends the checked module's source excerpt for `region` to `document`.
    fn addSourceRegionOf(self: *const Self, document: *Document, region: Region, annotation: reporting.Annotation) Allocator.Error!void {
        try self.addSourceRegionTo(document, self.module_env.calcRegionInfo(region), annotation);
    }

    fn addSourceHighlightRegion(self: *Self, report: *Report, region: Region) Allocator.Error!void {
        try self.addSourceRegionOf(&report.document, try self.expressionHighlightRegion(region), .error_highlight);
    }

    /// Add source code warning highlighting for a region.
    fn addSourceWarningRegion(self: *Self, report: *Report, region: Region) Allocator.Error!void {
        try self.addSourceRegionOf(&report.document, region, .warning_highlight);
    }

    fn addPlatformRequirementSourceHighlight(self: *Self, report: *Report, region: Region) Allocator.Error!void {
        const source = self.platform_requirement_source orelse return;
        const region_info = source.env.calcRegionInfo(region);
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            source.filename,
            source.env.common.source,
            source.env.getLineStarts(),
        );
    }

    /// Add source code highlighting for a variable's region.
    /// Consolidates the common pattern of: get region -> calc info -> add to document.
    fn addFocusedSourceHighlight(self: *Self, report: *Report, outer_region: Region, inner_region: Region) Allocator.Error!void {
        const outer_region_info = self.module_env.calcRegionInfo(outer_region);

        const inner_region_info = self.module_env.calcRegionInfo(try self.expressionHighlightRegion(inner_region));

        const display_region = SourceCodeDisplayRegion{
            .line_text = outer_region_info.calculateLineText(self.source, self.module_env.getLineStarts()),
            .start_line = outer_region_info.start_line_idx + 1,
            .start_column = outer_region_info.start_col_idx + 1,
            .end_line = outer_region_info.end_line_idx + 1,
            .end_column = outer_region_info.end_col_idx + 1,
            .region_annotation = .dimmed,
            .filename = self.filename,
        };
        const underline_regions = [_]UnderlineRegion{
            .{
                .start_line = inner_region_info.start_line_idx + 1,
                .start_column = inner_region_info.start_col_idx + 1,
                .end_line = inner_region_info.end_line_idx + 1,
                .end_column = inner_region_info.end_col_idx + 1,
                .annotation = .error_highlight,
            },
        };

        try report.document.addSourceCodeWithUnderlines(display_region, &underline_regions);
    }

    // Generic Reports

    const ProblemRegion = union(enum) {
        direct: Region,
        focused: struct { outer: Region, highlight: Region },
    };

    /// A lightweight document fragment for building error report text.
    ///
    /// Doc provides a declarative way to construct report messages by composing
    /// small fragments (text, identifiers, numbers) with optional annotations.
    /// Fragments are rendered immediately via `renderSlice` - they are NOT stored.
    ///
    /// ## Usage Pattern
    ///
    /// Create Doc slices inline using anonymous array literals and render immediately:
    ///
    /// ```zig
    /// try D.renderSlice(&.{
    ///     D.bytes("Expected"),
    ///     D.num(3),
    ///     D.bytes("arguments"),
    /// }, self, &report);
    /// ```
    ///
    /// ## IMPORTANT: Slice Lifetime Constraints
    ///
    /// Doc slices created with `&.{...}` are stack-allocated and must be rendered
    /// immediately. NEVER store Doc slices for later use - the underlying memory
    /// becomes invalid after the enclosing scope ends.
    ///
    /// BAD (dangling pointer):
    /// ```zig
    /// var stored_slices: ArrayList([]const Doc) = ...;
    /// for (items) |item| {
    ///     stored_slices.append(&.{ D.ident(item.name) }); // BUG: stack memory!
    /// }
    /// // Later iteration sees garbage data
    /// ```
    ///
    /// GOOD (render immediately):
    /// ```zig
    /// for (items) |item| {
    ///     try D.renderSlice(&.{ D.ident(item.name) }, self, &report);
    /// }
    /// ```
    ///
    /// For dynamic content that varies per iteration, render directly using
    /// `report.document` methods instead of the Doc abstraction.
    const Doc = struct {
        type_: union(enum) {
            bytes: []const u8,
            link: []const u8,
            ident: Ident.Idx,
            type_ident: Ident.Idx,
            num_ord: u32,
            num: u32,
        },
        preceding_space: bool,
        annotation: ?reporting.Annotation,

        /// Create a Doc containing literal text bytes.
        /// The bytes must have static lifetime (string literals) or be owned elsewhere.
        fn bytes(b: []const u8) Doc {
            return Doc{
                .type_ = .{ .bytes = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Create a Doc containing a hyperlink.
        fn link(b: []const u8) Doc {
            return Doc{
                .type_ = .{ .link = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Create a Doc that will render an identifier's text.
        /// The ident is resolved at render time via the ReportBuilder's can_ir.
        fn ident(b: Ident.Idx) Doc {
            return Doc{
                .type_ = .{ .ident = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Create a Doc rendering a TYPE identifier's display name: import-mapped
        /// when available, else the ident text with the implementation-detail
        /// `Builtin.` / `Num.` qualification stripped (users see `Dec`, never
        /// `Builtin.Num.Dec`).
        fn typeIdent(b: Ident.Idx) Doc {
            return Doc{
                .type_ = .{ .type_ident = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Create a Doc containing an ordinal number (1st, 2nd, 3rd, etc.).
        fn num_ord(b: u32) Doc {
            return Doc{
                .type_ = .{ .num_ord = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Create a Doc containing a cardinal number.
        fn num(b: u32) Doc {
            return Doc{
                .type_ = .{ .num = b },
                .preceding_space = true,
                .annotation = null,
            };
        }

        /// Add a visual annotation (inline_code, emphasized, etc.) to this Doc.
        fn withAnnotation(doc: Doc, anno: reporting.Annotation) Doc {
            var result = doc;
            result.annotation = anno;
            return result;
        }

        /// Remove the default space that precedes this Doc when rendered in a slice.
        fn withNoPrecedingSpace(doc: Doc) Doc {
            var result = doc;
            result.preceding_space = false;
            return result;
        }

        /// Render a single Doc fragment into `out` (a document owned by `report`).
        fn render(doc: Doc, builder: *ReportBuilder, report: *Report, out: *Document) Allocator.Error!void {
            switch (doc.type_) {
                .bytes => |b| {
                    if (doc.annotation) |annotation| {
                        try out.addAnnotated(b, annotation);
                    } else {
                        try out.addReflowingText(b);
                    }
                },
                .link => |b| {
                    try out.addLink(b);
                },
                .ident => |i| {
                    const ident_bytes = try report.addOwnedString(builder.can_ir.getIdent(i));
                    if (doc.annotation) |annotation| {
                        try out.addAnnotated(ident_bytes, annotation);
                    } else {
                        try out.addReflowingText(ident_bytes);
                    }
                },
                .type_ident => |i| {
                    const mapped = builder.import_mapping.get(i) orelse i;
                    const display = types_mod.TypeWriter.stripBuiltinQualification(builder.can_ir.getIdent(mapped));
                    const ident_bytes = try report.addOwnedString(display);
                    if (doc.annotation) |annotation| {
                        try out.addAnnotated(ident_bytes, annotation);
                    } else {
                        try out.addReflowingText(ident_bytes);
                    }
                },
                .num_ord => |ord| {
                    const ord_bytes = try builder.getOrdinalOwned(report, ord);
                    if (doc.annotation) |annotation| {
                        try out.addAnnotated(ord_bytes, annotation);
                    } else {
                        try out.addReflowingText(ord_bytes);
                    }
                },
                .num => |n| {
                    const num_bytes = try builder.getNumOwned(report, n);
                    if (doc.annotation) |annotation| {
                        try out.addAnnotated(num_bytes, annotation);
                    } else {
                        try out.addReflowingText(num_bytes);
                    }
                },
            }
        }

        /// Render a slice of Doc fragments to the report, joining with spaces.
        ///
        /// This is the primary way to use Docs - create an inline slice and render
        /// immediately. The slice is processed in a single pass with no allocations
        /// beyond what individual Doc variants require (e.g., ident lookup).
        ///
        /// Performance: O(n) where n is the number of docs. Each doc involves:
        /// - A switch on the doc type
        /// - For .bytes/.link: direct string append (very fast)
        /// - For .ident: one hash lookup + string copy
        /// - For .num/.num_ord: integer formatting to scratch buffer + copy
        fn renderSlice(docs: []const Doc, builder: *ReportBuilder, report: *Report) Allocator.Error!void {
            for (docs, 0..) |doc, i| {
                if (i != 0 and doc.preceding_space) try report.document.addReflowingText(" ");
                try doc.render(builder, report, &report.document);
            }
        }

        /// Render a slice of Doc fragments into `out` (a document owned by
        /// `report`), joining with spaces—like `renderSlice`, but targeting an
        /// arbitrary document such as `report.headline` so inline styling is kept.
        fn renderSliceInto(docs: []const Doc, builder: *ReportBuilder, report: *Report, out: *Document) Allocator.Error!void {
            for (docs, 0..) |doc, i| {
                if (i != 0 and doc.preceding_space) try out.addReflowingText(" ");
                try doc.render(builder, report, out);
            }
        }

        pub const ArrayList = std.array_list.Managed(Doc);
    };
    const D = Doc;

    /// Helper to create a "type mismatch" report, where both the actual type and
    /// the expected type need to be displayed
    fn makeMismatchReport(
        self: *Self,
        region: ProblemRegion,
        title: []const Doc,
        actual_label: []const Doc,
        actual_snapshot: SnapshotContentIdx,
        expected_label: []const Doc,
        expected_snapshot: SnapshotContentIdx,
        hints: []const []const Doc,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        if (self.method_conflict) |conflict| {
            const operator: ?[]const u8 = if (conflict.from_operator) self.getOperatorForMethod(conflict.method_name) else null;
            if (operator) |operator_text| {
                try D.renderSliceInto(&.{
                    D.bytes("This is used in a way that requires its type to have two different, incompatible"),
                    D.ident(conflict.method_name).withAnnotation(.inline_code),
                    D.bytes("methods (which"),
                    D.bytes(operator_text).withAnnotation(.inline_code),
                    D.bytes("calls), but no type can have more than one"),
                    D.ident(conflict.method_name).withAnnotation(.inline_code),
                    D.bytes("method."),
                }, self, &report, &report.headline);
            } else {
                try D.renderSliceInto(&.{
                    D.bytes("This is used in a way that requires its type to have two different, incompatible"),
                    D.ident(conflict.method_name).withAnnotation(.inline_code),
                    D.bytes("methods, but no type can have more than one"),
                    D.ident(conflict.method_name).withAnnotation(.inline_code),
                    D.bytes("method."),
                }, self, &report, &report.headline);
            }
        } else {
            try D.renderSliceInto(title, self, &report, &report.headline);
        }

        // Add the region to highlight
        switch (region) {
            .direct => |direct_region| {
                try self.addSourceHighlightRegion(&report, direct_region);
            },
            .focused => |ctx| {
                try self.addFocusedSourceHighlight(&report, ctx.outer, ctx.highlight);
            },
        }
        try report.document.addLineBreak();

        if (self.method_conflict) |conflict| {
            try D.renderSlice(&.{
                D.bytes("One part of this use needs"),
                D.ident(conflict.method_name).withAnnotation(.inline_code),
                D.bytes("to have this type:"),
            }, self, &report);
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(try report.addOwnedString(self.problems.getExtraString(conflict.first_type)));
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("Another part needs it to have this type:"),
            }, self, &report);
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(try report.addOwnedString(self.problems.getExtraString(conflict.second_type)));
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("A type has only one"),
                D.ident(conflict.method_name).withAnnotation(.inline_code),
                D.bytes("method, so no type can satisfy both."),
            }, self, &report);
            return report;
        }

        const actual_formatted = try self.getFormattedString(actual_snapshot);
        const expected_formatted = try self.getFormattedString(expected_snapshot);
        const actual_display = try self.type_displays.insert(self.gpa, actual_formatted);
        const expected_display = try self.type_displays.insert(self.gpa, expected_formatted);

        if (actual_display == expected_display) {
            try D.renderSlice(&.{D.bytes("The type involved is:")}, self, &report);
            try report.document.addLineBreaks(2);
            const type_str = try report.addOwnedString(actual_formatted);
            try report.document.addCodeBlock(type_str);

            try report.document.addLineBreaks(2);
            try D.renderSlice(
                &.{D.bytes("The difference is inside this type, but it is not visible in this display.")},
                self,
                &report,
            );
        } else {
            // Print the actual
            try D.renderSlice(actual_label, self, &report);
            try report.document.addLineBreaks(2);
            const actual_type_str = try report.addOwnedString(actual_formatted);
            try report.document.addCodeBlock(actual_type_str);

            try report.document.addLineBreaks(2);

            // Print the expected
            try D.renderSlice(expected_label, self, &report);
            try report.document.addLineBreaks(2);
            const expected_type_str = try report.addOwnedString(expected_formatted);
            try report.document.addCodeBlock(expected_type_str);
        }

        if (self.row_kind_refusal) |refusal| try self.appendRowKindRefusal(&report, refusal, &.{ expected_snapshot, actual_snapshot });

        // Print static hints
        for (hints, 0..) |hint, i| {
            if (i == 0) try report.document.addLineBreak();
            try report.document.addLineBreak();
            try D.renderSlice(hint, self, &report);
        }

        // For a too-narrow record-destructure pattern, show the tailored
        // `field: _` / `..` hint instead of the generic field-level diff.
        if (self.record_pattern_hint) |rp| {
            if (try self.renderRecordPatternHint(&report, rp.pattern, rp.value)) {
                return report;
            }
        }

        // Generate and print type comparison hints. Types that differ only
        // somewhere inside are described by the pair whose relation failed.
        var diff_hints = try diff.compareTypes(
            self.snapshots.?,
            self.module_env.getIdentStoreConst(),
            expected_snapshot,
            actual_snapshot,
            self.gpa,
            &self.diff_fields,
            &self.diff_tags,
        );
        if (diff_hints.len == 0) {
            if (self.mismatchLeafFor(expected_snapshot, actual_snapshot)) |leaf| {
                diff_hints = try diff.compareTypes(
                    self.snapshots.?,
                    self.module_env.getIdentStoreConst(),
                    leaf.expected,
                    leaf.actual,
                    self.gpa,
                    &self.diff_fields,
                    &self.diff_tags,
                );
            }
        }
        try self.renderDiffHints(&report, diff_hints, hints.len > 0);

        return report;
    }

    /// The pair whose relation failed inside the current mismatch, in the
    /// roles a report gives the mismatch's root types: `expected` and `actual`
    /// are the root snapshots the report shows as expected and as actual. A
    /// report showing other types has no such pair.
    fn mismatchLeafFor(
        self: *const Self,
        expected: SnapshotContentIdx,
        actual: SnapshotContentIdx,
    ) ?struct { expected: SnapshotContentIdx, actual: SnapshotContentIdx } {
        const mismatch = self.mismatch_leaf orelse return null;
        if (mismatch.root.expected_snapshot == expected and mismatch.root.actual_snapshot == actual) {
            return .{ .expected = mismatch.leaf.expected_snapshot, .actual = mismatch.leaf.actual_snapshot };
        }
        if (mismatch.root.expected_snapshot == actual and mismatch.root.actual_snapshot == expected) {
            return .{ .expected = mismatch.leaf.actual_snapshot, .actual = mismatch.leaf.expected_snapshot };
        }
        return null;
    }

    /// Helper to create a "bad type" report, where only the actual type needs
    /// to be displayed
    fn makeBadTypeReport(
        self: *Self,
        region: ProblemRegion,
        title: []const Doc,
        actual_label: []const Doc,
        actual_snapshot: SnapshotContentIdx,
        hints: []const []const Doc,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(title, self, &report, &report.headline);

        // Add the region to highlight
        switch (region) {
            .direct => |direct_region| try self.addSourceHighlightRegion(&report, direct_region),
            .focused => |ctx| try self.addFocusedSourceHighlight(&report, ctx.outer, ctx.highlight),
        }
        try report.document.addLineBreak();

        // Print the actual
        try D.renderSlice(actual_label, self, &report);
        try report.document.addLineBreaks(2);
        const actual_type_str = try report.addOwnedString(try self.getFormattedString(actual_snapshot));
        try report.document.addCodeBlock(actual_type_str);

        // Print hints
        for (hints, 0..) |hint, i| {
            if (i == 0) try report.document.addLineBreak();
            try report.document.addLineBreak();
            try D.renderSlice(hint, self, &report);
        }

        return report;
    }

    /// Helper to create a "type mismatch" report, where both the actual type and
    /// the expected type need to be displayed
    fn makeCustomReport(
        self: *Self,
        region: ProblemRegion,
        title: []const Doc,
        hints: []const []const Doc,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(title, self, &report, &report.headline);

        // Add the region to highlight
        switch (region) {
            .direct => |direct_region| {
                try self.addSourceHighlightRegion(&report, direct_region);
            },
            .focused => |ctx| {
                try self.addFocusedSourceHighlight(&report, ctx.outer, ctx.highlight);
            },
        }

        // Print static hints
        for (hints) |hint| {
            try report.document.addLineBreak();
            try D.renderSlice(hint, self, &report);
        }

        return report;
    }

    /// Render type comparison hints (arity mismatch, missing fields, typos, effect mismatch)
    fn renderDiffHints(self: *Self, report: *Report, hints: diff.HintList, had_static_hints: bool) Allocator.Error!void {
        var rendered: usize = 0;
        for (hints.slice()) |hint| {
            if (hint == .fields_missing and self.record_gained_field) continue;
            const i = rendered;
            rendered += 1;
            // Add spacing before first hint
            if (i == 0 and !had_static_hints) {
                try report.document.addLineBreak();
            }
            try report.document.addLineBreak();

            switch (hint) {
                .arity_mismatch => |am| {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("This function expects"),
                        D.num(am.expected),
                        D.bytes(pluralize(am.expected, "argument", "arguments")),
                        D.bytes("but got"),
                        D.num(am.actual),
                        D.bytes(".").withNoPrecedingSpace(),
                    }, self, report);
                },
                .fields_missing => |fm| {
                    // Build slice from range
                    const fields = self.diff_fields.sliceRange(fm.fields).items(.name);
                    if (fields.len == 1) {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("This record is missing the field:"),
                            D.ident(fields[0]).withAnnotation(.inline_code),
                        }, self, report);
                    } else {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("This record is missing these fields:"),
                        }, self, report);
                        for (fields) |field| {
                            try report.document.addLineBreak();
                            try D.renderSlice(&.{
                                D.bytes(" -"),
                                D.ident(field).withAnnotation(.inline_code),
                            }, self, report);
                        }
                    }
                },
                inline .field_typo, .tag_typo => |ft| {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("Maybe"),
                        D.ident(ft.typo).withAnnotation(.inline_code),
                        D.bytes("should be"),
                        D.ident(ft.suggestion).withAnnotation(.inline_code),
                        D.bytes("?").withNoPrecedingSpace(),
                    }, self, report);
                },
                .effect_mismatch => |em| {
                    switch (em.expected) {
                        .pure => {
                            try D.renderSlice(&.{
                                D.bytes("Hint:").withAnnotation(.emphasized),
                                D.bytes("This function is effectful, but a pure function is expected."),
                            }, self, report);
                            if (self.effectful_body) |body| try self.appendEffectCause(report, body.cause, .error_highlight);
                        },
                        .effectful => {
                            try D.renderSlice(&.{
                                D.bytes("Hint:").withAnnotation(.emphasized),
                                D.bytes("This function is pure, but an effectful function is expected."),
                            }, self, report);
                        },
                    }
                },
                .field_presence_mismatch => |fpm| {
                    switch (fpm.optional_side) {
                        .expected => {
                            try D.renderSlice(&.{
                                D.bytes("Hint:").withAnnotation(.emphasized),
                                D.bytes("The"),
                                D.ident(fpm.field).withAnnotation(.inline_code),
                                D.bytes("field is optional, so it may be missing."),
                                D.bytes("It cannot be used as if it is always present—access it with"),
                                D.bytes(".?").withAnnotation(.inline_code),
                                D.bytes("instead."),
                            }, self, report);
                        },
                        .actual => {
                            try D.renderSlice(&.{
                                D.bytes("Hint:").withAnnotation(.emphasized),
                                D.bytes("The"),
                                D.ident(fpm.field).withAnnotation(.inline_code),
                                D.bytes("field is optional here, so it may be missing—but I expected a record whose"),
                                D.ident(fpm.field).withAnnotation(.inline_code),
                                D.bytes("field is always present."),
                            }, self, report);
                        },
                    }
                },
                // Usually diverted before this renderer runs: `build` probes
                // the mismatch's top-level snapshot pair
                // (`findFieldDefaultMismatch`) and emits the dedicated
                // Incompatible Defaults report when the default conflict is
                // the sole finding. A builder can still re-compare a NESTED
                // snapshot pair (e.g. record-update field payloads), or the
                // conflict can accompany other findings, so render the hint
                // inline here rather than assuming unreachability.
                .field_default_mismatch => |fdm| {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("The"),
                        D.ident(fdm.field).withAnnotation(.inline_code),
                        D.bytes("field has a"),
                        D.bytes("??").withAnnotation(.inline_code),
                        D.bytes("default in both types, but they are two different defaults\u{2014}two separately written defaults never merge, even when their values look the same."),
                    }, self, report);
                },
                .ext_mismatch => |em| {
                    switch (em.type) {
                        .tag_union => {
                            switch (em.situation) {
                                .expected_rigid_was_closed => |rigid_idx| {
                                    if (rigid_idx == self.can_ir.idents.open_ext) {
                                        // `open_ext` is the internal name assigned to
                                        // rigid vars defined via `..`, eg [A, B, ..]
                                        //
                                        // These can only come from annotation
                                        //
                                        // The above check is a little fragile,
                                        // can we store this with structured
                                        // data somehow?
                                        try D.renderSlice(&.{
                                            D.bytes("Hint:").withAnnotation(.emphasized),
                                            D.bytes("This tag union is closed, but I expected it to be open."),
                                        }, self, report);
                                    } else {
                                        try D.renderSlice(&.{
                                            D.bytes("Hint:").withAnnotation(.emphasized),
                                            D.bytes("This tag union is closed, but I expected it be extended by"),
                                            D.ident(rigid_idx).withAnnotation(.inline_code),
                                            D.bytes(".").withNoPrecedingSpace(),
                                        }, self, report);
                                    }
                                },
                                .expected_closed_was_rigid => |rigid_idx| {
                                    if (rigid_idx == self.can_ir.idents.open_ext) {
                                        // `open_ext` is the internal name assigned to
                                        // rigid vars defined via `..`, eg [A, B, ..]
                                        //
                                        // These can only come from annotation
                                        //
                                        // The above check is a little fragile,
                                        // can we store this with structured
                                        // data somehow?
                                        try D.renderSlice(&.{
                                            D.bytes("Hint:").withAnnotation(.emphasized),
                                            D.bytes("This tag union open, but I expected it to be closed."),
                                        }, self, report);
                                    } else {
                                        try D.renderSlice(&.{
                                            D.bytes("Hint:").withAnnotation(.emphasized),
                                            D.bytes("This tag union is extended by"),
                                            D.ident(rigid_idx).withAnnotation(.inline_code),
                                            D.bytes(", but I expected it to be closed."),
                                        }, self, report);
                                    }
                                },
                            }
                        },
                    }
                },
            }
        }
    }

    ////////////////////////////////////////////////////////////////////////////
    // Build reports

    /// Build a report for a problem
    pub fn build(
        self: *Self,
        problem: Problem,
    ) Allocator.Error!Report {
        const trace = tracy.trace(@src());
        defer trace.end();

        self.reset();

        switch (problem) {
            .type_mismatch => |mismatch| {
                // A defaulted-field identity conflict gets its own dedicated
                // report before any per-context mismatch builder runs: the
                // generic shape renders two often identical-looking types,
                // hiding that the real difference is two distinct `??`
                // default identities (design.md "Defaulted Fields"—two
                // separately written defaults never merge).
                if (try self.findFieldDefaultMismatch(mismatch.types)) |fdm| {
                    return self.buildIncompatibleDefaultsReport(mismatch.types, mismatch.actual_region, fdm);
                }
                // A use that gave one interpolation's values different types
                // is reported as that, whatever relation exposed it.
                if (mismatch.interpolation_tie) |tie| {
                    if (mismatch.leaf) |leaf| return self.buildInterpolationTieReport(tie, leaf);
                }
                self.method_conflict = mismatch.method_conflict;
                self.row_kind_refusal = mismatch.row_kind_refusal;
                self.record_gained_field = if (mismatch.record_tail_refusal) |refusal| refusal == .added_field else false;
                if (mismatch.leaf) |leaf| self.mismatch_leaf = .{ .root = mismatch.types, .leaf = leaf };
                self.effectful_body = mismatch.effectful_body;
                if (mismatch.effectful_body) |body| {
                    if (body.annotation_region) |annotation_region| {
                        if (try self.rootTypesExpectPureGotEffectful(mismatch.types)) {
                            return self.buildEffectfulBodyPureAnnotationReport(mismatch, body, annotation_region);
                        }
                    }
                }
                var report = try self.buildTypeMismatchForContext(mismatch);
                errdefer report.deinit();
                // The checker decides every conversion before it finishes.
                std.debug.assert(mismatch.pending_str_methods == null);
                try self.addStrConversionHint(&report, mismatch.str_conversion, false);
                if (mismatch.host_fixed_row) try self.appendHostFixedRowHint(&report, mismatch.host_fixed_origin, mismatch.types.actual_snapshot);
                if (mismatch.record_tail_refusal) |refusal| try self.appendRecordTailRefusal(&report, refusal);
                if (mismatch.tag_tail_closing) |closing| try self.appendTagTailClosing(&report, closing);
                return report;
            },
            .type_apply_mismatch_arities => |data| {
                return self.buildTypeApplyArityMismatchReport(data);
            },
            .cannot_access_opaque_nominal => |data| {
                return self.buildCannotAccessOpaqueNominal(data);
            },
            .nominal_type_resolution_failed => |data| {
                return self.buildNominalTypeResolutionFailed(data);
            },
            .alias_names_no_nominal_type => |data| {
                return self.buildAliasNamesNoNominalType(data);
            },
            .static_dispatch => |detail| {
                switch (detail) {
                    .dispatcher_not_nominal => |data| return self.buildStaticDispatchDispatcherNotNominal(data),
                    .dispatcher_does_not_impl_method => |data| {
                        var report = try self.buildStaticDispatchDispatcherDoesNotImplMethod(data);
                        errdefer report.deinit();
                        try self.addStrConversionHint(&report, data.str_conversion, data.origin.literalKind() == .numeral);
                        return report;
                    },
                    .type_does_not_support_equality => |data| return self.buildTypeDoesNotSupportEquality(data),
                    .type_does_not_support_map => |data| return self.buildTypeDoesNotSupportMap(data),
                    .undetermined_codec_type => |data| return self.buildUndeterminedCodecType(data),
                    .unresolved_dispatcher => |data| return self.buildStaticDispatchUnresolvedDispatcher(data),
                    .recursive_dispatch => |data| return self.buildStaticDispatchRecursiveDispatch(data),
                    .undetermined_type => |data| return self.buildUndeterminedType(data),
                    .local_value_method => |data| return self.buildStaticDispatchLocalValueMethod(data),
                }
            },
            .recursive_alias => |data| {
                return self.buildRecursiveAliasReport(data);
            },
            .not_a_where_alias => |data| {
                return self.buildNotAWhereAliasReport(data);
            },
            .where_alias_in_type_position => |data| {
                return self.buildWhereAliasInTypePositionReport(data);
            },
            .recursive_where_alias => |data| {
                return self.buildRecursiveWhereAliasReport(data);
            },
            .where_clause_receiver_not_introduced => |data| {
                return self.buildWhereClauseReceiverNotIntroducedReport(data);
            },
            .where_requirement_not_function => |data| {
                return self.buildWhereRequirementNotFunctionReport(data);
            },
            .invalid_nominal_decl_recursion => |data| {
                return self.buildInvalidNominalDeclRecursionReport(data);
            },
            .infinite_recursion => |data| {
                return self.buildInfiniteTypeReport(data);
            },
            .anonymous_recursion => |data| {
                return self.buildAnonymousRecursionReport(data);
            },
            .local_type_escape => |data| {
                return self.buildLocalTypeEscapeReport(data);
            },
            .row_label_conflict => |data| {
                return self.buildRowLabelConflictReport(data);
            },
            .rest_field_taken => |data| {
                return self.buildRestFieldTakenReport(data);
            },
            .polymorphic_value => |data| {
                return self.buildPolymorphicValueReport(data);
            },
            .polymorphic_var_annotation => |data| {
                return self.buildPolymorphicVarAnnotationReport(data);
            },
            .polymorphic_value_annotation => |data| {
                return self.buildPolymorphicValueAnnotationReport(data);
            },
            .effectful_top_level => |data| {
                return self.buildEffectfulTopLevelReport(data);
            },
            .effectful_comptime_expression => |data| {
                return self.buildEffectfulComptimeExpressionReport(data);
            },
            .effectful_expect => |data| {
                return self.buildEffectfulExpectReport(data);
            },
            .effectful_function_name => |data| {
                return self.buildEffectfulFunctionNameReport(data);
            },
            .annotation_only_value => |data| {
                return self.buildAnnotationOnlyValueReport(data);
            },
            .annotation_only_value_use => |data| {
                return self.buildAnnotationOnlyValueUseReport(data);
            },
            .hosted_where_requirement => |data| {
                return self.buildHostedWhereRequirementReport(data);
            },
            .derived_method_value_use => |data| {
                return self.buildDerivedMethodValueUseReport(data);
            },
            .capturing_method => |data| {
                return self.buildCapturingMethodReport(data);
            },
            .unsupported_generated_method => |data| {
                return self.buildUnsupportedGeneratedMethodReport(data);
            },
            .associated_item_not_found => |data| {
                return self.buildAssociatedItemNotFoundReport(data);
            },
            .hosted_unboxed_function => |data| {
                return self.buildHostedUnboxedFunctionReport(data);
            },
            .polymorphic_recursion => |data| {
                return self.buildPolymorphicRecursionReport(data);
            },
            .hosted_function_not_effectful => |data| {
                return self.buildHostedFunctionNotEffectfulReport(data);
            },
            .hosted_type_variable_not_boxed => |data| {
                return self.buildHostedTypeVariableNotBoxedReport(data);
            },
            .hosted_type_variable_without_source => |data| {
                return self.buildHostedTypeVariableWithoutSourceReport(data);
            },
            .host_boundary_open_row => |data| {
                return self.buildHostBoundaryOpenRowReport(data);
            },
            .host_boundary_optional_field => |data| {
                return self.buildHostBoundaryOptionalFieldReport(data);
            },
            .polymorphic_provided_function => |data| {
                return self.buildPolymorphicProvidedFunctionReport(data);
            },
            .platform_hosted_section => |data| {
                return self.buildPlatformHostedSection(data);
            },
            .platform_def_not_found => |data| {
                return self.buildPlatformDefNotFound(data);
            },
            .comptime_crash => |data| return self.buildComptimeCrashReport(data),
            .comptime_invalid_numeral => |data| return self.buildComptimeInvalidLiteralReport(data, "Invalid Number", "The from_numeral implementation for this number literal's type rejected it."),
            .comptime_invalid_quote => |data| return self.buildComptimeInvalidLiteralReport(data, "Invalid String", "The from_quote implementation for this string literal's type rejected it."),
            .comptime_invalid_interpolation => |data| return self.buildComptimeInvalidInterpolationReport(data),
            .comptime_expect_failed => |data| return self.buildComptimeExpectFailedReport(data),
            .comptime_eval_error => |data| return self.buildComptimeEvalErrorReport(data),
            .invalid_numeric_literal => |data| return self.buildInvalidNumericLiteralReport(data),
            .tuple_access_needs_annotation => |data| return self.buildTupleAccessNeedsAnnotationReport(data),
            .invalid_tuple_access => |data| return self.buildInvalidTupleAccessReport(data),
            .optional_access_of_required_field => |data| return self.buildOptionalAccessOfRequiredFieldReport(data),
            .derived_parser_error_row => |data| return self.buildDerivedParserErrorRowReport(data),
            .derived_codec_open_record => |data| return self.buildDerivedCodecOpenRecordReport(data),
            .row_kind_type_argument => |data| return self.buildRowKindTypeArgumentReport(data),
            .row_kind_conflict => |data| return self.buildRowKindConflictReport(data),
            .unset_of_required_field => |data| return self.buildUnsetOfRequiredFieldReport(data),
            .unset_of_defaulted_field => |data| return self.buildUnsetOfDefaultedFieldReport(data),
            .effectful_default_value => |data| return self.buildEffectfulDefaultValueReport(data),
            .default_constrains_type_parameter => |data| return self.buildDefaultConstrainsTypeParameterReport(data),
            .recursive_default_value => |data| return self.buildRecursiveDefaultValueReport(data),
            .circular_value_definition => |data| return self.buildCircularValueDefinitionReport(data),
            .invalid_recursion => |data| return self.buildInvalidRecursionReport(data),
            .recursive_value => |data| return self.buildRecursiveValueReport(data),
            .literal_defaulted => |data| return self.buildLiteralDefaultedReport(data),
            .non_exhaustive_match => |data| return self.buildNonExhaustiveMatchReport(data),
            .non_exhaustive_destructure => |data| return self.buildNonExhaustiveDestructureReport(data),
            .redundant_pattern => |data| return self.buildRedundantPatternReport(data),
            .redundant_open_tag_union => |data| return self.buildRedundantOpenTagUnionReport(data),
            .unmatchable_pattern => |data| return self.buildUnmatchablePatternReport(data),
            .match_alt_binder_missing => |data| return self.buildMatchAltBinderMissingReport(data),
            .discarded_var_update => |data| return self.buildDiscardedVarUpdateReport(data),
            .comptime_condition => |data| return self.buildComptimeConditionReport(data),
            .generalization_nesting_too_deep => |data| return self.buildGeneralizationNestingTooDeepReport(data),
        }
    }

    // type mismatch //

    /// Build a type mismatch's report for the context it occurred in.
    fn buildTypeMismatchForContext(self: *Self, mismatch: TypeMismatch) Allocator.Error!Report {
        return switch (mismatch.context) {
            .if_condition => self.buildNonBoolReport(mismatch.types, mismatch.actual_region, "if", "condition must evaluate to a"),
            .if_branch => |ctx| self.buildIfBranchReport(mismatch.types, mismatch.actual_region, ctx),
            .match_pattern => |ctx| self.buildMatchPatternReport(mismatch.types, mismatch.actual_region, ctx),
            .match_alt_binder => |ctx| self.buildMatchAltBinderReport(mismatch.types, mismatch.actual_region, ctx),
            .match_branch => |ctx| self.buildMatchBranchReport(mismatch.types, mismatch.actual_region, ctx),
            .list_entry => |ctx| self.buildListEntryReport(mismatch.types, mismatch.actual_region, ctx),
            .interpolation_part => |region| self.buildGenericMismatchAtRegion(mismatch.types, .{ .direct = region }),
            .fn_call_arity => |ctx| self.buildIncompatibleFnCallArity(mismatch.types, mismatch.actual_region, ctx),
            .fn_call_non_function => |ctx| self.buildFnCallNonFunction(mismatch.types, mismatch.actual_region, ctx),
            .fn_call_arg => |ctx| self.buildIncompatibleFnCallArg(mismatch.types, ctx),
            .fn_call_args_conflict => |ctx| self.buildFnCallArgsConflict(mismatch.types, ctx),
            .binop_lhs => |ctx| self.buildBinopReport(mismatch.types, mismatch.actual_region, ctx, .lhs),
            .binop_rhs => |ctx| self.buildBinopReport(mismatch.types, mismatch.actual_region, ctx, .rhs),
            .try_operator_expr => |ctx| self.buildTryOperatorExprReport(mismatch.types, ctx),
            .try_operator_value => |ctx| self.buildTryOperatorValueReport(mismatch.types, ctx),
            .statement_value => self.buildStatementValueReport(mismatch.types, mismatch.actual_region),
            .var_update_call => |ctx| self.buildVarUpdateCallReport(mismatch.types, mismatch.actual_region, ctx),
            .early_return => self.buildEarlyReturnReport(mismatch.types, mismatch.actual_region),
            .try_operator => |ctx| self.buildTryOperatorReport(mismatch.types, mismatch.actual_region, ctx),
            .nominal_constructor => |ctx| switch (ctx.backing_type) {
                .tag => self.buildInvalidNominalTag(mismatch.types, mismatch.actual_region),
                .record => self.buildInvalidNominalBacking(mismatch.types, mismatch.actual_region, "Invalid Nominal Record", "I'm having trouble with this nominal type that wraps a record.", "The record I found is:"),
                .tuple => self.buildInvalidNominalBacking(mismatch.types, mismatch.actual_region, "Invalid Nominal Tuple", "I'm having trouble with this nominal type that wraps a tuple.", "The tuple I found is:"),
                .value => self.buildInvalidNominalBacking(mismatch.types, mismatch.actual_region, "Invalid Nominal Type", "I'm having trouble with this nominal type.", "The value I found has type:"),
            },
            .fn_args_bound_var => |ctx| self.buildIncompatibleFnArgsBoundVar(mismatch.types, ctx),
            .method_type => |ctx| self.buildIncompatibleMethodType(mismatch.types, ctx, mismatch.copied_requirement),
            .expect => self.buildNonBoolReport(mismatch.types, mismatch.actual_region, "expect", "statement must evaluate to a"),
            .record_access => |ctx| self.buildRecordAccess(mismatch.types, mismatch.actual_region, mismatch.evidence, ctx),
            .record_update => |ctx| self.buildRecordUpdate(mismatch.types, mismatch.actual_region, mismatch.evidence, ctx),
            .recursive_def => |ctx| self.buildRecursiveDef(mismatch.types, mismatch.actual_region, ctx),
            .predeclared_use => |ctx| self.buildPredeclaredUse(mismatch.types, ctx),
            .platform_requirement, .platform_requirement_return => |ctx| {
                const is_return = mismatch.context == .platform_requirement_return;
                var report = try self.makeMismatchReport(
                    ProblemRegion{ .direct = mismatch.actual_region },
                    &.{ D.bytes("The platform requires "), D.ident(ctx.required_ident), D.bytes(if (is_return) " to return a specific type." else " to have a specific type.") },
                    &.{D.bytes(if (is_return) "This function currently returns:" else "Here it has the type:")},
                    mismatch.types.actual_snapshot,
                    &.{D.bytes(if (is_return) "But the platform requires it to return:" else "But the platform requires:")},
                    mismatch.types.expected_snapshot,
                    &.{},
                );
                try report.document.addLineBreak();
                try report.document.addText("The requirement is declared here:");
                try report.document.addLineBreak();
                try self.addPlatformRequirementSourceHighlight(&report, ctx.platform_region);
                return report;
            },
            .type_annotation => return try self.makeMismatchReport(
                ProblemRegion{ .direct = mismatch.actual_region },
                &.{D.bytes("This expression is used in an unexpected way.")},
                &.{D.bytes("It has the type:")},
                mismatch.types.actual_snapshot,
                &.{D.bytes("But the annotation says it should be:")},
                mismatch.types.expected_snapshot,
                &.{},
            ),
            .tag_not_in_annotation => |ctx| return try self.makeMismatchReport(
                ProblemRegion{ .direct = ctx.region },
                switch (ctx.source) {
                    .expression => &.{
                        D.bytes("This expression produces the tag"),
                        D.ident(ctx.tag_name).withAnnotation(.inline_code),
                        D.bytes("but the annotated tag union does not list it."),
                    },
                    .pattern => &.{
                        D.bytes("This pattern matches the tag"),
                        D.ident(ctx.tag_name).withAnnotation(.inline_code),
                        D.bytes("on a value an annotated definition produces, but that definition's annotated tag union does not list it."),
                    },
                    .generated_codec => &.{
                        D.bytes("This definition can produce the tag"),
                        D.ident(ctx.tag_name).withAnnotation(.inline_code),
                        D.bytes("but the annotated tag union does not list it."),
                    },
                },
                &.{D.bytes("It has the type:")},
                mismatch.types.actual_snapshot,
                &.{D.bytes("But the annotation says it should be:")},
                mismatch.types.expected_snapshot,
                &.{&.{D.bytes("A tag union in an output position is open for the callers of this definition, which may use the result at a wider union, but the annotation still bounds the definition itself: it may only produce the tags the annotation lists.")}},
            ),
            .record_destructure => return try self.buildRecordDestructureMismatch(mismatch.types, mismatch.actual_region),
            .none => return try self.buildGenericMismatch(mismatch.types, mismatch.actual_region),
        };
    }

    /// Add the hint for how to turn a value into the `Str` it is used as.
    /// `numeral` says the value is a number literal, which can also be
    /// written in quotes.
    fn addStrConversionHint(self: *Self, report: *Report, conversion: problem_mod.StrConversion, numeral: bool) Allocator.Error!void {
        switch (conversion) {
            .none => return,
            .call, .call_then_handle_err, .define_to_str, .inspect => {},
        }
        try report.document.addLineBreaks(2);
        switch (conversion) {
            .none => unreachable, // the switch above returns for .none
            .call => |method| {
                const call = method.callText();
                if (numeral) try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("Write the number in quotes to make it a"),
                    D.bytes("Str").withAnnotation(.inline_code),
                    D.bytes(", or convert it with").withNoPrecedingSpace(),
                    D.bytes(call).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report) else try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("Convert it to a"),
                    D.bytes("Str").withAnnotation(.inline_code),
                    D.bytes("with"),
                    D.bytes(call).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
            },
            .call_then_handle_err => |method| {
                const call = method.callText();
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("Convert it to a"),
                    D.bytes("Str").withAnnotation(.inline_code),
                    D.bytes("with"),
                    D.bytes(call).withAnnotation(.inline_code),
                    D.bytes(", then handle the").withNoPrecedingSpace(),
                    D.bytes("Err").withAnnotation(.inline_code),
                    D.bytes("case."),
                }, self, report);
            },
            .define_to_str => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("This type has no"),
                D.bytes("to_str").withAnnotation(.inline_code),
                D.bytes("method. Give it one to convert its values to a"),
                D.bytes("Str").withAnnotation(.inline_code),
                D.bytes(", or use").withNoPrecedingSpace(),
                D.bytes("Str.inspect").withAnnotation(.inline_code),
                D.bytes("to get a representation of a value for debugging."),
            }, self, report),
            .inspect => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("To get a representation of this value for debugging, use"),
                D.bytes("Str.inspect").withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, report),
        }
    }

    fn buildGenericMismatch(self: *Self, types: TypePair, actual_region: Region) Allocator.Error!Report {
        return self.buildGenericMismatchAtRegion(types, .{ .direct = actual_region });
    }

    fn buildGenericMismatchAtRegion(self: *Self, types: TypePair, region: ProblemRegion) Allocator.Error!Report {
        return try self.makeMismatchReport(
            region,
            &.{D.bytes("This expression is used in an unexpected way.")},
            &.{D.bytes("It has the type:")},
            types.actual_snapshot,
            &.{D.bytes("But you are trying to use it as:")},
            types.expected_snapshot,
            &.{},
        );
    }

    /// Build a report for a record-destructure pattern that fails to match its
    /// value (e.g. `{ x, y } = { x: 1, y: 2, z: 3 }`). Here the pattern is the
    /// `expected` side and the value is the `actual` side.
    fn buildRecordDestructureMismatch(self: *Self, types: TypePair, actual_region: Region) Allocator.Error!Report {
        // The pattern is the `expected` side, the value the `actual` side.
        self.record_pattern_hint = .{ .pattern = types.expected_snapshot, .value = types.actual_snapshot };
        return try self.makeMismatchReport(
            ProblemRegion{ .direct = actual_region },
            &.{D.bytes("This expression is used in an unexpected way.")},
            &.{D.bytes("It has the type:")},
            types.actual_snapshot,
            &.{D.bytes("But you are trying to use it as:")},
            types.expected_snapshot,
            &.{},
        );
    }

    /// When a closed record-destructure pattern fails to match a record that
    /// carries fields the pattern doesn't bind, suggest the two ways to cover
    /// them: matching a field explicitly with `field: _`, or matching all the
    /// rest with `..`. `pattern_snapshot` is the destructure pattern's type and
    /// `value_snapshot` is the type of the value it is matched against. Returns
    /// whether a hint was rendered (false when this isn't a too-narrow pattern).
    fn renderRecordPatternHint(
        self: *Self,
        report: *Report,
        pattern_snapshot: SnapshotContentIdx,
        value_snapshot: SnapshotContentIdx,
    ) Allocator.Error!bool {
        // Only a closed record pattern can be "too narrow"; an open (`..`)
        // pattern would have absorbed the extra fields rather than mismatching.
        if (!self.snapshots.?.isClosedRecord(pattern_snapshot)) return false;

        self.diff_fields.clearRetainingCapacity();

        const pattern_range: ?SnapshotRecordFieldSafeList.Range =
            switch (try self.snapshots.?.gatherRecordFields(pattern_snapshot, self.gpa, &self.diff_fields)) {
                .record => |r| r,
                .empty_record => null,
                .not_a_record => return false,
            };
        const value_range = switch (try self.snapshots.?.gatherRecordFields(value_snapshot, self.gpa, &self.diff_fields)) {
            .record => |r| r,
            .empty_record, .not_a_record => return false,
        };

        // Slice only after both gathers, since the second append may reallocate.
        const pattern_names: []const Ident.Idx = if (pattern_range) |r|
            self.diff_fields.sliceRange(r).items(.name)
        else
            &.{};
        const value_names = self.diff_fields.sliceRange(value_range).items(.name);

        // Collect the value's fields that the pattern doesn't bind.
        var unmatched_buf: [16]Ident.Idx = undefined;
        var unmatched_len: usize = 0;
        for (value_names) |value_name| {
            var found = false;
            for (pattern_names) |pattern_name| {
                if (value_name.eql(pattern_name)) {
                    found = true;
                    break;
                }
            }
            if (!found and unmatched_len < unmatched_buf.len) {
                unmatched_buf[unmatched_len] = value_name;
                unmatched_len += 1;
            }
        }
        if (unmatched_len == 0) return false;
        const unmatched = unmatched_buf[0..unmatched_len];

        const ident_store = self.module_env.getIdentStoreConst();
        const example_text = try std.fmt.allocPrint(self.gpa, "{s}: _", .{ident_store.getText(unmatched[0])});
        defer self.gpa.free(example_text);
        const underscore_example = try report.addOwnedString(example_text);

        try report.document.addLineBreak();
        if (unmatched.len == 1) {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("This pattern doesn't bind the"),
                D.ident(unmatched[0]).withAnnotation(.inline_code),
                D.bytes("field. Match it explicitly with"),
                D.bytes(underscore_example).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("or add"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes("to match all the remaining fields."),
            }, self, report);
        } else {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("This pattern doesn't bind these fields:"),
            }, self, report);
            for (unmatched) |fld| {
                try report.document.addLineBreak();
                try D.renderSlice(&.{
                    D.bytes(" -"),
                    D.ident(fld).withAnnotation(.inline_code),
                }, self, report);
            }
            try report.document.addLineBreak();
            try D.renderSlice(&.{
                D.bytes("Match them explicitly with"),
                D.bytes(underscore_example).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("or add"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes("to match all the remaining fields."),
            }, self, report);
        }
        return true;
    }

    /// Build a report for an `if` condition or `expect` statement that is not a
    /// `Bool`. `keyword` names the construct and `requirement` continues the
    /// sentence after it.
    fn buildNonBoolReport(self: *Self, types: TypePair, actual_region: Region, keyword: []const u8, requirement: []const u8) Allocator.Error!Report {
        return try self.makeBadTypeReport(
            .{ .direct = actual_region },
            &.{
                D.bytes("This"),
                D.bytes(keyword).withAnnotation(.inline_code),
                D.bytes(requirement),
                D.bytes("Bool").withAnnotation(.inline_code),
                D.bytes("– either"),
                D.bytes("True").withAnnotation(.inline_code),
                D.bytes("or"),
                D.bytes("False").withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            },
            &.{D.bytes("It is:")},
            types.actual_snapshot,
            &.{
                &.{
                    D.bytes("But I need this to be a"),
                    D.bytes("Bool").withAnnotation(.inline_code),
                    D.bytes("value."),
                },
            },
        );
    }

    /// Build a report for a branch of an `if` or `match` (named by `keyword`)
    /// whose type does not match. `branch_index_0` is the 0-based branch index.
    /// `disagreement_hints` are advice for branches that disagree with each
    /// other; they do not help a branch that has to fit the expected type.
    fn buildBranchReport(self: *Self, types: TypePair, actual_region: Region, branch_index_0: u32, compared_with: Context.BranchComparison, keyword: []const u8, disagreement_hints: []const []const Doc) Allocator.Error!Report {
        const branch_index = branch_index_0 + 1;
        const actual_intro: []const Doc = &.{
            D.bytes("The"),
            D.num_ord(branch_index),
            D.bytes("branch is:"),
        };
        if (compared_with == .expected_type) {
            return try self.makeMismatchReport(
                .{ .direct = actual_region },
                &.{
                    D.bytes("The"),
                    D.num_ord(branch_index),
                    D.bytes("branch of this"),
                    D.bytes(keyword).withAnnotation(.inline_code),
                    D.bytes("does not have the type this"),
                    D.bytes(keyword).withAnnotation(.inline_code),
                    D.bytes("is expected to have."),
                },
                actual_intro,
                types.actual_snapshot,
                &.{
                    D.bytes("But the"),
                    D.bytes(keyword).withAnnotation(.inline_code),
                    D.bytes("is expected to have the type:"),
                },
                types.expected_snapshot,
                &.{},
            );
        }
        return try self.makeMismatchReport(
            .{ .direct = actual_region },
            &.{
                D.bytes("The"),
                D.num_ord(branch_index),
                D.bytes("branch of this"),
                D.bytes(keyword).withAnnotation(.inline_code),
                D.bytes("does not match the previous"),
                D.bytes(switch (compared_with) {
                    .expected_type => unreachable, // the branch above returns for .expected_type
                    .previous_branches => if (branch_index_0 > 1) "branches" else "branch",
                    .previous_fitting_branch => "branch that fits the expected type",
                    .previous_fitting_branches => "branches that fit the expected type",
                }),
                D.bytes(".").withNoPrecedingSpace(),
            },
            actual_intro,
            types.actual_snapshot,
            &.{
                D.bytes(switch (compared_with) {
                    .expected_type => unreachable, // the branch above returns for .expected_type
                    .previous_branches => if (branch_index_0 > 1) "But the previous branches result" else "But the previous branch results",
                    .previous_fitting_branch => "But that branch results",
                    .previous_fitting_branches => "But those branches result",
                }),
                D.bytes("in:"),
            },
            types.expected_snapshot,
            disagreement_hints,
        );
    }

    /// Build a report for if branch type mismatch
    fn buildIfBranchReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.IfBranchContext) Allocator.Error!Report {
        return self.buildBranchReport(types, actual_region, ctx.branch_index, ctx.compared_with, "if", &.{});
    }

    /// Build a report for match pattern type mismatch
    fn buildMatchPatternReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.MatchPatternContext) Allocator.Error!Report {
        const branch_index = ctx.branch_index + 1;
        if (branch_index == 1) {
            const title_parts: []const Doc =
                if (ctx.num_patterns == 1)
                    &.{
                        D.bytes("The first pattern in this"),
                        D.bytes("match").withAnnotation(.inline_code),
                        D.bytes("is incompatible."),
                    }
                else
                    &.{
                        D.bytes("This pattern in this"),
                        D.bytes("match").withAnnotation(.inline_code),
                        D.bytes("is incompatible."),
                    };
            const actual_parts: []const Doc =
                if (ctx.num_patterns == 1)
                    &.{D.bytes("The first pattern is trying to match:")}
                else
                    &.{D.bytes("This pattern is trying to match:")};
            // The pattern is the `actual` side; the scrutinee is the `expected` side.
            self.record_pattern_hint = .{ .pattern = types.actual_snapshot, .value = types.expected_snapshot };
            return try self.makeMismatchReport(
                ProblemRegion{ .focused = .{
                    .outer = self.can_ir.store.getExprRegion(ctx.match_expr),
                    .highlight = actual_region,
                } },
                title_parts,
                actual_parts,
                types.actual_snapshot,
                &.{
                    D.bytes("But the value being matched on has the type:"),
                },
                types.expected_snapshot,
                &.{
                    &.{
                        D.bytes("These can never match! Either the pattern or expression has a problem."),
                    },
                },
            );
        } else {
            const title_parts: []const Doc =
                if (ctx.num_patterns == 1)
                    &.{
                        D.bytes("The"),
                        D.num_ord(branch_index),
                        D.bytes("branch of this"),
                        D.bytes("match").withAnnotation(.inline_code),
                        D.bytes("does not match the previous ones."),
                    }
                else
                    &.{
                        D.bytes("This pattern in the "),
                        D.num_ord(branch_index),
                        D.bytes("branch of this"),
                        D.bytes("match").withAnnotation(.inline_code),
                        D.bytes("does not match the previous ones."),
                    };
            const actual_parts: []const Doc =
                if (ctx.num_patterns == 1)
                    &.{
                        D.bytes("This"),
                        D.num_ord(branch_index),
                        D.bytes("branch is trying to match:"),
                    }
                else
                    &.{
                        D.bytes("This pattern is trying to match:"),
                    };
            // The pattern is the `actual` side; the scrutinee is the `expected` side.
            self.record_pattern_hint = .{ .pattern = types.actual_snapshot, .value = types.expected_snapshot };
            return try self.makeMismatchReport(
                ProblemRegion{ .focused = .{
                    .outer = self.can_ir.store.getExprRegion(ctx.match_expr),
                    .highlight = actual_region,
                } },
                title_parts,
                actual_parts,
                types.actual_snapshot,
                &.{
                    D.bytes("But the value being matched on has the type:"),
                },
                types.expected_snapshot,
                &.{
                    &.{
                        D.bytes("These can never match! Either the pattern or expression has a problem."),
                    },
                },
            );
        }
    }

    /// Build a report for match branch type mismatch
    fn buildMatchBranchReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.MatchBranchContext) Allocator.Error!Report {
        return self.buildBranchReport(types, actual_region, ctx.branch_index, ctx.compared_with, "match", &.{
            &.{
                D.bytes("All branches in a"),
                D.bytes("match").withAnnotation(.inline_code),
                D.bytes("must have compatible types."),
            },
            &.{
                D.bytes("Note:").withAnnotation(.underline),
                D.bytes("You can wrap branch values in a tag to make them compatible."),
            },
            &.{
                D.bytes("To learn about tags, see"),
                D.link("https://www.roc-lang.org/tutorial#tags"),
            },
        });
    }

    fn buildMatchAltBinderReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.MatchAltBinderContext) Allocator.Error!Report {
        const branch_index = ctx.branch_index + 1;
        const pattern_index = ctx.pattern_index + 1;
        const first_pattern_index = ctx.first_pattern_index + 1;

        return try self.makeMismatchReport(
            ProblemRegion{ .focused = .{
                .outer = self.can_ir.store.getExprRegion(ctx.match_expr),
                .highlight = actual_region,
            } },
            &.{
                D.bytes("The"),
                D.ident(ctx.binder_ident).withAnnotation(.inline_code),
                D.bytes("binding in the"),
                D.num_ord(pattern_index),
                D.bytes("pattern of the"),
                D.num_ord(branch_index),
                D.bytes("branch of this"),
                D.bytes("match").withAnnotation(.inline_code),
                D.bytes("does not match the same binding in the"),
                D.num_ord(first_pattern_index),
                D.bytes("pattern."),
            },
            &.{
                D.bytes("In the"),
                D.num_ord(pattern_index),
                D.bytes("pattern,"),
                D.ident(ctx.binder_ident).withAnnotation(.inline_code),
                D.bytes("is:"),
            },
            types.actual_snapshot,
            &.{
                D.bytes("But in the"),
                D.num_ord(first_pattern_index),
                D.bytes("pattern,"),
                D.ident(ctx.binder_ident).withAnnotation(.inline_code),
                D.bytes("is:"),
            },
            types.expected_snapshot,
            &.{
                &.{
                    D.bytes("A name shared across"),
                    D.bytes("|").withAnnotation(.inline_code),
                    D.bytes("patterns in the same"),
                    D.bytes("match").withAnnotation(.inline_code),
                    D.bytes("branch must have one compatible type."),
                },
            },
        );
    }

    /// Build a report for list entry type mismatch
    fn buildListEntryReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.ListEntryContext) Allocator.Error!Report {
        const elem_idx = ctx.elem_index;
        const title: []const Doc = if (ctx.list_length == 2)
            &.{D.bytes("The two elements in this list have incompatible types.")}
        else if (elem_idx == 1)
            &.{D.bytes("The first two elements in this list have incompatible types.")}
        else
            &.{
                D.bytes("The"),
                D.num_ord(elem_idx),
                D.bytes("and"),
                D.num_ord(elem_idx + 1),
                D.bytes("elements in this list have incompatible types."),
            };

        return try self.makeMismatchReport(
            .{ .direct = actual_region },
            title,
            &.{
                D.bytes("The"),
                D.num_ord(elem_idx),
                D.bytes("element has this type:"),
            },
            types.expected_snapshot,
            &.{
                D.bytes("However, the"),
                D.num_ord(elem_idx + 1),
                D.bytes("element has this type:"),
            },
            types.actual_snapshot,
            &.{
                &.{D.bytes("All elements in a list must have compatible types.")},
                &.{
                    D.bytes("Note:").withAnnotation(.underline),
                    D.bytes("You can wrap each element in a tag to make them compatible."),
                },
                &.{
                    D.bytes("To learn about tags, see"),
                    D.link("https://www.roc-lang.org/tutorial#tags"),
                },
            },
        );
    }

    /// Build a report for an operand of `and` or `or` that is not a `Bool`,
    /// or an arithmetic operand that can't be a number although the other
    /// operand is a number literal.
    fn buildBinopReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.BinopContext, side: enum { lhs, rhs }) Allocator.Error!Report {
        const side_str = if (side == .lhs) "left" else "right";
        const op_str: []const u8 = switch (ctx.operator) {
            .@"and" => "and",
            .@"or" => "or",
            .plus => "+",
            .minus => "-",
            .times => "*",
            .div => "/",
            .rem => "%",
            .div_trunc => "//",
        };
        switch (ctx.operator) {
            .@"and", .@"or" => return try self.makeBadTypeReport(
                .{ .direct = actual_region },
                &.{D.bytes("I'm having trouble with this bool operation.")},
                &.{
                    D.bytes("Both sides of"),
                    D.bytes(op_str).withAnnotation(.inline_code),
                    D.bytes("must be"),
                    D.bytes("Bool").withAnnotation(.inline_code),
                    D.bytes("values, but the"),
                    D.bytes(side_str),
                    D.bytes("side is:"),
                },
                types.actual_snapshot,
                &.{
                    &.{
                        D.bytes("Note:").withAnnotation(.underline),
                        D.bytes("Roc does not have \"truthiness\". You must convert values to bools yourself."),
                    },
                },
            ),
            .plus, .minus, .times, .div, .rem, .div_trunc => return try self.makeBadTypeReport(
                .{ .direct = actual_region },
                &.{
                    D.bytes("I'm having trouble with this"),
                    D.bytes(op_str).withAnnotation(.binary_operator),
                    D.bytes("operation."),
                },
                &.{
                    D.bytes("The other side of"),
                    D.bytes(op_str).withAnnotation(.binary_operator),
                    D.bytes("is a number, so the"),
                    D.bytes(side_str),
                    D.bytes("side must be a number too, but it is:"),
                },
                types.actual_snapshot,
                &.{},
            ),
        }
    }

    /// Build a report for invalid try operator expression
    fn buildTryOperatorExprReport(self: *Self, types: TypePair, ctx: Context.TryOperatorContext) Allocator.Error!Report {
        return try self.makeBadTypeReport(
            .{ .direct = self.can_ir.store.getExprRegion(ctx.expr) },
            &.{
                D.bytes("The"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("operator expects a"),
                D.bytes("Try").withAnnotation(.inline_code),
                D.bytes("type (a tag union containing ONLY"),
                D.bytes("Ok").withAnnotation(.inline_code),
                D.bytes("and"),
                D.bytes("Err").withAnnotation(.inline_code),
                D.bytes("tags), but I found."),
            },
            &.{D.bytes("This expression has type:")},
            types.actual_snapshot,
            &.{
                &.{
                    D.bytes("Tip:").withAnnotation(.underline),
                    D.bytes("Maybe wrap a value using"),
                    D.bytes("Ok(value)").withAnnotation(.inline_code),
                    D.bytes("or"),
                    D.bytes("Err(value)").withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                },
            },
        );
    }

    /// Build a report for statement value type error
    fn buildStatementValueReport(self: *Self, types: TypePair, actual_region: Region) Allocator.Error!Report {
        return try self.makeBadTypeReport(
            .{ .direct = actual_region },
            &.{D.bytes("This expression produces a value, but it's not being used.")},
            &.{D.bytes("It has the type:")},
            types.actual_snapshot,
            &.{
                &.{
                    D.bytes("Since this expression is used as a statement, it must evaluate to"),
                    D.bytes("{}").withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                },
                &.{
                    D.bytes("If you don't need the value, you can ignore it with"),
                    D.bytes("_ =").withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                },
            },
        );
    }

    /// Build a report for a var update call whose method's result does not
    /// fit the reassignment the call desugars to.
    fn buildVarUpdateCallReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.VarUpdateCallContext) Allocator.Error!Report {
        const var_text = self.can_ir.getIdent(ctx.var_ident);
        const var_name = D.ident(ctx.var_ident).withAnnotation(.inline_code);
        switch (ctx.form) {
            .statement => {
                const meaning = try std.fmt.allocPrint(self.gpa, "{s} = {s}.method(args)", .{ var_text, var_text });
                defer self.gpa.free(meaning);
                const as_value = try std.fmt.allocPrint(self.gpa, "result = {s}->method(args)", .{var_text});
                defer self.gpa.free(as_value);
                return try self.makeMismatchReport(
                    .{ .direct = actual_region },
                    &.{
                        D.bytes("This var update call stores its method's result back in"),
                        var_name,
                        D.bytes(", but the result does not have").withNoPrecedingSpace(),
                        var_name,
                        D.bytes("'s type.").withNoPrecedingSpace(),
                    },
                    &.{D.bytes("The method returns:")},
                    types.actual_snapshot,
                    &.{ D.bytes("But"), var_name, D.bytes("has the type:") },
                    types.expected_snapshot,
                    &.{
                        &.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("Written as a statement, the call means"),
                            D.bytes(meaning).withAnnotation(.inline_code),
                            D.bytes(". If the method returns a pair of a result and the updated value, use the call as a value instead, as in").withNoPrecedingSpace(),
                            D.bytes(as_value).withAnnotation(.inline_code),
                            D.bytes(".").withNoPrecedingSpace(),
                        },
                    },
                );
            },
            .expression => {
                const meaning = try std.fmt.allocPrint(self.gpa, "(result, {s}) = {s}.method(args)", .{ var_text, var_text });
                defer self.gpa.free(meaning);
                return try self.makeMismatchReport(
                    .{ .direct = actual_region },
                    &.{
                        D.bytes("This var update call is used as a value, so its method must return a pair of the call's value and the updated"),
                        var_name,
                        D.bytes(".").withNoPrecedingSpace(),
                    },
                    &.{D.bytes("The method returns:")},
                    types.actual_snapshot,
                    &.{ D.bytes("But it needs to return a pair whose second element has"), var_name, D.bytes("'s type:").withNoPrecedingSpace() },
                    types.expected_snapshot,
                    &.{
                        &.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("Used as a value, the call means"),
                            D.bytes(meaning).withAnnotation(.inline_code),
                            D.bytes(". To store the method's result in").withNoPrecedingSpace(),
                            var_name,
                            D.bytes("instead, write the call as a statement on its own line."),
                        },
                    },
                );
            },
        }
    }

    /// Build a report for early return type mismatch
    fn buildEarlyReturnReport(self: *Self, types: TypePair, actual_region: Region) Allocator.Error!Report {
        return try self.makeMismatchReport(
            .{ .direct = actual_region },
            &.{
                D.bytes("This"),
                D.bytes("return").withAnnotation(.inline_code),
                D.bytes("does not match the function's return type."),
            },
            &.{D.bytes("It has the type:")},
            types.actual_snapshot,
            &.{D.bytes("But the function's return type is:")},
            types.expected_snapshot,
            &.{
                &.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("All"),
                    D.bytes("return").withAnnotation(.inline_code),
                    D.bytes("statements and the final expression in a function must have the same type."),
                },
            },
        );
    }

    /// Build a report for a `?` whose unwrapped value does not match what its position expects
    fn buildTryOperatorValueReport(self: *Self, types: TypePair, ctx: Context.TryOperatorContext) Allocator.Error!Report {
        return try self.makeMismatchReport(
            .{ .direct = self.can_ir.store.getExprRegion(ctx.expr) },
            &.{
                D.bytes("This"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("unwraps to a value whose type doesn't match what is needed here."),
            },
            &.{
                D.bytes("On success, this"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("unwraps to:"),
            },
            types.actual_snapshot,
            &.{D.bytes("But this position needs:")},
            types.expected_snapshot,
            &.{},
        );
    }

    /// Build a report for a `?` whose early return does not match the function body
    fn buildTryOperatorReport(self: *Self, types: TypePair, actual_region: Region, ctx: Context.TryReturnContext) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("This"),
            D.bytes("?").withAnnotation(.inline_code),
            D.bytes("may return early with a type that doesn't match the function body."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, actual_region);
        try report.document.addLineBreak();

        const has_error_payload_type = try self.addTryErrorPayloadType(&report, types);
        if (has_error_payload_type) {
            try D.renderSlice(&.{
                D.bytes("Returning an"),
                D.bytes("Err").withAnnotation(.inline_code),
                D.bytes("with that type only works if the function itself returns a"),
                D.bytes("Try").withAnnotation(.inline_code),
                D.bytes("with a compatible error type, but this function's return type is:"),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("On error, this"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("returns an"),
                D.bytes("Err").withAnnotation(.inline_code),
                D.bytes(", so this function must return a").withNoPrecedingSpace(),
                D.bytes("Try").withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report);
        }
        if (!has_error_payload_type) {
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{D.bytes("But its body evaluates to:")}, self, &report);
        }
        try report.document.addLineBreaks(2);
        const body_type_str = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));
        try report.document.addCodeBlock(body_type_str);
        try report.document.addLineBreaks(2);

        if (ctx.body_tail_try) |tail_try| {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("The function body ends with a"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes(":").withNoPrecedingSpace(),
            }, self, &report);
            try report.document.addLineBreaks(2);
            try self.addSourceHighlightRegion(&report, self.trySuffixOperatorRegion(tail_try));
            try report.document.addLineBreak();
            try D.renderSlice(&.{
                D.bytes("That"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("unwraps the"),
                D.bytes("Try").withAnnotation(.inline_code),
                D.bytes("the body would otherwise return. Removing it may fix this."),
            }, self, &report);
        } else if (ctx.hosted_origin == null) {
            // A host-boundary row's report says how to write the value again
            // instead (`appendHostFixedRowHint`).
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("The error types from all"),
                D.bytes("?").withAnnotation(.inline_code),
                D.bytes("operators and the function body must be compatible, since any of them could be the actual return value."),
            }, self, &report);
        }

        return report;
    }

    /// The region to highlight for a `?` desugared into `expr_idx`: just the
    /// `?` itself when the expression's source ends with it (the suffix form),
    /// and the whole expression otherwise (the `lhs ? handler` form).
    fn trySuffixOperatorRegion(self: *const Self, expr_idx: CIR.Expr.Idx) Region {
        const region = self.can_ir.store.getExprRegion(expr_idx);
        const region_source = self.source[region.start.offset..region.end.offset];
        if (region_source.len > 0 and region_source[region_source.len - 1] == '?') {
            return Region{
                .start = .{ .offset = region.end.offset - 1 },
                .end = region.end,
            };
        }
        return region;
    }

    /// Describe the `Err` a `?` returns early with, showing its payload type
    /// as a code block when that type is known. Reports whether it was.
    ///
    /// The error slot can still be unresolved when the mismatch is found: a
    /// `?` on a call whose dispatch settles only once the enclosing function's
    /// own type is known. Naming a bare type variable there would read as a
    /// type called `err`, so the payload is described without one.
    fn addTryErrorPayloadType(self: *Self, report: *Report, types: TypePair) Allocator.Error!bool {
        const content = self.snapshots.?.getContentUnwrapAlias(types.actual_snapshot);
        if (content != .structure or content.structure != .nominal_type) return false;
        const snapshot_args = self.snapshots.?.sliceVars(content.structure.nominal_type.vars);
        if (snapshot_args.len == 0) return false;
        const err_snapshot = snapshot_args[snapshot_args.len - 1];
        // An unconstrained payload says nothing, and an erroneous one already
        // has its own report.
        switch (self.snapshots.?.getContent(err_snapshot)) {
            .flex, .err => return false,
            .rigid, .alias, .structure, .recursive => {},
        }
        const err_type = try self.getFormattedString(err_snapshot);

        try D.renderSlice(&.{
            D.bytes("If this"),
            D.bytes("Try").withAnnotation(.inline_code),
            D.bytes("is an"),
            D.bytes("Err").withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("then the"),
            D.bytes("?").withAnnotation(.inline_code),
            D.bytes("after it immediately returns an"),
            D.bytes("Err").withAnnotation(.inline_code),
            D.bytes("whose payload has this type:"),
        }, self, report);
        try report.document.addLineBreaks(2);
        const err_type_str = try report.addOwnedString(err_type);
        try report.document.addCodeBlock(err_type_str);
        try report.document.addLineBreaks(2);
        return true;
    }

    /// Build a report for a call whose callee is not a function
    fn buildFnCallNonFunction(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        ctx: Context.FnCallNonFunctionContext,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Not A Function", "", .runtime_error, .source);
        errdefer report.deinit();
        if (ctx.fn_name) |fn_name| {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.ident(fn_name).withAnnotation(.inline_code),
                D.bytes("value is not a function, but it was given"),
                D.num(ctx.actual_args),
                D.bytes(pluralize(ctx.actual_args, "argument", "arguments")),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This value is not a function, but it was given"),
                D.num(ctx.actual_args),
                D.bytes(pluralize(ctx.actual_args, "argument", "arguments")),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        }

        try self.addSourceHighlightRegion(&report, actual_region);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("It has the type:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        const expected_type_str = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));
        try report.document.addCodeBlock(expected_type_str);

        return report;
    }

    /// Build a report for function argument type mismatch
    fn buildIncompatibleFnCallArity(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        ctx: Context.FnCallArityContext,
    ) Allocator.Error!Report {
        const title = blk: {
            if (ctx.expected_args > ctx.actual_args) {
                break :blk "Too Few Args";
            } else if (ctx.expected_args < ctx.actual_args) {
                break :blk "Too Many Args";
            } else {
                std.debug.assert(false);
                break :blk "Wrong Number Of Args";
            }
        };

        var report = try Report.init(self.gpa, title, "", .runtime_error, .source);
        errdefer report.deinit();
        if (ctx.fn_name) |fn_name| {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.ident(fn_name).withAnnotation(.inline_code),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This"),
            }, self, &report, &report.headline);
        }
        try D.renderSliceInto(&.{
            D.bytes(" function expects"),
            D.num(ctx.expected_args),
            D.bytes(pluralize(ctx.expected_args, "argument", "arguments")),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("but it got"),
            D.num(ctx.actual_args),
            D.bytes("instead."),
        }, self, &report, &report.headline);

        // Add region
        try self.addSourceHighlightRegion(&report, actual_region);
        try report.document.addLineBreak();

        if (ctx.fn_name) |fn_name| {
            try D.renderSlice(&.{
                D.bytes("The"),
                D.ident(fn_name).withAnnotation(.inline_code),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("This"),
            }, self, &report);
        }
        try D.renderSlice(&.{
            D.bytes(" function has the type:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        const expected_type_str = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));
        try report.document.addCodeBlock(expected_type_str);

        if (ctx.actual_args < ctx.expected_args) {
            try report.document.addLineBreaks(2);

            try D.renderSlice(&.{
                D.bytes("Are there any missing commas?"),
            }, self, &report);
        }

        return report;
    }

    /// Build a report for function argument type mismatch
    fn buildIncompatibleFnCallArg(
        self: *Self,
        types: TypePair,
        ctx: Context.FnCallArgContext,
    ) Allocator.Error!Report {
        // Extract only the argument types from the function snapshots
        const actual_arg_type = types.actual_snapshot;
        const expected_arg_type = types.expected_snapshot;

        var var_hint: [9]Doc = undefined;
        var var_hints: [1][]const Doc = undefined;
        const hints: []const []const Doc = if (self.sharedVarCallee(ctx.callee_var)) |var_ident| blk: {
            var_hint = varNotGeneralizedHint(var_ident);
            var_hints[0] = &var_hint;
            break :blk &var_hints;
        } else &.{};

        if (ctx.fn_name) |fn_name_ident| {
            return try self.makeMismatchReport(
                .{ .focused = .{
                    .outer = self.can_ir.store.getExprRegion(ctx.call_expr),
                    .highlight = ctx.arg_region,
                } },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.arg_index + 1),
                    D.bytes("argument being passed to this function has the wrong type."),
                },
                &.{D.bytes("This argument has the type:")},
                actual_arg_type,
                &.{
                    D.bytes("But"),
                    D.ident(fn_name_ident).withAnnotation(.inline_code),
                    D.bytes("needs the"),
                    D.num_ord(ctx.arg_index + 1),
                    D.bytes("argument to be:"),
                },
                expected_arg_type,
                hints,
            );
        } else {
            return try self.makeMismatchReport(
                .{ .direct = ctx.arg_region },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.arg_index + 1),
                    D.bytes("argument being passed to this function has the wrong type."),
                },
                &.{D.bytes("This argument has the type:")},
                actual_arg_type,
                &.{
                    D.bytes("But the function needs the"),
                    D.num_ord(ctx.arg_index + 1),
                    D.bytes("argument to be:"),
                },
                expected_arg_type,
                hints,
            );
        }
    }

    /// The name of the mutable variable a call's callee reads, when the
    /// program reads it more than once: its uses share its one type, so
    /// another use may be what gave this call's parameter the type it has.
    fn sharedVarCallee(self: *Self, callee_var: ?CIR.Pattern.Idx) ?Ident.Idx {
        const binder = callee_var orelse return null;
        if (!var_uses.hasSeveralReads(&self.can_ir.store, binder)) return null;
        return self.can_ir.store.patternView(binder).var_assign.get(.ident);
    }

    /// Why every use of the mutable variable `ident` shares one type.
    fn varNotGeneralizedHint(ident: Ident.Idx) [9]Doc {
        return .{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.ident(ident).withAnnotation(.inline_code),
            D.bytes("is a mutable variable, and a mutable variable is never generalized, even when it holds a function, so every use of"),
            D.ident(ident).withAnnotation(.inline_code),
            D.bytes("shares one type. If it doesn't need to be reassigned, defining it without"),
            D.bytes("var").withAnnotation(.inline_code),
            D.bytes("(and without the"),
            D.bytes("$").withAnnotation(.inline_code),
            D.bytes("in its name) gives each use its own type."),
        };
    }

    /// Build a report for two operands of one call whose types conflict with
    /// each other under the called function's declared type.
    fn buildFnCallArgsConflict(
        self: *Self,
        types: TypePair,
        ctx: Context.FnCallArgsConflictContext,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();

        // Each operand is named by at most two fragments.
        var first_buf: [2]Doc = undefined;
        const first: []const Doc = switch (ctx.first) {
            .receiver => blk: {
                first_buf[0] = D.bytes("value this method is called on");
                break :blk first_buf[0..1];
            },
            .arg => |index| blk: {
                first_buf = .{ D.num_ord(index + 1), D.bytes("argument") };
                break :blk first_buf[0..2];
            },
        };
        const second = [_]Doc{ D.num_ord(ctx.second_arg_index + 1), D.bytes("argument") };

        var docs = Doc.ArrayList.init(self.gpa);
        defer docs.deinit();

        try docs.append(D.bytes("The"));
        switch (ctx.first) {
            .receiver => {
                try docs.appendSlice(first);
                try docs.append(D.bytes("and the"));
                try docs.appendSlice(&second);
            },
            .arg => |index| try docs.appendSlice(&.{
                D.num_ord(index + 1),
                D.bytes("and"),
                D.num_ord(ctx.second_arg_index + 1),
                D.bytes("arguments"),
            }),
        }
        if (ctx.fn_name) |fn_name| {
            try docs.appendSlice(&.{
                D.bytes("of this call to"),
                D.ident(fn_name).withAnnotation(.inline_code),
            });
        } else {
            try docs.append(D.bytes("of this call"));
        }
        try docs.append(D.bytes("have types that conflict with each other."));
        try D.renderSliceInto(docs.items, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, ctx.first_region);
        try report.document.addLineBreak();
        docs.clearRetainingCapacity();
        try docs.append(D.bytes("The"));
        try docs.appendSlice(first);
        try docs.append(D.bytes("has the type:"));
        try D.renderSlice(docs.items, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(types.expected_snapshot)));
        try report.document.addLineBreaks(2);

        try self.addSourceHighlightRegion(&report, ctx.second_region);
        try report.document.addLineBreak();
        docs.clearRetainingCapacity();
        try docs.append(D.bytes("But the"));
        try docs.appendSlice(&second);
        try docs.append(D.bytes("has the type:"));
        try D.renderSlice(docs.items, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(types.actual_snapshot)));
        try report.document.addLineBreaks(2);

        if (ctx.fn_name) |fn_name| {
            try D.renderSlice(&.{
                D.bytes("Each fits the type of"),
                D.ident(fn_name).withAnnotation(.inline_code),
                D.bytes("by itself, but that type needs them to agree with each other:"),
            }, self, &report);
        } else {
            try D.renderSlice(&.{D.bytes("Each fits the function's type by itself, but that type needs them to agree with each other:")}, self, &report);
        }
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(ctx.fn_type)));

        return report;
    }

    /// Build a report for incompatible match branches
    fn buildInvalidNominalTag(
        self: *Self,
        types: TypePair,
        actual_region: Region,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Invalid Nominal Tag", "I'm having trouble with this nominal tag.", .runtime_error, .source);
        errdefer report.deinit();

        // Create actual tag str
        const actual_content = self.snapshots.?.getContentUnwrapAlias(types.actual_snapshot);
        std.debug.assert(actual_content == .structure);
        std.debug.assert(actual_content.structure == .tag_union);
        std.debug.assert(actual_content.structure.tag_union.tags.len() == 1);
        const actual_tag = self.snapshots.?.tags.get(actual_content.structure.tag_union.tags.start);
        const actual_tag_str = try report.addOwnedString(snapshot.Store.getFormattedTagString(actual_tag));

        // The context describes the constructor syntax the user wrote, not the
        // shape of the nominal's declared backing. In particular, tag syntax
        // can mismatch a value-, record-, tuple-, or empty-tag-backed nominal.
        const expected_content = self.snapshots.?.getContentUnwrapAlias(types.expected_snapshot);
        const expected_tag_union = if (expected_content == .structure and expected_content.structure == .tag_union)
            expected_content.structure.tag_union
        else
            null;

        try self.addSourceRegionOf(&report.document, actual_region, .error_highlight);
        try report.document.addLineBreak();

        // Show the invalid tag
        try report.document.addText("The tag is:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(actual_tag_str);
        try report.document.addLineBreaks(2);

        // Show the expected tags when the nominal wraps a non-empty tag union.
        // Otherwise, explain the backing shape mismatch directly.
        if (expected_tag_union) |tag_union| {
            if (tag_union.tags.len() == 1) {
                const expected_tag = self.snapshots.?.tags.get(tag_union.tags.start);
                const expected_tag_str = try report.addOwnedString(snapshot.Store.getFormattedTagString(expected_tag));

                try report.document.addText("But the nominal type needs it to be:");
                try report.document.addLineBreaks(2);
                try report.document.addCodeBlock(expected_tag_str);
                return report;
            }

            const expected_type = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));

            try report.document.addText("But the nominal type needs it to be one of:");
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(expected_type);

            // Check if there's a tag with the same name in the list of possible tags

            var iter = tag_union.tags.iterIndices();
            while (iter.next()) |tag_index| {
                const cur_expected_tag = self.snapshots.?.tags.get(tag_index);

                if (actual_tag.name.eql(cur_expected_tag.name)) {
                    const cur_expected_tag_str = try report.addOwnedString(snapshot.Store.getFormattedTagString(cur_expected_tag));

                    try report.document.addLineBreaks(2);
                    try report.document.addAnnotated("Hint:", .emphasized);
                    try report.document.addReflowingText(" The nominal type has a tag with the same name, but different args:");
                    try report.document.addLineBreak();
                    try report.document.addCodeBlock(cur_expected_tag_str);

                    break;
                }
            }

            return report;
        }

        const expected_type = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));
        try report.document.addText("But the nominal type wraps:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(expected_type);

        return report;
    }

    /// Build a report for a nominal type whose wrapped record, tuple, or value
    /// does not match what the nominal type expects.
    fn buildInvalidNominalBacking(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        title: []const u8,
        headline: []const u8,
        found_intro: []const u8,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, title, headline, .runtime_error, .source);
        errdefer report.deinit();

        try self.addSourceRegionOf(&report.document, actual_region, .error_highlight);
        try report.document.addLineBreak();

        const actual_type = try report.addOwnedString(try self.getFormattedString(types.actual_snapshot));
        const expected_type = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));

        try report.document.addText(found_intro);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(actual_type);
        try report.document.addLineBreaks(2);

        try report.document.addText("But the nominal type expects:");
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(expected_type);

        return report;
    }

    fn buildIncompatibleFnArgsBoundVar(
        self: *Self,
        types: TypePair,
        ctx: Context.FnArgsBoundVarContext,
    ) Allocator.Error!Report {
        // expected = first argument, actual = second argument
        if (ctx.fn_name) |fn_name_ident| {
            return try self.makeMismatchReport(
                .{ .direct = ctx.second_arg_region },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.first_arg_index + 1),
                    D.bytes("and"),
                    D.num_ord(ctx.second_arg_index + 1),
                    D.bytes("arguments to"),
                    D.ident(fn_name_ident).withAnnotation(.inline_code),
                    D.bytes("must have compatible types, but they are incompatible in this call."),
                },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.first_arg_index + 1),
                    D.bytes("argument has the type:"),
                },
                types.expected_snapshot,
                &.{
                    D.bytes("But the"),
                    D.num_ord(ctx.second_arg_index + 1),
                    D.bytes("argument has the type:"),
                },
                types.actual_snapshot,
                &.{
                    &.{
                        D.ident(fn_name_ident).withAnnotation(.inline_code),
                        D.bytes("needs these arguments to have compatible types."),
                    },
                },
            );
        } else {
            return try self.makeMismatchReport(
                .{ .direct = ctx.second_arg_region },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.first_arg_index + 1),
                    D.bytes("and"),
                    D.num_ord(ctx.second_arg_index + 1),
                    D.bytes("arguments to this function must have compatible types, but they are incompatible in this call."),
                },
                &.{
                    D.bytes("The"),
                    D.num_ord(ctx.first_arg_index + 1),
                    D.bytes("argument has the type:"),
                },
                types.expected_snapshot,
                &.{
                    D.bytes("But the"),
                    D.num_ord(ctx.second_arg_index + 1),
                    D.bytes("argument has the type:"),
                },
                types.actual_snapshot,
                &.{
                    &.{D.bytes("This function needs these arguments to have compatible types.")},
                },
            );
        }
    }

    // annotation problems //

    /// Build a report for "number does not fit in type" diagnostic
    fn buildTypeApplyArityMismatchReport(
        self: *Self,
        data: TypeApplyArityMismatch,
    ) Allocator.Error!Report {
        const title = blk: {
            if (data.num_expected_args > data.num_actual_args) {
                break :blk "Too Few Args";
            } else if (data.num_expected_args < data.num_actual_args) {
                break :blk "Too Many Args";
            } else {
                break :blk "Wrong Number Of Args";
            }
        };
        // Look up display name in import mapping (handles auto-imported builtin types)
        // If the type_name is in the mapping (e.g., "Builtin.Bool"), use the mapped display name ("Bool")
        // Otherwise, use the identifier as-is
        const type_name_ident = if (self.import_mapping.get(data.type_name)) |display_ident|
            display_ident
        else
            data.type_name;

        var report = try Report.init(self.gpa, title, "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The type"),
            D.ident(type_name_ident).withAnnotation(.type_variable),
            D.bytes("expects"),
            D.num(data.num_expected_args),
            D.bytes(pluralize(data.num_expected_args, "argument,", "arguments,")),
            D.bytes("but got"),
            D.num(data.num_actual_args),
            D.bytes("instead."),
        }, self, &report, &report.headline);

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);

        return report;
    }

    /// Build a report for when a type alias references itself recursively
    fn buildRecursiveAliasReport(
        self: *Self,
        data: RecursiveAlias,
    ) Allocator.Error!Report {
        // Look up display name in import mapping (handles auto-imported builtin types)
        const type_name_ident = if (self.import_mapping.get(data.type_name)) |display_ident|
            display_ident
        else
            data.type_name;

        var report = try Report.init(self.gpa, "Recursive Alias", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The type alias"),
            D.ident(type_name_ident).withAnnotation(.type_variable),
            D.bytes("references itself, which is not allowed."),
        }, self, &report, &report.headline);

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Type aliases cannot be recursive. If you need a recursive type, use a nominal type"),
            D.bytes(":=").withAnnotation(.inline_code),
            D.bytes("instead of an alias"),
            D.bytes(":").withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report);

        return report;
    }

    /// Build a report for when alias syntax is used in a where clause
    /// This syntax was used for abilities which have been removed
    fn buildNotAWhereAliasReport(
        self: *Self,
        data: NotAWhereAlias,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Not a Where Alias", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("A where clause can only name a where alias, but"),
            D.ident(data.name).withAnnotation(.type_variable),
            D.bytes("is a type."),
        }, self, &report, &report.headline);

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("A where alias names a set of method constraints, declared like"),
            D.bytes("a.Sortable : where [a.order_relative_to : a -> [Before, Same, After]]").withAnnotation(.inline_code),
            D.bytes("and written in a where clause as"),
            D.bytes("where [a.Sortable]").withAnnotation(.inline_code),
        }, self, &report);

        return report;
    }

    fn buildWhereAliasInTypePositionReport(
        self: *Self,
        data: WhereAliasInTypePosition,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Where Alias Used as a Type", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.ident(data.name).withAnnotation(.type_variable),
            D.bytes("is a where alias, not a type."),
        }, self, &report, &report.headline);

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("A where alias names a set of method constraints, so it constrains a type variable in a"),
            D.bytes("where").withAnnotation(.inline_code),
            D.bytes("clause rather than standing in for a type of its own."),
        }, self, &report);

        return report;
    }

    fn buildRecursiveWhereAliasReport(
        self: *Self,
        data: RecursiveWhereAlias,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Recursive Where Alias", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The where alias"),
            D.ident(data.name).withAnnotation(.type_variable),
            D.bytes("names itself."),
        }, self, &report, &report.headline);

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("A where alias is expanded where it is used, so it cannot reach itself, directly or through other where aliases."),
        }, self, &report);

        return report;
    }

    /// Build a report for a where constraint whose receiver is not owned by this annotation.
    fn buildRedundantOpenTagUnionReport(self: *Self, data: RedundantOpenTagUnion) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Redundant Open Tag Union", "This tag union has an explicit `..`, but it is already implicitly open.", .warning, .source);
        errdefer report.deinit();

        try self.addSourceWarningRegion(&report, data.region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Tag unions in output positions, like the return type of a function, are automatically open. Remove the"),
            D.bytes("..").withAnnotation(.inline_code),
            D.bytes("or bind it to a named type variable like"),
            D.bytes("..others").withAnnotation(.inline_code),
            D.bytes("if you want to refer to the extension elsewhere."),
        }, self, &report);
        return report;
    }

    fn buildWhereClauseReceiverNotIntroducedReport(
        self: *Self,
        data: WhereClauseReceiverNotIntroduced,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Unbound Where Receiver", "", .runtime_error, .source);
        errdefer report.deinit();
        const requirement_name, const requirement_kind = switch (data.requirement) {
            .method => |method_name| .{ D.ident(method_name).withAnnotation(.symbol), D.bytes("method to it.") },
            .where_alias => |alias_name| .{ D.ident(alias_name).withAnnotation(.inline_code), D.bytes("requirements to it.") },
        };
        try D.renderSliceInto(&.{
            D.bytes("The type variable"),
            D.ident(data.type_var_name).withAnnotation(.inline_code),
            D.bytes("is not introduced by this annotation's type or a connected method constraint, so this where clause cannot add the"),
            requirement_name,
            requirement_kind,
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("A where clause receiver must be introduced by the annotation's type, or by the method type of a receiver that is already connected to the annotation. Connect"),
            D.ident(data.type_var_name).withAnnotation(.inline_code),
            D.bytes("to the annotation, or remove this constraint."),
        }, self, &report);

        return report;
    }

    fn buildWhereRequirementNotFunctionReport(
        self: *Self,
        data: WhereRequirementNotFunction,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Where Requirement Not A Function", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("This"),
            D.bytes("where").withAnnotation(.inline_code),
            D.bytes("clause requires a"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("method whose type is not a function."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("A"),
            D.bytes("where").withAnnotation(.inline_code),
            D.bytes("clause can only require methods, and a method is a function. To require a method that takes no arguments, give it a type like"),
            D.bytes("() -> a").withAnnotation(.inline_code),
            D.bytes("instead."),
        }, self, &report);

        return report;
    }

    // static dispatch //

    /// Headline for a failed obligation that a use of an annotated value
    /// created from its `where` clause: the violation is at that use.
    fn renderOwnedObligationMissingMethodHeadline(
        self: *Self,
        report: *Report,
        method_name: Ident.Idx,
    ) Allocator.Error!void {
        try D.renderSliceInto(&.{
            D.bytes("A"),
            D.bytes("where").withAnnotation(.inline_code),
            D.bytes("clause requires the"),
            D.ident(method_name).withAnnotation(.inline_code),
            D.bytes("method here, but the type being used doesn't have that method."),
        }, self, report, &report.headline);
    }

    fn renderCopiedObligationMissingMethodHeadline(
        self: *Self,
        report: *Report,
        method_name: Ident.Idx,
    ) Allocator.Error!void {
        try D.renderSliceInto(&.{
            D.bytes("This use needs the"),
            D.ident(method_name).withAnnotation(.inline_code),
            D.bytes("method, but the type being used doesn't have that method."),
        }, self, report, &report.headline);
    }

    /// Highlight where a static dispatch constraint failed: at the expression
    /// that owns the failed obligation when there is one, and otherwise at the
    /// constraint's own provenance.
    fn addConstraintFailureHighlight(
        self: *Self,
        report: *Report,
        owner_region: ?Region,
        fn_region: Region,
    ) Allocator.Error!void {
        const region: Region = owner_region orelse fn_region;
        try self.addSourceRegionOf(&report.document, region, .error_highlight);
        try report.document.addLineBreak();
    }

    /// Build a report for when a type is not nominal, but you're trying to
    /// static dispatch on it
    fn buildStaticDispatchDispatcherNotNominal(
        self: *Self,
        data: DispatcherNotNominal,
    ) Allocator.Error!Report {
        if (try self.buildLiteralMismatchReport(data.origin, .{
            .dispatcher_var = data.dispatcher_var,
            .dispatcher_region = data.dispatcher_region,
            .dispatcher_snapshot = data.dispatcher_snapshot,
            .num_literal = data.num_literal,
            .string_literal_region = data.string_literal_region,
            .copied = data.copied,
        })) |report| return report;

        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();
        if (data.owner_region != null and data.origin == .where_clause) {
            try self.renderOwnedObligationMissingMethodHeadline(&report, data.method_name);
        } else if (data.copied != null) {
            try self.renderCopiedObligationMissingMethodHeadline(&report, data.method_name);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method is being called on a value whose type doesn't have that method."),
            }, self, &report, &report.headline);
        }

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        try D.renderSlice(&.{
            D.bytes("The value's type, which does not have a method named "),
            D.ident(data.method_name).withAnnotation(.inline_code).withNoPrecedingSpace(),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("is:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        if (data.copied) |copied| try self.addCopiedRequirementNotes(&report, copied);

        return report;
    }

    /// Whether this failed dispatch is the `iter` call of a plain `for` loop
    /// whose operand is a `Stream`, which only `for!` can consume.
    fn isPlainForLoopOverStream(self: *Self, data: DispatcherDoesNotImplMethod) bool {
        const types_store = &self.module_env.types;
        const failed_fn = types_store.resolveVar(data.fn_var).var_;
        for (self.module_env.for_loop_dispatch_plans.items()) |plan| {
            if (!types_store.callableHasRoot(@fromBackingInt(@intCast(plan.iter_fn_var)), failed_fn)) continue;
            const nominal = types_store.resolveVar(data.dispatcher_var).desc.content.unwrapNominalType() orelse return false;
            return nominal.ident.ident_idx.eql(self.module_env.idents.builtin_stream);
        }
        return false;
    }

    /// Build a report for when a type doesn't have the expected static dispatch
    /// method
    fn buildStaticDispatchDispatcherDoesNotImplMethod(
        self: *Self,
        data: DispatcherDoesNotImplMethod,
    ) Allocator.Error!Report {
        if (data.origin.literalKind() != null) {
            if (try self.buildLiteralMismatchReport(data.origin, .{
                .dispatcher_var = data.dispatcher_var,
                .dispatcher_region = data.dispatcher_region,
                .dispatcher_snapshot = data.dispatcher_snapshot,
                .num_literal = data.num_literal,
                .string_literal_region = data.string_literal_region,
                .copied = data.copied,
            })) |report| return report;
        } else if (data.annotated_row) |annotated_row| {
            return self.buildAnnotatedRowMissingMethod(data, annotated_row);
        }

        var report = try self.buildStaticDispatchMissingMethod(data);
        errdefer report.deinit();
        if (data.copied) |copied| try self.addCopiedRequirementNotes(&report, copied);
        return report;
    }

    /// A method called on a record or tag union whose row ends in a row
    /// variable an annotation names, whose `where` clause does not require it:
    /// a caller can pass any type with these fields or tags, which need not
    /// have the method.
    fn buildAnnotatedRowMissingMethod(
        self: *Self,
        data: DispatcherDoesNotImplMethod,
        annotated_row: DispatcherDoesNotImplMethod.AnnotatedRow,
    ) Allocator.Error!Report {
        const is_eq = data.method_name.eql(self.can_ir.idents.is_eq);
        const is_hash = data.method_name.eql(self.can_ir.idents.to_hash);
        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();
        const row_kind_text = switch (annotated_row.kind) {
            .tag_union => "a tag union with",
            .record => "a record with",
        };
        const ext_text = if (annotated_row.row_name) |name| blk: {
            const text = try std.fmt.allocPrint(self.gpa, "..{s}", .{self.can_ir.getIdentText(name)});
            defer self.gpa.free(text);
            break :blk try report.addOwnedString(text);
        } else "..";
        if (is_eq or is_hash) {
            try D.renderSliceInto(&.{
                D.bytes(if (is_eq)
                    "This equality check can't compare these values, because their type is"
                else
                    "These values can't be hashed, because their type is"),
                D.bytes(row_kind_text),
                D.bytes(ext_text).withAnnotation(.inline_code),
                D.bytes("in it."),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method can't be called on this value, because its type is"),
                D.bytes(row_kind_text),
                D.bytes(ext_text).withAnnotation(.inline_code),
                D.bytes("in it."),
            }, self, &report, &report.headline);
        }

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        const value_str = try report.addOwnedString(try self.getFormattedString(annotated_row.value_snapshot));
        try D.renderSlice(&.{
            D.bytes("The value's type is:"),
        }, self, &report);
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        try report.document.addCodeBlock(value_str);
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        const others = switch (annotated_row.kind) {
            .tag_union => "means a caller can pass any type that has these tags, such as a nominal type, and it doesn't necessarily have",
            .record => "means a caller can pass any type that has these fields, such as a nominal type, and it doesn't necessarily have",
        };
        try D.renderSlice(&.{
            D.bytes("The"),
            D.bytes(ext_text).withAnnotation(.inline_code),
            D.bytes(others),
            D.bytes(switch (self.can_ir.getIdentText(data.method_name)[0]) {
                'a', 'e', 'i', 'o', 'u' => "an",
                else => "a",
            }),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("method."),
        }, self, &report);
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        const var_name = if (annotated_row.row_name) |name| self.can_ir.getIdentText(name) else "others";
        const where_text: ?[]const u8 = if (is_eq or is_hash) blk: {
            const text = if (is_eq)
                try std.fmt.allocPrint(self.gpa, "where [{s}.is_eq : {s}, {s} -> Bool]", .{ var_name, var_name, var_name })
            else
                try std.fmt.allocPrint(self.gpa, "where [{s}.to_hash : {s}, Hasher -> Hasher]", .{ var_name, var_name });
            defer self.gpa.free(text);
            break :blk try report.addOwnedString(text);
        } else null;
        const where_word = D.bytes("where").withAnnotation(.inline_code);
        if (annotated_row.row_name != null) {
            const lead = [_]Doc{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("Require"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("on"),
                D.bytes(var_name).withAnnotation(.inline_code),
            };
            if (where_text != null) {
                try D.renderSlice(&(lead ++ [_]Doc{D.bytes("by adding this to the type annotation:")}), self, &report);
            } else {
                try D.renderSlice(&(lead ++ [_]Doc{ D.bytes("in the type annotation's"), where_word, D.bytes("clause.") }), self, &report);
            }
        } else {
            const lead = [_]Doc{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("Give the"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes("a name in the type annotation (for example"),
                D.bytes("..others").withAnnotation(.inline_code),
                D.bytes(") and require").withNoPrecedingSpace(),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("on it"),
            };
            if (where_text != null) {
                try D.renderSlice(&(lead ++ [_]Doc{D.bytes("by adding this to the annotation:")}), self, &report);
            } else {
                try D.renderSlice(&(lead ++ [_]Doc{ D.bytes("in its"), where_word, D.bytes("clause.") }), self, &report);
            }
        }
        if (where_text) |text| {
            try report.document.addLineBreak();
            try report.document.addLineBreak();
            try report.document.addCodeBlock(text);
        }
        return report;
    }

    /// What a report of a failed requirement that a use copied out of another
    /// definition's type adds after its own explanation: the code in that
    /// definition that needs the requirement, and the uses of one method that
    /// the definition's type made one requirement when they relate its types.
    fn addCopiedRequirementNotes(self: *Self, report: *Report, copied: CopiedRequirement) Allocator.Error!void {
        const region = copied.requirement_region orelse return self.addSharedMethodNote(report, copied, .after_text);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("This use needs that because of this code in the definition it uses:"),
        }, self, report);
        try report.document.addLineBreak();
        try self.addSourceHighlightRegion(report, region);
        try self.addSharedMethodNote(report, copied, .after_source);
    }

    /// The uses of one method that the definition's type made one
    /// requirement, when they relate the failed requirement's types. A
    /// source highlight already ends with a blank line.
    fn addSharedMethodNote(
        self: *Self,
        report: *Report,
        copied: CopiedRequirement,
        comptime follows: enum { after_text, after_source },
    ) Allocator.Error!void {
        const shared = copied.shared_method orelse return;
        switch (follows) {
            .after_text => try report.document.addLineBreaks(2),
            .after_source => try report.document.addLineBreak(),
        }
        try D.renderSlice(&.{
            D.bytes("These"),
            D.ident(shared.method_name).withAnnotation(.inline_code),
            D.bytes("calls share one"),
            D.ident(shared.method_name).withAnnotation(.inline_code),
            D.bytes("type, because the type of the value they are called on is not known where they are:"),
        }, self, report);
        try report.document.addLineBreak();
        try self.addSourceHighlightRegion(report, shared.first_region);
        try report.document.addLineBreak();
        try self.addSourceHighlightRegion(report, shared.second_region);
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Giving that value a type annotation lets each call have its own type."),
        }, self, report);
    }

    fn buildStaticDispatchMissingMethod(
        self: *Self,
        data: DispatcherDoesNotImplMethod,
    ) Allocator.Error!Report {
        // Check if this method corresponds to an operator (using ident index comparison, not strings)
        const is_from_binop = data.origin == .desugared_binop;
        const mb_operator = self.getOperatorForMethod(data.method_name);

        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();
        if (is_from_binop and mb_operator != null) {
            try D.renderSliceInto(&.{
                D.bytes("The value before this"),
                D.bytes(mb_operator.?).withAnnotation(.binary_operator),
                D.bytes("operator has a type that doesn't have a"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method."),
            }, self, &report, &report.headline);
        } else if (data.owner_region != null and data.origin == .where_clause) {
            try self.renderOwnedObligationMissingMethodHeadline(&report, data.method_name);
        } else if (data.copied != null) {
            try self.renderCopiedObligationMissingMethodHeadline(&report, data.method_name);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method is being called on a value whose type doesn't have that method."),
            }, self, &report, &report.headline);
        }

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        if (data.derive_blocker) |blocker| {
            const blocker_str = try self.addDeriveBlockerExplanation(&report, data.dispatcher_snapshot, data.method_name, blocker, .not_shown);
            switch (blocker.kind) {
                .missing_method => {
                    try report.document.addLineBreaks(2);
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("For this to work,"),
                        D.bytes(blocker_str).withAnnotation(.inline_code),
                        D.bytes("would need to have a method named"),
                        D.ident(data.method_name).withAnnotation(.inline_code),
                        D.bytes("associated with it in its type's declaration."),
                    }, self, &report);
                },
                .function => {},
            }
            return report;
        }

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));
        try D.renderSlice(&.{
            D.bytes("The value's type, which does not have a method named "),
            D.ident(data.method_name).withAnnotation(.inline_code).withNoPrecedingSpace(),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("is:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);

        try report.document.addLineBreaks(2);

        switch (data.dispatcher_type) {
            .nominal => {
                if (is_from_binop) {
                    if (mb_operator) |operator| {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("The"),
                            D.bytes(operator).withAnnotation(.binary_operator),
                            D.bytes("operator calls a method named"),
                            D.ident(data.method_name).withAnnotation(.inline_code),
                            D.bytes("on the value preceding it, passing the value after the operator as the one argument."),
                        }, self, &report);
                    } else {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("For this to work, the type would need to have a method named"),
                            D.ident(data.method_name).withAnnotation(.inline_code),
                            D.bytes("associated with it in the type's declaration."),
                        }, self, &report);
                    }
                } else if (self.isPlainForLoopOverStream(data)) {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("A"),
                        D.bytes("for").withAnnotation(.inline_code),
                        D.bytes("loop can only go through pure iterators. To loop over a"),
                        D.bytes("Stream").withAnnotation(.inline_code),
                        D.bytes(", use").withNoPrecedingSpace(),
                        D.bytes("for!").withAnnotation(.inline_code),
                        D.bytes("instead, which pulls each item with the effectful"),
                        D.bytes("next!").withAnnotation(.inline_code),
                        D.bytes("and so can only be used in an effectful function."),
                    }, self, &report);
                } else {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("For this to work, the type would need to have a method named"),
                        D.ident(data.method_name).withAnnotation(.inline_code),
                        D.bytes("associated with it in the type's declaration."),
                    }, self, &report);
                }
            },
            .rigid => {
                if (is_from_binop) {
                    if (mb_operator) |operator| {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("The"),
                            D.bytes(operator).withAnnotation(.binary_operator),
                            D.bytes("operator requires the type to have a"),
                            D.ident(data.method_name).withAnnotation(.inline_code),
                            D.bytes("method. Did you forget to specify it in the type annotation?"),
                        }, self, &report);
                    } else {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("Did you forget to specify"),
                            D.ident(data.method_name).withAnnotation(.inline_code),
                            D.bytes("in the type annotation?"),
                        }, self, &report);
                    }
                } else {
                    try D.renderSlice(&.{
                        D.bytes("Hint:").withAnnotation(.emphasized),
                        D.bytes("Did you forget to specify"),
                        D.ident(data.method_name).withAnnotation(.inline_code),
                        D.bytes("in the type annotation?"),
                    }, self, &report);
                }
            },
        }

        return report;
    }

    /// Explain that the type `outer_snapshot` derives `method_name` from the
    /// types it contains, and show the contained type that keeps the
    /// derivation from being built. Ends after the code block showing it, and
    /// returns that type's text for a sentence. `outer_code_block` says whether
    /// the report has already shown `outer_snapshot`.
    fn addDeriveBlockerExplanation(
        self: *Self,
        report: *Report,
        outer_snapshot: SnapshotContentIdx,
        method_name: Ident.Idx,
        blocker: DeriveBlocker,
        outer_code_block: enum { shown, not_shown },
    ) Allocator.Error![]const u8 {
        const outer_is_nominal = switch (self.snapshots.?.getContentUnwrapAlias(outer_snapshot)) {
            .structure => |flat| flat == .nominal_type,
            .flex, .rigid, .alias, .recursive, .err => false,
        };
        const outer_str = try report.addOwnedString(try self.getFormattedStringWithoutWhere(outer_snapshot));
        const subject = if (outer_is_nominal)
            D.bytes(outer_str).withAnnotation(.inline_code)
        else
            D.bytes("This type");
        const method_and_combination = [_]D{
            subject,
            D.bytes("gets its"),
            D.ident(method_name).withAnnotation(.inline_code),
            D.bytes("method by combining the"),
            D.ident(method_name).withAnnotation(.inline_code),
            D.bytes("methods of the types it contains, but it contains"),
        };
        switch (blocker.kind) {
            .missing_method => try D.renderSlice(&(method_and_combination ++ [_]D{
                D.bytes("this type, which does not have a method named "),
                D.ident(method_name).withAnnotation(.inline_code).withNoPrecedingSpace(),
                D.bytes(":").withNoPrecedingSpace(),
            }), self, report),
            .function => try D.renderSlice(&(method_and_combination ++ [_]D{
                D.bytes("this function type, and functions can't be"),
                D.bytes(if (method_name.eql(self.can_ir.idents.is_eq)) "compared for equality:" else "hashed:"),
            }), self, report),
        }
        try report.document.addLineBreaks(2);
        // The contained type uses the outer type's names for their shared
        // variables when the reader has seen the outer type.
        const outer_is_named = outer_is_nominal or switch (outer_code_block) {
            .shown => true,
            .not_shown => false,
        };
        if (!outer_is_named) {
            try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(blocker.snapshot)));
            return report.addOwnedString(try self.getFormattedStringWithoutWhere(blocker.snapshot));
        }
        var names = try self.variableNames(outer_snapshot);
        defer names.deinit(self.gpa);
        try report.document.addCodeBlock(try self.addPartString(report, blocker.snapshot, &names, .shown));
        return self.addPartString(report, blocker.snapshot, &names, .omitted);
    }

    /// Build a report for a static dispatch whose receiver's type is a type
    /// variable that never resolved to a concrete type, and that no
    /// instantiation can ever pin down. Methods belong to concrete types, so
    /// the variable has no method for the dispatch to call: it is reported as
    /// a missing method, naming the variable when the program wrote one.
    fn buildStaticDispatchUnresolvedDispatcher(
        self: *Self,
        data: UnresolvedDispatcher,
    ) Allocator.Error!Report {
        // For a desugared operator, the report names the source operator
        // symbol alongside the method it calls (`==` calls `is_eq`, `+` calls
        // `plus`).
        const operator: ?[]const u8 = if (data.is_binop) self.getOperatorForMethod(data.method_name) else null;
        const is_equality = data.is_binop and data.method_name.eql(self.can_ir.idents.is_eq);
        const operator_text: ?[]const u8 = if (is_equality)
            (if (data.binop_negated) "!=" else operator orelse "==")
        else
            operator;

        // When the dispatch is hidden inside a helper, the call site (primary
        // region) and the argument the receiver's type comes from (secondary
        // region) differ, and the report shows both. When they coincide, the
        // dispatch is the call site itself.
        const hidden_argument: ?Region = if (data.secondary_region) |secondary|
            if (secondary.start.offset != data.region.start.offset or
                secondary.end.offset != data.region.end.offset) secondary else null
        else
            null;

        // A variable the program wrote (such as `output` in an annotation)
        // is named; one inference introduced has no name the reader has seen.
        const variable_name: ?Ident.Idx = switch (self.snapshots.?.getContentUnwrapAlias(data.dispatcher_snapshot)) {
            .flex => |flex| flex.name,
            .rigid => |rigid| rigid.name,
            .structure, .alias, .recursive, .err => null,
        };

        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();

        var subject_buffer: [4]Doc = undefined;
        const subject: []const Doc = if (variable_name) |name| blk: {
            subject_buffer[0] = D.bytes(if (operator_text != null) "values of type" else "a value of type");
            subject_buffer[1] = D.ident(name).withAnnotation(.inline_code);
            subject_buffer[2] = D.bytes(",").withNoPrecedingSpace();
            subject_buffer[3] = D.bytes("which never resolved to a concrete type,");
            break :blk subject_buffer[0..4];
        } else blk: {
            subject_buffer[0] = D.bytes(if (operator_text != null)
                "values whose type never resolved to a concrete type,"
            else
                "a value whose type never resolved to a concrete type,");
            break :blk subject_buffer[0..1];
        };

        var headline_buffer: [12]Doc = undefined;
        var headline_len: usize = 0;
        if (operator_text) |text| {
            if (hidden_argument != null) {
                headline_buffer[0] = D.bytes("This call uses the");
                headline_buffer[1] = D.bytes(text).withAnnotation(.inline_code);
                headline_buffer[2] = D.bytes("operator on");
                headline_len = 3;
            } else {
                headline_buffer[0] = D.bytes("This");
                headline_buffer[1] = D.bytes(text).withAnnotation(.inline_code);
                headline_buffer[2] = D.bytes(if (is_equality) "compares" else "operates on");
                headline_len = 3;
            }
        } else if (hidden_argument != null) {
            headline_buffer[0] = D.bytes("This call uses a");
            headline_buffer[1] = D.ident(data.method_name).withAnnotation(.inline_code);
            headline_buffer[2] = D.bytes("method on");
            headline_len = 3;
        } else {
            headline_buffer[0] = D.bytes("This");
            headline_buffer[1] = D.ident(data.method_name).withAnnotation(.inline_code);
            headline_buffer[2] = D.bytes("call is on");
            headline_len = 3;
        }
        for (subject) |doc| {
            headline_buffer[headline_len] = doc;
            headline_len += 1;
        }
        headline_buffer[headline_len] = D.bytes(if (operator_text != null) "so they have no" else "so it has no");
        headline_buffer[headline_len + 1] = D.ident(data.method_name).withAnnotation(.inline_code);
        headline_len += 2;
        if (operator_text) |text| {
            headline_buffer[headline_len] = D.bytes("method for");
            headline_buffer[headline_len + 1] = D.bytes(text).withAnnotation(.inline_code);
            headline_buffer[headline_len + 2] = D.bytes("to call.");
            headline_len += 3;
        } else {
            headline_buffer[headline_len] = D.bytes("method.");
            headline_len += 1;
        }
        try D.renderSliceInto(headline_buffer[0..headline_len], self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        if (hidden_argument) |secondary| {
            if (variable_name) |name| {
                try D.renderSlice(&.{
                    D.ident(name).withAnnotation(.inline_code),
                    D.bytes("comes from this argument:"),
                }, self, &report);
            } else {
                try D.renderSlice(&.{
                    D.bytes("That type comes from this argument:"),
                }, self, &report);
            }
            try report.document.addLineBreak();

            const secondary_info = self.module_env.calcRegionInfo(secondary);
            try self.addSourceRegionTo(&report.document, secondary_info, .error_highlight);
            try report.document.addLineBreak();
        }

        try D.renderSlice(&.{
            D.bytes(if (operator_text != null)
                "Using the values somewhere that requires a specific type, or annotating them, will give them one."
            else
                "Using the value somewhere that requires a specific type, or annotating it, will give it one."),
        }, self, &report);

        return report;
    }

    /// Build a report for an unproductive static-dispatch cycle.
    fn buildStaticDispatchLocalValueMethod(
        self: *Self,
        data: LocalValueMethod,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Method Is a Local Value", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("is a value of the function body around this type, so it can't be called as a method."),
        }, self, &report, &report.headline);

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));

        try self.addSourceRegionOf(&report.document, data.fn_region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("The method is being selected for this type:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("A method of a type declared in a function body must be a function written in the type's declaration, like"),
            D.bytes("|x| ...").withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("or a local function. Write"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("as a function, or declare the type at the top level, where a method can be any function value."),
        }, self, &report);
        return report;
    }

    fn buildStaticDispatchRecursiveDispatch(
        self: *Self,
        data: RecursiveDispatch,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Recursive Dispatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The type requirements for"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("cannot be resolved."),
        }, self, &report, &report.headline);

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));

        try self.addSourceRegionOf(&report.document, data.fn_region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("The method is being selected for this type:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreaks(2);

        if (data.grown_from_snapshot) |grown_from_snapshot| {
            const grown_from_str = try report.addOwnedString(try self.getFormattedString(grown_from_snapshot));
            try D.renderSlice(&.{
                D.bytes("Satisfying this dispatch re-enters"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("with a dispatch state that has grown—in its dispatcher or in the method type it requires—since an earlier step on the same chain, whose dispatcher was:"),
            }, self, &report);
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(grown_from_str);
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("The dispatch state grows on every such step, so the chain can never terminate."),
            }, self, &report);
            try report.document.addLineBreaks(2);
        } else {
            try D.renderSlice(&.{
                D.bytes("Using"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("for this type requires the same method again, before all of its type requirements have been determined."),
            }, self, &report);
            try report.document.addLineBreaks(2);
        }

        try D.renderSlice(&.{
            D.bytes("Recursive function calls are allowed. This error is about a cycle in the type requirements, before the function can run."),
        }, self, &report);
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Check the argument, result, and additional method requirements of"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("to find which requirement leads back to this call."),
        }, self, &report);

        return report;
    }

    /// A literal whose `from_*` conversion failed, whatever kind of type the
    /// literal was used as.
    const LiteralMismatch = struct {
        dispatcher_var: Var,
        dispatcher_region: Region,
        dispatcher_snapshot: SnapshotContentIdx,
        num_literal: ?types_mod.NumeralInfo,
        string_literal_region: ?Region,
        copied: ?CopiedRequirement = null,
    };

    /// Report a literal used where a type lacking its `from_*` conversion
    /// method is expected, in terms of the literal rather than the conversion
    /// method it implicitly calls. Null when the failure is not a literal's
    /// conversion, or is a suffixed number literal's: the suffix names the
    /// type, so the missing method is reported on that type.
    fn buildLiteralMismatchReport(
        self: *Self,
        origin: types_mod.StaticDispatchConstraint.Origin,
        data: LiteralMismatch,
    ) Allocator.Error!?Report {
        const kind = origin.literalKind() orelse return null;
        return switch (kind) {
            // number literal used where a non-number type is expected
            .numeral => if (data.num_literal != null and data.num_literal.?.explicit_suffix)
                null
            else
                try self.buildNumberUsedAsNonNumber(data),
            // string/interpolation literal used where a non-string type is expected
            inline .quote, .interpolation => |string_kind| try self.buildStringUsedAsNonString(data, string_kind),
        };
    }

    /// Build a report for when a string literal is used where a non-string type is expected
    fn buildStringUsedAsNonString(
        self: *Self,
        data: LiteralMismatch,
        comptime kind: types_mod.StaticDispatchConstraint.LiteralKind,
    ) Allocator.Error!Report {
        if (data.copied) |copied| {
            var report = try Report.init(self.gpa, "Type Mismatch", "This use needs a string literal in the definition it uses to have a non-string type.", .runtime_error, .source);
            errdefer report.deinit();
            try self.addCopiedLiteralHighlights(&report, copied, data.string_literal_region, "The string literal is here:");
            try self.addExpectedLiteralType(&report, data.dispatcher_snapshot);
            try self.addStringLiteralTypesNote(&report, kind);
            try self.addSharedMethodNote(&report, copied, .after_text);
            return report;
        }

        var report = try Report.init(self.gpa, "Type Mismatch", "This string literal is being used where a non-string type is needed.", .runtime_error, .source);
        errdefer report.deinit();

        const literal_region = data.string_literal_region orelse data.dispatcher_region;
        const region_info = self.module_env.calcRegionInfo(literal_region);

        try self.addSourceRegionTo(&report.document, region_info, .error_highlight);
        try report.document.addLineBreak();

        try self.addExpectedLiteralType(&report, data.dispatcher_snapshot);
        try self.addStringLiteralTypesNote(&report, kind);

        return report;
    }

    /// The type that the code around a mismatched literal expects it to have.
    fn addExpectedLiteralType(self: *Self, report: *Report, expected: SnapshotContentIdx) Allocator.Error!void {
        const snapshot_str = try report.addOwnedString(try self.getFormattedString(expected));
        try D.renderSlice(&.{
            D.bytes("Other code expects this to have the type:"),
        }, self, report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
    }

    /// Which types a string literal of this kind can have.
    fn addStringLiteralTypesNote(
        self: *Self,
        report: *Report,
        comptime kind: types_mod.StaticDispatchConstraint.LiteralKind,
    ) Allocator.Error!void {
        const method_name = switch (kind) {
            .quote => "from_quote",
            .interpolation => "from_interpolation",
            .numeral => @compileError("number literals are not string literals"),
        };
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("String literals can only have the type"),
            D.bytes("Str").withAnnotation(.inline_code),
            D.bytes(", or another type with a").withNoPrecedingSpace(),
            D.bytes(method_name).withAnnotation(.inline_code),
            D.bytes("method."),
        }, self, report);
    }

    /// The use a copied literal conversion fails at, then the literal in the
    /// definition it uses.
    fn addCopiedLiteralHighlights(
        self: *Self,
        report: *Report,
        copied: CopiedRequirement,
        literal_region: ?Region,
        literal_label: []const u8,
    ) Allocator.Error!void {
        try self.addSourceHighlightRegion(report, copied.use_region);
        try report.document.addLineBreak();
        if (literal_region) |region| {
            try D.renderSlice(&.{D.bytes(literal_label)}, self, report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(report, region);
            try report.document.addLineBreak();
        }
    }

    /// Build a report for when a number literal is used where a non-number type is expected
    fn buildNumberUsedAsNonNumber(
        self: *Self,
        data: LiteralMismatch,
    ) Allocator.Error!Report {
        if (data.copied) |copied| {
            var report = try Report.init(self.gpa, "Type Mismatch", "This use needs a number in the definition it uses to have a non-number type.", .runtime_error, .source);
            errdefer report.deinit();
            try self.addCopiedLiteralHighlights(&report, copied, data.num_literal.?.region, "The number is here:");
            try self.addExpectedLiteralType(&report, data.dispatcher_snapshot);
            try self.addSharedMethodNote(&report, copied, .after_text);
            return report;
        }

        var report = try Report.init(self.gpa, "Type Mismatch", "This number is being used where a non-number type is needed.", .runtime_error, .source);
        errdefer report.deinit();

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));

        // Get the region of the number literal from the num_literal info
        const num_literal = data.num_literal.?;
        const num_region = num_literal.region;
        const num_region_info = self.module_env.calcRegionInfo(num_region);

        // Get the region of the dispatcher (the type that was expected)
        // This might be different if the type came from somewhere else (e.g., a type annotation)
        const dispatcher_region = data.dispatcher_region;

        try self.addSourceRegionTo(&report.document, num_region_info, .error_highlight);
        try report.document.addLineBreak();

        // Check if we have a different origin region we can show
        if (dispatcher_region.start.offset != num_region.start.offset or
            dispatcher_region.end.offset != num_region.end.offset)
        {
            const dispatcher_region_info = self.module_env.calcRegionInfo(dispatcher_region);
            try D.renderSlice(&.{
                D.bytes("It gets that type from here:"),
            }, self, &report);
            try report.document.addLineBreak();

            try self.addSourceRegionTo(&report.document, dispatcher_region_info, .error_highlight);
            try report.document.addLineBreak();
        }

        try D.renderSlice(&.{
            D.bytes("Other code expects this to have the type:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);

        if (self.lowercaseNumberSuffix(num_region)) |type_name| {
            const literal_text = self.source[num_region.start.offset..num_region.end.offset];
            const suggestion = try std.fmt.allocPrint(self.gpa, "{s}.{s}", .{ literal_text, type_name });
            defer self.gpa.free(suggestion);
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("Type suffixes on number literals are capitalized and go directly after the number. To give this number the type"),
                D.bytes(type_name).withAnnotation(.type_variable),
                D.bytes(", write").withNoPrecedingSpace(),
                D.bytes(try report.addOwnedString(suggestion)).withAnnotation(.inline_code),
                D.bytes("instead."),
            }, self, &report);
        }

        return report;
    }

    /// When the number literal at `literal_region` is the receiver of a field
    /// access whose first field is a builtin number type's name in lowercase
    /// (as in `1.u64`), the builtin number type that access most likely meant
    /// as a type suffix.
    fn lowercaseNumberSuffix(self: *Self, literal_region: Region) ?[]const u8 {
        const builtin_number_types = [_][]const u8{ "U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128", "F32", "F64", "Dec" };
        // A rejected literal and its access are replaced by runtime errors, so
        // both are read as written in source.
        const store = &self.can_ir.store;
        var raw: u32 = CIR.Node.first_idx;
        while (raw < store.nodes.len()) : (raw += 1) {
            const node_idx: CIR.Node.Idx = @fromBackingInt(raw);
            if (store.sourceNode(node_idx).tag != .expr_field_access) continue;
            const access = store.getSourceExpr(@fromBackingInt(raw)).e_field_access;
            switch (store.getSourceExpr(access.receiver)) {
                .e_num, .e_num_from_numeral, .e_frac_f32, .e_frac_f64, .e_dec, .e_dec_small => {},
                .e_anno_only,
                .e_binop,
                .e_block,
                .e_break,
                .e_continue,
                .e_bytes_literal,
                .e_call,
                .e_closure,
                .e_crash,
                .e_dbg,
                .e_deferred_import_ref,
                .e_derived_method,
                .e_dispatch_call,
                .e_ellipsis,
                .e_empty_list,
                .e_empty_record,
                .e_expect,
                .e_expect_err,
                .e_field_access,
                .e_for,
                .e_hosted_lambda,
                .e_if,
                .e_interpolation,
                .e_lambda,
                .e_list,
                .e_lookup_associated,
                .e_lookup_associated_local,
                .e_lookup_associated_resolved,
                .e_lookup_external,
                .e_lookup_local,
                .e_lookup_required,
                .e_match,
                .e_method_call,
                .e_method_eq,
                .e_nominal,
                .e_nominal_external,
                .e_record,
                .e_return,
                .e_run_low_level,
                .e_runtime_error,
                .e_str,
                .e_str_segment,
                .e_structural_eq,
                .e_structural_hash,
                .e_tag,
                .e_tuple,
                .e_tuple_access,
                .e_typed_frac,
                .e_typed_int,
                .e_type_dispatch_call,
                .e_typed_num_from_numeral,
                .e_type_method_call,
                .e_unary_minus,
                .e_zero_argument_tag,
                => continue,
            }
            const receiver_region = store.getExprRegion(access.receiver);
            if (receiver_region.start.offset > literal_region.start.offset or
                receiver_region.end.offset < literal_region.end.offset) continue;
            std.debug.assert(access.segments.len > 0);
            const first_segment = store.getFieldAccessSegment(store.fieldAccessSegmentAt(access.segments, 0));
            const field_name = self.can_ir.getIdentText(first_segment.name);
            for (builtin_number_types) |type_name| {
                if (std.ascii.eqlIgnoreCase(field_name, type_name)) return type_name;
            }
            return null;
        }
        return null;
    }

    fn buildInvalidNumericLiteralReport(
        self: *Self,
        data: InvalidNumericLiteral,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Invalid Number", "This number literal does not fit in the inferred type.", .runtime_error, .source);
        errdefer report.deinit();

        const expected_type = try report.addOwnedString(try self.getFormattedString(data.expected_type));

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("The inferred type is:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(expected_type);

        return report;
    }

    fn buildTupleAccessNeedsAnnotationReport(
        self: *Self,
        data: TupleAccessNeedsAnnotation,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Ambiguous Tuple Access", "", .runtime_error, .source);
        errdefer report.deinit();

        const field_text = try std.fmt.allocPrint(self.gpa, ".{d}", .{data.elem_index});
        defer self.gpa.free(field_text);
        const owned_field = try report.addOwnedString(field_text);

        try D.renderSliceInto(&.{
            D.bytes("I can't tell the full type of this tuple from this"),
            D.bytes(owned_field).withAnnotation(.inline_code),
            D.bytes("access alone."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("The tuple's type is ambiguous here. One way to make it unambiguous is to add a type annotation for the tuple somewhere."),
        }, self, &report);

        return report;
    }

    fn buildInvalidTupleAccessReport(
        self: *Self,
        data: InvalidTupleAccess,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Invalid Tuple Access", "", .runtime_error, .source);
        errdefer report.deinit();

        const message = switch (data.reason) {
            .not_tuple => try std.fmt.allocPrint(
                self.gpa,
                "This value is not a tuple, so it has no .{d} element.",
                .{data.elem_index},
            ),
            .index_out_of_bounds => |tuple_length| try std.fmt.allocPrint(
                self.gpa,
                "This tuple has {d} elements, so it has no .{d} element.",
                .{ tuple_length, data.elem_index },
            ),
        };
        defer self.gpa.free(message);
        const owned_message = try report.addOwnedString(message);
        try D.renderSliceInto(&.{D.bytes(owned_message)}, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);

        return report;
    }

    /// Build a warning report for a literal (number or string) defaulted at a
    /// generalization boundary (the `-Wtype-defaults` analogue): nothing reachable
    /// from the definition's type constrains the literal, so the checker committed
    /// a default and tells the user how to override it.
    fn buildLiteralDefaultedReport(
        self: *Self,
        data: LiteralDefaulted,
    ) Allocator.Error!Report {
        // Exhaustive over literal kinds: adding a kind forces a wording decision here.
        const intro: []const u8 = switch (data.kind) {
            .numeral => "Nothing in this definition's type determines the type of this number literal, so it was given the default type",
            .quote, .interpolation => "Nothing in this definition's type determines the type of this string literal, so it was given the default type",
        };

        var report = try Report.init(self.gpa, "Literal Defaulted", "", .warning, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes(intro),
            D.bytes(try self.getFormattedString(data.default_snapshot)).withAnnotation(.inline_code),
            D.bytes("instead."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        const hint: []const u8 = switch (data.kind) {
            .numeral => "To use a different numeric type here, add a suffix or a type annotation.",
            .quote, .interpolation => "To use a different string type here, add a type annotation.",
        };

        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes(hint),
        }, self, &report);

        return report;
    }

    /// Build a report for when an anonymous type doesn't support equality
    fn buildTypeDoesNotSupportEquality(
        self: *Self,
        data: TypeDoesNotSupportEquality,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Does Not Support Equality", "", .runtime_error, .source);
        errdefer report.deinit();
        if (data.owner_region != null and data.origin == .where_clause) {
            try D.renderSliceInto(&.{
                D.bytes("A"),
                D.bytes("where").withAnnotation(.inline_code),
                D.bytes("clause requires equality here, but the type being used doesn't support equality."),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This expression is doing an equality check on a type that doesn't support equality."),
            }, self, &report, &report.headline);
        }

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        try D.renderSlice(&.{
            D.bytes("The type is:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreaks(2);

        var names = try self.variableNames(data.dispatcher_snapshot);
        defer names.deinit(self.gpa);

        // Get the content and explain which parts don't support equality
        const content = self.snapshots.?.getContentUnwrapAlias(data.dispatcher_snapshot);
        var explained_parts = false;
        if (content == .structure) {
            switch (content.structure) {
                .record => |record| {
                    explained_parts = try self.explainRecordEqualityFailure(&report, record, &names);
                },
                .tuple => |tuple| {
                    explained_parts = try self.explainTupleEqualityFailure(&report, tuple, &names);
                },
                .tag_union => |tag_union| {
                    explained_parts = try self.explainTagUnionEqualityFailure(&report, tag_union, &names);
                },
                .fn_pure, .fn_effectful, .fn_unbound => {
                    try D.renderSlice(&.{
                        D.bytes("Functions cannot be compared for equality."),
                    }, self, &report);
                    try report.document.addLineBreak();
                    explained_parts = true;
                },
                .box,
                .empty_record,
                .nominal_type,
                .empty_tag_union,
                => {},
            }
        }

        if (data.derive_blocker) |blocker| {
            if (explained_parts) try report.document.addLineBreak();
            _ = try self.addDeriveBlockerExplanation(&report, data.dispatcher_snapshot, self.can_ir.idents.is_eq, blocker, .shown);
        }

        return report;
    }

    fn buildTypeDoesNotSupportMap(
        self: *Self,
        data: TypeDoesNotSupportMap,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Does Not Support Map", "This type does not have an unambiguous direct tag payload for compiler-derived mapping.", .runtime_error, .source);
        errdefer report.deinit();

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));
        try D.renderSlice(&.{D.bytes("The type is:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{
            D.bytes("The compiler can derive"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("when exactly one direct tag payload is non-zero-sized and every other direct payload is zero-sized."),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("If every payload is zero-sized, one tag must have exactly one payload and every other tag must have no payloads. Opaque payload types always count as non-zero-sized, and nested values are not searched for a different payload to transform."),
        }, self, &report);

        return report;
    }

    fn buildUndeterminedCodecType(
        self: *Self,
        data: UndeterminedCodecType,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The compiler derives"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("here from every part of the type it works on, but part of that type never resolved to a concrete type, so that part has no"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("method."),
        }, self, &report, &report.headline);

        try self.addConstraintFailureHighlight(&report, data.owner_region, data.fn_region);

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.dispatcher_snapshot));
        try D.renderSlice(&.{D.bytes("The type is:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("A type annotation that names the full type would let the compiler derive it."),
        }, self, &report);

        return report;
    }

    /// Build a report for a requirement that failed on a type that never
    /// resolved to a concrete type, so it has no method to satisfy it. The type
    /// is shown as the program wrote it; the default the compiler chose for it
    /// is never named, because the user never wrote it.
    fn buildUndeterminedType(
        self: *Self,
        data: UndeterminedType,
    ) Allocator.Error!Report {
        switch (data.subject) {
            .number_literal, .string_literal, .value => {},
            .string_literal_shared_with_number, .number_literal_shared_with_string => return self.buildUndeterminedSharedLiteralType(data),
        }

        var report = try Report.init(self.gpa, "Missing Method", "", .runtime_error, .source);
        errdefer report.deinit();
        const subject: []const u8 = switch (data.subject) {
            .number_literal => "This number's type never resolved to a concrete type, so it has no",
            .string_literal => "This string's type never resolved to a concrete type, so it has no",
            .value => "A type this needs never resolved to a concrete type, so it has no",
            .string_literal_shared_with_number, .number_literal_shared_with_string => unreachable, // the switch at the top returns for shared-literal subjects
        };
        const operator: ?[]const u8 = if (data.is_binop) self.getOperatorForMethod(data.method_name) else null;
        if (operator) |operator_text| {
            try D.renderSliceInto(&.{
                D.bytes(subject),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method for"),
                D.bytes(operator_text).withAnnotation(.inline_code),
                D.bytes("to call."),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes(subject),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method."),
            }, self, &report, &report.headline);
        }

        const region_info = self.module_env.calcRegionInfo(data.region);
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            self.filename,
            self.source,
            self.module_env.getLineStarts(),
        );
        try report.document.addLineBreak();

        const snapshot_str = try report.addOwnedString(try self.getFormattedString(data.requirements_snapshot.?));
        try D.renderSlice(&.{D.bytes("Its type needs all of these:")}, self, &report);
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        try report.document.addCodeBlock(snapshot_str);
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        if (data.builtin_candidates_lack_method) {
            const builtin_types: []const u8 = switch (data.subject) {
                .number_literal => "None of the built-in number types",
                .string_literal => "None of the built-in string types",
                .value, .string_literal_shared_with_number, .number_literal_shared_with_string => unreachable, // the checker sets builtin_candidates_lack_method only with a literal subject; shared subjects returned above
            };
            if (operator) |operator_text| {
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes(builtin_types),
                    D.bytes("support"),
                    D.bytes(operator_text).withAnnotation(.binary_operator),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, &report);
            } else {
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes(builtin_types),
                    D.bytes("have a method named"),
                    D.ident(data.method_name).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, &report);
            }
            return report;
        }

        const remedy: []const u8 = switch (data.subject) {
            .number_literal => "Giving the number a suffix, using it somewhere that requires a specific type, or annotating it will give it one.",
            .string_literal => "Using the string somewhere that requires a specific type, or annotating it, will give it one.",
            .value => "Using the value somewhere that requires a specific type, or annotating it, will give it one.",
            .string_literal_shared_with_number, .number_literal_shared_with_string => unreachable, // the switch at the top returns for shared-literal subjects
        };
        try D.renderSlice(&.{D.bytes(remedy)}, self, &report);

        return report;
    }

    /// A string literal and a number literal were passed to two calls to one
    /// mutable variable, which has one type, so the literals must share it.
    fn buildSharedLiteralThroughVar(
        self: *Self,
        data: UndeterminedType,
        through_var: UndeterminedType.ThroughVar,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        const this_literal: []const u8, const other_literal: []const u8 = switch (data.subject) {
            .string_literal_shared_with_number => .{ "string literal", "number literal" },
            .number_literal_shared_with_string => .{ "number literal", "string literal" },
            .number_literal, .string_literal, .value => unreachable, // buildUndeterminedType delegates only shared-literal subjects here
        };
        try D.renderSliceInto(&.{
            D.bytes("This"),
            D.bytes(this_literal),
            D.bytes("and a"),
            D.bytes(other_literal),
            D.bytes("are both passed to"),
            D.ident(through_var.ident).withAnnotation(.inline_code),
            D.bytes(", so they must have the same type, and nothing in this program determines a type that can be both.").withNoPrecedingSpace(),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, data.region);
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("The"),
            D.bytes(other_literal),
            D.bytes("is passed to"),
            D.ident(through_var.ident).withAnnotation(.inline_code),
            D.bytes("here:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try self.addSourceHighlightRegion(&report, through_var.other_literal_region);
        try report.document.addLineBreak();

        try D.renderSlice(&varNotGeneralizedHint(through_var.ident), self, &report);
        return report;
    }

    /// A string literal and a number literal must have the same type, and
    /// nothing in the program says which type that is.
    fn buildUndeterminedSharedLiteralType(
        self: *Self,
        data: UndeterminedType,
    ) Allocator.Error!Report {
        if (data.through_var) |through_var| return self.buildSharedLiteralThroughVar(data, through_var);
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        const headline: []const u8 = switch (data.subject) {
            .string_literal_shared_with_number => "This string literal must have the same type as a number literal, and nothing in this program determines a type that can be both.",
            .number_literal_shared_with_string => "This number literal must have the same type as a string literal, and nothing in this program determines a type that can be both.",
            .number_literal, .string_literal, .value => unreachable, // buildUndeterminedType delegates only shared-literal subjects here
        };
        try D.renderSliceInto(&.{D.bytes(headline)}, self, &report, &report.headline);

        const region_info = self.module_env.calcRegionInfo(data.region);
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            self.filename,
            self.source,
            self.module_env.getLineStarts(),
        );
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Add a type annotation saying which type it should be."),
        }, self, &report);

        return report;
    }

    /// Build a report for a use that gives one interpolation's values two
    /// different types: the interpolation converts all of them with one
    /// `from_interpolation` call, so they share one type.
    fn buildInterpolationTieReport(
        self: *Self,
        tie: problem_mod.InterpolationTie,
        leaf: TypePair,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();

        if (tie.interpolation_region) |interpolation_region| {
            try D.renderSliceInto(&.{
                D.bytes("The values interpolated into this string must all have the same type."),
            }, self, &report, &report.headline);
            try self.addSourceHighlightRegion(&report, interpolation_region);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("But this use gives them different types:")}, self, &report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(&report, tie.use_region);
            try report.document.addLineBreak();
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This use gives different types to values that are interpolated into the same string, so they must all have the same type."),
            }, self, &report, &report.headline);
            try self.addSourceHighlightRegion(&report, tie.use_region);
        }
        try report.document.addLineBreak();

        try D.renderSlice(&.{D.bytes("One of them has the type:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(leaf.expected_snapshot)));
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes("But another has the type:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(leaf.actual_snapshot)));
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Convert the values to one type before interpolating them, for example with"),
            D.bytes(".to_str()").withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report);

        return report;
    }

    /// Build a report for when a method exists but its type doesn't match the where clause requirement
    fn buildIncompatibleMethodType(
        self: *Self,
        types: TypePair,
        ctx: Context.MethodTypeContext,
        copied_requirement: ?CopiedRequirement,
    ) Allocator.Error!Report {
        // Note: The unifier's actual/expected are opposite to display order.
        // We want to show "type has X" (from expected_snapshot) then "expected Y" (from actual_snapshot)
        var report = try self.makeMismatchReport(
            if (copied_requirement) |copied|
                .{ .direct = copied.use_region }
            else if (ctx.source_region) |region|
                .{ .direct = region }
            else
                .{ .direct = ctx.constraint_region },
            &.{
                D.bytes("The"),
                D.ident(ctx.method_name).withAnnotation(.inline_code),
                D.bytes("method on"),
                D.typeIdent(ctx.dispatcher_name).withAnnotation(.inline_code),
                D.bytes("has an incompatible type."),
            },
            &.{
                D.bytes("The method"),
                D.ident(ctx.method_name).withAnnotation(.inline_code),
                D.bytes("has the type:"),
            },
            types.expected_snapshot,
            &.{D.bytes("But I need it to have the type:")},
            types.actual_snapshot,
            &.{
                // TODO: Once we have nicer type diff hints, use them here
            },
        );
        errdefer report.deinit();
        if (copied_requirement) |copied| try self.addCopiedRequirementNotes(&report, copied);
        return report;
    }

    /// Build a typo suggestions report for when a record field is not found.
    /// This is used by both buildRecordAccess and buildRecordUpdate.
    fn buildTypoSuggestionsReport(
        self: *Self,
        field_name: Ident.Idx,
        available_fields: []const Ident.Idx,
        source_region: Region,
        is_record_update: bool,
    ) Allocator.Error!Report {
        // Get a sorted list of the most similar field names
        try diff.findBestTypoSuggestions(
            field_name,
            available_fields,
            self.can_ir.getIdentStoreConst(),
            &self.typo_suggestions,
        );
        std.debug.assert(self.typo_suggestions.items.len > 0);
        const best_suggestion = self.typo_suggestions.items[0];

        // Create report directly and render dynamic suggestions inline
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("This record does not have a field named"),
            D.ident(field_name).withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report, &report.headline);

        // Add source highlight
        try self.addSourceHighlightRegion(&report, source_region);

        // Render typo suggestions directly
        try report.document.addLineBreak();
        try report.document.addReflowingText("This is often due to a typo. The most similar fields are:");
        try report.document.addLineBreak();
        const count = @min(self.typo_suggestions.items.len, 3);
        for (self.typo_suggestions.items[0..count]) |suggestion| {
            try report.document.addLineBreak();
            try report.document.addText("    - ");
            try report.document.addAnnotated(self.can_ir.getIdentText(suggestion.ident), .inline_code);
        }
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("So maybe ");
        try report.document.addAnnotated(self.can_ir.getIdentText(field_name), .inline_code);
        try report.document.addReflowingText(" should be ");
        try report.document.addAnnotated(self.can_ir.getIdentText(best_suggestion.ident), .inline_code);
        try report.document.addText("?");

        // Add note about record update syntax limitations
        if (is_record_update) {
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("Note:").withAnnotation(.underline),
                D.bytes("You cannot add new fields to a record with the record update syntax."),
            }, self, &report);
        }

        return report;
    }

    /// Build a report for `.?` access of a field the checker proved is always
    /// present: the inverse of `buildOptionalFieldAccessReport`. The access is
    /// sound (the Try would always be Ok) but almost certainly not what the
    /// user intended, so it is rejected (design.md "Existential Presence",
    /// definitely-present optional access).
    /// A field default must be pure: the compiler materializes it at every
    /// construction site that omits the field, so an effectful default would
    /// run effects at unpredictable times (design.md "Defaulted Fields").
    /// A default is evaluated once at compile time, so its type must be
    /// concrete (design.md "Defaulted Fields").
    /// Probe a mismatch's two snapshots for a defaulted-field identity
    /// conflict (design.md "Defaulted Fields": `defaulted(d1) ~
    /// defaulted(d2)` unifies only when d1 = d2). The conflict is fully
    /// visible in the snapshots, so no unify-side detail channel is needed.
    ///
    /// The dedicated Incompatible Defaults report exists for the case where
    /// the generic report would render two identical-looking types, hiding
    /// that the real difference is two distinct default identities. So this
    /// only reports a conflict when it is the SOLE finding: any other hint
    /// kind means the generic report has something visible to say, and
    /// diverting would replace it with a report about a possibly unrelated
    /// field (the conflict still renders as an inline hint there, in
    /// `renderDiffHints`).
    fn findFieldDefaultMismatch(self: *Self, types: TypePair) Allocator.Error!?diff.FieldDefaultMismatch {
        const hints = try diff.compareTypes(
            self.snapshots.?,
            self.module_env.getIdentStoreConst(),
            types.expected_snapshot,
            types.actual_snapshot,
            self.gpa,
            &self.diff_fields,
            &self.diff_tags,
        );
        var found: ?diff.FieldDefaultMismatch = null;
        for (hints.slice()) |hint| {
            switch (hint) {
                .field_default_mismatch => |fdm| {
                    if (found == null) found = fdm;
                },
                .arity_mismatch,
                .fields_missing,
                .field_typo,
                .tag_typo,
                .effect_mismatch,
                .ext_mismatch,
                .field_presence_mismatch,
                => return null,
            }
        }
        return found;
    }

    /// Build the dedicated report for a defaulted-field identity conflict:
    /// both types default the named field with two DIFFERENT identities, so
    /// unification rejected the pair—merging would leave no coherent
    /// default for construction sites (design.md "Defaulted Fields").
    fn buildIncompatibleDefaultsReport(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        fdm: diff.FieldDefaultMismatch,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Incompatible Defaults", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(fdm.field).withAnnotation(.inline_code),
            D.bytes("field has a"),
            D.bytes("??").withAnnotation(.inline_code),
            D.bytes("default in both of these types, but they are two different defaults\u{2014}two separately written defaults never merge, even when their values look the same."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, actual_region);
        try report.document.addLineBreak();

        try D.renderSlice(&.{D.bytes("One type is:")}, self, &report);
        try report.document.addLineBreaks(2);
        const actual_type_str = try report.addOwnedString(try self.getFormattedString(types.actual_snapshot));
        try report.document.addCodeBlock(actual_type_str);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes("The other is:")}, self, &report);
        try report.document.addLineBreaks(2);
        const expected_type_str = try report.addOwnedString(try self.getFormattedString(types.expected_snapshot));
        try report.document.addCodeBlock(expected_type_str);
        try report.document.addLineBreak();

        // A foreign default's declaration is not reachable from this
        // module's report (`defaultDeclRegion` is null), so render only
        // the locally declared side(s), with labels that read correctly
        // for two, one, or zero available declarations.
        var decl_regions: [2]Region = undefined;
        var decl_count: usize = 0;
        if (self.defaultDeclRegion(fdm.actual_default)) |region| {
            decl_regions[decl_count] = region;
            decl_count += 1;
        }
        if (self.defaultDeclRegion(fdm.expected_default)) |region| {
            decl_regions[decl_count] = region;
            decl_count += 1;
        }
        if (decl_count == 2) {
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("One default is declared here:")}, self, &report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(&report, decl_regions[0]);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("And the other is declared here:")}, self, &report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(&report, decl_regions[1]);
        } else if (decl_count == 1) {
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("One of the defaults is declared here; the other comes from another module:")}, self, &report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(&report, decl_regions[0]);
        }

        try report.document.addLineBreak();
        try report.document.addReflowingText("To share one default, declare it once on a nominal type and use that type in both places.");

        return report;
    }

    fn buildDefaultConstrainsTypeParameterReport(
        self: *Self,
        data: problem_mod.DefaultConstrainsTypeParameter,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Default Constrains A Type Parameter", "", .runtime_error, .source);
        errdefer report.deinit();

        if (data.method_name) |method_name| {
            try D.renderSliceInto(&.{
                D.bytes("The default value for the"),
                D.ident(data.field_name).withAnnotation(.inline_code),
                D.bytes("field requires the type parameter"),
                D.ident(data.type_param).withAnnotation(.inline_code),
                D.bytes("to have a"),
                D.ident(method_name).withAnnotation(.inline_code),
                D.bytes("method."),
            }, self, &report, &report.headline);
        } else if (data.aliased_param) |aliased_param| {
            try D.renderSliceInto(&.{
                D.bytes("The default value for the"),
                D.ident(data.field_name).withAnnotation(.inline_code),
                D.bytes("field forces the type parameters"),
                D.ident(data.type_param).withAnnotation(.inline_code),
                D.bytes("and"),
                D.ident(aliased_param).withAnnotation(.inline_code),
                D.bytes("to be the same type."),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("The default value for the"),
                D.ident(data.field_name).withAnnotation(.inline_code),
                D.bytes("field forces the type parameter"),
                D.ident(data.type_param).withAnnotation(.inline_code),
                D.bytes("to a concrete type."),
            }, self, &report, &report.headline);
        }

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("A field default can never place a requirement on the type's parameters: type declarations do not carry where clauses, and the compiler never infers such requirements onto a type. Make the field's type concrete, or use a default value that demands nothing of the parameter.");

        return report;
    }

    fn buildEffectfulDefaultValueReport(
        self: *Self,
        data: EffectfulDefaultValue,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Effectful Default Value", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The default value for the"),
            D.ident(data.field_name).withAnnotation(.inline_code),
            D.bytes("field"),
        }, self, &report, &report.headline);
        try self.addEffectCauseHeadline(&report, data.cause.kind, ", but a field default must be pure.");

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        if (data.cause.region.eq(data.region)) {
            try report.document.addLineBreak();
        } else {
            try self.appendEffectCause(&report, data.cause, .error_highlight);
            try report.document.addLineBreaks(2);
        }
        try report.document.addReflowingText("A default is filled in by the compiler wherever construction omits the field, so it would run at unpredictable times. Compute the value in an effectful function first, then pass it explicitly.");

        return report;
    }

    fn buildRecursiveDefaultValueReport(
        self: *Self,
        data: RecursiveDefaultValue,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Recursive Default Value", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The default value for the"),
            D.ident(data.field_name).withAnnotation(.inline_code),
            D.bytes("field constructs a record that eventually needs this same default again."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("Every omitted defaulted field is filled in by the compiler. This chain of omitted fields comes back to the default it started from, so construction would never finish. Supply a field explicitly somewhere in the cycle or use a non-recursive default.");

        return report;
    }

    fn buildCircularValueDefinitionReport(
        self: *Self,
        data: CircularValueDefinition,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Circular Value Definition", "", .runtime_error, .source);
        errdefer report.deinit();

        const owned_ident = try report.addOwnedString(self.can_ir.getIdent(data.ident));
        try report.headline.addReflowingText("The value ");
        try report.headline.addUnqualifiedSymbol(owned_ident);
        try report.headline.addReflowingText(" is part of a recursive non-function definition cycle.");
        try report.document.addReflowingText("Only functions can be recursive. Non-function top-level values must be fully computable without depending on themselves through other values.");
        try report.document.addLineBreaks(2);
        try self.addSourceHighlightRegion(&report, data.region);

        return report;
    }

    fn buildInvalidRecursionReport(self: *Self, data: InvalidRecursion) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Invalid Recursion", "", .runtime_error, .source);
        errdefer report.deinit();

        const owned_ident = try report.addOwnedString(self.can_ir.getIdent(data.ident));
        try report.headline.addReflowingText("The local function ");
        try report.headline.addUnqualifiedSymbol(owned_ident);
        try report.headline.addReflowingText(if (data.called) " calls itself" else " refers to itself");
        try report.headline.addReflowingText(", but it is not defined using a plain lambda.");

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("Recursive functions must always be defined either at the top level or as plain lambdas.");

        if (data.wrapping) |wrapping| {
            const definition = self.source[wrapping.definition.start.offset..wrapping.definition.end.offset];
            // A definition of several lines is named rather than repeated.
            const definition_lines = self.module_env.calcRegionInfo(wrapping.definition);
            const elided = definition_lines.start_line_idx != definition_lines.end_line_idx;

            var example: std.ArrayList(u8) = .empty;
            defer example.deinit(self.gpa);
            var arguments: std.ArrayList(u8) = .empty;
            defer arguments.deinit(self.gpa);
            try self.can_ir.common.appendUnusedIdents(self.gpa, &arguments, "arg", wrapping.arity);
            const parenthesized = elided or wrapping.parenthesize;
            try example.print(self.gpa, "{s} = |{s}| {s}{s}{s}({s})", .{
                self.source[wrapping.name.start.offset..wrapping.name.end.offset],
                arguments.items,
                if (parenthesized) "(" else "",
                if (elided) "..." else definition,
                if (parenthesized) ")" else "",
                arguments.items,
            });

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Tip:", .underline);
            try report.document.addReflowingText(switch (wrapping.arity) {
                0 => " Wrap the definition in a lambda that calls it, like this:",
                1 => " Wrap the definition in a lambda that passes its argument on, like this:",
                else => " Wrap the definition in a lambda that passes its arguments on, like this:",
            });
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(try report.addOwnedString(example.items));
            if (elided) {
                try report.document.addLineBreaks(2);
                try report.document.addReflowingText("Here, ");
                try report.document.addInlineCode("...");
                try report.document.addReflowingText(" stands for the current definition.");
            }
        }

        return report;
    }

    fn buildRecursiveValueReport(self: *Self, data: RecursiveValue) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Recursive Value", "", .runtime_error, .source);
        errdefer report.deinit();

        const owned_ident = try report.addOwnedString(self.can_ir.getIdent(data.ident));
        try report.headline.addReflowingText("The value ");
        try report.headline.addUnqualifiedSymbol(owned_ident);
        try report.headline.addReflowingText(" references itself, but it is not a function:");

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("Only functions may refer to themselves.");

        return report;
    }

    fn buildOptionalAccessOfRequiredFieldReport(
        self: *Self,
        data: OptionalAccessOfRequiredField,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Optional Access Of Required Field", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(data.field_name).withAnnotation(.inline_code),
            D.bytes("field is always present, but it is being accessed as if it were optional."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("An optional access produces a ");
        try report.document.addAnnotated("Try", .inline_code);
        try report.document.addReflowingText(" for a field that may be missing\u{2014}but this field can never be missing, so the ");
        try report.document.addAnnotated("Try", .inline_code);
        try report.document.addReflowingText(" would always be ");
        try report.document.addAnnotated("Ok", .inline_code);
        try report.document.addReflowingText(". Use ");
        try report.document.addAnnotated(".", .inline_code);
        try report.document.addReflowingText(" to access it directly.");

        return report;
    }

    /// Build a report for a derived parser whose error-row demand failed
    /// against a closed row. The location is the expression that introduced
    /// the parser relation (the call that fixes the record type), and the
    /// body names the record type, the tags, and the row they had to fit in.
    fn buildDerivedParserErrorRowReport(
        self: *Self,
        data: DerivedParserErrorRow,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Parser Error Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("Every operation in a derived parser must use the same format-owned error type."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try report.document.addReflowingText("One operation uses the error type:");
        try report.document.addLineBreaks(2);
        const tags_str = try report.addOwnedString(try self.getFormattedString(data.tags_snapshot));
        try report.document.addCodeBlock(tags_str);

        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("But this parser requires:");
        try report.document.addLineBreaks(2);
        const row_str = try report.addOwnedString(try self.getFormattedString(data.row_snapshot));
        try report.document.addCodeBlock(row_str);
        try report.document.addLineBreak();

        try report.document.addReflowingText("Use the format's error type in each parser operation, translating custom domain errors explicitly.");

        return report;
    }

    /// What a row variable of `kind` stands for.
    fn rowKindRest(kind: problem_mod.RowKind) []const u8 {
        return switch (kind) {
            .record => "the rest of a record's fields",
            .tag_union => "the rest of a tag union's tags",
        };
    }

    fn rowKindTypeName(kind: problem_mod.RowKind) []const u8 {
        return switch (kind) {
            .record => "record",
            .tag_union => "tag union",
        };
    }

    /// Explain that a row variable can only be a row of its kind, after a
    /// mismatch it refused. When the relation already settled the variable to a type of its kind,
    /// the types shown say everything, and nothing is added. The variable has
    /// the name it has in the first of the `shown` types that holds it.
    fn appendRowKindRefusal(
        self: *Self,
        report: *Report,
        refusal: problem_mod.RowKindRefusal,
        shown: []const SnapshotContentIdx,
    ) Allocator.Error!void {
        switch (self.snapshots.?.getContent(refusal.variable)) {
            .flex, .rigid => {},
            .alias, .structure, .recursive, .err => return,
        }
        const variable = for (shown) |whole| {
            var names = try self.variableNames(whole);
            defer names.deinit(self.gpa);
            if (self.snapshots.?.isNamedBy(refusal.variable, &names)) break try self.addPartString(report, refusal.variable, &names, .omitted);
        } else try report.addOwnedString(try self.getFormattedStringWithoutWhere(refusal.variable));
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes(variable).withAnnotation(.inline_code),
            D.bytes("stands for"),
            D.bytes(rowKindRest(refusal.kind)),
            D.bytes(", so it can only be a").withNoPrecedingSpace(),
            D.bytes(rowKindTypeName(refusal.kind)),
            D.bytes("type."),
        }, self, report);
    }

    fn buildRowKindTypeArgumentReport(self: *Self, data: problem_mod.RowKindTypeArgument) Allocator.Error!Report {
        const type_name = if (self.import_mapping.get(data.type_name)) |display_ident| display_ident else data.type_name;
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{D.bytes("This type argument can't be used here.")}, self, &report, &report.headline);
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        const argument = try report.addOwnedString(try self.getFormattedStringWithoutWhere(data.argument));
        const type_name_text = try report.addOwnedString(self.module_env.getIdent(type_name));
        try D.renderSlice(&.{
            D.bytes(type_name_text).withAnnotation(.inline_code),
            D.bytes("uses this argument as"),
            D.bytes(rowKindRest(data.kind)),
            D.bytes(", so it has to be a").withNoPrecedingSpace(),
            D.bytes(rowKindTypeName(data.kind)),
            D.bytes("type."),
            D.bytes(argument).withAnnotation(.inline_code),
            D.bytes("is not a"),
            D.bytes(rowKindTypeName(data.kind)),
            D.bytes("type."),
        }, self, &report);
        return report;
    }

    fn buildRowKindConflictReport(self: *Self, data: problem_mod.RowKindConflict) Allocator.Error!Report {
        const other_kind: problem_mod.RowKind = switch (data.kind) {
            .record => .tag_union,
            .tag_union => .record,
        };
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        const variable = try report.addOwnedString(try self.getFormattedStringWithoutWhere(data.variable));
        try D.renderSliceInto(&.{
            D.bytes(variable).withAnnotation(.inline_code),
            D.bytes("can't be the rest of both a tag union and a record."),
        }, self, &report, &report.headline);
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("It is already used as"),
            D.bytes(rowKindRest(other_kind)),
            D.bytes(", so it can't also be").withNoPrecedingSpace(),
            D.bytes(switch (data.kind) {
                .record => "the rest of this record's fields.",
                .tag_union => "the rest of this tag union's tags.",
            }),
        }, self, &report);
        return report;
    }

    /// Build a report for a derived parser or encoder requested for a record
    /// whose row is still open in its definition's type.
    fn buildDerivedCodecOpenRecordReport(
        self: *Self,
        data: DerivedCodecOpenRecord,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Record Fields Not Known", "", .runtime_error, .source);
        errdefer report.deinit();

        const action = switch (data.direction) {
            .parse => "decodes",
            .encode => "encodes",
        };
        const codec = switch (data.direction) {
            .parse => "A decoder",
            .encode => "An encoder",
        };

        try D.renderSliceInto(&.{
            D.bytes("This"),
            D.bytes(action),
            D.bytes("a record whose full set of fields is not known."),
        }, self, &report, &report.headline);

        const region_info = self.module_env.calcRegionInfo(data.region);
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            self.filename,
            self.source,
            self.module_env.getLineStarts(),
        );
        try report.document.addLineBreak();

        try report.document.addReflowingText("Its type is:");
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        const record_str = try report.addOwnedString(try self.getFormattedString(data.record_snapshot));
        try report.document.addCodeBlock(record_str);
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        try report.document.addReflowingText("The record's type comes only from the fields this definition uses, and the record is part of the definition's own type, so callers could use it with other fields too. ");
        try report.document.addReflowingText(codec);
        try report.document.addReflowingText(" needs the exact set of fields.");
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        try report.document.addAnnotated("Hint:", .emphasized);
        try report.document.addReflowingText(" Destructure the record to list every field, for example ");
        try report.document.addAnnotated("{ name, email } = record", .inline_code);
        try report.document.addReflowingText(", or add a type annotation that lists them.");

        return report;
    }

    /// Build a report for unsetting (`x: _`) a field whose presence resolved
    /// to `required`: the field is always present, so there is no missing
    /// state to select (design.md "In Progress: Unsetting an Optional Field").
    fn buildUnsetOfRequiredFieldReport(
        self: *Self,
        data: problem_mod.UnsetOfRequiredField,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Unset Of Required Field", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(data.field_name).withAnnotation(.inline_code),
            D.bytes("field is required, but it is being unset as if it were optional."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("Unsetting a field selects the missing state of an optional field\u{2014}but a required field is always present, so there is no missing state to select. You cannot change whether a field is required or optional here. To get a record without this field, construct a new record that omits it.");

        return report;
    }

    /// Build a report for unsetting (`x: _`) a field whose presence resolved
    /// to `defaulted`: the field is an inline slot with no missing state, and
    /// "unsetting" it would have to rematerialize the default—construction
    /// behavior, not update (design.md "In Progress: Unsetting an Optional
    /// Field").
    fn buildUnsetOfDefaultedFieldReport(
        self: *Self,
        data: problem_mod.UnsetOfDefaultedField,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Unset Of Defaulted Field", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(data.field_name).withAnnotation(.inline_code),
            D.bytes("field has a default value, but it is being unset as if it were optional."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();
        try report.document.addReflowingText("A defaulted field always has a value, so there is no missing state to select. If you want the field to take its default, construct a new record that omits the field instead.");

        return report;
    }

    /// Build a report for direct access of an optional (`?:`) field: the
    /// field exists, but its presence is not guaranteed, so treating it as
    /// always present is the actual error—not a missing field or a typo.
    /// (Record UPDATE no longer routes here: a supplied update field has
    /// creation semantics, so its kind-flexible probe joins an optional base
    /// field instead of mismatching—design.md "Field Kinds".)
    fn buildOptionalFieldAccessReport(
        self: *Self,
        field_name: Ident.Idx,
        source_region: Region,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Type Mismatch", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(field_name).withAnnotation(.inline_code),
            D.bytes("field is optional, but it is being accessed as if it is always present."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, source_region);

        try report.document.addLineBreak();
        try report.document.addReflowingText("An optional field may be missing from the record. Use ");
        try report.document.addAnnotated(".?", .inline_code);
        try report.document.addReflowingText(" to access it—that produces a ");
        try report.document.addAnnotated("Try", .inline_code);
        try report.document.addReflowingText(" you can match on or default with ");
        try report.document.addAnnotated("??", .inline_code);
        try report.document.addText(".");

        return report;
    }

    /// Build a report for when a record field is accessed but doesn't exist
    fn buildRecordAccess(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        evidence: TypeMismatchEvidence,
        ctx: Context.RecordAccessContext,
    ) Allocator.Error!Report {
        self.diff_fields.clearRetainingCapacity();

        const actual_snapshot = switch (evidence) {
            .record => |record| record.actual_snapshot,
            .none => types.actual_snapshot,
        };
        const record = try self.snapshots.?.gatherRecordFields(actual_snapshot, self.gpa, &self.diff_fields);

        const region = ProblemRegion{ .direct = actual_region };
        switch (record) {
            .not_a_record => {
                return try self.makeBadTypeReport(
                    region,
                    &.{D.bytes("This is not a record, so it does not have any fields to access.")},
                    &.{D.bytes("It is:")},
                    types.actual_snapshot,
                    &.{
                        &.{
                            D.bytes("But I need a record with a"),
                            D.ident(ctx.field_name).withAnnotation(.inline_code),
                            D.bytes("field."),
                        },
                    },
                );
            },
            .empty_record => {
                return try self.makeCustomReport(
                    region,
                    &.{
                        D.bytes("This record does not have a field named"),
                        D.ident(ctx.field_name).withAnnotation(.inline_code),
                        D.bytes(".").withNoPrecedingSpace(),
                    },
                    &.{
                        &.{D.bytes("It is actually a record with no fields.")},
                    },
                );
            },
            .record => |actual_fields_range| {
                const actual_slice = self.diff_fields.sliceRange(actual_fields_range);

                // If the record HAS the field but its kind SOLVED `optional`
                // (`?:`), the failure is the kind axis: direct access demands
                // a required field. Without this check the error reads as a
                // baffling "missing field"—with a typo suggestion of the
                // field's own name.
                for (actual_slice.items(.name), actual_slice.items(.presence)) |name, presence| {
                    if (name.eql(ctx.field_name) and presence == .optional) {
                        return try self.buildOptionalFieldAccessReport(
                            ctx.field_name,
                            ctx.field_region,
                        );
                    }
                }

                return try self.buildTypoSuggestionsReport(
                    ctx.field_name,
                    actual_slice.items(.name),
                    ctx.field_region,
                    false,
                );
            },
        }
    }

    /// Build a report for when a method exists but its type doesn't match the where clause requirement
    fn buildRecordUpdate(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        evidence: TypeMismatchEvidence,
        ctx: Context.RecordUpdateContext,
    ) Allocator.Error!Report {
        self.diff_fields.clearRetainingCapacity();

        const expected_snapshot = switch (evidence) {
            .record => |record| record.expected_snapshot,
            .none => types.expected_snapshot,
        };
        const actual_snapshot = switch (evidence) {
            .record => |record| record.actual_snapshot,
            .none => types.actual_snapshot,
        };

        // Get the record data of the type we tried to  update
        const expected_record = try self.snapshots.?.gatherRecordFields(expected_snapshot, self.gpa, &self.diff_fields);
        switch (expected_record) {
            .not_a_record => {
                return try self.makeBadTypeReport(
                    ProblemRegion{ .direct = ctx.record_region },
                    &.{D.bytes("This is not a record, so it does not have any fields to update.")},
                    &.{D.bytes("It is:")},
                    types.expected_snapshot,
                    &.{
                        &.{D.bytes("But I need a record with a record!")},
                    },
                );
            },
            .empty_record => {
                return try self.makeCustomReport(
                    ProblemRegion{ .direct = ctx.record_region },
                    if (ctx.record_name) |record_name| &.{
                        D.bytes("The"),
                        D.ident(record_name).withAnnotation(.inline_code),
                        D.bytes("record does not have a field named"),
                        D.ident(ctx.field_name).withAnnotation(.inline_code),
                        D.bytes(".").withNoPrecedingSpace(),
                    } else &.{
                        D.bytes("This record does not have a field named"),
                        D.ident(ctx.field_name).withAnnotation(.inline_code),
                        D.bytes(".").withNoPrecedingSpace(),
                    },
                    &.{
                        &.{D.bytes("It is actually a record with no fields.")},
                    },
                );
            },
            .record => |expected_fields| {
                // In this variant, we have to dynamically calculate and
                // print similar record fields. This gets hairy with the
                // makeCustomReport  abstraction, so we fall back to the more
                // robust full record builder

                // Get the record data of the type we tried to  update
                const actual_record = try self.snapshots.?.gatherRecordFields(actual_snapshot, self.gpa, &self.diff_fields);
                const actual_field = switch (actual_record) {
                    .record => |fields| blk: {
                        const slice = self.diff_fields.sliceRange(fields);
                        for (slice.items(.name), slice.items(.content), slice.items(.presence)) |name, content, presence| {
                            if (name.eql(ctx.field_name)) break :blk SnapshotRecordField{
                                .name = name,
                                .content = content,
                                .presence = presence,
                            };
                        }

                        // Should be impossible for the thing we're updating to
                        // not have the field, but if so show a generic message.
                        std.debug.assert(false);
                        return try self.buildGenericMismatch(types, actual_region);
                    },
                    .empty_record, .not_a_record => {
                        // Should be impossible for the thing we're updating to
                        // not be a record, but if so show a generic message.
                        std.debug.assert(false);
                        return try self.buildGenericMismatch(types, actual_region);
                    },
                };

                // Get the possible field we're trying to update
                const mb_expected_field = blk: {
                    const slice = self.diff_fields.sliceRange(expected_fields);
                    for (slice.items(.name), slice.items(.content), slice.items(.presence)) |name, content, presence| {
                        if (name.eql(ctx.field_name)) break :blk SnapshotRecordField{
                            .name = name,
                            .content = content,
                            .presence = presence,
                        };
                    }
                    break :blk null;
                };

                if (mb_expected_field) |expected_field| {
                    // A mismatch that lands here is a PAYLOAD-type mismatch:
                    // every update probe's kind is flexible (a fresh
                    // `.unknown` presence var), so presence unification
                    // always merges. Rejecting an unset of a
                    // `required`/`defaulted` base field is the judgment's
                    // job (`judgeOptionalFieldAccesses`), reported as Unset
                    // Of Required/Defaulted Field (design.md "Field Kinds",
                    // "In Progress: Unsetting an Optional Field").
                    //
                    // The report shows the field's two types in the roles
                    // the records have, so the failed pair lies inside them.
                    if (self.mismatch_leaf) |*mismatch| {
                        mismatch.root.expected_snapshot = expected_field.content;
                        mismatch.root.actual_snapshot = actual_field.content;
                    }
                    return try self.makeMismatchReport(
                        ProblemRegion{ .direct = ctx.field_region },
                        &.{
                            D.bytes("The type of the field"),
                            D.ident(ctx.field_name).withAnnotation(.inline_code),
                            D.bytes("is incompatible."),
                        },
                        &.{
                            D.bytes("You are trying to update the"),
                            D.ident(ctx.field_name).withAnnotation(.inline_code),
                            D.bytes("field to be the type:"),
                        },
                        actual_field.content,
                        if (ctx.record_name) |record_name| &.{
                            D.bytes("But the"),
                            D.ident(record_name).withAnnotation(.inline_code),
                            D.bytes("record needs it to be"),
                        } else &.{
                            D.bytes("But it should be:"),
                        },
                        expected_field.content,
                        &.{
                            &.{
                                D.bytes("Note:").withAnnotation(.underline),
                                D.bytes("You cannot change the type of a record field with the record update syntax."),
                                D.bytes("You can do that by create a new record, copying over the unchanged fields, then transforming"),
                                D.ident(ctx.field_name).withAnnotation(.inline_code),
                                D.bytes("to be the new type."),
                            },
                        },
                    );
                } else {
                    // If the expected field does NOT exist, then it likely means
                    // there was a typo.
                    const expected_field_names = self.diff_fields.sliceRange(expected_fields).items(.name);
                    return try self.buildTypoSuggestionsReport(
                        ctx.field_name,
                        expected_field_names,
                        ctx.record_region,
                        true,
                    );
                }
            },
        }
    }

    /// Build a report for when a method exists but its type doesn't match the where clause requirement
    fn buildRecursiveDef(
        self: *Self,
        types: TypePair,
        actual_region: Region,
        ctx: problem_mod.Context.RecursiveDef,
    ) Allocator.Error!Report {
        return try self.makeMismatchReport(
            ProblemRegion{ .direct = actual_region },
            if (ctx.def_name) |def_name|
                &.{
                    D.bytes("The recursive definition"),
                    D.ident(def_name).withAnnotation(.inline_code),
                    D.bytes("is used in an unexpected way."),
                }
            else
                &.{D.bytes("This recursive definition is used in an unexpected way.")},
            &.{D.bytes("It has the type:")},
            types.actual_snapshot,
            &.{D.bytes("But other places expect it to be:")},
            types.expected_snapshot,
            &.{},
        );
    }

    fn buildPredeclaredUse(
        self: *Self,
        types: TypePair,
        ctx: problem_mod.Context.PredeclaredUseContext,
    ) Allocator.Error!Report {
        return try self.makeMismatchReport(
            ProblemRegion{ .direct = ctx.region },
            if (ctx.def_name) |def_name|
                &.{
                    D.bytes("This use of"),
                    D.ident(def_name).withAnnotation(.inline_code),
                    D.bytes("needs a type its definition does not have."),
                }
            else
                &.{D.bytes("This use needs a type its definition does not have.")},
            &.{D.bytes("Here it is used as:")},
            types.actual_snapshot,
            &.{D.bytes("But its definition has the type:")},
            types.expected_snapshot,
            &.{&.{D.bytes("A tag union in an output position is open for callers only as far as the definition's body leaves it open. This definition's body narrows it (for example, by returning a value whose tag union is closed), so no use, including one inside the definition itself, may rely on the annotation alone.")}},
        );
    }

    /// Build a report for when an anonymous type doesn't support equality
    fn buildCannotAccessOpaqueNominal(
        self: *Self,
        data: CannotAccessOpaqueNominal,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Cannot Use Opaque Nominal Type", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("You're attempting to create an instance of"),
            D.ident(data.nominal_type_name).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("but it's an"),
            D.bytes("opaque").withAnnotation(.keyword),
            D.bytes("type."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);

        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("To create an instance of this type outside the module it's defined in, you have to define it with"),
            D.bytes(":=").withAnnotation(.binary_operator),
            D.bytes("instead of"),
            D.bytes("::").withAnnotation(.binary_operator),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report);

        return report;
    }

    fn buildAliasNamesNoNominalType(
        self: *Self,
        data: AliasNamesNoNominalType,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Expected Nominal Type", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("You are using the type"),
            D.ident(data.alias_name).withAnnotation(.inline_code),
            D.bytes("like a nominal type, but it is an alias of a type that is not nominal."),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);

        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("You can declare the type it aliases with"),
            D.bytes(":=").withAnnotation(.binary_operator),
            D.bytes("to make it nominal."),
        }, self, &report);

        return report;
    }

    /// Build a report for when a nominal type variable doesn't resolve properly.
    /// This is a compiler bug - it should never happen in correctly compiled code.
    fn buildNominalTypeResolutionFailed(
        self: *Self,
        data: NominalTypeResolutionFailed,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Compiler Bug", "An internal compiler error occurred while checking this nominal type usage.", .runtime_error, .build);
        errdefer report.deinit();

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);

        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("The nominal type declaration variable did not resolve to a nominal type structure. This indicates a bug in the Roc compiler. Please report this issue at"),
            D.link("https://github.com/roc-lang/roc/issues"),
        }, self, &report);

        return report;
    }

    /// Explain which positions of a structural type don't support equality.
    /// Returns false, adding nothing, when every position does. Otherwise `intro` names
    /// the type and its positions, each failing position is explained by
    /// `positions.explain`, and the hint says the type has `is_eq` only when
    /// all of its `hint_positions` do.
    fn explainEqualityFailure(
        self: *Self,
        report: *Report,
        positions: anytype,
        intro: []const u8,
        hint_subject: []const u8,
        hint_positions: []const u8,
    ) Allocator.Error!bool {
        var has_problem = false;
        for (0..positions.len) |index| {
            if (!positions.supportsEquality(self, index)) {
                has_problem = true;
                break;
            }
        }
        if (!has_problem) return false;

        try report.document.addReflowingText(intro);
        try report.document.addAnnotated(Ident.IS_EQ_METHOD_NAME, .emphasized);
        try report.document.addReflowingText(":");
        try report.document.addLineBreaks(2);

        for (0..positions.len) |index| {
            if (positions.supportsEquality(self, index)) continue;
            try positions.explain(self, report, index);
        }
        try report.document.addAnnotated("Hint:", .emphasized);
        try report.document.addReflowingText(hint_subject);
        try report.document.addAnnotated(Ident.IS_EQ_METHOD_NAME, .emphasized);
        try report.document.addReflowingText(hint_positions);
        try report.document.addAnnotated(Ident.IS_EQ_METHOD_NAME, .emphasized);
        try report.document.addReflowingText(" methods.");
        try report.document.addLineBreak();
        return true;
    }

    /// Explain which record fields don't support equality
    fn explainRecordEqualityFailure(
        self: *Self,
        report: *Report,
        record: snapshot.SnapshotRecord,
        type_names: *const snapshot.Store.VariableNames,
    ) Allocator.Error!bool {
        const Fields = struct {
            type_names: *const snapshot.Store.VariableNames,
            names: []const Ident.Idx,
            contents: []const snapshot.SnapshotContentIdx,
            len: usize,

            fn supportsEquality(fields: @This(), builder: *Self, index: usize) bool {
                return builder.snapshotSupportsEquality(fields.contents[index]);
            }

            fn explain(fields: @This(), builder: *Self, rep: *Report, index: usize) Allocator.Error!void {
                const field_name = builder.can_ir.getIdentText(fields.names[index]);

                const field_type_str = try builder.addPartString(rep, fields.contents[index], fields.type_names, .omitted);

                try rep.document.addText("    ");
                try rep.document.addAnnotated(field_name, .emphasized);
                try rep.document.addText(": ");
                try rep.document.addAnnotated(field_type_str, .type_variable);
                try rep.document.addLineBreak();

                // Explain WHY this field doesn't support equality
                _ = try builder.explainWhyNoEquality(rep, fields.contents[index], "        ");
            }
        };
        const fields = self.snapshots.?.sliceRecordFields(record.fields);
        return self.explainEqualityFailure(
            report,
            Fields{ .type_names = type_names, .names = fields.items(.name), .contents = fields.items(.content), .len = fields.len },
            "This record does not support equality because these fields have types that don't support ",
            " Anonymous records only have an ",
            " method if all of their fields have ",
        );
    }

    /// Explain which tuple elements don't support equality
    fn explainTupleEqualityFailure(
        self: *Self,
        report: *Report,
        tuple: snapshot.SnapshotTuple,
        type_names: *const snapshot.Store.VariableNames,
    ) Allocator.Error!bool {
        const Elems = struct {
            type_names: *const snapshot.Store.VariableNames,
            contents: []const snapshot.SnapshotContentIdx,
            len: usize,

            fn supportsEquality(elems: @This(), builder: *Self, index: usize) bool {
                return builder.snapshotSupportsEquality(elems.contents[index]);
            }

            fn explain(elems: @This(), builder: *Self, rep: *Report, index: usize) Allocator.Error!void {
                const elem_type_str = try builder.addPartString(rep, elems.contents[index], elems.type_names, .omitted);

                try rep.document.addText("    element ");
                try builder.addAnnotatedFmt(rep, "{d}", .{index}, .emphasized);
                try rep.document.addText(": ");
                try rep.document.addAnnotated(elem_type_str, .type_variable);
                try rep.document.addLineBreak();

                // Explain WHY this element doesn't support equality
                _ = try builder.explainWhyNoEquality(rep, elems.contents[index], "        ");
            }
        };
        const elems = self.snapshots.?.sliceVars(tuple.elems);
        return self.explainEqualityFailure(
            report,
            Elems{ .type_names = type_names, .contents = elems, .len = elems.len },
            "This tuple does not support equality because these elements have types that don't support ",
            " Tuples only have an ",
            " method if all of their elements have ",
        );
    }

    /// Explain which tag union payloads don't support equality
    fn explainTagUnionEqualityFailure(
        self: *Self,
        report: *Report,
        tag_union: snapshot.SnapshotTagUnion,
        type_names: *const snapshot.Store.VariableNames,
    ) Allocator.Error!bool {
        const Tags = struct {
            type_names: *const snapshot.Store.VariableNames,
            names: []const Ident.Idx,
            args: []const @FieldType(snapshot.SnapshotTag, "args"),
            len: usize,

            fn supportsEquality(tags: @This(), builder: *Self, index: usize) bool {
                for (builder.snapshots.?.sliceVars(tags.args[index])) |arg_content_idx| {
                    if (!builder.snapshotSupportsEquality(arg_content_idx)) return false;
                }
                return true;
            }

            fn explain(tags: @This(), builder: *Self, rep: *Report, index: usize) Allocator.Error!void {
                const args = builder.snapshots.?.sliceVars(tags.args[index]);
                const tag_name = builder.can_ir.getIdentText(tags.names[index]);
                try rep.document.addText("    ");
                try rep.document.addAnnotated(tag_name, .emphasized);

                // Show the problematic payload types
                if (args.len > 0) {
                    try rep.document.addText(" (");
                    var first = true;
                    for (args) |arg_content_idx| {
                        if (!first) try rep.document.addText(", ");
                        first = false;

                        const arg_type_str = try builder.addPartString(rep, arg_content_idx, tags.type_names, .omitted);
                        try rep.document.addAnnotated(arg_type_str, .type_variable);
                    }
                    try rep.document.addText(")");
                }
                try rep.document.addLineBreak();

                // Explain WHY each problematic payload doesn't support equality
                for (args) |arg_content_idx| {
                    if (!builder.snapshotSupportsEquality(arg_content_idx)) {
                        _ = try builder.explainWhyNoEquality(rep, arg_content_idx, "        ");
                    }
                }
            }
        };
        const tags = self.snapshots.?.sliceTags(tag_union.tags);
        return self.explainEqualityFailure(
            report,
            Tags{ .type_names = type_names, .names = tags.items(.name), .args = tags.items(.args), .len = tags.len },
            "This tag union does not support equality because these tags have payload types that don't support ",
            " Tag unions only have an ",
            " method if all of their payload types have ",
        );
    }

    /// Check if a snapshotted type supports equality
    fn snapshotSupportsEquality(self: *Self, content_idx: snapshot.SnapshotContentIdx) bool {
        const content = self.snapshots.?.getContentUnwrapAlias(content_idx);
        return switch (content) {
            .structure => |s| switch (s) {
                // Functions never support equality
                .fn_pure, .fn_effectful, .fn_unbound => false,
                // Empty types trivially support equality
                .empty_record, .empty_tag_union => true,
                // Records: all fields must support equality
                .record => |record| {
                    const fields = self.snapshots.?.sliceRecordFields(record.fields);
                    for (fields.items(.content)) |field_content| {
                        if (!self.snapshotSupportsEquality(field_content)) return false;
                    }
                    return true;
                },
                // Tuples: all elements must support equality
                .tuple => |tuple| {
                    const elems = self.snapshots.?.sliceVars(tuple.elems);
                    for (elems) |elem_content| {
                        if (!self.snapshotSupportsEquality(elem_content)) return false;
                    }
                    return true;
                },
                // Tag unions: all payloads must support equality
                .tag_union => |tag_union| {
                    const tags_slice = self.snapshots.?.sliceTags(tag_union.tags);
                    for (tags_slice.items(.args)) |tag_args| {
                        const args = self.snapshots.?.sliceVars(tag_args);
                        for (args) |arg_content| {
                            if (!self.snapshotSupportsEquality(arg_content)) return false;
                        }
                    }
                    return true;
                },
                // Nominal types: check the backing type (first element in vars)
                .nominal_type => |nominal| {
                    const vars = self.snapshots.?.sliceVars(nominal.vars);
                    if (vars.len > 0) {
                        // First var is the backing type
                        return self.snapshotSupportsEquality(vars[0]);
                    }
                    return true;
                },
                // Other types (box, etc.) assumed to support equality
                .box => true,
            },
            // Aliases: check the underlying type
            .alias => |alias| self.snapshotSupportsEquality(alias.backing),
            // Other types (flex, rigid, recursive, err) assumed to support equality
            .flex, .rigid, .recursive, .err => true,
        };
    }

    /// Explain why a type doesn't support equality, adding the explanation to the report.
    /// Returns true if an explanation was added.
    fn explainWhyNoEquality(self: *Self, report: *Report, content_idx: snapshot.SnapshotContentIdx, indent: []const u8) Allocator.Error!bool {
        const content = self.snapshots.?.getContentUnwrapAlias(content_idx);
        switch (content) {
            .structure => |s| switch (s) {
                .fn_pure, .fn_effectful, .fn_unbound => {
                    try report.document.addText(indent);
                    try report.document.addReflowingText("Function equality is not supported.");
                    try report.document.addLineBreak();
                    return true;
                },
                .record => |record| {
                    const fields = self.snapshots.?.sliceRecordFields(record.fields);
                    const field_names = fields.items(.name);
                    const field_contents = fields.items(.content);
                    for (field_names, field_contents) |name, field_content| {
                        if (!self.snapshotSupportsEquality(field_content)) {
                            const field_name = self.can_ir.getIdentText(name);
                            try report.document.addText(indent);
                            try report.document.addReflowingText("The ");
                            try report.document.addAnnotated(field_name, .emphasized);
                            try report.document.addReflowingText(" field doesn't support equality:");
                            try report.document.addLineBreak();
                            // Recurse with more indent
                            const deeper_indent = try self.allocDeeperIndent(indent);
                            defer self.gpa.free(deeper_indent);
                            _ = try self.explainWhyNoEquality(report, field_content, deeper_indent);
                            return true;
                        }
                    }
                    return false;
                },
                .tuple => |tuple| {
                    const elems = self.snapshots.?.sliceVars(tuple.elems);
                    for (elems, 0..) |elem_content, i| {
                        if (!self.snapshotSupportsEquality(elem_content)) {
                            try report.document.addText(indent);
                            try report.document.addReflowingText("Element ");
                            try self.addAnnotatedFmt(report, "{d}", .{i}, .emphasized);
                            try report.document.addReflowingText(" doesn't support equality:");
                            try report.document.addLineBreak();
                            // Recurse with more indent
                            const deeper_indent = try self.allocDeeperIndent(indent);
                            defer self.gpa.free(deeper_indent);
                            _ = try self.explainWhyNoEquality(report, elem_content, deeper_indent);
                            return true;
                        }
                    }
                    return false;
                },
                .tag_union => |tag_union| {
                    const tags_slice = self.snapshots.?.sliceTags(tag_union.tags);
                    const tag_names = tags_slice.items(.name);
                    const tag_args_list = tags_slice.items(.args);
                    for (tag_names, tag_args_list) |name, tag_args| {
                        const args = self.snapshots.?.sliceVars(tag_args);
                        for (args, 0..) |arg_content, i| {
                            if (!self.snapshotSupportsEquality(arg_content)) {
                                const tag_name = self.can_ir.getIdentText(name);
                                try report.document.addText(indent);
                                try report.document.addReflowingText("The ");
                                try report.document.addAnnotated(tag_name, .emphasized);
                                if (args.len > 1) {
                                    try self.addReflowingTextFmt(report, " tag's payload {d}", .{i});
                                } else {
                                    try report.document.addReflowingText(" tag's payload");
                                }
                                try report.document.addReflowingText(" doesn't support equality:");
                                try report.document.addLineBreak();
                                // Recurse with more indent
                                const deeper_indent = try self.allocDeeperIndent(indent);
                                defer self.gpa.free(deeper_indent);
                                _ = try self.explainWhyNoEquality(report, arg_content, deeper_indent);
                                return true;
                            }
                        }
                    }
                    return false;
                },
                .nominal_type => |nominal| {
                    const vars = self.snapshots.?.sliceVars(nominal.vars);
                    if (vars.len > 0) {
                        const backing = vars[0];
                        if (!self.snapshotSupportsEquality(backing)) {
                            const nominal_name = self.can_ir.getIdentText(nominal.ident.ident_idx);
                            try report.document.addText(indent);
                            try report.document.addReflowingText("The ");
                            try report.document.addAnnotated(nominal_name, .emphasized);
                            try report.document.addReflowingText(" type's backing structure doesn't support equality:");
                            try report.document.addLineBreak();
                            // Recurse with more indent
                            const deeper_indent = try self.allocDeeperIndent(indent);
                            defer self.gpa.free(deeper_indent);
                            _ = try self.explainWhyNoEquality(report, backing, deeper_indent);
                            return true;
                        }
                    }
                    return false;
                },
                .box, .empty_record, .empty_tag_union => return false,
            },
            .alias => |alias| {
                if (!self.snapshotSupportsEquality(alias.backing)) {
                    return try self.explainWhyNoEquality(report, alias.backing, indent);
                }
                return false;
            },
            .flex, .rigid, .recursive, .err => return false,
        }
    }

    /// Build a report for infinite type recursion (e.g., `func = |a| func([a])` creates `a = List(a)`)
    /// Build a report for a nominal type declaration whose backing recursion
    /// is invalid (structurally infinite, or anonymous recursion that never
    /// passes back through a nominal declaration).
    fn buildInvalidNominalDeclRecursionReport(self: *Self, data: InvalidNominalDeclRecursion) Allocator.Error!Report {
        // Look up display name in import mapping (handles auto-imported builtin types)
        const type_name_ident = if (self.import_mapping.get(data.type_name)) |display_ident|
            display_ident
        else
            data.type_name;

        var report = try Report.init(self.gpa, "Invalid Recursive Type", "", .runtime_error, .source);
        errdefer report.deinit();

        switch (data.kind) {
            .infinite => try D.renderSliceInto(&.{
                D.bytes("The nominal type"),
                D.ident(type_name_ident).withAnnotation(.type_variable),
                D.bytes("refers to itself in a way that would make it infinite."),
            }, self, &report, &report.headline),
            .anonymous => try D.renderSliceInto(&.{
                D.bytes("The nominal type"),
                D.ident(type_name_ident).withAnnotation(.type_variable),
                D.bytes("contains recursion that never passes back through a nominal type."),
            }, self, &report, &report.headline),
            .growing_args => try D.renderSliceInto(&.{
                D.bytes("The nominal type"),
                D.ident(type_name_ident).withAnnotation(.type_variable),
                D.bytes("passes changing type arguments to its own recursion, so it would need infinitely many instantiations."),
            }, self, &report, &report.headline),
            .reordered_args => try D.renderSliceInto(&.{
                D.bytes("The nominal type"),
                D.ident(type_name_ident).withAnnotation(.type_variable),
                D.bytes("passes its type arguments to its own recursion in a different order."),
            }, self, &report, &report.headline),
        }

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Its definition is:"),
        }, self, &report);
        try report.document.addLineBreaks(2);

        const actual_type_str = try report.addOwnedString(try self.getFormattedString(data.snapshot));
        try report.document.addCodeBlock(actual_type_str);
        try report.document.addLineBreaks(2);

        switch (data.kind) {
            .infinite, .anonymous => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("Recursion in a nominal type is only allowed inside a tag union payload or record field—for example"),
                D.bytes("ConsList(a) := [Nil, Cons(a, ConsList(a))]").withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report),
            .growing_args => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("A recursive use of a nominal type must pass each of its type parameters through unchanged, like"),
                D.bytes("Tree(a) := [Leaf(a), Node(Tree(a), Tree(a))]").withAnnotation(.inline_code),
                D.bytes(", or apply it to a type with no type variables, like").withNoPrecedingSpace(),
                D.bytes("Chain(a) := [End, Link(a, Chain(Str))]").withAnnotation(.inline_code),
                D.bytes(". An argument that wraps a type parameter, like").withNoPrecedingSpace(),
                D.bytes("Nest(List(a))").withAnnotation(.inline_code),
                D.bytes("inside the declaration of"),
                D.bytes("Nest(a)").withAnnotation(.inline_code),
                D.bytes(", would create a different type at every level of the recursion.").withNoPrecedingSpace(),
            }, self, &report),
            .reordered_args => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("A recursive use of a nominal type must pass each of its type parameters through unchanged, like"),
                D.bytes("Tree(a) := [Leaf(a), Node(Tree(a), Tree(a))]").withAnnotation(.inline_code),
                D.bytes(", or apply it to a type with no type variables, like").withNoPrecedingSpace(),
                D.bytes("Chain(a) := [End, Link(a, Chain(Str))]").withAnnotation(.inline_code),
                D.bytes(". Arguments in a different order, like").withNoPrecedingSpace(),
                D.bytes("Flip(b, a)").withAnnotation(.inline_code),
                D.bytes("inside the declaration of"),
                D.bytes("Flip(a, b)").withAnnotation(.inline_code),
                D.bytes(", would make each level of the recursion a different type from the one around it.").withNoPrecedingSpace(),
            }, self, &report),
        }

        return report;
    }

    fn buildInfiniteTypeReport(self: *Self, data: VarWithSnapshot) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Infinite Type", "I am inferring a weird self-referential type.", .runtime_error, .source);
        errdefer report.deinit();

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Here is my best effort at writing down the type. You will see"),
            D.bytes("<RecursiveType>").withAnnotation(.inline_code),
            D.bytes("for parts of the type that repeat infinitely."),
        }, self, &report);
        try report.document.addLineBreaks(2);

        const actual_type_str = try report.addOwnedString(try self.getFormattedString(data.snapshot));
        try report.document.addCodeBlock(actual_type_str);
        try report.document.addLineBreak();

        return report;
    }

    /// Build a report for infinite type recursion (e.g., `func = |a| func([a])` creates `a = List(a)`)
    fn buildRowLabelConflictReport(self: *Self, data: RowLabelConflict) Allocator.Error!Report {
        const title, const noun, const conflict, const rule = switch (data.row_kind) {
            .tag_union => .{ "Conflicting Tag", "tag", "comes from two places with different payloads.", "A tag union has each tag once, so every occurrence of a tag must have the same payload." },
            .record => .{ "Conflicting Field", "field", "would be in the same record twice.", "A record has each field once. When a type or a pattern names a field next to `..`, the `..` part holds only the record's other fields." },
        };
        var report = try Report.init(self.gpa, title, "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.ident(data.label).withAnnotation(.inline_code),
            D.bytes(noun),
            D.bytes(conflict),
        }, self, &report, &report.headline);

        // The first source region is the report's location: the value whose
        // type holds both occurrences when checking knows it, otherwise the
        // outer occurrence.
        if (data.value_region) |value_region| {
            try self.addSourceHighlightRegion(&report, value_region);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("One comes from here:")}, self, &report);
            try report.document.addLineBreak();
            try self.addSourceHighlightRegion(&report, data.outer_region);
            try report.document.addLineBreak();
        } else {
            try self.addSourceHighlightRegion(&report, data.outer_region);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("Here it is:")}, self, &report);
            try report.document.addLineBreak();
        }
        try report.document.addLineBreak();
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(data.outer_snapshot)));
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{D.bytes("It also comes from here:")}, self, &report);
        try report.document.addLineBreak();
        try self.addSourceHighlightRegion(&report, data.inner_region);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes("where it is:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(data.inner_snapshot)));
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{D.bytes(rule)}, self, &report);
        return report;
    }

    /// Build a report for a use, on a record pattern's rest binder, of a field
    /// the pattern takes out.
    fn buildRestFieldTakenReport(self: *Self, data: RestFieldTaken) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Missing Field", "", .runtime_error, .source);
        errdefer report.deinit();
        const field = D.ident(data.field_name).withAnnotation(.inline_code);
        const rest = D.ident(data.rest_name).withAnnotation(.inline_code);
        try D.renderSliceInto(&.{
            D.bytes("The"),
            rest,
            D.bytes("record does not have a field named"),
            field,
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, data.field_region);
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("This pattern takes"),
            field,
            D.bytes("out of the record, so"),
            rest,
            D.bytes("holds only the other fields:"),
        }, self, &report);
        try report.document.addLineBreak();
        try self.addSourceHighlightRegion(&report, data.pattern_region);
        try report.document.addLineBreak();
        switch (data.use) {
            .access => try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("Get"),
                field,
                D.bytes("from the pattern instead of from"),
                rest,
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report),
            .update => {
                try D.renderSlice(&.{
                    D.bytes("Note:").withAnnotation(.underline),
                    D.bytes("You cannot add new fields to a record with the record update syntax."),
                }, self, &report);
                try report.document.addLineBreaks(2);
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("To change"),
                    field,
                    D.bytes("and keep the other fields, give the whole record a name and update that."),
                }, self, &report);
            },
        }
        return report;
    }

    fn buildAnonymousRecursionReport(self: *Self, data: VarWithSnapshot) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Anonymous Recursion", "", .runtime_error, .source);
        errdefer report.deinit();
        if (data.def_name) |def_name| {
            try D.renderSliceInto(&.{
                D.bytes("I am inferring a recursive type that has no name somewhere in"),
                D.ident(def_name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("I am inferring a recursive type that has no name."),
            }, self, &report, &report.headline);
        }

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Here is the type I'm inferring. You will see"),
            D.bytes("<RecursiveType>").withAnnotation(.inline_code),
            D.bytes("for parts of the type that repeat."),
        }, self, &report);
        try report.document.addLineBreaks(2);

        const actual_type_str = try report.addOwnedString(try self.getFormattedString(data.snapshot));
        try report.document.addCodeBlock(actual_type_str);
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Recursive types are only allowed through nominal types."),
            D.bytes("If you need a recursive data structure, define a nominal type using"),
            D.bytes(":=").withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report);

        return report;
    }

    fn buildLocalTypeEscapeReport(self: *Self, data: LocalTypeEscape) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Local Type Escapes", "", .runtime_error, .source);
        errdefer report.deinit();
        const subject: D = if (data.def_name) |def_name| D.ident(def_name).withAnnotation(.inline_code) else D.bytes("this definition");
        if (data.owner_name) |owner_name| {
            try D.renderSliceInto(&.{
                D.bytes("The type of"),
                subject,
                D.bytes("uses"),
                D.ident(data.type_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("a type that depends on the type variable"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes("of"),
                D.ident(owner_name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("The type of"),
                subject,
                D.bytes("uses"),
                D.ident(data.type_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("a type that depends on the type variable"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        }

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{D.bytes("Its type is:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(data.def_snapshot)));
        try report.document.addLineBreaks(2);

        try D.renderSlice(&.{
            D.ident(data.type_name).withAnnotation(.inline_code),
            D.bytes("is declared here:"),
        }, self, &report);
        try report.document.addLineBreak();
        try self.addSourceRegionOf(&report.document, data.type_region, .dimmed);
        try report.document.addLineBreak();

        if (data.owner_name) |owner_name| {
            try D.renderSlice(&.{
                D.bytes("Because"),
                D.ident(data.type_name).withAnnotation(.inline_code),
                D.bytes("depends on"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes("from"),
                D.ident(owner_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("each use of"),
                D.ident(owner_name).withAnnotation(.inline_code),
                D.bytes("at a different"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes("gives it a different type, so it can't be used outside"),
                D.ident(owner_name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("Because"),
                D.ident(data.type_name).withAnnotation(.inline_code),
                D.bytes("depends on"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("it can't be used outside the function that introduces"),
                D.ident(data.var_name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, &report);
        }
        try report.document.addLineBreaks(2);

        const parameterized = blk: {
            const text = try std.fmt.allocPrint(self.gpa, "{s}({s})", .{ self.can_ir.getIdentText(data.type_name), self.can_ir.getIdentText(data.var_name) });
            defer self.gpa.free(text);
            break :blk try report.addOwnedString(text);
        };
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Declare"),
            D.ident(data.type_name).withAnnotation(.inline_code),
            D.bytes("at the top level with a type parameter, like"),
            D.bytes(parameterized).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("so each use says which"),
            D.ident(data.var_name).withAnnotation(.inline_code),
            D.bytes("it means."),
        }, self, &report);

        return report;
    }

    fn buildPolymorphicValueReport(self: *Self, data: VarWithSnapshot) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Polymorphic Value", "This top-level value still has an unresolved polymorphic type.", .runtime_error, .source);
        errdefer report.deinit();

        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        const type_str = try report.addOwnedString(try self.getFormattedString(data.snapshot));
        try report.document.addLineBreak();
        try report.document.addReflowingText("Its type is:");
        try report.document.addLineBreak();
        try report.document.addAnnotated(type_str, .code_block);
        try report.document.addLineBreak();
        try report.document.addReflowingText("Add an annotation or use this value in a way that fixes its concrete type.");

        return report;
    }

    fn buildPlatformHostedSection(self: *Self, data: PlatformHostedSection) Allocator.Error!Report {
        const name = self.problems.getExtraString(data.name);
        var report = try Report.init(self.gpa, "Invalid Hosted Section", "", .runtime_error, .source);
        errdefer report.deinit();
        switch (data.reason) {
            .function_not_in_section => try D.renderSliceInto(&.{
                D.bytes("This platform declares a hosted function named"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but the platform header's"),
                D.bytes("hosted").withAnnotation(.inline_code),
                D.bytes("section has no entry for it. Every hosted function needs an entry mapping a linker symbol to it."),
            }, self, &report, &report.headline),
            .unknown_function => try D.renderSliceInto(&.{
                D.bytes("The platform header's"),
                D.bytes("hosted").withAnnotation(.inline_code),
                D.bytes("section has an entry for"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but no exposed module declares a hosted function with that name."),
            }, self, &report, &report.headline),
            .function_has_implementation => try D.renderSliceInto(&.{
                D.bytes("The platform header's"),
                D.bytes("hosted").withAnnotation(.inline_code),
                D.bytes("section has an entry for"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but that function has an implementation. Hosted functions must have a type annotation without a Roc implementation."),
            }, self, &report, &report.headline),
            .duplicate_function => try D.renderSliceInto(&.{
                D.bytes("The platform header's"),
                D.bytes("hosted").withAnnotation(.inline_code),
                D.bytes("section maps the hosted function"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes("to more than one linker symbol. Each hosted function takes exactly one entry."),
            }, self, &report, &report.headline),
            .duplicate_symbol => try D.renderSliceInto(&.{
                D.bytes("The platform header maps more than one function to the linker symbol"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
                D.bytes("Each provides and hosted entry needs a distinct symbol."),
            }, self, &report, &report.headline),
            .invalid_symbol => try D.renderSliceInto(&.{
                D.bytes("The platform header uses the linker symbol"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but linker symbols in platform headers must be valid C identifiers: start with a letter or underscore, followed by only letters, digits, and underscores."),
            }, self, &report, &report.headline),
            .reserved_symbol => try D.renderSliceInto(&.{
                D.bytes("The platform header uses the linker symbol"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but that name is reserved for the Roc runtime. Pick a different symbol."),
            }, self, &report, &report.headline),
            .reserved_prefix => try D.renderSliceInto(&.{
                D.bytes("The platform header uses the linker symbol"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("but the"),
                D.bytes("roc__").withAnnotation(.inline_code),
                D.bytes("prefix is reserved for symbols the Roc compiler generates internally. Pick a different symbol."),
            }, self, &report, &report.headline),
        }

        return report;
    }

    fn buildPlatformDefNotFound(self: *Self, data: PlatformDefNotFound) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Missing Platform Required Definition", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The platform expects your"),
            D.bytes("app").withAnnotation(.inline_code),
            D.bytes("module to expose a definition named"),
            D.ident(data.expected_def_ident).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("but I couldn't find one."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, data.app_region);
        try report.document.addLineBreak();
        try self.addPlatformRequirementSourceHighlight(&report, data.platform_region);
        try report.document.addLineBreak();

        switch (data.ctx) {
            .not_found => {
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("Define and expose"),
                    D.ident(data.expected_def_ident).withAnnotation(.inline_code),
                    D.bytes("in your app header."),
                }, self, &report);
            },
            .found_but_not_exported => {
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("You have a definition named"),
                    D.ident(data.expected_def_ident).withAnnotation(.inline_code),
                    D.bytes(",").withNoPrecedingSpace(),
                    D.bytes("but it is not listed in your"),
                    D.bytes("app").withAnnotation(.inline_code),
                    D.bytes("header. Add it there so the platform can use it."),
                }, self, &report);
            },
        }

        return report;
    }

    /// Build a report that highlights `region` and follows it with `details`.
    fn buildHighlightedRegionReport(
        self: *Self,
        title: []const u8,
        headline: []const u8,
        severity: reporting.Severity,
        region: Region,
        details: []const D,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, title, headline, severity, .source);
        errdefer report.deinit();

        try self.addSourceHighlightRegion(&report, region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(details, self, &report);
        return report;
    }

    fn buildPolymorphicRecursionReport(self: *Self, data: PolymorphicRecursion) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Polymorphic Recursion", "This use passes changing types to a recursion.", .runtime_error, data.region, &.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("A function that reaches itself again, directly or through other functions, must pass each of its type variables through unchanged, or use types with no type variables. An argument that wraps a type variable, like"),
            D.bytes("f([x])").withAnnotation(.inline_code),
            D.bytes("inside"),
            D.bytes("f : a -> U64").withAnnotation(.inline_code),
            D.bytes("would use the function at a different type at every level of the recursion."),
        });
    }

    fn buildHostedUnboxedFunctionReport(self: *Self, data: HostedUnboxedFunction) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Hosted Function Requires Boxed Lambda", "Host-visible functions must be boxed.", .runtime_error, data.region, &.{
            D.bytes(self.problems.getExtraString(data.path)).withAnnotation(.inline_code),
            D.bytes("contains an unboxed"),
            D.bytes("function").withAnnotation(.inline_code),
            D.bytes("value. Make that value the immediate payload of its own Box, or box a record, tuple, list, tag, or user type that holds it. An argument or result of a boxed function does not count, because the host passes and receives those values itself."),
        });
    }

    fn buildHostedFunctionNotEffectfulReport(self: *Self, data: HostedFunctionNotEffectful) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Hosted Function Must Be Effectful", "Every function the host provides is effectful.", .runtime_error, data.region, &.{
            D.bytes("Every use of it crashes at runtime until it is declared with"),
            D.bytes("=>").withAnnotation(.inline_code),
            D.bytes("instead of"),
            D.bytes("->").withAnnotation(.inline_code),
            D.bytes("like every other hosted function."),
        });
    }

    fn buildHostedTypeVariableNotBoxedReport(self: *Self, data: HostedTypeVariableNotBoxed) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Hosted Type Variable Must Be Boxed", "A hosted function's type variables can only appear inside a Box.", .runtime_error, data.region, &.{
            D.bytes("The host has one C signature for every use of this function, so it can only receive or return a value of an unknown type through a pointer. Wrap each type variable in"),
            D.bytes("Box").withAnnotation(.inline_code),
            D.bytes("so the host only ever sees that pointer."),
        });
    }

    fn buildHostedTypeVariableWithoutSourceReport(self: *Self, data: HostedTypeVariableWithoutSource) Allocator.Error!Report {
        const explanation = [_]D{
            D.bytes("The host has to be able to build every value this hosted function gives back from the values Roc gives it, using an argument's value directly, a parameter of a function the host returns, or the result of a callback it can call because it has everything that callback needs. Nothing Roc gives the host supplies a value of this type where the result needs one. Every caller chooses the variable's type, and the host cannot know which type was chosen, so it has no value of that type to give. Take an argument whose type fixes the variable, like a"),
            D.bytes("Box(a)").withAnnotation(.inline_code),
            D.bytes("or a typed handle such as"),
            D.bytes("Capability(a)").withAnnotation(.inline_code),
            D.bytes("."),
        };
        if (data.variable) |variable| {
            return self.buildHighlightedRegionReport("Hosted Type Variable Has No Source", "The host has no way to obtain a value of this type variable's type.", .runtime_error, data.region, &([_]D{
                D.bytes("The result of this hosted function mentions the type variable"),
                D.ident(variable).withAnnotation(.inline_code),
                D.bytes("."),
            } ++ explanation));
        }
        return self.buildHighlightedRegionReport("Hosted Type Variable Has No Source", "The host has no way to obtain a value of this type variable's type.", .runtime_error, data.region, &([_]D{
            D.bytes("The result of this hosted function mentions a type variable."),
        } ++ explanation));
    }

    fn buildPolymorphicProvidedFunctionReport(self: *Self, data: problem_mod.PolymorphicProvidedFunction) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Polymorphic Provided Function", "A function provided to the host cannot have type variables.", .runtime_error, .source);
        errdefer report.deinit();
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("Its type is:");
        try report.document.addLineBreak();
        try report.document.addAnnotated(try report.addOwnedString(try self.getFormattedString(data.snapshot)), .code_block);
        try report.document.addLineBreaks(2);
        try report.document.addReflowingText("The host cannot instantiate a polymorphic Roc function. Give this entrypoint a monomorphic type; platform abstract aliases are allowed.");
        if (data.suggestion) |suggestion| {
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("Use"),
                D.ident(suggestion.alias).withAnnotation(.inline_code),
                D.bytes("instead of"),
                D.ident(suggestion.variable).withAnnotation(.inline_code),
                D.bytes("here. The lowercase variable in this function's type is independent of the platform requirement's binder."),
            }, self, &report);
        }
        return report;
    }

    fn buildHostBoundaryOpenRowReport(self: *Self, data: HostBoundaryOpenRow) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Host Boundary Requires Closed Rows", "Host-bound types cannot contain open record or tag-union rows.", .runtime_error, data.region, &.{
            D.bytes("Close every record and tag-union row in this type before it crosses the host boundary."),
        });
    }

    fn buildHostBoundaryOptionalFieldReport(self: *Self, data: HostBoundaryOptionalField) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Host Boundary Forbids Optional Fields", "Host-bound types cannot contain `?:` record fields.", .runtime_error, data.region, &.{
            D.bytes("Replace each"),
            D.bytes("?:").withAnnotation(.inline_code),
            D.bytes("field with a required field whose value explicitly represents absence before it crosses the host boundary."),
        });
    }

    fn buildEffectfulTopLevelReport(self: *Self, data: EffectfulTopLevel) Allocator.Error!Report {
        return self.buildEffectCauseReport("Effectful Top Level Value", "This top-level definition", " while initializing.", data.region, data.cause, switch (data.cause.kind) {
            .effectful_call => "Move the call into a function body so it runs when the function is called.",
            .stream_for_loop => "Move the loop into a function body so it runs when the function is called.",
        });
    }

    fn buildEffectfulComptimeExpressionReport(self: *Self, data: EffectfulComptimeExpression) Allocator.Error!Report {
        return self.buildEffectCauseReport("Effectful Compile Time Expression", "This REPL expression", ", but REPL expressions are evaluated at compile time.", data.region, data.cause, "Use a pure expression here, or run effectful code from a Roc application.");
    }

    fn buildEffectfulExpectReport(self: *Self, data: EffectfulExpect) Allocator.Error!Report {
        var report = try self.buildEffectCauseReport("Effectful Expect", "This expect", " while evaluating its condition.", data.region, data.cause, "Keep expect conditions pure, and test effectful behavior from a function body instead.");
        report.expect_performs_effects = true;
        return report;
    }

    /// A report on `region` whose headline is `subject`, what makes it
    /// effectful, then `rest`. It also shows the effect's cause, unless the
    /// cause is all of `region`, then `advice`.
    fn buildEffectCauseReport(
        self: *Self,
        title: []const u8,
        subject: []const u8,
        rest: []const u8,
        region: Region,
        cause: EffectCause,
        advice: []const u8,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, title, "", .runtime_error, .source);
        errdefer report.deinit();
        try report.headline.addReflowingText(subject);
        try self.addEffectCauseHeadline(&report, cause.kind, rest);

        try self.addSourceHighlightRegion(&report, region);
        if (!cause.region.eq(region)) try self.appendEffectCause(&report, cause, .error_highlight);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes(advice)}, self, &report);
        return report;
    }

    /// Continue `report`'s headline with what makes the code effectful
    /// ("calls an effectful function" or "runs a `for!` loop"), then `rest`,
    /// which starts with its own space or punctuation.
    fn addEffectCauseHeadline(self: *Self, report: *Report, kind: EffectCause.Kind, rest: []const u8) Allocator.Error!void {
        try report.headline.addReflowingText(" ");
        switch (kind) {
            .effectful_call => try report.headline.addReflowingText("calls an effectful function"),
            .stream_for_loop => try D.renderSliceInto(&.{
                D.bytes("runs a"),
                D.bytes("for!").withAnnotation(.inline_code),
                D.bytes("loop"),
            }, self, report, &report.headline),
        }
        try report.headline.addReflowingText(rest);
    }

    /// Show the operation that makes checked code effectful.
    fn appendEffectCause(self: *Self, report: *Report, cause: EffectCause, highlight: reporting.Annotation) Allocator.Error!void {
        try report.document.addLineBreaks(2);
        switch (cause.kind) {
            .effectful_call => try D.renderSlice(&.{
                D.bytes("It calls an effectful function here:"),
            }, self, report),
            .stream_for_loop => try D.renderSlice(&.{
                D.bytes("It runs a"),
                D.bytes("for!").withAnnotation(.inline_code),
                D.bytes("loop here:"),
            }, self, report),
        }
        try report.document.addLineBreak();
        try self.addSourceRegionOf(&report.document, cause.region, highlight);
    }

    /// Whether a mismatch's root types are a pure function expected and an
    /// effectful one found.
    fn rootTypesExpectPureGotEffectful(self: *Self, types: TypePair) Allocator.Error!bool {
        const hints = try diff.compareTypes(
            self.snapshots.?,
            self.module_env.getIdentStoreConst(),
            types.expected_snapshot,
            types.actual_snapshot,
            self.gpa,
            &self.diff_fields,
            &self.diff_tags,
        );
        for (hints.slice()) |hint| switch (hint) {
            .effect_mismatch => |em| switch (em.expected) {
                .pure => return true,
                .effectful => {},
            },
            .arity_mismatch, .fields_missing, .field_typo, .tag_typo, .ext_mismatch, .field_presence_mismatch, .field_default_mismatch => {},
        };
        return false;
    }

    /// A function written under a pure (`->`) annotation whose body is
    /// effectful.
    fn buildEffectfulBodyPureAnnotationReport(
        self: *Self,
        mismatch: TypeMismatch,
        body: EffectfulBody,
        annotation_region: Region,
    ) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Effectful Function Annotated As Pure", "", .runtime_error, .source);
        errdefer report.deinit();
        try report.headline.addReflowingText("This function is annotated as pure, but its body");
        try self.addEffectCauseHeadline(&report, body.cause.kind, ".");

        try self.addSourceHighlightRegion(&report, mismatch.actual_region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("The annotation uses the"),
            D.bytes("->").withAnnotation(.inline_code),
            D.bytes("arrow before the function's return type, which means pure:"),
        }, self, &report);
        try report.document.addLineBreak();
        try self.addSourceRegionOf(&report.document, annotation_region, .error_highlight);

        try self.appendEffectCause(&report, body.cause, .error_highlight);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes("Its type is:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(mismatch.types.actual_snapshot)));
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{D.bytes("But the annotation says it should be:")}, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(try report.addOwnedString(try self.getFormattedString(mismatch.types.expected_snapshot)));

        try report.document.addLineBreaks(2);
        if (body.name_lacks_bang) {
            try D.renderSlice(&.{
                D.bytes("If it should be effectful, replace this"),
                D.bytes("->").withAnnotation(.inline_code),
                D.bytes("with"),
                D.bytes("=>").withAnnotation(.inline_code),
                D.bytes("in the annotation and add"),
                D.bytes("!").withAnnotation(.inline_code),
                D.bytes("to the end of its name. Otherwise, remove the effect from its body."),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("If it should be effectful, replace this"),
                D.bytes("->").withAnnotation(.inline_code),
                D.bytes("with"),
                D.bytes("=>").withAnnotation(.inline_code),
                D.bytes("in the annotation. Otherwise, remove the effect from its body."),
            }, self, &report);
        }
        return report;
    }

    fn buildEffectfulFunctionNameReport(self: *Self, data: EffectfulFunctionName) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Effectful Function Name", "", .warning, .source);
        errdefer report.deinit();
        switch (data.cause) {
            .body => |cause| {
                try report.headline.addReflowingText("This function");
                try self.addEffectCauseHeadline(&report, cause.kind, ",");
            },
            .hosted => try report.headline.addReflowingText("This function is provided by the host,"),
        }
        try D.renderSliceInto(&.{
            D.bytes(" so there must be a"),
            D.bytes("!").withAnnotation(.inline_code),
            D.bytes("at the end of its name."),
        }, self, &report, &report.headline);

        try self.addSourceWarningRegion(&report, data.region);
        switch (data.cause) {
            .body => |cause| try self.appendEffectCause(&report, cause, .warning_highlight),
            .hosted => {},
        }

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Add a trailing"),
            D.bytes("!").withAnnotation(.inline_code),
            D.bytes("to this function name."),
        }, self, &report);
        return report;
    }

    fn buildAnnotationOnlyValueReport(self: *Self, data: AnnotationOnlyValue) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Declaration Has No Value", "This declaration has a type annotation but no implementation.", .warning, data.region, &.{
            D.bytes("Add a value body here, or put hosted functions in a platform type module so they are published through the host boundary."),
        });
    }

    /// A value whose tag row a host-boundary annotation wrote cannot be used
    /// as part of a wider union (design.md "Row Joins"): the hint says to
    /// write the value again, with the cases spelled out for its own tags.
    /// Explain why a use's record could not become what the use asked for:
    /// a use may close the record a function built or takes apart, or make
    /// it a nominal type with exactly its fields stored the same way, and
    /// nothing more (design.md "Uncommitted Record Tails").
    /// Show the `match` that closed the tag row the relation failed on, and
    /// the case its branches leave open when that is why it closed it.
    fn appendTagTailClosing(self: *Self, report: *Report, closing: problem_mod.TagTailClosing) Allocator.Error!void {
        try report.document.addLineBreaks(2);
        if (closing.uncovered_row) |row| {
            try D.renderSlice(&.{
                D.bytes("This"),
                D.bytes("match").withAnnotation(.inline_code),
                D.bytes("limits the tag union to the tags its branches name, because no branch handles"),
                D.bytes(try report.addOwnedString(self.problems.getExtraString(row))).withAnnotation(.inline_code),
                D.bytes(", where").withNoPrecedingSpace(),
                D.bytes(problem_mod.TagTailClosing.other_tag).withAnnotation(.inline_code),
                D.bytes("is a tag no branch names:"),
            }, self, report);
        } else {
            try D.renderSlice(&.{
                D.bytes("This"),
                D.bytes("match").withAnnotation(.inline_code),
                D.bytes("limits the tag union to the tags its branches name, because no branch handles any other tag:"),
            }, self, report);
        }
        try report.document.addLineBreak();
        try self.addSourceRegionOf(&report.document, self.can_ir.store.getExprRegion(closing.match_expr), .dimmed);
    }

    fn appendRecordTailRefusal(self: *Self, report: *Report, refusal: problem_mod.RecordTailRefusal) Allocator.Error!void {
        try report.document.addLineBreaks(2);
        switch (refusal) {
            .padded_nominal => |padded| {
                const nominal = padded.nominal;
                if (padded.taken_apart) {
                    try D.renderSlice(&.{
                        D.typeIdent(nominal).withAnnotation(.inline_code),
                        D.bytes("has more (anonymous) fields than the record this function takes apart, making it incompatible."),
                    }, self, report);
                    try report.document.addLineBreaks(2);
                    if (padded.omits_omittable_field) {
                        try self.renderNominalPatternHint(report, nominal, "{s}.{{ ..., .. }}", true);
                    } else {
                        try self.renderNominalPatternHint(report, nominal, "{s}.{{ ... }}", false);
                    }
                } else {
                    try D.renderSlice(&.{
                        D.typeIdent(nominal).withAnnotation(.inline_code),
                        D.bytes("has more (anonymous) fields than this, making it incompatible."),
                    }, self, report);
                    try report.document.addLineBreaks(2);
                    try self.renderNominalConstructorHint(report, nominal, null);
                }
            },
            .compared_plain => |nominal| {
                try D.renderSlice(&.{
                    D.bytes("The function that built this record compared or hashed it as a plain record, so it can't become"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
                try report.document.addLineBreaks(2);
                const constructor = try std.fmt.allocPrint(self.gpa, "{s}.{{ ... }}", .{self.nominalDisplayName(nominal)});
                defer self.gpa.free(constructor);
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("If you want"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(", you can write").withNoPrecedingSpace(),
                    D.bytes(try report.addOwnedString(constructor)).withAnnotation(.inline_code),
                    D.bytes("instead of"),
                    D.bytes("{ ... }").withAnnotation(.inline_code),
                    D.bytes("where this record is built, so the function compares it as"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(". You can also give the function that builds it a type annotation that says it's").withNoPrecedingSpace(),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
            },
            .compared_plain_tags => |nominal| {
                try D.renderSlice(&.{
                    D.bytes("The function that built this value compared or hashed it as a plain tag union, so it can't become"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
                try report.document.addLineBreaks(2);
                const qualifier = try std.fmt.allocPrint(self.gpa, "{s}.", .{self.nominalDisplayName(nominal)});
                defer self.gpa.free(qualifier);
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("If you want"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(", you can write its tags with"),
                    D.bytes(try report.addOwnedString(qualifier)).withAnnotation(.inline_code),
                    D.bytes("in front where this value is built, so the function compares it as"),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(". You can also give the function that builds it a type annotation that says it's").withNoPrecedingSpace(),
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
            },
            .added_field => |added| {
                const field = added.field;
                if (added.taken_apart) {
                    try D.renderSlice(&.{
                        D.bytes("This function takes apart a record that has no"),
                        D.ident(field).withAnnotation(.inline_code),
                        D.bytes("field, so it can't take a record that has one."),
                    }, self, report);
                    try report.document.addLineBreaks(2);
                    if (added.nominal) |nominal| {
                        try self.renderNominalPatternHint(report, nominal, "{s}.{{ ..., .. }}", true);
                    } else {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("End the function's record pattern with"),
                            D.bytes("..").withAnnotation(.inline_code),
                            D.bytes("so it accepts records with more fields, or give the function a type annotation whose record has"),
                            D.ident(field).withAnnotation(.inline_code),
                            D.bytes(".").withNoPrecedingSpace(),
                        }, self, report);
                    }
                } else {
                    try D.renderSlice(&.{
                        D.bytes("This record has no"),
                        D.ident(field).withAnnotation(.inline_code),
                        D.bytes("field. The function it came from built it without one, and a record can't gain fields after it's built."),
                    }, self, report);
                    try report.document.addLineBreaks(2);
                    if (added.nominal) |nominal| {
                        try self.renderNominalConstructorHint(report, nominal, field);
                    } else {
                        try D.renderSlice(&.{
                            D.bytes("Hint:").withAnnotation(.emphasized),
                            D.bytes("Add"),
                            D.ident(field).withAnnotation(.inline_code),
                            D.bytes("to the record where it's built. You can also give the function that builds it a type annotation whose record has"),
                            D.ident(field).withAnnotation(.inline_code),
                            D.bytes(".").withNoPrecedingSpace(),
                        }, self, report);
                    }
                }
            },
            .plain_record => |plain_row| try self.renderPlainRowRefusal(report, plain_row, .record),
            .plain_tag_union => |plain_row| try self.renderPlainRowRefusal(report, plain_row, .tag_union),
            .closed_tags_non_exhaustive => |nominal| {
                try D.renderSlice(&.{
                    D.typeIdent(nominal).withAnnotation(.inline_code),
                    D.bytes("is declared non-exhaustive: its tag list ends with"),
                    D.bytes("..").withAnnotation(.inline_code),
                    D.bytes(", so it may gain more tags later. This tag union has exactly the tags a").withNoPrecedingSpace(),
                    D.bytes("match").withAnnotation(.inline_code),
                    D.bytes("or pattern handles, so it can't hold a value of a type that may gain tags."),
                }, self, report);
                try report.document.addLineBreaks(2);
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("Wherever these tags are handled, handle every other tag too, for example with a"),
                    D.bytes("_").withAnnotation(.inline_code),
                    D.bytes("branch in a"),
                    D.bytes("match").withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, report);
            },
        }
    }

    /// Why a nominal type and a committed plain record or tag union don't
    /// relate, and the fixes that hold for this refusal: write the nominal in
    /// the annotation that says the value is plain, and, for a record of a
    /// nominal this module can build or take apart, convert between the two
    /// with the nominal's record syntax (design.md "Uncommitted Record
    /// Tails"). A nominal with anonymous fields is converted only by building
    /// it, so that fix is offered only where the plain record is the value.
    fn renderPlainRowRefusal(self: *Self, report: *Report, refusal: problem_mod.RecordTailRefusal.PlainRow, comptime row: enum { record, tag_union }) Allocator.Error!void {
        const nominal = refusal.nominal;
        const plain = switch (row) {
            .record => "plain record",
            .tag_union => "plain tag union",
        };
        const members = switch (row) {
            .record => "fields",
            .tag_union => "tags",
        };
        const row_type = switch (row) {
            .record => "record type",
            .tag_union => "tag union type",
        };
        const record_syntax = try std.fmt.allocPrint(self.gpa, "{s}.{{ ... }}", .{self.nominalDisplayName(nominal)});
        defer self.gpa.free(record_syntax);
        var docs: [24]D = undefined;
        var len: usize = 0;
        const anonymous_fields = [_]D{
            D.bytes("anonymous"),
            D.bytes("("),
            D.bytes("_").withAnnotation(.inline_code).withNoPrecedingSpace(),
            D.bytes(")").withNoPrecedingSpace(),
            D.bytes("fields"),
        };
        switch (refusal.plain_side) {
            .expected => {
                docs[len] = D.typeIdent(nominal).withAnnotation(.inline_code);
                len += 1;
                if (refusal.nominal_padded) {
                    docs[len] = D.bytes("is a nominal type with");
                    len += 1;
                    @memcpy(docs[len..][0..anonymous_fields.len], &anonymous_fields);
                    len += anonymous_fields.len;
                    docs[len] = D.bytes(", and a nominal type is never the same as a " ++ plain ++ ".").withNoPrecedingSpace();
                    len += 1;
                } else {
                    docs[len] = D.bytes("is a nominal type, and a nominal type is never the same as a " ++ plain ++ ", even one with exactly its " ++ members ++ ".");
                    len += 1;
                }
            },
            .actual => {
                docs[len] = D.bytes("A " ++ plain ++ " is never the same as a nominal type like");
                docs[len + 1] = D.typeIdent(nominal).withAnnotation(.inline_code);
                len += 2;
                if (refusal.nominal_padded) {
                    docs[len] = D.bytes(", which also has").withNoPrecedingSpace();
                    len += 1;
                    @memcpy(docs[len..][0..anonymous_fields.len], &anonymous_fields);
                    len += anonymous_fields.len;
                    docs[len] = D.bytes(".").withNoPrecedingSpace();
                    len += 1;
                } else {
                    docs[len] = D.bytes(", even when it has exactly its " ++ members ++ ".").withNoPrecedingSpace();
                    len += 1;
                }
            },
        }
        try D.renderSlice(docs[0..len], self, report);
        try report.document.addLineBreaks(2);
        len = 0;
        const annotation_hint = [_]D{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("To use"),
            D.typeIdent(nominal).withAnnotation(.inline_code),
            D.bytes("here, write"),
            D.typeIdent(nominal).withAnnotation(.inline_code),
            D.bytes("instead of the " ++ row_type ++ " in the type annotation that says it's a " ++ plain ++ "."),
        };
        @memcpy(docs[0..annotation_hint.len], &annotation_hint);
        len = annotation_hint.len;
        const converts_both_ways = row == .record and !refusal.nominal_opaque and !refusal.nominal_padded;
        const builds = row == .record and !refusal.nominal_opaque and refusal.nominal_padded and refusal.plain_side == .actual;
        if (converts_both_ways) {
            const syntax = try report.addOwnedString(record_syntax);
            const conversion = [_]D{
                D.bytes("You can also convert between"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes("and a plain record with"),
                D.bytes(syntax).withAnnotation(.inline_code),
                D.bytes(": build a value of type").withNoPrecedingSpace(),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes("from a record's fields, or take one apart and build a record from its fields."),
            };
            @memcpy(docs[len..][0..conversion.len], &conversion);
            len += conversion.len;
        } else if (builds) {
            const building = [_]D{
                D.bytes("You can also build"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes("from the record's fields with"),
                D.bytes(try report.addOwnedString(record_syntax)).withAnnotation(.inline_code),
                D.bytes(", which provides the anonymous fields automatically.").withNoPrecedingSpace(),
            };
            @memcpy(docs[len..][0..building.len], &building);
            len += building.len;
        }
        try D.renderSlice(docs[0..len], self, report);
    }

    /// The text of a nominal type's name as the report shows it.
    fn nominalDisplayName(self: *Self, nominal: Ident.Idx) []const u8 {
        const mapped = self.import_mapping.get(nominal) orelse nominal;
        return types_mod.TypeWriter.stripBuiltinQualification(self.can_ir.getIdent(mapped));
    }

    /// "If you want `Name`, you can write `Name.{ ... }` instead of
    /// `{ ... }` where this record is built, since that provides `field` (or
    /// the anonymous fields) automatically. You can also give the function
    /// that builds it a type annotation that says it's `Name`."
    fn renderNominalConstructorHint(self: *Self, report: *Report, nominal: Ident.Idx, field: ?Ident.Idx) Allocator.Error!void {
        const constructor = try std.fmt.allocPrint(self.gpa, "{s}.{{ ... }}", .{self.nominalDisplayName(nominal)});
        defer self.gpa.free(constructor);
        const provided: D = if (field) |name| D.ident(name).withAnnotation(.inline_code) else D.bytes("the anonymous fields");
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("If you want"),
            D.typeIdent(nominal).withAnnotation(.inline_code),
            D.bytes(", you can write").withNoPrecedingSpace(),
            D.bytes(try report.addOwnedString(constructor)).withAnnotation(.inline_code),
            D.bytes("instead of"),
            D.bytes("{ ... }").withAnnotation(.inline_code),
            D.bytes("where this record is built, since that provides"),
            provided,
            D.bytes("automatically. You can also give the function that builds it a type annotation that says it's"),
            D.typeIdent(nominal).withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, report);
    }

    /// "If you want this function to take `Name`, you can write `pattern`
    /// instead of `{ ... }` in its pattern (ending it with `..` to match the
    /// fields it doesn't name, when `rest`). You can also give it a type
    /// annotation that says it takes `Name`."
    fn renderNominalPatternHint(self: *Self, report: *Report, nominal: Ident.Idx, comptime pattern_format: []const u8, rest: bool) Allocator.Error!void {
        const pattern = try std.fmt.allocPrint(self.gpa, pattern_format, .{self.nominalDisplayName(nominal)});
        defer self.gpa.free(pattern);
        const name = try report.addOwnedString(pattern);
        if (rest) {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("If you want this function to take"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes(", you can write").withNoPrecedingSpace(),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes("instead of"),
                D.bytes("{ ... }").withAnnotation(.inline_code),
                D.bytes("in its pattern, ending it with"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes("to match the fields it doesn't name. You can also give it a type annotation that says it takes"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, report);
        } else {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("If you want this function to take"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes(", you can write").withNoPrecedingSpace(),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes("instead of"),
                D.bytes("{ ... }").withAnnotation(.inline_code),
                D.bytes("in its pattern. You can also give it a type annotation that says it takes"),
                D.typeIdent(nominal).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
            }, self, report);
        }
    }

    fn appendHostFixedRowHint(self: *Self, report: *Report, origin: ?Ident.Idx, actual: SnapshotContentIdx) Allocator.Error!void {
        try report.document.addLineBreaks(2);
        if (origin) |hosted_origin| {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("This value's tag union comes from host function"),
                D.ident(hosted_origin).withAnnotation(.inline_code),
                D.bytes(".").withNoPrecedingSpace(),
                D.bytes("The host was compiled with that exact union, so it can't gain tags, even when every one of its tags is listed in the wider union."),
            }, self, report);
        } else {
            try D.renderSlice(&.{
                D.bytes("Hint:").withAnnotation(.emphasized),
                D.bytes("This value's tag union is declared at the host boundary. The host was compiled with that exact union, so it can't gain tags, even when every one of its tags is listed in the wider union."),
            }, self, report);
        }
        var example = std.ArrayList(u8).empty;
        defer example.deinit(self.gpa);
        if (try self.hostRowRebuildExample(&example, actual)) {
            try D.renderSlice(&.{D.bytes("To use it as part of a wider union, rebuild it so each tag is created again:")}, self, report);
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(try report.addOwnedString(example.items));
        } else {
            try D.renderSlice(&.{
                D.bytes("To use it as part of a wider union, rebuild it with a"),
                D.bytes("match").withAnnotation(.inline_code),
                D.bytes("that creates each tag again."),
            }, self, report);
        }
    }

    /// The code that rebuilds a value of the snapshotted type tag by tag:
    /// `.map_err(..)` for a `Try` whose error union is the host's, a `match`
    /// for a bare tag union. False when the snapshot is neither.
    fn hostRowRebuildExample(self: *Self, out: *std.ArrayList(u8), actual: SnapshotContentIdx) Allocator.Error!bool {
        const snapshots = self.snapshots.?;
        const content = snapshots.getContentUnwrapAlias(actual);
        if (content != .structure) return false;
        var cases = std.ArrayList(u8).empty;
        defer cases.deinit(self.gpa);
        switch (content.structure) {
            .nominal_type => |nominal| {
                const args = snapshots.sliceVars(nominal.vars);
                // Nominal snapshots store the backing before the two `Try` arguments.
                if (args.len != 3) return false;
                const tag_count = try self.appendRebuildCases(&cases, args[2]);
                if (tag_count == 0) return false;
                if (tag_count == 1) {
                    try out.print(self.gpa, ".map_err(|{s}| {s})", .{ cases.items, cases.items });
                } else {
                    try out.print(self.gpa, ".map_err(|err| match err {{ {s} }})", .{cases.items});
                }
                return true;
            },
            .tag_union => {
                const tag_count = try self.appendRebuildCases(&cases, actual);
                if (tag_count == 0) return false;
                if (tag_count == 1) {
                    try out.print(self.gpa, "match value {{ {s} => {s} }}", .{ cases.items, cases.items });
                } else {
                    try out.print(self.gpa, "match value {{ {s} }}", .{cases.items});
                }
                return true;
            },
            .box, .record, .tuple, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .empty_tag_union => return false,
        }
    }

    /// Append the `match` cases that write each tag of a tag union again
    /// snapshot, `A(e) => A(e), B => B`, and return how many tags it has. A
    /// single tag appends only its pattern, `A(e)`, which also spells its
    /// rebuilt value. Zero when the snapshot is not a tag union.
    fn appendRebuildCases(self: *Self, out: *std.ArrayList(u8), row: SnapshotContentIdx) Allocator.Error!usize {
        const snapshots = self.snapshots.?;
        var patterns = std.ArrayList(u8).empty;
        defer patterns.deinit(self.gpa);
        var pattern_ends = std.ArrayList(usize).empty;
        defer pattern_ends.deinit(self.gpa);
        // A label repeated along the chain is one tag with one arity
        // (design.md "Row Union Normalization"), so it is written once.
        var names = std.ArrayList(Ident.Idx).empty;
        defer names.deinit(self.gpa);
        var cursor = row;
        while (true) {
            const content = snapshots.getContentUnwrapAlias(cursor);
            if (content != .structure) break;
            switch (content.structure) {
                .empty_tag_union => break,
                .tag_union => |tag_union| {
                    const tags = snapshots.sliceTags(tag_union.tags);
                    for (tags.items(.name), tags.items(.args)) |name, args| {
                        const repeated = for (names.items) |seen| {
                            if (seen.eql(name)) break true;
                        } else false;
                        if (repeated) continue;
                        try names.append(self.gpa, name);
                        try patterns.appendSlice(self.gpa, self.can_ir.getIdentText(name));
                        const arity = snapshots.sliceVars(args).len;
                        if (arity == 1) {
                            try patterns.appendSlice(self.gpa, "(e)");
                        } else if (arity > 1) {
                            try patterns.append(self.gpa, '(');
                            for (0..arity) |index| {
                                if (index != 0) try patterns.appendSlice(self.gpa, ", ");
                                try patterns.print(self.gpa, "e{d}", .{index + 1});
                            }
                            try patterns.append(self.gpa, ')');
                        }
                        try pattern_ends.append(self.gpa, patterns.items.len);
                    }
                    cursor = tag_union.ext;
                },
                .box, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record => break,
            }
        }
        if (pattern_ends.items.len == 1) {
            try out.appendSlice(self.gpa, patterns.items);
            return 1;
        }
        var start: usize = 0;
        for (pattern_ends.items, 0..) |end, index| {
            if (index != 0) try out.appendSlice(self.gpa, ", ");
            const pattern = patterns.items[start..end];
            try out.print(self.gpa, "{s} => {s}", .{ pattern, pattern });
            start = end;
        }
        return pattern_ends.items.len;
    }

    fn buildHostedWhereRequirementReport(self: *Self, data: HostedWhereRequirement) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Hosted Function In Where Clause", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.ident(data.dispatcher_name).withAnnotation(.inline_code),
            D.bytes("'s").withNoPrecedingSpace(),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("is a hosted function, so it can't satisfy this"),
            D.bytes("where").withAnnotation(.inline_code),
            D.bytes("requirement."),
        }, self, &report, &report.headline);
        try self.addSourceHighlightRegion(&report, data.region);
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("The requirement's result has a tag union, and the function that requires it may use that union as part of a wider one. A hosted function's unions have the exact representation the host was compiled with, so they can never gain tags."),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Wrap the hosted function in a Roc function that rebuilds each tag of its result, for example with"),
            D.bytes(".map_err(|HostErr(e)| HostErr(e))").withAnnotation(.inline_code),
            D.bytes(", and give the type that function instead.").withNoPrecedingSpace(),
        }, self, &report);
        return report;
    }

    fn buildAnnotationOnlyValueUseReport(self: *Self, data: AnnotationOnlyValueUse) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Reference Has No Value", "This refers to a declaration that has a type annotation but no implementation, so there is no value here to use.", .runtime_error, data.region, &.{
            D.bytes("Give that declaration a value body, or stop referring to it here."),
        });
    }

    fn buildCapturingMethodReport(self: *Self, data: CapturingMethod) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Method Captures a Local Value", "", .runtime_error, .source);
        errdefer report.deinit();

        if (data.referenced_name.eql(data.captured_name)) {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method uses"),
                D.ident(data.captured_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("which is defined in the function body around this method's type."),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.ident(data.method_name).withAnnotation(.inline_code),
                D.bytes("method uses"),
                D.ident(data.referenced_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("which uses"),
                D.ident(data.captured_name).withAnnotation(.inline_code),
                D.bytes(",").withNoPrecedingSpace(),
                D.bytes("which is defined in the function body around this method's type."),
            }, self, &report, &report.headline);
        }

        try self.addSourceHighlightRegion(&report, data.region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Methods can't capture values from the function body around them. Pass"),
            D.ident(data.captured_name).withAnnotation(.inline_code),
            D.bytes("to the method as an argument instead."),
        }, self, &report);
        return report;
    }

    fn buildDerivedMethodValueUseReport(self: *Self, data: DerivedMethodValueUse) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Derived Method Used As Value", "", .runtime_error, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The compiler derives"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes("for this type, so it can only be called directly, not used as a value."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, data.region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Call it here with its arguments instead."),
        }, self, &report);
        return report;
    }

    fn buildUnsupportedGeneratedMethodReport(self: *Self, data: UnsupportedGeneratedMethod) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Unsupported Generated Method", "", .warning, .source);
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The compiler cannot generate the associated method"),
            D.ident(data.method_name).withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report, &report.headline);
        try self.addSourceHighlightRegion(&report, data.region);

        try report.document.addLineBreaks(2);
        try D.renderSlice(&.{
            D.bytes("Using"),
            D.bytes("_").withAnnotation(.inline_code),
            D.bytes("as the entire annotation requests a compiler-generated implementation. The compiler currently supports this for"),
            D.bytes(Ident.IS_EQ_METHOD_NAME).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes(Ident.TO_HASH_METHOD_NAME).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes(Ident.PARSER_FOR_METHOD_NAME).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes(Ident.ENCODER_FOR_METHOD_NAME).withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("map").withAnnotation(.inline_code),
            D.bytes(",").withNoPrecedingSpace(),
            D.bytes("and"),
            D.bytes("map!").withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report);
        return report;
    }

    fn buildAssociatedItemNotFoundReport(self: *Self, data: AssociatedItemNotFound) Allocator.Error!Report {
        var report = try Report.init(
            self.gpa,
            if (data.called) "Associated Function Not Found" else "Associated Constant Not Found",
            "",
            .runtime_error,
            .source,
        );
        errdefer report.deinit();

        try D.renderSliceInto(&.{
            D.bytes("The type"),
            D.ident(data.type_name).withAnnotation(.inline_code),
            D.bytes(if (data.called) "does not have an associated function named" else "does not have an associated constant named"),
            D.ident(data.item_name).withAnnotation(.inline_code),
            D.bytes(".").withNoPrecedingSpace(),
        }, self, &report, &report.headline);
        try self.addSourceHighlightRegion(&report, data.region);
        return report;
    }

    /// Build a report for a mutable `var` whose annotation introduces an unbound
    /// type variable.
    fn buildPolymorphicVarAnnotationReport(self: *Self, data: PolymorphicVarAnnotation) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Polymorphic Var", "This var is declared with a polymorphic type annotation, but a mutable variable must have a single concrete type.", .runtime_error, data.region, &.{
            D.bytes("Give it a concrete type, or replace the type variable with"),
            D.bytes("_").withAnnotation(.inline_code),
            D.bytes("to let the type be inferred from how the"),
            D.bytes("var").withAnnotation(.inline_code),
            D.bytes("is used."),
        });
    }

    fn buildPolymorphicValueAnnotationReport(self: *Self, data: PolymorphicValueAnnotation) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Value Is Not Polymorphic", "", .runtime_error, .source);
        errdefer report.deinit();

        const name_text: ?[]const u8 = if (data.name_region) |name_region|
            try report.addOwnedString(self.source[name_region.start.offset..name_region.end.offset])
        else
            null;
        if (name_text) |name| {
            try D.renderSliceInto(&.{
                D.bytes("The type annotation on"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes("says it can be used at many types, but"),
                D.bytes(name).withAnnotation(.inline_code),
                D.bytes("isn't defined as a function (like"),
                D.bytes("|x| ...").withAnnotation(.inline_code),
                D.bytes("), so it can only have one type.").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        } else {
            try D.renderSliceInto(&.{
                D.bytes("This type annotation says its value can be used at many types, but the value isn't defined as a function (like"),
                D.bytes("|x| ...").withAnnotation(.inline_code),
                D.bytes("), so it can only have one type.").withNoPrecedingSpace(),
            }, self, &report, &report.headline);
        }

        try self.addSourceHighlightRegion(&report, data.region);
        try report.document.addLineBreak();
        try report.document.addLineBreak();

        if (data.stub_arity) |arity| {
            // An unimplemented function: the stub itself must be a function.
            var stub = std.ArrayList(u8).empty;
            defer stub.deinit(self.gpa);
            try stub.append(self.gpa, '|');
            for (0..arity) |index| {
                if (index != 0) try stub.appendSlice(self.gpa, ", ");
                try stub.append(self.gpa, '_');
            }
            try stub.print(self.gpa, "| {s}", .{self.source[data.rhs_region.start.offset..data.rhs_region.end.offset]});
            if (name_text) |name| {
                try D.renderSlice(&.{
                    D.bytes("If this function is not implemented yet, write its placeholder body inside a function:"),
                }, self, &report);
                try report.document.addLineBreak();
                const suggestion = try std.fmt.allocPrint(self.gpa, "{s} = {s}", .{ name, stub.items });
                defer self.gpa.free(suggestion);
                try report.document.addCodeBlock(try report.addOwnedString(suggestion));
                try report.document.addLineBreak();
            } else {
                try D.renderSlice(&.{
                    D.bytes("If this function is not implemented yet, write its placeholder body inside a function, like"),
                    D.bytes(try report.addOwnedString(stub.items)).withAnnotation(.inline_code),
                    D.bytes(".").withNoPrecedingSpace(),
                }, self, &report);
            }
            return report;
        }

        if (data.writes_named_variable and data.writes_open_extension) {
            try D.renderSlice(&.{
                D.bytes("If you want me to infer its type, write"),
                D.bytes("_").withAnnotation(.inline_code),
                D.bytes("in place of each type variable and remove each"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes(", or write a concrete type.").withNoPrecedingSpace(),
            }, self, &report);
        } else if (data.writes_named_variable) {
            try D.renderSlice(&.{
                D.bytes("If you want me to infer its type, write"),
                D.bytes("_").withAnnotation(.inline_code),
                D.bytes("in place of each type variable, or write a concrete type."),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("If you want me to infer its type, remove each"),
                D.bytes("..").withAnnotation(.inline_code),
                D.bytes(", or write a concrete type.").withNoPrecedingSpace(),
            }, self, &report);
        }

        const name = name_text orelse return report;
        const type_text = self.problems.getExtraString(data.thunk_result);
        const rhs_text = self.source[data.rhs_region.start.offset..data.rhs_region.end.offset];

        try report.document.addLineBreak();
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("If you want to use it at many types, make it a function that takes"),
            D.bytes("{}").withAnnotation(.inline_code),
            D.bytes(":").withNoPrecedingSpace(),
        }, self, &report);
        try report.document.addLineBreak();

        var suggestion = std.ArrayList(u8).empty;
        defer suggestion.deinit(self.gpa);
        try suggestion.print(self.gpa, "{s} : {{}} -> ", .{name});
        if (data.type_is_function) {
            try suggestion.print(self.gpa, "({s})", .{type_text});
        } else {
            try suggestion.appendSlice(self.gpa, type_text);
        }
        if (data.where_region) |where_region| {
            try suggestion.appendSlice(self.gpa, self.source[where_region.start.offset..where_region.end.offset]);
            try suggestion.append(self.gpa, ']');
        }
        // A multi-line body is elided rather than re-indented.
        const rhs_info = self.module_env.calcRegionInfo(data.rhs_region);
        if (rhs_info.start_line_idx == rhs_info.end_line_idx) {
            try suggestion.print(self.gpa, "\n{s} = |{{}}| {s}", .{ name, rhs_text });
        } else {
            try suggestion.print(self.gpa, "\n{s} = |{{}}| ...", .{name});
        }
        try report.document.addCodeBlock(try report.addOwnedString(suggestion.items));
        try report.document.addLineBreak();

        const call_text = try std.fmt.allocPrint(self.gpa, "{s}({{}})", .{name});
        defer self.gpa.free(call_text);
        try D.renderSlice(&.{
            D.bytes("Then call it as"),
            D.bytes(try report.addOwnedString(call_text)).withAnnotation(.inline_code),
            D.bytes("wherever you use it."),
        }, self, &report);
        return report;
    }

    /// Format a compile-time failure's foreign origin (source inlined from
    /// another module, e.g. a `??` field default materialized per
    /// specialization) as `Module (line N, column M),` owned by the report.
    /// Shared by every comptime problem kind that carries provenance.
    /// A foreign compile-time failure's module and position. A module
    /// qualified by a package that has no shorthand starts with that
    /// package's path, so the module name is shown as a path: the report
    /// spells it the way reports spell every path, and a name that is not an
    /// absolute path shows as written.
    const OriginLocation = struct {
        module_name: []const u8,
        position: []const u8,
    };

    fn comptimeOriginLocation(self: *Self, report: *Report, origin: ComptimeOrigin) Allocator.Error!OriginLocation {
        const position = try std.fmt.allocPrint(self.gpa, " (line {d}, column {d}),", .{ origin.line, origin.column });
        defer self.gpa.free(position);
        return .{
            .module_name = try report.addOwnedString(self.problems.getExtraString(origin.module_name)),
            .position = try report.addOwnedString(position),
        };
    }

    /// The docs naming a foreign failure's location (`comptimeOriginLocation`).
    fn originLocationDocs(location: OriginLocation) [2]D {
        return .{
            D.bytes(location.module_name).withAnnotation(.path),
            D.bytes(location.position).withAnnotation(.emphasized).withNoPrecedingSpace(),
        };
    }

    /// Build a report for compile-time crash
    /// Build a report for a literal that its type's compile-time conversion
    /// (`from_numeral` or `from_quote`) rejected.
    fn buildComptimeInvalidLiteralReport(self: *Self, data: anytype, title: []const u8, headline: []const u8) Allocator.Error!Report {
        var report = try Report.init(self.gpa, title, headline, .runtime_error, .source);
        errdefer report.deinit();

        const owned_message = try report.addOwnedString(
            self.problems.getExtraString(data.message),
        );

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        if (data.origin) |origin| {
            // The rejected literal was inlined from another module (see
            // ComptimeOrigin); name its declaring module and exact location.
            const origin_docs = originLocationDocs(try self.comptimeOriginLocation(&report, origin));
            try D.renderSlice(&.{
                D.bytes("The rejected literal is in the module"),
                origin_docs[0],
                origin_docs[1],
                D.bytes("and the implementation returned this error message:"),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("It returned this error message:"),
            }, self, &report);
        }
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(owned_message);

        return report;
    }

    fn buildComptimeInvalidInterpolationReport(self: *Self, data: ComptimeInvalidInterpolation) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Invalid String Interpolation", "The from_interpolation implementation for this string interpolation's type rejected it.", .runtime_error, .source);
        errdefer report.deinit();

        const owned_message = try report.addOwnedString(
            self.problems.getExtraString(data.message),
        );

        const region_info = self.module_env.calcRegionInfo(data.region);
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            self.filename,
            self.source,
            self.module_env.getLineStarts(),
        );
        try report.document.addLineBreak();

        if (data.origin) |origin| {
            const origin_docs = originLocationDocs(try self.comptimeOriginLocation(&report, origin));
            try D.renderSlice(&.{
                D.bytes("The rejected interpolation is in the module"),
                origin_docs[0],
                origin_docs[1],
                D.bytes("and the implementation returned this error message:"),
            }, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("It returned this error message:"),
            }, self, &report);
        }
        try report.document.addLineBreak();
        try report.document.addLineBreak();
        try report.document.addCodeBlock(owned_message);

        return report;
    }

    fn buildComptimeCrashReport(self: *Self, data: ComptimeCrash) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Compile Time Crash", "This definition crashed during compile-time evaluation.", .runtime_error, .source);
        errdefer report.deinit();

        const owned_message = try report.addOwnedString(
            self.problems.getExtraString(data.message),
        );

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        if (data.origin) |origin| {
            // The crash was in source inlined from another module (e.g. a
            // `??` field default materialized per specialization), so the
            // failing expression is not in this module's source; name its
            // declaring module and exact location instead.
            const origin_docs = originLocationDocs(try self.comptimeOriginLocation(&report, origin));
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("crash").withAnnotation(.keyword),
                D.bytes("happened in the module"),
                origin_docs[0],
                origin_docs[1],
                D.bytes("with this message:"),
            }, self, &report);
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock(owned_message);

            return report;
        }

        if (data.failure_region) |failure_region| {
            // The definition called a function of this module whose body
            // crashed, so show the crash after the definition.
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("crash").withAnnotation(.keyword),
                D.bytes("happened here:"),
            }, self, &report);
            try report.document.addLineBreak();
            try self.addSourceRegionOf(&report.document, failure_region, .error_highlight);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("with this message:")}, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("crash").withAnnotation(.keyword),
                D.bytes("happened with this message:"),
            }, self, &report);
        }
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(owned_message);

        return report;
    }

    /// Build a report for compile-time expect failure
    fn buildComptimeExpectFailedReport(self: *Self, data: ComptimeExpectFailed) Allocator.Error!Report {
        // The headline names what the first snippet shows.
        const headline = if (data.origin != null or data.failure_region != null)
            "This definition failed an expect during compile-time evaluation."
        else
            "This expect failed during compile-time evaluation.";
        var report = try Report.init(self.gpa, "Compile Time Expect Failed", headline, .runtime_error, .source);
        errdefer report.deinit();
        const owned_message = try report.addOwnedString(
            self.problems.getExtraString(data.message),
        );

        // The expect itself, or the definition whose evaluation failed it when
        // the expect is outside that definition's source.
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreaks(2);
        if (data.origin) |origin| {
            // The expect was in source inlined from another module (e.g. a
            // `??` field default materialized per specialization), so the
            // failing statement is not in this module's source; name its
            // declaring module and exact location instead.
            const origin_docs = originLocationDocs(try self.comptimeOriginLocation(&report, origin));
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("expect").withAnnotation(.keyword),
                D.bytes("failed in the module"),
                origin_docs[0],
                origin_docs[1],
                D.bytes("with this message:"),
            }, self, &report);
        } else if (data.failure_region) |failure_region| {
            // The definition called a function of this module whose body
            // failed the expect, so show the expect after the definition.
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("expect").withAnnotation(.keyword),
                D.bytes("failed here:"),
            }, self, &report);
            try report.document.addLineBreak();
            try self.addSourceRegionOf(&report.document, failure_region, .error_highlight);
            try report.document.addLineBreak();
            try D.renderSlice(&.{D.bytes("with this message:")}, self, &report);
        } else {
            try D.renderSlice(&.{
                D.bytes("The"),
                D.bytes("expect").withAnnotation(.keyword),
                D.bytes("failed with this message:"),
            }, self, &report);
        }
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(owned_message);

        return report;
    }

    /// Build a report for compile-time evaluation error
    fn buildComptimeEvalErrorReport(self: *Self, data: ComptimeEvalError) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Compile Time Eval Error", "This definition could not be evaluated at compile time.", .runtime_error, .source);
        errdefer report.deinit();

        const owned_error_name = try report.addOwnedString(
            self.problems.getExtraString(data.error_name),
        );

        // Add source region highlighting
        try self.addSourceRegionOf(&report.document, data.region, .error_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("The evaluation failed with error:"),
        }, self, &report);
        try report.document.addLineBreaks(2);
        try report.document.addCodeBlock(owned_error_name);

        return report;
    }

    /// List a non-exhaustive report's missing patterns. When the check
    /// stopped looking before counting the rest, the list says it holds
    /// examples; when it counted them, it says how many more there are.
    fn appendMissingPatterns(self: *Self, report: *Report, range: problem_mod.MissingPatternsRange, unlisted: problem_mod.UnlistedMissingPatterns) Allocator.Error!void {
        try D.renderSlice(&.{
            D.bytes(switch (unlisted) {
                .none, .counted => "Missing patterns:",
                .uncounted => "Here are some examples of missing patterns:",
            }),
        }, self, report);
        try report.document.addLineBreak();

        const missing_patterns = self.problems.getMissingPatterns(range);
        for (missing_patterns) |pattern_idx| {
            const pattern = self.problems.getExtraString(pattern_idx);
            const owned_pattern = try report.addOwnedString(pattern);
            try report.document.addText("    ");
            try report.document.addCodeBlock(owned_pattern);
            try report.document.addLineBreak();
        }
        switch (unlisted) {
            .none, .uncounted => {},
            .counted => |count| {
                // "...and 18,446,744,073,709,551,615 more." fits in 48 bytes.
                var digits: [20]u8 = undefined;
                const plain = std.fmt.bufPrint(&digits, "{d}", .{count}) catch unreachable; // a u64 has at most 20 digits
                var buf: [48]u8 = undefined;
                var len: usize = 0;
                for ("...and ") |c| {
                    buf[len] = c;
                    len += 1;
                }
                for (plain, 0..) |digit, i| {
                    if (i > 0 and (plain.len - i) % 3 == 0) {
                        buf[len] = ',';
                        len += 1;
                    }
                    buf[len] = digit;
                    len += 1;
                }
                for (" more.") |c| {
                    buf[len] = c;
                    len += 1;
                }
                try report.document.addText("    ");
                try report.document.addText(buf[0..len]);
                try report.document.addLineBreak();
            },
        }
    }

    /// Explain that a missing pattern stands for the tags a non-exhaustive
    /// nominal type does not list, when one does.
    fn appendUnlistedTagsExplanation(self: *Self, report: *Report, type_name: problem_mod.ExtraStringIdx, site: enum { match, destructure }) Allocator.Error!void {
        if (type_name.count == 0) return;
        const name = try report.addOwnedString(self.problems.getExtraString(type_name));
        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes(name).withAnnotation(.type_variable),
            D.bytes("is declared non-exhaustive: its tag list ends with"),
            D.bytes("..").withAnnotation(.inline_code),
            D.bytes(", so it may gain more tags later.").withNoPrecedingSpace(),
            D.bytes(switch (site) {
                .match => "A match on it needs a branch that handles tags it does not list yet, even when every tag it lists today has a branch.",
                .destructure => "A pattern on it cannot cover every value, even when it names every tag the type lists today.",
            }),
        }, self, report);
        try report.document.addLineBreak();
    }

    fn buildNonExhaustiveMatchReport(self: *Self, data: NonExhaustiveMatch) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Non Exhaustive Match", "This match expression doesn't cover all possible cases.", .runtime_error, .source);
        errdefer report.deinit();

        // Add source region highlighting
        try self.addSourceHighlightRegion(&report, self.can_ir.store.getExprRegion(data.match_expr));
        try report.document.addLineBreak();

        const condition_type = self.problems.getExtraString(data.condition_type);
        try D.renderSlice(&.{
            D.bytes("The value being matched on has type:"),
        }, self, &report);
        try report.document.addLineBreak();
        try report.document.addText("        ");
        try report.document.addAnnotated(condition_type, .type_variable);
        try report.document.addLineBreaks(2);

        try self.appendMissingPatterns(&report, data.missing_patterns, data.unlisted_missing);
        try self.appendUnlistedTagsExplanation(&report, data.unlisted_tags_type, .match);

        try report.document.addLineBreak();
        try D.renderSlice(&.{
            D.bytes("Hint: Add branches to handle these cases, or use"),
            D.bytes("_").withAnnotation(.keyword),
            D.bytes("to match anything."),
        }, self, &report);
        if (data.empirical) {
            try report.document.addLineBreaks(2);
            try D.renderSlice(&.{
                D.bytes("Note: This non-exhaustive match was discovered empirically during compile-time evaluation."),
            }, self, &report);
        }

        return report;
    }

    fn buildNonExhaustiveDestructureReport(self: *Self, data: NonExhaustiveDestructure) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Non Exhaustive Destructure", "This destructuring pattern doesn't cover all possible cases.", .runtime_error, .source);
        errdefer report.deinit();

        try self.addSourceHighlightRegion(&report, self.can_ir.store.getPatternRegion(data.pattern));
        try report.document.addLineBreak();

        const value_type = self.problems.getExtraString(data.value_type);
        try D.renderSlice(&.{
            D.bytes("The value being destructured has type:"),
        }, self, &report);
        try report.document.addLineBreak();
        try report.document.addText("        ");
        try report.document.addAnnotated(value_type, .type_variable);
        try report.document.addLineBreaks(2);

        try self.appendMissingPatterns(&report, data.missing_patterns, data.unlisted_missing);
        try self.appendUnlistedTagsExplanation(&report, data.unlisted_tags_type, .destructure);

        if (data.empirical) {
            try report.document.addLineBreak();
            try D.renderSlice(&.{
                D.bytes("Note: This non-exhaustive destructure was discovered empirically during compile-time evaluation."),
            }, self, &report);
        }

        return report;
    }

    fn buildRedundantPatternReport(self: *Self, data: RedundantPattern) Allocator.Error!Report {
        const branch_patterns = self.uselessPatternBranchPatterns(data.match_expr, data.branch_index);
        var report = try self.beginUselessPatternReport("Redundant Pattern", branch_patterns, data.branch_index, data.part, "is redundant.");
        errdefer report.deinit();
        try D.renderSlice(&.{
            D.bytes(if (data.part.alternativeIndex() == null)
                "Earlier branches already handle every case covered by this branch, so it will never run."
            else
                "Earlier patterns already handle every case covered by this pattern, so it will never match."),
        }, self, &report);
        return report;
    }

    fn buildUnmatchablePatternReport(self: *Self, data: UnmatchablePattern) Allocator.Error!Report {
        switch (data.reason) {
            .uninhabited => return self.buildUselessPatternReport("Unmatchable Pattern", data.match_expr, data.branch_index, data.part, "can never match.", .{
                .one = "This pattern matches a type that has no possible values (an uninhabited type), so no value can ever match it.",
                .many = "Each of these patterns matches a type that has no possible values (an uninhabited type), so no value can ever match it.",
            }),
            .tag_never_produced => |tag| {
                const branch_patterns = self.uselessPatternBranchPatterns(data.match_expr, data.branch_index);
                var report = try self.beginUselessPatternReport("Unmatchable Pattern", branch_patterns, data.branch_index, data.part, "can never match.");
                errdefer report.deinit();
                if (uselessPatternCount(branch_patterns, data.part) > 1) {
                    try D.renderSlice(&.{
                        D.bytes("Each of these patterns needs a tag that the value it matches never has, such as"),
                        D.ident(tag).withAnnotation(.inline_code),
                        D.bytes(". Only").withNoPrecedingSpace(),
                        D.bytes("match").withAnnotation(.keyword),
                        D.bytes("patterns mention these tags; nothing ever produces them."),
                    }, self, &report);
                } else {
                    try D.renderSlice(&.{
                        D.bytes("The value this pattern matches never has the"),
                        D.ident(tag).withAnnotation(.inline_code),
                        D.bytes("tag. Only"),
                        D.bytes("match").withAnnotation(.keyword),
                        D.bytes("patterns mention it; nothing ever produces it."),
                    }, self, &report);
                }
                try report.document.addLineBreaks(2);
                try D.renderSlice(&.{
                    D.bytes("Hint:").withAnnotation(.emphasized),
                    D.bytes("If"),
                    D.ident(tag).withAnnotation(.inline_code),
                    D.bytes("should be possible here, add a type annotation to the value that lists it."),
                }, self, &report);
                return report;
            },
        }
    }

    /// A warning about a match branch, or one `|` alternative of it, that can
    /// never match. It highlights exactly the patterns it is about.
    fn buildUselessPatternReport(
        self: *Self,
        title: []const u8,
        match_expr: CIR.Expr.Idx,
        branch_index: u32,
        part: problem_mod.MatchBranchPart,
        verdict: []const u8,
        explanation: struct { one: []const u8, many: []const u8 },
    ) Allocator.Error!Report {
        const branch_patterns = self.uselessPatternBranchPatterns(match_expr, branch_index);
        var report = try self.beginUselessPatternReport(title, branch_patterns, branch_index, part, verdict);
        errdefer report.deinit();
        try D.renderSlice(&.{
            D.bytes(if (uselessPatternCount(branch_patterns, part) > 1) explanation.many else explanation.one),
        }, self, &report);
        return report;
    }

    /// How many patterns a useless-pattern warning is about: one alternative,
    /// or every alternative of its branch.
    fn uselessPatternCount(branch_patterns: []const CIR.Expr.Match.BranchPattern.Idx, part: problem_mod.MatchBranchPart) usize {
        if (part != .whole_branch) return 1;
        return branch_patterns.len;
    }

    /// The patterns of the `match` branch a useless-pattern warning is about.
    /// Error recovery can put a runtime error in place of the `match` after
    /// the warning is recorded, so this reads the `match` as written.
    fn uselessPatternBranchPatterns(self: *Self, match_expr: CIR.Expr.Idx, branch_index: u32) []const CIR.Expr.Match.BranchPattern.Idx {
        const store = &self.can_ir.store;
        const match = store.getSourceExpr(match_expr).e_match;
        const branch = store.getMatchBranch(store.matchBranchSlice(match.branches)[branch_index]);
        return store.sliceMatchBranchPatterns(branch.patterns);
    }

    /// A useless-pattern warning's headline and highlighted patterns, before
    /// its explanation.
    fn beginUselessPatternReport(
        self: *Self,
        title: []const u8,
        branch_patterns: []const CIR.Expr.Match.BranchPattern.Idx,
        branch_index: u32,
        part: problem_mod.MatchBranchPart,
        verdict: []const u8,
    ) Allocator.Error!Report {
        const store = &self.can_ir.store;

        var report = try Report.init(self.gpa, title, "", .warning, .source);
        errdefer report.deinit();
        if (part.alternativeIndex()) |alternative_index| {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.num_ord(alternative_index + 1),
                D.bytes("pattern in the"),
                D.num_ord(branch_index + 1),
                D.bytes("branch of this"),
                D.bytes("match").withAnnotation(.keyword),
                D.bytes(verdict),
            }, self, &report, &report.headline);
            const pattern = store.getMatchBranchPattern(branch_patterns[alternative_index]).pattern;
            try self.addSourceWarningRegion(&report, store.getPatternRegion(pattern));
        } else {
            try D.renderSliceInto(&.{
                D.bytes("The"),
                D.num_ord(branch_index + 1),
                D.bytes("branch of this"),
                D.bytes("match").withAnnotation(.keyword),
                D.bytes(verdict),
            }, self, &report, &report.headline);
            const first = store.getPatternRegion(store.getMatchBranchPattern(branch_patterns[0]).pattern);
            const last = store.getPatternRegion(store.getMatchBranchPattern(branch_patterns[branch_patterns.len - 1]).pattern);
            try self.addSourceWarningRegion(&report, Region.from_raw_offsets(first.start.offset, last.end.offset));
        }
        try report.document.addLineBreak();
        return report;
    }

    fn buildMatchAltBinderMissingReport(self: *Self, data: MatchAltBinderMissing) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Name Not Bound In Every Alternative", "", .runtime_error, .source);
        errdefer report.deinit();
        try D.renderSliceInto(&.{
            D.bytes("The"),
            D.num_ord(data.bound_pattern_index + 1),
            D.bytes("pattern in the"),
            D.num_ord(data.branch_index + 1),
            D.bytes("branch of this"),
            D.bytes("match").withAnnotation(.inline_code),
            D.bytes("gives a value the name"),
            D.ident(data.binder_ident).withAnnotation(.inline_code),
            D.bytes(", but the").withNoPrecedingSpace(),
            D.num_ord(data.missing_pattern_index + 1),
            D.bytes("pattern does not."),
        }, self, &report, &report.headline);

        try self.addSourceHighlightRegion(&report, self.can_ir.store.getPatternRegion(data.missing_pattern));
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Every pattern separated by"),
            D.bytes("|").withAnnotation(.inline_code),
            D.bytes("in a branch must give values the same names, so the branch can use those names no matter which pattern matched."),
        }, self, &report);

        return report;
    }

    fn buildDiscardedVarUpdateReport(self: *Self, data: DiscardedVarUpdate) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Discarded Var Update", "", .warning, .source);
        errdefer report.deinit();
        const var_name = D.ident(data.var_ident).withAnnotation(.inline_code);
        try D.renderSliceInto(&.{
            D.bytes("This returns an updated copy of"),
            var_name,
            D.bytes(", but the copy is never used.").withNoPrecedingSpace(),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.expr_region, .warning_highlight);
        try report.document.addLineBreak();

        try D.renderSlice(&.{
            D.bytes("Calling a method on"),
            var_name,
            D.bytes("with"),
            D.bytes(".").withAnnotation(.inline_code),
            D.bytes("does not change"),
            var_name,
            D.bytes(". To store the updated copy in").withNoPrecedingSpace(),
            var_name,
            D.bytes(", call the method with").withNoPrecedingSpace(),
            D.bytes("->").withAnnotation(.inline_code),
            D.bytes("instead:"),
        }, self, &report);
        try report.document.addLineBreak();

        const update_call = try std.fmt.allocPrint(self.gpa, "{s}->{s}", .{
            self.can_ir.getIdent(data.var_ident),
            self.source[data.method_name_region.start.offset..data.expr_region.end.offset],
        });
        defer self.gpa.free(update_call);
        try report.document.addCodeBlock(try report.addOwnedString(update_call));

        return report;
    }

    fn buildGeneralizationNestingTooDeepReport(self: *Self, data: GeneralizationNestingTooDeep) Allocator.Error!Report {
        return self.buildHighlightedRegionReport("Definitions Nested Too Deeply", "This definition is nested inside too many other definitions for the compiler to generalize its type.", .runtime_error, data.region, &.{
            D.bytes("Hint:").withAnnotation(.emphasized),
            D.bytes("Move some of the enclosing definitions to the top level."),
        });
    }

    fn buildComptimeConditionReport(self: *Self, data: ComptimeCondition) Allocator.Error!Report {
        var report = try Report.init(self.gpa, "Unconditional Condition", "", .warning, .source);
        errdefer report.deinit();

        const noun = switch (data.kind) {
            .if_condition => "if condition",
            .if_guard => "if guard",
            .match_scrutinee => "match value",
        };
        const consequence = switch (data.kind) {
            .if_condition,
            .if_guard,
            => "this conditional will always make the same choice.",
            .match_scrutinee => "this match will always inspect the same value.",
        };

        try D.renderSliceInto(&.{
            D.bytes("This"),
            D.bytes(noun),
            D.bytes("is known at compile time, so"),
            D.bytes(consequence),
        }, self, &report, &report.headline);

        try self.addSourceRegionOf(&report.document, data.region, .warning_highlight);

        return report;
    }

    // helpers //

    /// Get a number string ("1", "2", ...)
    fn getNumOwned(self: *Self, report: *Report, n: u32) Allocator.Error![]const u8 {
        self.bytes_buf.clearRetainingCapacity();
        var tmp: [20]u8 = undefined;
        const formatted = std.fmt.bufPrint(&tmp, "{d}", .{n}) catch unreachable; // a u32 has at most 10 decimal digits
        try self.bytes_buf.appendSlice(formatted);
        return try report.addOwnedString(self.bytes_buf.items);
    }

    /// Get an ordinal string (1st, 2nd, 3rd, etc.) as an owned string in the report.
    /// Consolidates the common pattern of: clear buffer -> append ordinal -> add owned string.
    fn getOrdinalOwned(self: *Self, report: *Report, index: u32) Allocator.Error![]const u8 {
        self.bytes_buf.clearRetainingCapacity();
        try appendOrdinal(&self.bytes_buf, index);
        return try report.addOwnedString(self.bytes_buf.items);
    }

    fn addAnnotatedFmt(self: *Self, report: *Report, comptime fmt: []const u8, args: anytype, annotation: reporting.Annotation) Allocator.Error!void {
        self.bytes_buf.clearRetainingCapacity();
        const len = std.fmt.count(fmt, args);
        try self.bytes_buf.resize(len);
        _ = std.fmt.bufPrint(self.bytes_buf.items, fmt, args) catch unreachable; // bytes_buf was resized to std.fmt.count of this format and args
        try report.document.addAnnotated(self.bytes_buf.items, annotation);
    }

    fn addReflowingTextFmt(self: *Self, report: *Report, comptime fmt: []const u8, args: anytype) Allocator.Error!void {
        self.bytes_buf.clearRetainingCapacity();
        const len = std.fmt.count(fmt, args);
        try self.bytes_buf.resize(len);
        _ = std.fmt.bufPrint(self.bytes_buf.items, fmt, args) catch unreachable; // bytes_buf was resized to std.fmt.count of this format and args
        try report.document.addReflowingText(self.bytes_buf.items);
    }

    fn allocDeeperIndent(self: *Self, indent: []const u8) Allocator.Error![]u8 {
        return try std.fmt.allocPrint(self.gpa, "{s}    ", .{indent});
    }

    // Given a buffer and a number, write a the human-readably ordinal number
    // Note that the caller likely needs to clear the buffer before calling this function
    fn appendOrdinal(buf: *std.array_list.Managed(u8), n: u32) Allocator.Error!void {
        switch (n) {
            1 => try buf.appendSlice("first"),
            2 => try buf.appendSlice("second"),
            3 => try buf.appendSlice("third"),
            4 => try buf.appendSlice("fourth"),
            5 => try buf.appendSlice("fifth"),
            6 => try buf.appendSlice("sixth"),
            7 => try buf.appendSlice("seventh"),
            8 => try buf.appendSlice("eighth"),
            9 => try buf.appendSlice("ninth"),
            10 => try buf.appendSlice("tenth"),
            else => {
                // Using character arrays to avoid typo checker flagging these strings as typos
                // (e.g. it thinks ['n', 'd'] is a typo of "and") - and that's a useful typo
                // to catch, so we're sacrificing readability of this particular code snippet
                // for the sake of catching actual typos of "and" elsewhere in the code base.
                const suffix = if (n % 100 >= 11 and n % 100 <= 13) &[_]u8{ 't', 'h' } else switch (n % 10) {
                    1 => &[_]u8{ 's', 't' },
                    2 => &[_]u8{ 'n', 'd' },
                    3 => &[_]u8{ 'r', 'd' },
                    else => &[_]u8{ 't', 'h' },
                };
                var tmp: [32]u8 = undefined;
                const formatted = std.fmt.bufPrint(&tmp, "{d}{s}", .{ n, suffix }) catch unreachable; // a u32 has at most 10 decimal digits and the suffix is 2 bytes
                try buf.appendSlice(formatted);
            },
        }
    }

    /// Request only the frozen type this diagnostic displays.
    fn getFormattedString(self: *const Self, idx: SnapshotContentIdx) Allocator.Error![]const u8 {
        return @constCast(self.snapshots.?).formatType(idx);
    }

    /// The type's text for a sentence or a list item, which has no where clause.
    fn getFormattedStringWithoutWhere(self: *const Self, idx: SnapshotContentIdx) Allocator.Error![]const u8 {
        return @constCast(self.snapshots.?).formatTypeWithoutWhere(idx);
    }

    /// The names `whole`'s text gives its variables, for text about its parts.
    fn variableNames(self: *const Self, whole: SnapshotContentIdx) Allocator.Error!snapshot.Store.VariableNames {
        return @constCast(self.snapshots.?).variableNames(whole);
    }

    /// The text of a part of the type `names` came from, owned by `report`.
    fn addPartString(
        self: *const Self,
        report: *Report,
        idx: SnapshotContentIdx,
        names: *const snapshot.Store.VariableNames,
        where_clause: types_mod.TypeWriter.WhereClause,
    ) Allocator.Error![]const u8 {
        const text = try @constCast(self.snapshots.?).formatPart(idx, names, where_clause);
        defer self.gpa.free(text);
        return report.addOwnedString(text);
    }

    /// Returns the operator symbol for a given method ident, or null if not an operator method.
    /// Maps method idents like plus, minus, times, div_by to their corresponding operator symbols.
    fn getOperatorForMethod(self: *const Self, method_ident: Ident.Idx) ?[]const u8 {
        const idents = self.can_ir.idents;
        if (method_ident.eql(idents.plus)) return "+";
        if (method_ident.eql(idents.minus)) return "-";
        if (method_ident.eql(idents.times)) return "*";
        if (method_ident.eql(idents.div_by)) return "/";
        if (method_ident.eql(idents.div_trunc_by)) return "//";
        if (method_ident.eql(idents.rem_by)) return "%";
        if (method_ident.eql(idents.negate)) return "-";
        if (method_ident.eql(idents.is_eq)) return "==";
        if (method_ident.eql(idents.is_lt)) return "<";
        if (method_ident.eql(idents.is_lte)) return "<=";
        if (method_ident.eql(idents.is_gt)) return ">";
        if (method_ident.eql(idents.is_gte)) return ">=";
        if (method_ident.eql(idents.not)) return "not";
        if (method_ident.eql(idents.range_exclusive_to)) return "..<";
        if (method_ident.eql(idents.range_inclusive_to)) return "..=";
        return null;
    }
};

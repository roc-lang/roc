//! Problem storage for type checking errors
//!
//! The Store collects problems during type checking and provides backing
//! storage for extra data like formatted strings and missing patterns.

const std = @import("std");
const base = @import("base");
const can = @import("can");

const checked_ids = @import("../checked_ids.zig");
const types = @import("types.zig");
const types_mod = @import("types");

const Allocator = std.mem.Allocator;
const CheckedExhaustivenessSiteId = checked_ids.CheckedExhaustivenessSiteId;
const Problem = types.Problem;
const ExtraStringIdx = types.ExtraStringIdx;
const MissingPatternsRange = types.MissingPatternsRange;

const ByteList = std.array_list.Managed(u8);

/// Whenever a type error occurs, we update the `Var` in the type store to
/// have `.err` content. This is necessary to continue type-checking but
/// looses essential error information. So before doing this, we create a fully
/// resolved snapshot of the type that we can use in reporting
///
/// Entry point is `appendProblem`
pub const Store = struct {
    const Self = @This();
    const ALIGNMENT = std.mem.Alignment.@"16";

    pub const EmpiricalSiteKind = enum {
        match,
        destructure,
    };

    pub const PendingStaticExhaustivenessMode = can.ModuleEnv.ExhaustivenessObligation.Mode;

    pub const ExhaustivenessSiteSource = can.ModuleEnv.ExhaustivenessObligation.Source;

    pub const PendingStaticExhaustiveness = struct {
        kind: EmpiricalSiteKind,
        mode: PendingStaticExhaustivenessMode,
        source: ExhaustivenessSiteSource,
        site: ?CheckedExhaustivenessSiteId = null,
        reported: bool = false,
        /// The site's settled type covers every value, so nothing is pending
        /// (`dropWithdrawnStaticExhaustiveness`).
        withdrawn: bool = false,
        region: base.Region,
        problem: Problem,

        /// Whether this is a match that misses tags a non-exhaustive nominal
        /// type does not list. No value has such a tag, so evaluation never
        /// decides it: the match is reported however its site is decided.
        pub fn missesUnlistedTags(self: PendingStaticExhaustiveness) bool {
            if (self.problem != .non_exhaustive_match) return false;
            return self.problem.non_exhaustive_match.unlisted_tags_type.count != 0;
        }
    };

    /// Owns every list in the store, so whoever appends a problem, on
    /// whichever thread or after an ownership transfer, grows it with the
    /// allocator that made it.
    gpa: Allocator,
    problems: std.ArrayListAligned(Problem, ALIGNMENT) = .empty,
    pending_static_exhaustiveness: std.ArrayList(PendingStaticExhaustiveness) = .empty,
    /// Where each site's diagnostic is in that list while the module is being
    /// checked, and whether one there is withdrawn.
    pending_by_source: std.AutoHashMapUnmanaged(ExhaustivenessSiteSource, u32) = .empty,
    holds_withdrawn: bool = false,

    /// Backing storage for formatted pattern strings
    extra_strings_backing: ByteList,
    /// Backing storage for missing patterns index arrays
    missing_patterns_backing: std.array_list.Managed(ExtraStringIdx),
    /// Whether compile-time evaluation reported a problem here that the
    /// store's module's checked cache entry cannot reproduce: a literal's
    /// rejection or a literal root's failure, which the program's literal
    /// roots decide again in every compilation; an exhaustiveness failure
    /// another module's root reached; or a failure in another module named by
    /// that module's package-qualified name, which is workspace information
    /// rather than part of the entry's identity.
    unreproducible_reports: bool = false,

    /// Move the lists into allocations that hold exactly their entries. A
    /// list that grows again afterwards, as compile-time evaluation's reports
    /// make it, regrows from its length.
    pub fn releaseUnusedCapacity(self: *Self) Allocator.Error!void {
        self.pending_by_source.clearAndFree(self.gpa);
        try self.problems.shrinkAndFreePrecise(self.gpa, self.problems.items.len);
        try self.pending_static_exhaustiveness.shrinkAndFreePrecise(self.gpa, self.pending_static_exhaustiveness.items.len);
        var strings = self.extra_strings_backing.moveToUnmanaged();
        defer self.extra_strings_backing = strings.toManaged(self.gpa);
        try strings.shrinkAndFreePrecise(self.gpa, strings.items.len);
        var missing = self.missing_patterns_backing.moveToUnmanaged();
        defer self.missing_patterns_backing = missing.toManaged(self.gpa);
        try missing.shrinkAndFreePrecise(self.gpa, missing.items.len);
    }

    /// Allocation-free empty store, including after ownership transfer.
    pub fn initEmpty(gpa: Allocator) Self {
        return .{
            .gpa = gpa,
            .extra_strings_backing = ByteList.init(gpa),
            .missing_patterns_backing = std.array_list.Managed(ExtraStringIdx).init(gpa),
        };
    }

    pub fn init(gpa: Allocator) std.mem.Allocator.Error!Self {
        return .{
            .gpa = gpa,
            .problems = try std.ArrayListAligned(Problem, ALIGNMENT).initCapacity(gpa, 16),
            .pending_static_exhaustiveness = .empty,
            .extra_strings_backing = try ByteList.initCapacity(gpa, 512),
            .missing_patterns_backing = try std.array_list.Managed(ExtraStringIdx).initCapacity(gpa, 64),
        };
    }

    pub fn initCapacity(gpa: Allocator, capacity: usize) std.mem.Allocator.Error!Self {
        return .{
            .gpa = gpa,
            .problems = try std.ArrayListAligned(Problem, ALIGNMENT).initCapacity(gpa, capacity),
            .pending_static_exhaustiveness = .empty,
            .extra_strings_backing = try ByteList.initCapacity(gpa, 512),
            .missing_patterns_backing = try std.array_list.Managed(ExtraStringIdx).initCapacity(gpa, 64),
        };
    }

    pub fn deinit(self: *Self) void {
        self.extra_strings_backing.deinit();
        self.missing_patterns_backing.deinit();
        self.pending_static_exhaustiveness.deinit(self.gpa);
        self.pending_by_source.deinit(self.gpa);
        self.problems.deinit(self.gpa);
    }

    /// Hand every type variable a problem holds to `visitor`, as sealing the
    /// checked module's type store needs them
    /// (`types.Store.canonicalizeAndSeal`). A problem holds its variables as
    /// `types.Var` fields, at any depth of its structs, unions, optionals and
    /// arrays.
    pub fn visitSealHolders(self: *Self, visitor: anytype) void {
        for (self.problems.items) |*problem| visitProblemVars(Problem, problem, visitor);
        for (self.pending_static_exhaustiveness.items) |*pending| visitProblemVars(Problem, &pending.problem, visitor);
    }

    fn visitProblemVars(comptime T: type, value: *T, visitor: anytype) void {
        if (T == types_mod.Var) return visitor.typeVar(value);
        const info = @typeInfo(T);
        if (info == .@"struct") {
            if (info.@"struct".layout == .@"packed") {
                comptime if (containsVar(T)) @compileError("a packed problem field holds a type variable: " ++ @typeName(T));
                return;
            }
            inline for (info.@"struct".field_names) |name| visitProblemVars(@FieldType(T, name), &@field(value, name), visitor);
        } else if (info == .@"union") {
            const Tag = info.@"union".tag_type orelse {
                comptime if (containsVar(T)) @compileError("an untagged problem union holds a type variable: " ++ @typeName(T));
                return;
            };
            inline for (info.@"union".field_names) |name| {
                if (value.* == @field(Tag, name)) visitProblemVars(@FieldType(T, name), &@field(value.*, name), visitor);
            }
        } else if (info == .optional) {
            if (value.*) |*present| visitProblemVars(info.optional.child, present, visitor);
        } else if (info == .array) {
            for (value) |*element| visitProblemVars(info.array.child, element, visitor);
        } else if (info == .pointer) {
            comptime if (containsVar(info.pointer.child)) @compileError("a problem refers to type variables it does not hold: " ++ @typeName(T));
        }
    }

    fn containsVar(comptime T: type) bool {
        if (T == types_mod.Var) return true;
        const info = @typeInfo(T);
        const children: []const type = if (info == .@"struct")
            info.@"struct".field_types
        else if (info == .@"union")
            info.@"union".field_types
        else if (info == .optional)
            &.{info.optional.child}
        else if (info == .array)
            &.{info.array.child}
        else
            &.{};
        for (children) |child| {
            if (containsVar(child)) return true;
        }
        return false;
    }

    /// Put an extra string in the backing store, returning an "id" (range)
    pub fn putExtraString(self: *Self, str: []const u8) std.mem.Allocator.Error!ExtraStringIdx {
        const start = self.extra_strings_backing.items.len;
        try self.extra_strings_backing.appendSlice(str);
        const end = self.extra_strings_backing.items.len;
        return ExtraStringIdx{ .start = start, .count = end - start };
    }

    /// Get a stored pattern string by its range
    pub fn getExtraString(self: *const Self, idx: ExtraStringIdx) []const u8 {
        return self.extra_strings_backing.items[@as(usize, @intCast(idx.start))..][0..@as(usize, @intCast(idx.count))];
    }

    /// Get the slice of missing pattern indices by range
    pub fn getMissingPatterns(self: *const Self, range: MissingPatternsRange) []const ExtraStringIdx {
        return self.missing_patterns_backing.items[@as(usize, @intCast(range.start))..][0..@as(usize, @intCast(range.count))];
    }

    /// Create a deep snapshot from a Var, storing it in this SnapshotStore
    pub fn appendProblem(self: *Self, problem: Problem) std.mem.Allocator.Error!Problem.Idx {
        const idx: Problem.Idx = @fromBackingInt(@intCast(self.problems.items.len));
        try self.problems.append(self.gpa, problem);
        return idx;
    }

    pub fn appendPendingStaticExhaustiveness(
        self: *Self,
        kind: EmpiricalSiteKind,
        mode: PendingStaticExhaustivenessMode,
        source: ExhaustivenessSiteSource,
        region: base.Region,
        pending_problem: Problem,
    ) std.mem.Allocator.Error!void {
        const position = try self.pending_by_source.getOrPutValue(self.gpa, source, @intCast(self.pending_static_exhaustiveness.items.len));
        if (position.value_ptr.* != self.pending_static_exhaustiveness.items.len) {
            base.invariant("an exhaustiveness site recorded a second pending diagnostic", .{});
        }
        try self.pending_static_exhaustiveness.append(self.gpa, .{
            .kind = kind,
            .mode = mode,
            .source = source,
            .region = region,
            .problem = pending_problem,
        });
    }

    /// Record that a checker-selected compile-time root will execute this site.
    /// The pending diagnostic must therefore be decided empirically by that
    /// root rather than flushed as an unconditionally runtime-reachable error.
    pub fn markPendingStaticExhaustivenessEmpirical(
        self: *Self,
        source: ExhaustivenessSiteSource,
    ) void {
        const position = self.pending_by_source.get(source) orelse base.invariant("checked artifact invariant violated: empirical exhaustiveness source had no pending diagnostic", .{});
        self.pending_static_exhaustiveness.items[position].mode = .empirical;
    }

    /// Decide the pending diagnostic a site recorded before its scrutinee's
    /// type settled: `settled` replaces it when the settled type still leaves
    /// values uncovered, and `null` withdraws it when it covers every value.
    /// The site keeps its mode, so a root that runs it still decides it.
    pub fn settlePendingStaticExhaustiveness(
        self: *Self,
        source: ExhaustivenessSiteSource,
        settled: ?Problem,
    ) void {
        const position = self.pending_by_source.get(source) orelse base.invariant("checked artifact invariant violated: a postponed exhaustiveness site had no pending diagnostic", .{});
        const pending = &self.pending_static_exhaustiveness.items[position];
        if (settled) |problem| {
            pending.problem = problem;
        } else {
            pending.withdrawn = true;
            self.holds_withdrawn = true;
            _ = self.pending_by_source.remove(source);
        }
    }

    /// Move every pending diagnostic from `start` on to the end of `held`.
    pub fn holdPendingStaticExhaustiveness(self: *Self, start: usize, held: *std.ArrayListUnmanaged(PendingStaticExhaustiveness)) std.mem.Allocator.Error!void {
        const moved = self.pending_static_exhaustiveness.items[start..];
        try held.appendSlice(self.gpa, moved);
        for (moved) |pending| {
            if (!pending.withdrawn) _ = self.pending_by_source.remove(pending.source);
        }
        self.pending_static_exhaustiveness.shrinkRetainingCapacity(start);
    }

    /// Record diagnostics that `holdPendingStaticExhaustiveness` moved out, in
    /// their order.
    pub fn restorePendingStaticExhaustiveness(self: *Self, held: []const PendingStaticExhaustiveness) std.mem.Allocator.Error!void {
        for (held) |pending| {
            if (!pending.withdrawn) try self.pending_by_source.putNoClobber(self.gpa, pending.source, @intCast(self.pending_static_exhaustiveness.items.len));
            try self.pending_static_exhaustiveness.append(self.gpa, pending);
        }
    }

    /// Drop every diagnostic that was withdrawn, once no site is left to
    /// settle. The others keep their order.
    pub fn dropWithdrawnStaticExhaustiveness(self: *Self) std.mem.Allocator.Error!void {
        if (!self.holds_withdrawn) return;
        self.holds_withdrawn = false;
        var write: usize = 0;
        for (self.pending_static_exhaustiveness.items) |pending| {
            if (pending.withdrawn) continue;
            self.pending_static_exhaustiveness.items[write] = pending;
            try self.pending_by_source.put(self.gpa, pending.source, @intCast(write));
            write += 1;
        }
        self.pending_static_exhaustiveness.shrinkRetainingCapacity(write);
    }

    /// Drop the diagnostics evaluation decides at `site`, keeping a match that
    /// misses unlisted tags, which no evaluation decides.
    pub fn discardPendingStaticExhaustiveness(self: *Self, site: CheckedExhaustivenessSiteId) void {
        var write: usize = 0;
        for (self.pending_static_exhaustiveness.items) |pending| {
            if (pending.site != null and pending.site.? == site and !pending.missesUnlistedTags()) continue;
            self.pending_static_exhaustiveness.items[write] = pending;
            write += 1;
        }
        self.pending_static_exhaustiveness.shrinkRetainingCapacity(write);
    }

    pub fn appendEmpiricalExhaustivenessFailure(
        self: *Self,
        site: CheckedExhaustivenessSiteId,
    ) std.mem.Allocator.Error!bool {
        return self.appendEmpiricalExhaustivenessFailureRetaining(site, false);
    }

    /// Generic platform evaluation can share a diagnostic site with roots that
    /// require app bindings. Retain its recipe while reporting it only once.
    pub fn appendEmpiricalExhaustivenessFailureRetaining(
        self: *Self,
        site: CheckedExhaustivenessSiteId,
        retain: bool,
    ) std.mem.Allocator.Error!bool {
        var index: usize = 0;
        while (index < self.pending_static_exhaustiveness.items.len) {
            const pending = self.pending_static_exhaustiveness.items[index];
            if (pending.site == null or pending.site.? != site) {
                index += 1;
                continue;
            }
            var problem = pending.problem;
            if (pending.mode == .empirical) {
                switch (problem) {
                    .non_exhaustive_match => |*match| match.empirical = true,
                    .non_exhaustive_destructure => |*destructure| destructure.empirical = true,
                    .type_mismatch,
                    .type_apply_mismatch_arities,
                    .static_dispatch,
                    .cannot_access_opaque_nominal,
                    .nominal_type_resolution_failed,
                    .alias_names_no_nominal_type,
                    .recursive_alias,
                    .not_a_where_alias,
                    .where_alias_in_type_position,
                    .recursive_where_alias,
                    .where_clause_receiver_not_introduced,
                    .where_requirement_not_function,
                    .invalid_nominal_decl_recursion,
                    .infinite_recursion,
                    .anonymous_recursion,
                    .polymorphic_recursion,
                    .local_type_escape,
                    .row_label_conflict,
                    .polymorphic_value,
                    .polymorphic_var_annotation,
                    .polymorphic_value_annotation,
                    .effectful_top_level,
                    .effectful_comptime_expression,
                    .effectful_expect,
                    .effectful_function_name,
                    .annotation_only_value,
                    .annotation_only_value_use,
                    .hosted_where_requirement,
                    .derived_method_value_use,
                    .capturing_method,
                    .unsupported_generated_method,
                    .hosted_unboxed_function,
                    .hosted_function_not_effectful,
                    .hosted_type_variable_not_boxed,
                    .hosted_type_variable_without_source,
                    .host_boundary_open_row,
                    .host_boundary_optional_field,
                    .polymorphic_provided_function,
                    .platform_def_not_found,
                    .platform_hosted_section,
                    .comptime_crash,
                    .comptime_invalid_numeral,
                    .comptime_invalid_quote,
                    .comptime_invalid_interpolation,
                    .comptime_expect_failed,
                    .comptime_eval_error,
                    .invalid_numeric_literal,
                    .tuple_access_needs_annotation,
                    .invalid_tuple_access,
                    .optional_access_of_required_field,
                    .unset_of_required_field,
                    .unset_of_defaulted_field,
                    .effectful_default_value,
                    .default_constrains_type_parameter,
                    .recursive_default_value,
                    .circular_value_definition,
                    .invalid_recursion,
                    .recursive_value,
                    .literal_defaulted,
                    .redundant_pattern,
                    .unmatchable_pattern,
                    .match_alt_binder_missing,
                    .discarded_var_update,
                    .comptime_condition,
                    .generalization_nesting_too_deep,
                    .derived_parser_error_row,
                    .derived_codec_open_record,
                    .row_kind_type_argument,
                    .row_kind_conflict,
                    .associated_item_not_found,
                    .redundant_open_tag_union,
                    => unreachable, // the checker queues only non-exhaustive match and destructure problems as pending exhaustiveness diagnostics
                }
            }
            if (!pending.reported) _ = try self.appendProblem(problem);
            if (retain) {
                self.pending_static_exhaustiveness.items[index].reported = true;
            } else {
                _ = self.pending_static_exhaustiveness.swapRemove(index);
            }
            return true;
        }
        return false;
    }

    pub fn flushPendingStaticExhaustiveness(self: *Self) std.mem.Allocator.Error!usize {
        var count: usize = 0;
        for (self.pending_static_exhaustiveness.items) |pending| {
            if (pending.reported) continue;
            if (pending.mode != .static and !pending.missesUnlistedTags()) continue;
            _ = try self.appendProblem(pending.problem);
            count += 1;
        }
        self.pending_static_exhaustiveness.clearRetainingCapacity();
        return count;
    }

    pub fn flushAllPendingStaticExhaustiveness(self: *Self) std.mem.Allocator.Error!usize {
        var count: usize = 0;
        for (self.pending_static_exhaustiveness.items) |pending| {
            if (pending.reported) continue;
            _ = try self.appendProblem(pending.problem);
            count += 1;
        }
        self.pending_static_exhaustiveness.clearRetainingCapacity();
        return count;
    }

    pub fn get(self: *Self, idx: Problem.Idx) Problem {
        return self.problems.items[@backingInt(idx)];
    }

    pub fn len(self: *Self) usize {
        return self.problems.items.len;
    }

    /// Discard every problem appended after `new_len`—the rollback of a
    /// speculative probe that recorded against this store. Problem entries
    /// reference other stores by index (snapshots, extra strings) and own no
    /// memory themselves, so truncation is a plain length rewind; the caller
    /// rewinds the referenced stores in tandem.
    ///
    /// `extra_strings_backing` / `missing_patterns_backing` are deliberately
    /// NOT rewound here: no probe path writes them—they are appended to
    /// only by exhaustiveness checking (Check.zig, checkMatchExpr's
    /// non-exhaustive-match reporting), which never runs inside a probe. The
    /// probe rollback site asserts that their lengths are unchanged; if a
    /// probe path ever starts writing them, this rewind must learn to
    /// truncate them too.
    pub fn truncate(self: *Self, new_len: usize) void {
        std.debug.assert(new_len <= self.problems.items.len);
        self.problems.shrinkRetainingCapacity(new_len);
    }
};

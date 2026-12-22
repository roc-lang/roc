//! Deferred evaluation diagnostics are checked data, independent of the solver.
//! Each recipe preserves the source site, checked type display and missing
//! patterns selected during checking. Evaluation only decides its outcome.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const problem = @import("problem.zig");
const serde = @import("artifact_serialize.zig");
const Allocator = std.mem.Allocator;
const ImportMapping = @import("types").import_mapping.ImportMapping;
const ImportName = struct { qualified: base.Ident.Idx, display: base.Ident.Idx };

/// Solver-independent recipe for a deferred exhaustiveness diagnostic.
pub const Exhaustiveness = struct {
    kind: problem.Store.EmpiricalSiteKind,
    mode: problem.Store.PendingStaticExhaustivenessMode,
    source: problem.Store.ExhaustivenessSiteSource,
    site: ?@import("checked_ids.zig").CheckedExhaustivenessSiteId,
    region: base.Region,
    type_display: serde.Span,
    missing_patterns: serde.Span,
    unlisted_missing: problem.UnlistedMissingPatterns,
    /// Empty when no missing pattern needs a non-exhaustive type's unlisted tags.
    unlisted_tags_type: serde.Span,
    empirical: bool,
    reported: bool,
};

/// Serializable diagnostics and names retained until checked evaluation finishes.
pub const Templates = struct {
    import_names: collections.SafeList(ImportName) = .{},
    exhaustiveness: collections.SafeList(Exhaustiveness) = .{},
    strings: collections.SafeList(u8) = .{},
    missing_patterns: collections.SafeList(serde.Span) = .{},

    pub fn fromStore(allocator: Allocator, store: *const problem.Store) Allocator.Error!Templates {
        if (store.pending_static_exhaustiveness.items.len == 0) return .{};
        var result = Templates{};
        errdefer result.deinit(allocator);
        result.exhaustiveness = .fromOwnedSlice(try allocator.alloc(Exhaustiveness, store.pending_static_exhaustiveness.items.len));
        result.strings = .fromOwnedSlice(try allocator.dupe(u8, store.extra_strings_backing.items));
        result.missing_patterns = .fromOwnedSlice(try allocator.alloc(serde.Span, store.missing_patterns_backing.items.len));
        for (result.missing_patterns.items(), store.missing_patterns_backing.items) |*out, input| {
            out.* = .{ .start = @intCast(input.start), .len = @intCast(input.count) };
        }
        for (result.exhaustiveness.items(), store.pending_static_exhaustiveness.items) |*out, input| {
            std.debug.assert(input.problem == .non_exhaustive_match or input.problem == .non_exhaustive_destructure);
            const fields: struct { type_display: problem.ExtraStringIdx, missing: problem.MissingPatternsRange, unlisted: problem.UnlistedMissingPatterns, unlisted_tags_type: problem.ExtraStringIdx, empirical: bool } = if (input.problem == .non_exhaustive_match) blk: {
                const value = input.problem.non_exhaustive_match;
                break :blk .{ .type_display = value.condition_type, .missing = value.missing_patterns, .unlisted = value.unlisted_missing, .unlisted_tags_type = value.unlisted_tags_type, .empirical = value.empirical };
            } else blk: {
                const value = input.problem.non_exhaustive_destructure;
                break :blk .{ .type_display = value.value_type, .missing = value.missing_patterns, .unlisted = value.unlisted_missing, .unlisted_tags_type = value.unlisted_tags_type, .empirical = value.empirical };
            };
            out.* = .{
                .kind = input.kind,
                .mode = input.mode,
                .source = input.source,
                .site = input.site,
                .region = input.region,
                .type_display = .{ .start = @intCast(fields.type_display.start), .len = @intCast(fields.type_display.count) },
                .missing_patterns = .{ .start = @intCast(fields.missing.start), .len = @intCast(fields.missing.count) },
                .unlisted_missing = fields.unlisted,
                .unlisted_tags_type = .{ .start = @intCast(fields.unlisted_tags_type.start), .len = @intCast(fields.unlisted_tags_type.count) },
                .empirical = fields.empirical,
                .reported = input.reported,
            };
        }
        return result;
    }

    pub fn setImportMapping(self: *Templates, allocator: Allocator, mapping: *const ImportMapping) Allocator.Error!void {
        const rows = try allocator.alloc(ImportName, mapping.count());
        var entries = mapping.iterator();
        var i: usize = 0;
        while (entries.next()) |entry| : (i += 1) rows[i] = .{ .qualified = entry.key_ptr.*, .display = entry.value_ptr.* };
        std.mem.sort(ImportName, rows, {}, struct {
            fn lessThan(_: void, a: ImportName, b: ImportName) bool {
                return @as(u32, @bitCast(a.qualified)) < @as(u32, @bitCast(b.qualified));
            }
        }.lessThan);
        self.import_names.deinit(allocator);
        self.import_names = .fromOwnedSlice(rows);
    }

    pub fn instantiateImportMapping(self: *const Templates, allocator: Allocator) Allocator.Error!ImportMapping {
        var mapping = ImportMapping.init(allocator);
        errdefer mapping.deinit();
        try mapping.ensureTotalCapacity(@intCast(self.import_names.items().len));
        for (self.import_names.items()) |row| mapping.putAssumeCapacity(row.qualified, row.display);
        return mapping;
    }

    pub fn instantiate(self: *const Templates, allocator: Allocator) Allocator.Error!problem.Store {
        var result = try problem.Store.init(allocator);
        errdefer result.deinit();
        try result.extra_strings_backing.appendSlice(self.strings.items());
        try result.missing_patterns_backing.ensureTotalCapacity(self.missing_patterns.items().len);
        for (self.missing_patterns.items()) |input| result.missing_patterns_backing.appendAssumeCapacity(.{ .start = input.start, .count = input.len });
        try result.pending_static_exhaustiveness.ensureTotalCapacityPrecise(result.gpa, self.exhaustiveness.items().len);
        for (self.exhaustiveness.items()) |input| {
            result.pending_static_exhaustiveness.appendAssumeCapacity(.{
                .kind = input.kind,
                .mode = input.mode,
                .source = input.source,
                .site = input.site,
                .region = input.region,
                .reported = input.reported,
                .problem = switch (input.source) {
                    .match_expr => |expr| .{ .non_exhaustive_match = .{
                        .match_expr = expr,
                        .condition_type = .{ .start = input.type_display.start, .count = input.type_display.len },
                        .missing_patterns = .{ .start = input.missing_patterns.start, .count = input.missing_patterns.len },
                        .unlisted_missing = input.unlisted_missing,
                        .unlisted_tags_type = .{ .start = input.unlisted_tags_type.start, .count = input.unlisted_tags_type.len },
                        .empirical = input.empirical,
                    } },
                    .destructure_pattern => |pattern| .{ .non_exhaustive_destructure = .{
                        .pattern = pattern,
                        .value_type = .{ .start = input.type_display.start, .count = input.type_display.len },
                        .missing_patterns = .{ .start = input.missing_patterns.start, .count = input.missing_patterns.len },
                        .unlisted_missing = input.unlisted_missing,
                        .unlisted_tags_type = .{ .start = input.unlisted_tags_type.start, .count = input.unlisted_tags_type.len },
                        .empirical = input.empirical,
                    } },
                },
            });
        }
        return result;
    }

    pub fn deinit(self: *Templates, allocator: Allocator) void {
        self.import_names.deinit(allocator);
        self.exhaustiveness.deinit(allocator);
        self.strings.deinit(allocator);
        self.missing_patterns.deinit(allocator);
        self.* = .{};
    }

    pub const Serialized = extern struct {
        import_names: serde.SerializedSlice(ImportName) = .{},
        exhaustiveness: serde.SerializedSlice(Exhaustiveness) = .{},
        strings: serde.SerializedSlice(u8) = .{},
        missing_patterns: serde.SerializedSlice(serde.Span) = .{},
        const Serde = serde.SliceStoreSerde(Templates, @This());
        pub const serialize = Serde.serialize;
        pub const deserialize = Serde.deserialize;
    };
};

test "evaluation diagnostics retain exact checked text across serialization" {
    const allocator = std.testing.allocator;
    var templates = blk: {
        var source = try problem.Store.init(allocator);
        defer source.deinit();
        const type_text = try source.putExtraString("[Left(Str), Right(U64)]");
        const missing = try source.putExtraString("Right(_)");
        try source.missing_patterns_backing.append(missing);
        const unlisted_tags_type = try source.putExtraString("Origin");
        try source.appendPendingStaticExhaustiveness(.match, .empirical, .{ .match_expr = @fromBackingInt(@intCast(3)) }, base.Region.zero(), .{ .non_exhaustive_match = .{
            .match_expr = @fromBackingInt(@intCast(3)),
            .condition_type = type_text,
            .missing_patterns = .{ .start = 0, .count = 1 },
            .unlisted_missing = .{ .counted = 3 },
            .unlisted_tags_type = unlisted_tags_type,
        } });
        source.pending_static_exhaustiveness.items[0].site = @fromBackingInt(@intCast(2));
        break :blk try Templates.fromStore(allocator, &source);
    };
    defer templates.deinit(allocator);
    var names = ImportMapping.init(allocator);
    defer names.deinit();
    const qualified: base.Ident.Idx = @bitCast(@as(u32, 7));
    const display: base.Ident.Idx = @bitCast(@as(u32, 3));
    try names.put(qualified, display);
    try templates.setImportMapping(allocator, &names);
    var round_trip = try serde.roundTripForTest(allocator, Templates, &templates);
    defer allocator.free(round_trip.buffer);
    var restored_names = try round_trip.loaded.instantiateImportMapping(allocator);
    defer restored_names.deinit();
    try std.testing.expectEqual(display, restored_names.get(qualified).?);
    var evaluation = try round_trip.loaded.instantiate(allocator);
    defer evaluation.deinit();
    try std.testing.expect(try evaluation.appendEmpiricalExhaustivenessFailureRetaining(@fromBackingInt(@intCast(2)), true));
    try std.testing.expectEqual(@as(usize, 1), evaluation.pending_static_exhaustiveness.items.len);
    var retained = try Templates.fromStore(allocator, &evaluation);
    defer retained.deinit(allocator);
    var second = try retained.instantiate(allocator);
    defer second.deinit();
    try std.testing.expect(try second.appendEmpiricalExhaustivenessFailure(@fromBackingInt(@intCast(2))));
    try std.testing.expectEqual(@as(usize, 0), second.problems.items.len);
    try std.testing.expectEqual(@as(usize, 0), second.pending_static_exhaustiveness.items.len);
    const diagnostic = evaluation.problems.items[0].non_exhaustive_match;
    try std.testing.expect(diagnostic.empirical);
    try std.testing.expectEqualStrings("[Left(Str), Right(U64)]", evaluation.getExtraString(diagnostic.condition_type));
    try std.testing.expectEqualStrings("Right(_)", evaluation.getExtraString(evaluation.getMissingPatterns(diagnostic.missing_patterns)[0]));
    try std.testing.expectEqual(problem.UnlistedMissingPatterns{ .counted = 3 }, diagnostic.unlisted_missing);
    try std.testing.expectEqualStrings("Origin", evaluation.getExtraString(diagnostic.unlisted_tags_type));
}

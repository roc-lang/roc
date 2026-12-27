//! The parse-stage half of a canonicalized-module cache entry.
//!
//! A canonicalized-module cache entry holds two things: the serialized
//! `ModuleEnv` canonicalization produced, and the parse-stage facts the parse
//! task produces and the coordinator consumes before canonicalization is ever
//! reached. Those facts are the module's tokenizer and parser diagnostics and
//! the import inventory the parser recorded. They are a pure function of the
//! module's source, exactly like the env, but they live in the AST rather than
//! in the env, and a cache hit has no AST.
//! A declared source version pin also carries the normalized human version
//! used to validate it; a hit checks that input before accepting the env.
//!
//! The record is laid out to be used where it sits: a `Serialized` header of
//! `SafeList.Serialized` lists of fixed-size extern records (diagnostics,
//! local imports, external imports) plus one byte list every stored name
//! points into, written with a `CompactWriter`. Reading it is a pointer cast
//! (`View.init`); nothing is recovered, re-derived, or re-parsed on a hit.
//! Debug builds check every stored offset, length and enum value against the
//! record before it is used (design.md "Cache storage").
//!
//! Location-dependent import normalization is deliberately *not* stored. An
//! import's package-root-relative module name depends on the importing module's
//! logical path, and its filesystem path depends on the package root; neither
//! is a canonicalization input, so neither may key or live in an entry. The
//! record holds the parser's own spelling (`import_name`, `base`,
//! `parent_count`), and the parse task normalizes it against the task's own
//! package root on a hit exactly as it does on a miss.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const parse = @import("parse");

const Allocator = std.mem.Allocator;
const CompactWriter = collections.CompactWriter;
const SafeList = collections.SafeList;
const Sha256 = base.Sha256;
const AST = parse.AST;
const DeclIndex = AST.DeclIndex;

/// Version of the layout below. Folded into the cache entry's version hash,
/// so a format change invalidates every stored entry.
pub const format_version: u32 = 8;

/// A readable source pin was checked against this version. Null means the
/// caller did not report a recognized release/nightly version, which skips
/// mismatch warnings. Unpinned source carries no stamp at all.
pub const PinValidation = struct {
    compiler_version: ?[]const u8,
};

/// Returns the supplied compiler version only when source-pin parsing recognizes it.
pub fn recognizedPinVersion(version: ?[]const u8) ?[]const u8 {
    const text = version orelse return null;
    return if (@import("base").roc_version.parse(text) != null) text else null;
}

/// Records the compiler version used to validate a recognized source header pin.
pub fn pinValidationForAst(ast: *const AST, version: ?[]const u8) ?PinValidation {
    const field = switch (ast.store.getHeader(ast.store.getFile().header)) {
        .app => |header| header.roc_version,
        .package => |header| header.roc_version,
        .platform => |header| header.roc_version,
        .module, .hosted, .type_module, .default_app, .malformed => null,
    } orelse return null;
    const pinned = ast.rocVersionText(field) orelse return null;
    if (@import("base").roc_version.parse(pinned) == null) return null;
    return .{ .compiler_version = recognizedPinVersion(version) };
}

/// Checks whether a cached source pin used the same recognized compiler version.
/// Entries without a source pin match any compiler version.
pub fn pinValidationMatches(stamp: ?PinValidation, version: ?[]const u8) bool {
    const pinned = stamp orelse return true;
    const current = recognizedPinVersion(version);
    const previous = pinned.compiler_version orelse return current == null;
    const actual = current orelse return false;
    return std.mem.eql(u8, previous, actual);
}

/// Cache metadata for the source-pin validation input, independent of the
/// checked artifact's semantic key and its target-independent identity.
pub fn pinValidationHash(has_pin: bool, version: ?[]const u8) [32]u8 {
    if (!has_pin) return @splat(0);
    var hash = Sha256.init(.{});
    hash.update("roc-source-pin-validation-v1");
    if (recognizedPinVersion(version)) |text| hash.update(text);
    return hash.finalResult();
}

/// A local import exactly as the parser recorded it, before any
/// importer-relative or package-root normalization.
pub const LocalImport = struct {
    import_name: []const u8,
    base: DeclIndex.Import.LocalBase,
    parent_count: u16,
    /// Source span of the import, for reports about it.
    region: base.Region,
};

/// A package-qualified import exactly as the parser recorded it.
pub const ExternalImport = struct {
    import_name: []const u8,
    /// Source span of the import, for reports about it.
    region: base.Region,
};

/// The parse-stage facts one cache entry carries.
pub const ParseStageRecord = struct {
    diagnostics: []const AST.ResolvedDiagnostic,
    local_imports: []const LocalImport,
    external_imports: []const ExternalImport,
    pin_validation: ?PinValidation = null,
};

/// A byte range in a record's `names` list.
pub const StoredName = extern struct {
    start: u32,
    len: u32,
};

/// One resolved parse-stage diagnostic.
pub const StoredDiagnostic = extern struct {
    stage: u16,
    tag: u16,
    token_tag: u16,
    _padding: u16 = 0,
    region_start: u32,
    region_end: u32,
    token_end: u32,
};

/// One parser-recorded local import.
pub const StoredLocalImport = extern struct {
    name: StoredName,
    base: u16,
    parent_count: u16,
    region_start: u32,
    region_end: u32,
};

/// One parser-recorded package-qualified import.
pub const StoredExternalImport = extern struct {
    name: StoredName,
    region_start: u32,
    region_end: u32,
};

/// Whether the source declared a version pin, and whether the pin was checked
/// against a recognized compiler version.
pub const PinState = enum(u32) { unpinned = 0, pinned_unrecognized = 1, pinned = 2 };

/// The record's header. Its lists are relative to the start of the record.
pub const Serialized = extern struct {
    diagnostics: SafeList(StoredDiagnostic).Serialized,
    local_imports: SafeList(StoredLocalImport).Serialized,
    external_imports: SafeList(StoredExternalImport).Serialized,
    names: SafeList(u8).Serialized,
    pin_version: StoredName,
    pin_state: u32,
    _padding: u32 = 0,
};

/// Builds a record's byte list of names.
pub const NameTable = struct {
    bytes: SafeList(u8) = .{},

    /// Append `text` and return its range.
    pub fn add(self: *NameTable, gpa: Allocator, text: []const u8) Allocator.Error!StoredName {
        const start = std.math.cast(u32, self.bytes.len()) orelse return error.OutOfMemory;
        const len = std.math.cast(u32, text.len) orelse return error.OutOfMemory;
        _ = try self.bytes.appendSlice(gpa, text);
        return .{ .start = start, .len = len };
    }
};

/// Append `record` to `writer` as a `Serialized` header followed by its lists.
/// `gpa` must outlive the writer: the lists stay referenced until it is
/// written out.
pub fn write(record: ParseStageRecord, gpa: Allocator, writer: *CompactWriter) Allocator.Error!void {
    const header = try writer.appendAlloc(gpa, Serialized);

    var names = NameTable{};
    var diagnostics = try SafeList(StoredDiagnostic).initCapacity(gpa, record.diagnostics.len);
    for (record.diagnostics) |diagnostic| _ = diagnostics.appendAssumeCapacity(.{
        .stage = @backingInt(diagnostic.stage),
        .tag = diagnostic.tag,
        .token_tag = diagnostic.token_tag,
        .region_start = diagnostic.region.start.offset,
        .region_end = diagnostic.region.end.offset,
        .token_end = diagnostic.token_end,
    });
    var local_imports = try SafeList(StoredLocalImport).initCapacity(gpa, record.local_imports.len);
    for (record.local_imports) |local_import| _ = local_imports.appendAssumeCapacity(.{
        .name = try names.add(gpa, local_import.import_name),
        .base = @backingInt(local_import.base),
        .parent_count = local_import.parent_count,
        .region_start = local_import.region.start.offset,
        .region_end = local_import.region.end.offset,
    });
    var external_imports = try SafeList(StoredExternalImport).initCapacity(gpa, record.external_imports.len);
    for (record.external_imports) |external_import| _ = external_imports.appendAssumeCapacity(.{
        .name = try names.add(gpa, external_import.import_name),
        .region_start = external_import.region.start.offset,
        .region_end = external_import.region.end.offset,
    });

    var pin_state: PinState = .unpinned;
    var pin_version: StoredName = .{ .start = 0, .len = 0 };
    if (record.pin_validation) |stamp| {
        if (stamp.compiler_version) |version| {
            pin_state = .pinned;
            pin_version = try names.add(gpa, version);
        } else {
            pin_state = .pinned_unrecognized;
        }
    }

    try header.diagnostics.serialize(&diagnostics, gpa, writer);
    try header.local_imports.serialize(&local_imports, gpa, writer);
    try header.external_imports.serialize(&external_imports, gpa, writer);
    try header.names.serialize(&names.bytes, gpa, writer);
    header.pin_version = pin_version;
    header.pin_state = @backingInt(pin_state);
    header._padding = 0;
}

/// A stored record, read where it sits.
pub const View = struct {
    diagnostics: []const StoredDiagnostic,
    local_imports: []const StoredLocalImport,
    external_imports: []const StoredExternalImport,
    names: []const u8,
    pin_validation: ?PinValidation,

    /// View the record at the start of `bytes`, which must be aligned to
    /// `CompactWriter.SERIALIZATION_ALIGNMENT`. Debug builds check that the
    /// lists lie inside `bytes`, and each element as it is read.
    pub fn init(bytes: []const u8) View {
        const header: *const Serialized = @ptrCast(@alignCast(bytes.ptr));
        if (base.checks_cache_contents) {
            if (bytes.len < @sizeOf(Serialized)) corrupt();
            header.diagnostics.validateRelocations(bytes.len) catch corrupt();
            header.local_imports.validateRelocations(bytes.len) catch corrupt();
            header.external_imports.validateRelocations(bytes.len) catch corrupt();
            header.names.validateRelocations(bytes.len) catch corrupt();
        }
        const base_addr = @intFromPtr(bytes.ptr);
        var view = View{
            .diagnostics = header.diagnostics.deserializeInto(base_addr).items(),
            .local_imports = header.local_imports.deserializeInto(base_addr).items(),
            .external_imports = header.external_imports.deserializeInto(base_addr).items(),
            .names = header.names.deserializeInto(base_addr).items(),
            .pin_validation = null,
        };
        view.pin_validation = switch (storedEnum(PinState, header.pin_state)) {
            .unpinned => null,
            .pinned_unrecognized => .{ .compiler_version = null },
            .pinned => .{ .compiler_version = view.name(header.pin_version) },
        };
        return view;
    }

    /// The text of a stored name.
    pub fn name(self: View, stored: StoredName) []const u8 {
        if (base.checks_cache_contents and @as(u64, stored.start) + stored.len > self.names.len) corrupt();
        return self.names[stored.start..][0..stored.len];
    }

    /// The `index`th diagnostic.
    pub fn diagnostic(self: View, index: usize) AST.ResolvedDiagnostic {
        const stored = self.diagnostics[index];
        const stage = storedEnum(AST.ResolvedDiagnostic.Stage, stored.stage);
        if (base.checks_cache_contents) {
            switch (stage) {
                .tokenize => _ = storedEnum(parse.tokenize.Diagnostic.Tag, stored.tag),
                .parse => _ = storedEnum(AST.Diagnostic.Tag, stored.tag),
            }
            _ = storedEnum(AST.Token.Tag, stored.token_tag);
            if (stored.region_start > stored.region_end or
                stored.token_end < stored.region_start or
                stored.token_end > stored.region_end) corrupt();
        }
        return .{
            .stage = stage,
            .tag = stored.tag,
            .token_tag = stored.token_tag,
            .region = .{ .start = .{ .offset = stored.region_start }, .end = .{ .offset = stored.region_end } },
            .token_end = stored.token_end,
        };
    }

    /// The `index`th local import. Its name borrows from the record.
    pub fn localImport(self: View, index: usize) LocalImport {
        const stored = self.local_imports[index];
        if (base.checks_cache_contents and stored.region_start > stored.region_end) corrupt();
        return .{
            .import_name = self.name(stored.name),
            .base = storedEnum(DeclIndex.Import.LocalBase, stored.base),
            .parent_count = stored.parent_count,
            .region = .{ .start = .{ .offset = stored.region_start }, .end = .{ .offset = stored.region_end } },
        };
    }

    /// The `index`th package-qualified import. Its name borrows from the record.
    pub fn externalImport(self: View, index: usize) ExternalImport {
        const stored = self.external_imports[index];
        if (base.checks_cache_contents and stored.region_start > stored.region_end) corrupt();
        return .{
            .import_name = self.name(stored.name),
            .region = .{ .start = .{ .offset = stored.region_start }, .end = .{ .offset = stored.region_end } },
        };
    }
};

/// A stored enum value. Debug builds check that it names one of `E`'s values.
pub fn storedEnum(comptime E: type, value: anytype) E {
    if (base.checks_cache_contents) {
        inline for (@typeInfo(E).@"enum".field_names, @typeInfo(E).@"enum".field_values) |field_name, field_value| {
            if (value == field_value) return @field(E, field_name);
        }
        corrupt();
    }
    return @fromBackingInt(@intCast(value));
}

/// A stored record that is not the one its writer recorded, which only a
/// compiler bug produces once the file's recorded lengths match it.
fn corrupt() noreturn {
    base.invariant("a cache entry's parse-stage record is not the one its writer recorded", .{});
}

/// Write `record` into a fresh aligned buffer, for tests.
fn writeToBuffer(gpa: Allocator, record: ParseStageRecord) (Allocator.Error || error{BufferTooSmall})![]align(16) u8 {
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    var writer = CompactWriter.init();
    try write(record, arena.allocator(), &writer);
    const buffer = try gpa.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
    _ = try writer.writeToBuffer(buffer);
    return buffer;
}

test "parse-stage record round-trips every field" {
    const gpa = std.testing.allocator;

    const diagnostics = [_]AST.ResolvedDiagnostic{
        .{
            .stage = .tokenize,
            .tag = @backingInt(parse.tokenize.Diagnostic.Tag.UnclosedString),
            .token_tag = @backingInt(AST.Token.Tag.EndOfFile),
            .region = .{ .start = .{ .offset = 3 }, .end = .{ .offset = 9 } },
            .token_end = 3,
        },
        .{
            .stage = .parse,
            .tag = @backingInt(AST.Diagnostic.Tag.missing_arrow),
            .token_tag = @backingInt(AST.Token.Tag.LowerIdent),
            .region = .{ .start = .{ .offset = 11 }, .end = .{ .offset = 17 } },
            .token_end = 14,
        },
    };
    const local_imports = [_]LocalImport{
        .{ .import_name = "Shared/Foo", .base = .importer, .parent_count = 0, .region = .{ .start = .{ .offset = 0 }, .end = .{ .offset = 17 } } },
        .{ .import_name = "../Up", .base = .parent, .parent_count = 2, .region = .{ .start = .{ .offset = 18 }, .end = .{ .offset = 30 } } },
    };
    const external_imports = [_]ExternalImport{
        .{ .import_name = "pf.Stdout", .region = .{ .start = .{ .offset = 31 }, .end = .{ .offset = 47 } } },
        .{ .import_name = "json.Json", .region = .{ .start = .{ .offset = 48 }, .end = .{ .offset = 64 } } },
    };

    const record = ParseStageRecord{
        .diagnostics = &diagnostics,
        .local_imports = &local_imports,
        .external_imports = &external_imports,
        .pin_validation = .{ .compiler_version = "nightly-2026-10-05-abcdef0" },
    };

    const bytes = try writeToBuffer(gpa, record);
    defer gpa.free(bytes);
    const view = View.init(bytes);

    try std.testing.expectEqual(diagnostics.len, view.diagnostics.len);
    for (diagnostics, 0..) |expected, i| {
        const actual = view.diagnostic(i);
        try std.testing.expectEqual(expected.stage, actual.stage);
        try std.testing.expectEqual(expected.tag, actual.tag);
        try std.testing.expectEqual(expected.token_tag, actual.token_tag);
        try std.testing.expectEqual(expected.region.start.offset, actual.region.start.offset);
        try std.testing.expectEqual(expected.region.end.offset, actual.region.end.offset);
        try std.testing.expectEqual(expected.token_end, actual.token_end);
    }

    try std.testing.expectEqual(local_imports.len, view.local_imports.len);
    for (local_imports, 0..) |expected, i| {
        const actual = view.localImport(i);
        try std.testing.expectEqualStrings(expected.import_name, actual.import_name);
        try std.testing.expectEqual(expected.base, actual.base);
        try std.testing.expectEqual(expected.parent_count, actual.parent_count);
        try std.testing.expectEqual(expected.region.start.offset, actual.region.start.offset);
        try std.testing.expectEqual(expected.region.end.offset, actual.region.end.offset);
    }

    try std.testing.expectEqual(external_imports.len, view.external_imports.len);
    for (external_imports, 0..) |expected, i| {
        const actual = view.externalImport(i);
        try std.testing.expectEqualStrings(expected.import_name, actual.import_name);
        try std.testing.expectEqual(expected.region.start.offset, actual.region.start.offset);
        try std.testing.expectEqual(expected.region.end.offset, actual.region.end.offset);
    }

    try std.testing.expectEqualStrings(record.pin_validation.?.compiler_version.?, view.pin_validation.?.compiler_version.?);
}

test "parse-stage record round-trips an unpinned and an unrecognized pin" {
    const gpa = std.testing.allocator;
    for ([_]?PinValidation{ null, .{ .compiler_version = null } }) |pin| {
        const bytes = try writeToBuffer(gpa, .{ .diagnostics = &.{}, .local_imports = &.{}, .external_imports = &.{}, .pin_validation = pin });
        defer gpa.free(bytes);
        const view = View.init(bytes);
        try std.testing.expectEqual(pin == null, view.pin_validation == null);
        if (view.pin_validation) |stamp| try std.testing.expectEqual(@as(?[]const u8, null), stamp.compiler_version);
    }
}

fn viewRecordWithUnknownPinState() (Allocator.Error || error{BufferTooSmall})!void {
    const bytes = try writeToBuffer(std.testing.allocator, .{ .diagnostics = &.{}, .local_imports = &.{}, .external_imports = &.{} });
    defer std.testing.allocator.free(bytes);
    const header: *Serialized = @ptrCast(bytes.ptr);
    header.pin_state = 7;
    _ = View.init(bytes);
}

test "Debug builds reject a parse-stage record with an unknown pin state" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    try base.death_test.expectPanic("parse-stage record is not the one its writer recorded", viewRecordWithUnknownPinState, .{});
}

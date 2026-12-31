//! The per-module Boxy object cache (design.md "Caching Under `.boxy`").
//!
//! One entry per module, keyed by what the module's object is a function of
//! (`boxy_interface.Digests.objectInput`) extended with the target, the
//! optimization level, whether expects are compiled in, and the compiler's
//! compatibility identity. An entry holds
//! everything a build needs of the module's code: the export interface
//! each importing module compiles its calls against, the hosted symbols the
//! code references, and the code itself: for a target with native unit
//! images, the unit image (`backend.dev.UnitImage`), which a fast dev link
//! places directly and compile-time evaluation loads, with the image's code
//! locations; and the code in pieces (`backend.dev.UnitPieces`, design.md
//! "Unit Pieces And Whole-Program Dead Code") only in an entry filed under
//! its unit's pieces key (`piecesKey`), for a link that composes pieces, or
//! for a target without unit images, whose pieces are all of its code. The
//! image starts at a page-aligned offset in the entry's cache file, so a
//! mapped entry serves it in place. Nothing in it refers to another cache.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const compiler_identity = @import("compiler_identity");

const Allocator = std.mem.Allocator;

/// The entry format: bumped whenever `encode`'s layout changes.
pub const format_version: u32 = 35;

const magic = "RBXO";

/// The offset alignment of an entry's image within its cache file, so a
/// page-aligned mapping of the file holds the image at a page-aligned address.
pub const image_alignment: usize = 4096;

/// Where an entry begins in its cache file: after the file's length prefix.
const file_offset = @import("artifact_store.zig").length_prefix_len;

/// Zero bytes after `len` entry bytes that put the next byte at an
/// `image_alignment` offset in the cache file.
fn imagePadding(len: usize) usize {
    return std.mem.alignForward(usize, file_offset + len, image_alignment) - (file_offset + len);
}

/// The cache scope the entries are filed under.
pub const scope = "boxy";

/// Names one module's object in the cache.
pub const Key = struct {
    bytes: [32]u8,
};

/// Every input a module's object is a function of, and nothing else
/// (design.md "Per-Module Output").
pub const KeyInput = struct {
    /// The module's own source and stored values and its imports' interfaces
    /// (`boxy_interface.Digests.objectInput`).
    object_input: [32]u8,
    /// For a module declaring hosted functions: a digest of the platform
    /// header's hosted section, which binds them to the host symbols the
    /// module's calls name (`hostedBindingsDigest`).
    hosted_bindings: ?[32]u8 = null,
    /// The target the object is compiled for.
    target: []const u8,
    /// The optimization level, which decides the LIR passes and backend.
    opt: []const u8,
    /// Whether inline expects are compiled in (`roc test`) or dropped.
    inline_expects: bool,
    /// Whether the object is the root unit of a dev run image: its
    /// entrypoint wrappers take the `(ret_ptr, args_ptr)` convention the
    /// machine-code shim calls, and it materializes no provided data, which
    /// the shim's host does not take from the image.
    run_image: bool = false,
    /// Whether the object is a test unit (`roc test`): every inline expect
    /// it compiles counts into a site of its expect-site table, and it
    /// exports a wrapper per top-level expect of its modules.
    expect_sites: bool = false,
    /// For a wasm target: whether the platform reserves low memory, so the
    /// code checks its stack bounds.
    wasm_stack_checks: bool = false,
};

/// The key of a module's object for `input` under this compiler.
pub fn key(input: KeyInput) Key {
    var hasher = base.Sha256.init(.{});
    hasher.update("roc-boxy-object-key-v2");
    hasher.update(&compiler_identity.compiler_compatibility_hash);
    hashU32(&hasher, format_version);
    hasher.update(&input.object_input);
    if (input.hosted_bindings) |bindings| {
        hasher.update(&[_]u8{1});
        hasher.update(&bindings);
    } else {
        hasher.update(&[_]u8{0});
    }
    hashLengthPrefixed(&hasher, input.target);
    hashLengthPrefixed(&hasher, input.opt);
    hasher.update(&[_]u8{@intFromBool(input.inline_expects)});
    hasher.update(&[_]u8{@intFromBool(input.run_image)});
    hasher.update(&[_]u8{@intFromBool(input.expect_sites)});
    hasher.update(&[_]u8{@intFromBool(input.wasm_stack_checks)});
    return .{ .bytes = hasher.finalResult() };
}

/// One binding of a platform header's hosted section, as `hostedBindingsDigest`
/// digests it.
pub const HostedBindingInput = struct {
    target_module: [32]u8,
    target_def: u32,
    symbol: []const u8,
};

/// The digest of a platform header's hosted section: every binding, in the
/// section's order. Two platform headers binding the same hosted functions
/// to the same host symbols digest alike, whatever app they pair with.
pub fn hostedBindingsDigest(bindings: []const HostedBindingInput) [32]u8 {
    var hasher = base.Sha256.init(.{});
    hasher.update("roc-boxy-hosted-bindings-v1");
    hashU32(&hasher, @intCast(bindings.len));
    for (bindings) |binding| {
        hasher.update(&binding.target_module);
        hashU32(&hasher, binding.target_def);
        hashLengthPrefixed(&hasher, binding.symbol);
    }
    return hasher.finalResult();
}

/// The ownership signature and tail-drive summary ARC solved for one
/// exported worker (`LIR.LirProcSpec` `rc_*` fields), by the worker's
/// procedure identity.
pub const ExportRecord = struct {
    identity: [32]u8,
    rc_borrowed_params: u64,
    rc_ret_lenders: u64,
    rc_read_only_params: u64,
    rc_checked_params: u64,
    rc_ret_unique_fields: u64,
    rc_ret_borrowed: bool,
    rc_ret_unique: bool,
    may_leave_pending: bool,
    /// Whether the worker takes a tail carry
    /// (`LIR.LirProcSpec.takesTailCarry`): an importer's calls pass it one.
    tail_carry: bool,
    rc_ret_conditions: []const u32,
    /// The slots of its product parameters the worker never reads
    /// (`LIR.LirProcSpec.rc_param_unread_slots`), which an importer's call
    /// may have given away, and never transfers.
    rc_param_unread_slots: []const u32 = &.{},
    /// The outcome table the object publishes for the worker, as
    /// discriminant and mask word pairs (`LIR.LirProcSpec.rc_outcomes`);
    /// empty when it publishes none. The outcome-restitution variant of a
    /// table that has one (`LIR.outcomeTableHasVariant`) is an export of its
    /// own, with its own record.
    rc_outcomes: []const u32 = &.{},
    /// The worker's function parameters that never outlive its call
    /// (`LIR.LirProcSpec.nonescaping_fn_params`): an importer's calls build
    /// the callables they pass there in their own frames.
    nonescaping_fn_params: u64 = 0,
    /// The worker's function parameters a call may hand over through the
    /// erased ABI's reuse channel (`LIR.LirProcSpec.capture_reuse_fn_params`).
    capture_reuse_fn_params: u64 = 0,
    /// The worker's encoded needs list, for a worker that takes a type
    /// table (`LirProgram.Result.boxy_table_needs`); empty otherwise.
    table_needs: []const u8 = &.{},
    /// For a step slot variant, how it fills a loop's step slot
    /// (`LirProgram.Result.boxy_slot_fills`); empty otherwise.
    slot_fills: []const u32 = &.{},
    /// For a template's worker: the template's position in its module's
    /// checked table, which a needs list naming the worker by identity
    /// resolves it to (`LirProgram.BoxyExport.template`). It locates the
    /// worker in the module the entry was built from, so it is no part of
    /// the export digest. Absent for a worker that is no template's.
    template: collections.OptionalU32 = .none,
    /// Whether another unit can read this record
    /// (`LirProgram.BoxyExport.visible`): the export digest covers exactly
    /// these records.
    visible: bool = false,
    /// Whether the record is of a worker the object emits, rather than of a
    /// template the object names without emitting its worker, whose record
    /// only locates it (`LirProgram.BoxyScopeTemplate`) and is never
    /// visible.
    procedure: bool = true,
};

/// The digest of the importer-visible ones of `records` in identity order,
/// whatever order they are listed in: the part of a module's export
/// interface its own object solved that another unit can read
/// (`boxy_interface.Digests.recordExportsDigest` folds in its imports').
pub fn exportRecordsDigest(allocator: Allocator, records: []const ExportRecord) Allocator.Error![32]u8 {
    var visible_count: usize = 0;
    for (records) |record| visible_count += @intFromBool(record.visible);
    const sorted = try allocator.alloc(ExportRecord, visible_count);
    defer allocator.free(sorted);
    var at: usize = 0;
    for (records) |record| if (record.visible) {
        sorted[at] = record;
        at += 1;
    };
    std.mem.sort(ExportRecord, sorted, {}, struct {
        fn lessThan(_: void, a: ExportRecord, b: ExportRecord) bool {
            return std.mem.order(u8, &a.identity, &b.identity) == .lt;
        }
    }.lessThan);
    var hasher = base.Sha256.init(.{});
    hasher.update("roc.boxy.export_records.v8");
    for (sorted) |record| {
        hasher.update(&record.identity);
        inline for (.{ record.rc_borrowed_params, record.rc_ret_lenders, record.rc_read_only_params, record.rc_checked_params, record.rc_ret_unique_fields }) |word| hasher.update(std.mem.asBytes(&word));
        hasher.update(&[_]u8{ @intFromBool(record.rc_ret_borrowed), @intFromBool(record.rc_ret_unique), @intFromBool(record.may_leave_pending), @intFromBool(record.tail_carry) });
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(record.rc_ret_conditions.len))));
        hasher.update(std.mem.sliceAsBytes(record.rc_ret_conditions));
        // An importer's calls may give away what these parameters leave.
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(record.rc_param_unread_slots.len))));
        hasher.update(std.mem.sliceAsBytes(record.rc_param_unread_slots));
        // An importer's calls may demand the published outcome variant.
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(record.rc_outcomes.len))));
        hasher.update(std.mem.sliceAsBytes(record.rc_outcomes));
        // An importer's calls build frame callables for these parameters.
        hasher.update(std.mem.asBytes(&record.nonescaping_fn_params));
        hasher.update(std.mem.asBytes(&record.capture_reuse_fn_params));
        // An importer fills the worker's tables from its needs.
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(record.table_needs.len))));
        hasher.update(record.table_needs);
        // An importer's loops size the step slots they hand the worker.
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(record.slot_fills.len))));
        hasher.update(std.mem.sliceAsBytes(record.slot_fills));
    }
    return hasher.finalResult();
}

/// One inline `expect` a test unit counts, at the unit-local site id that
/// is its index in `Entry.expect_sites`. The module is named by its
/// content-derived lowering identity, never a workspace name or path.
pub const ExpectSiteRecord = struct {
    module: [32]u8,
    region_start: u32,
    region_end: u32,
};

/// One top-level `expect` a test unit exports a wrapper for: the module's
/// content-derived link identity, the root's index among the module's
/// test roots, and the image symbol the wrapper is exported under.
pub const TestRootRecord = struct {
    module: [32]u8,
    root_index: u32,
    symbol: u32,
};

/// One module's cached object. A wasm target's entry holds no pieces and no
/// code locations: its code is its wasm unit image (`WasmUnitImage`).
pub const Entry = struct {
    exports: []const ExportRecord,
    /// `exportRecordsDigest(exports)`, filed so a restored object's
    /// importers are keyed without hashing its records again. This is a
    /// semantic interface digest, not a checksum of the entry payload.
    exports_digest: [32]u8,
    /// The hosted function symbols the object references.
    hosted_symbols: []const []const u8,
    /// For the root program's object: the static data symbols the link
    /// keeps, and the symbols a shared library exports.
    link_root_symbols: []const []const u8 = &.{},
    app_export_symbols: []const []const u8 = &.{},
    /// For the root unit of a dev run image: each platform entrypoint's host
    /// boundary digest (`layout.host_boundary_digest`), in entrypoint
    /// order, which the run's checked host identity covers.
    host_boundary_digests: []const [32]u8 = &.{},
    /// For a test unit: the inline expects its code counts, by site id.
    expect_sites: []const ExpectSiteRecord = &.{},
    /// For a test unit: the wrapper of each top-level expect it exports.
    test_roots: []const TestRootRecord = &.{},
    /// The module's code in pieces, encoded (`UnitPieces.encode`): empty in
    /// a native image target's entry unless it is filed under the unit's
    /// pieces key (`piecesKey`).
    pieces: []const u8,
    /// Where the unit image's code came from (`CodeLocations`, over offsets
    /// from the start of the image's text), which compile-time evaluation
    /// reports a failure in the loaded image with; empty without an image.
    /// It stays beside the image so image placement depends only on code.
    /// Module names are semantic; module identities bind locations to the
    /// current compilation's source environments, independent of checkout.
    code_locations: []const u8 = &.{},
    /// How compile-time evaluation reads a function value whose code or data
    /// the unit image holds (`StoredFn.encodeMetadata`), which only a native
    /// library unit's entry carries.
    function_metadata: []const u8 = &.{},
    /// The module's unit image: a `UnitImage` for a target whose
    /// `boxy_unit.imageKind` is native, a `WasmUnitImage` for a wasm
    /// target, and empty for any other target.
    image: []const u8 = &.{},
};

/// An encoded entry in two parts, written one after the other: everything
/// before the image, and the image, which stays borrowed from the entry so
/// that filing it copies it only into the file.
pub const Encoded = struct {
    /// Owned by the encoding's allocator.
    head: []u8,
    image: []const u8,

    pub fn len(self: *const Encoded) usize {
        return self.head.len + self.image.len;
    }

    pub fn deinit(self: Encoded, allocator: Allocator) void {
        allocator.free(self.head);
    }

    /// Write the entry's bytes (a `CoreCtx.FileStream` producer).
    pub fn write(context: *const anyopaque, writer: *std.Io.Writer) std.Io.Writer.Error!void {
        const self: *const Encoded = @ptrCast(@alignCast(context));
        try writer.writeAll(self.head);
        try writer.writeAll(self.image);
    }
};

/// Encode `entry` as the bytes filed in the cache. The caller owns the result.
pub fn encode(allocator: Allocator, entry: Entry) Allocator.Error![]u8 {
    const parts = try encodeParts(allocator, entry);
    defer parts.deinit(allocator);
    const bytes = try allocator.alloc(u8, parts.len());
    @memcpy(bytes[0..parts.head.len], parts.head);
    @memcpy(bytes[parts.head.len..], parts.image);
    return bytes;
}

/// Encode `entry` as `encode` does, in two parts that borrow its image.
pub fn encodeParts(allocator: Allocator, entry: Entry) Allocator.Error!Encoded {
    var bytes: std.ArrayList(u8) = .empty;
    errdefer bytes.deinit(allocator);
    try bytes.appendSlice(allocator, magic);
    try appendU32(&bytes, allocator, format_version);
    try bytes.appendSlice(allocator, &entry.exports_digest);
    try appendU32(&bytes, allocator, @intCast(entry.exports.len));
    for (entry.exports) |record| {
        try bytes.appendSlice(allocator, &record.identity);
        try appendU64(&bytes, allocator, record.rc_borrowed_params);
        try appendU64(&bytes, allocator, record.rc_ret_lenders);
        try appendU64(&bytes, allocator, record.rc_read_only_params);
        try appendU64(&bytes, allocator, record.rc_checked_params);
        try appendU64(&bytes, allocator, record.rc_ret_unique_fields);
        try bytes.append(allocator, @intFromBool(record.rc_ret_borrowed));
        try bytes.append(allocator, @intFromBool(record.rc_ret_unique));
        try bytes.append(allocator, @intFromBool(record.may_leave_pending));
        try bytes.append(allocator, @intFromBool(record.tail_carry));
        try appendU32(&bytes, allocator, @intCast(record.rc_ret_conditions.len));
        for (record.rc_ret_conditions) |word| try appendU32(&bytes, allocator, word);
        try appendU32(&bytes, allocator, @intCast(record.rc_param_unread_slots.len));
        for (record.rc_param_unread_slots) |word| try appendU32(&bytes, allocator, word);
        try appendU32(&bytes, allocator, @intCast(record.rc_outcomes.len));
        for (record.rc_outcomes) |word| try appendU32(&bytes, allocator, word);
        try appendU64(&bytes, allocator, record.nonescaping_fn_params);
        try appendU64(&bytes, allocator, record.capture_reuse_fn_params);
        try appendU32(&bytes, allocator, @intCast(record.table_needs.len));
        try bytes.appendSlice(allocator, record.table_needs);
        try appendU32(&bytes, allocator, @intCast(record.slot_fills.len));
        for (record.slot_fills) |word| try appendU32(&bytes, allocator, word);
        try appendU32(&bytes, allocator, @backingInt(record.template));
        try bytes.append(allocator, @intFromBool(record.visible));
        try bytes.append(allocator, @intFromBool(record.procedure));
    }
    for ([_][]const []const u8{ entry.hosted_symbols, entry.link_root_symbols, entry.app_export_symbols }) |symbols| {
        try appendU32(&bytes, allocator, @intCast(symbols.len));
        for (symbols) |symbol| {
            try appendU32(&bytes, allocator, @intCast(symbol.len));
            try bytes.appendSlice(allocator, symbol);
        }
    }
    try appendU32(&bytes, allocator, @intCast(entry.host_boundary_digests.len));
    for (entry.host_boundary_digests) |*digest| try bytes.appendSlice(allocator, digest);
    try appendU32(&bytes, allocator, @intCast(entry.expect_sites.len));
    for (entry.expect_sites) |site| {
        try bytes.appendSlice(allocator, &site.module);
        try appendU32(&bytes, allocator, site.region_start);
        try appendU32(&bytes, allocator, site.region_end);
    }
    try appendU32(&bytes, allocator, @intCast(entry.test_roots.len));
    for (entry.test_roots) |root| {
        try bytes.appendSlice(allocator, &root.module);
        try appendU32(&bytes, allocator, root.root_index);
        try appendU32(&bytes, allocator, root.symbol);
    }
    try appendU64(&bytes, allocator, entry.pieces.len);
    try bytes.appendSlice(allocator, entry.pieces);
    try appendU64(&bytes, allocator, entry.code_locations.len);
    try bytes.appendSlice(allocator, entry.code_locations);
    try appendU64(&bytes, allocator, entry.function_metadata.len);
    try bytes.appendSlice(allocator, entry.function_metadata);
    try appendU64(&bytes, allocator, entry.image.len);
    if (entry.image.len != 0) try bytes.appendNTimes(allocator, 0, imagePadding(bytes.items.len));
    return .{ .head = try bytes.toOwnedSlice(allocator), .image = entry.image };
}

/// The key of the entry of the unit `image_key` names that also holds the
/// unit's pieces, for a target with native unit images. Only a link that
/// composes pieces reads them, so the entry every other command files under
/// `image_key` holds none.
pub fn piecesKey(image_key: Key) Key {
    var hasher = base.Sha256.init(.{});
    hasher.update("roc-boxy-pieces-unit-v1");
    hasher.update(&image_key.bytes);
    return .{ .bytes = hasher.finalResult() };
}

/// The bytes of an export record with no return conditions, outcome rows or
/// needs: its identity, seven 64-bit masks, six flags, and its condition
/// count, unread-slot word count, outcome-word count, needs length, slot fill
/// count and template position.
const min_export_record_size = 32 + 7 * @sizeOf(u64) + 6 + 6 * @sizeOf(u32);

/// The bytes of an expect-site or test-root record: a digest and two words.
const table_record_size = 32 + 2 * @sizeOf(u32);

/// Decoding allocates the entry's records. Its bytes are the ones this
/// compiler's encoder wrote, which Debug builds check as they are read
/// (design.md "Cache storage").
pub const DecodeError = Allocator.Error;

/// Decode an entry's bytes. Every slice of the result is allocated from
/// `allocator`; free them with `deinitEntry`. The image is copied to memory
/// aligned for `UnitImage.View`.
pub fn decode(allocator: Allocator, bytes: []const u8) DecodeError!Entry {
    const view = try decodeView(allocator, bytes);
    errdefer deinitEntryView(allocator, view);
    const pieces = try allocator.dupe(u8, view.pieces);
    errdefer allocator.free(pieces);
    const code_locations = try allocator.dupe(u8, view.code_locations);
    errdefer allocator.free(code_locations);
    const function_metadata = try allocator.dupe(u8, view.function_metadata);
    errdefer allocator.free(function_metadata);
    const image = try allocator.alignedAlloc(u8, .@"16", view.image.len);
    @memcpy(image, view.image);
    var entry = view;
    entry.pieces = pieces;
    entry.code_locations = code_locations;
    entry.function_metadata = function_metadata;
    entry.image = image;
    return entry;
}

/// Decode an entry's bytes, borrowing its pieces, code locations and image
/// from `bytes`; every other slice is allocated from `allocator`. Free them
/// with `deinitEntryView`. `bytes` is the payload of a cache file, which
/// begins after the file's length prefix; when the file is mapped at a page
/// boundary, the image is page-aligned.
pub fn decodeView(allocator: Allocator, bytes: []const u8) DecodeError!Entry {
    var reader = Reader{ .bytes = bytes };
    const found_magic = reader.take(magic.len);
    const found_version = reader.word32();
    if (base.checks_cache_contents and (!std.mem.eql(u8, found_magic, magic) or found_version != format_version)) corrupt();
    const exports_digest = (reader.take(32))[0..32].*;
    const export_count = reader.word32();
    reader.expectCount(export_count, min_export_record_size);
    const exports = try allocator.alloc(ExportRecord, export_count);
    errdefer allocator.free(exports);
    var decoded_exports: usize = 0;
    errdefer for (exports[0..decoded_exports]) |record| {
        allocator.free(record.rc_ret_conditions);
        allocator.free(record.rc_param_unread_slots);
        allocator.free(record.rc_outcomes);
        allocator.free(record.table_needs);
        allocator.free(record.slot_fills);
    };
    for (exports) |*record| {
        const identity = reader.take(32);
        record.* = .{
            .identity = identity[0..32].*,
            .rc_borrowed_params = reader.word64(),
            .rc_ret_lenders = reader.word64(),
            .rc_read_only_params = reader.word64(),
            .rc_checked_params = reader.word64(),
            .rc_ret_unique_fields = reader.word64(),
            .rc_ret_borrowed = reader.flag(),
            .rc_ret_unique = reader.flag(),
            .may_leave_pending = reader.flag(),
            .tail_carry = reader.flag(),
            .rc_ret_conditions = &.{},
        };
        const condition_count = reader.word32();
        reader.expectCount(condition_count, @sizeOf(u32));
        const conditions = try allocator.alloc(u32, condition_count);
        errdefer allocator.free(conditions);
        for (conditions) |*word| word.* = reader.word32();
        const unread_count = reader.word32();
        reader.expectCount(unread_count, @sizeOf(u32));
        const unread_slots = try allocator.alloc(u32, unread_count);
        errdefer allocator.free(unread_slots);
        for (unread_slots) |*word| word.* = reader.word32();
        const outcome_count = reader.word32();
        reader.expectCount(outcome_count, @sizeOf(u32));
        const outcomes = try allocator.alloc(u32, outcome_count);
        errdefer allocator.free(outcomes);
        for (outcomes) |*word| word.* = reader.word32();
        record.nonescaping_fn_params = reader.word64();
        record.capture_reuse_fn_params = reader.word64();
        const needs_len = reader.word32();
        const needs = try allocator.dupe(u8, reader.take(needs_len));
        errdefer allocator.free(needs);
        const fill_count = reader.word32();
        reader.expectCount(fill_count, @sizeOf(u32));
        const fills = try allocator.alloc(u32, fill_count);
        errdefer allocator.free(fills);
        for (fills) |*word| word.* = reader.word32();
        record.rc_ret_conditions = conditions;
        record.rc_param_unread_slots = unread_slots;
        record.rc_outcomes = outcomes;
        record.table_needs = needs;
        record.slot_fills = fills;
        record.template = @fromBackingInt(reader.word32());
        record.visible = reader.flag();
        record.procedure = reader.flag();
        // A record that only locates a template locates one and is never
        // visible.
        if (base.checks_cache_contents and !record.procedure and (record.visible or record.template == .none)) corrupt();
        decoded_exports += 1;
    }
    const hosted_symbols = try decodeSymbols(allocator, &reader);
    errdefer freeSymbols(allocator, hosted_symbols);
    const link_root_symbols = try decodeSymbols(allocator, &reader);
    errdefer freeSymbols(allocator, link_root_symbols);
    const app_export_symbols = try decodeSymbols(allocator, &reader);
    errdefer freeSymbols(allocator, app_export_symbols);
    const digest_count = reader.word32();
    reader.expectCount(digest_count, 32);
    const host_boundary_digests = try allocator.alloc([32]u8, digest_count);
    errdefer allocator.free(host_boundary_digests);
    for (host_boundary_digests) |*digest| digest.* = (reader.take(32))[0..32].*;
    const site_count = reader.word32();
    reader.expectCount(site_count, table_record_size);
    const expect_sites = try allocator.alloc(ExpectSiteRecord, site_count);
    errdefer allocator.free(expect_sites);
    for (expect_sites) |*site| site.* = .{
        .module = (reader.take(32))[0..32].*,
        .region_start = reader.word32(),
        .region_end = reader.word32(),
    };
    const root_count = reader.word32();
    reader.expectCount(root_count, table_record_size);
    const test_roots = try allocator.alloc(TestRootRecord, root_count);
    errdefer allocator.free(test_roots);
    for (test_roots) |*root| root.* = .{
        .module = (reader.take(32))[0..32].*,
        .root_index = reader.word32(),
        .symbol = reader.word32(),
    };
    const pieces_len = reader.word64();
    const pieces = reader.take(@intCast(pieces_len));
    const code_locations_len = reader.word64();
    const code_locations = reader.take(@intCast(code_locations_len));
    const metadata_len = reader.word64();
    const function_metadata = reader.take(@intCast(metadata_len));
    const image_len = reader.word64();
    const image_size: usize = @intCast(image_len);
    if (image_size != 0) _ = reader.take(imagePadding(reader.at));
    const image = reader.take(image_size);
    return .{
        .exports = exports,
        .exports_digest = exports_digest,
        .hosted_symbols = hosted_symbols,
        .link_root_symbols = link_root_symbols,
        .app_export_symbols = app_export_symbols,
        .host_boundary_digests = host_boundary_digests,
        .expect_sites = expect_sites,
        .test_roots = test_roots,
        .pieces = pieces,
        .code_locations = code_locations,
        .function_metadata = function_metadata,
        .image = image,
    };
}

fn decodeSymbols(allocator: Allocator, reader: *Reader) DecodeError![]const []const u8 {
    const count = reader.word32();
    reader.expectCount(count, @sizeOf(u32));
    const symbols = try allocator.alloc([]const u8, count);
    errdefer allocator.free(symbols);
    var decoded: usize = 0;
    errdefer for (symbols[0..decoded]) |symbol| allocator.free(symbol);
    for (symbols) |*symbol| {
        const len = reader.word32();
        symbol.* = try allocator.dupe(u8, reader.take(len));
        decoded += 1;
    }
    return symbols;
}

fn freeSymbols(allocator: Allocator, symbols: []const []const u8) void {
    for (symbols) |symbol| allocator.free(symbol);
    allocator.free(symbols);
}

/// Free an entry `decode` returned.
pub fn deinitEntry(allocator: Allocator, entry: Entry) void {
    allocator.free(entry.pieces);
    allocator.free(entry.code_locations);
    allocator.free(entry.function_metadata);
    const image: []align(16) const u8 = @alignCast(entry.image);
    allocator.free(image);
    deinitEntryView(allocator, entry);
}

/// Free an entry `decodeView` returned, leaving the bytes it borrows.
pub fn deinitEntryView(allocator: Allocator, entry: Entry) void {
    for (entry.exports) |record| {
        allocator.free(record.rc_ret_conditions);
        allocator.free(record.rc_param_unread_slots);
        allocator.free(record.rc_outcomes);
        allocator.free(record.table_needs);
        allocator.free(record.slot_fills);
    }
    allocator.free(entry.exports);
    freeSymbols(allocator, entry.hosted_symbols);
    freeSymbols(allocator, entry.link_root_symbols);
    freeSymbols(allocator, entry.app_export_symbols);
    allocator.free(entry.host_boundary_digests);
    allocator.free(entry.expect_sites);
    allocator.free(entry.test_roots);
}

/// Reads an entry's bytes in order. Debug builds check every read against
/// the end of the bytes.
const Reader = struct {
    bytes: []const u8,
    at: usize = 0,

    fn take(self: *Reader, len: usize) []const u8 {
        if (base.checks_cache_contents and self.bytes.len - self.at < len) corrupt();
        const slice = self.bytes[self.at..][0..len];
        self.at += len;
        return slice;
    }

    fn word32(self: *Reader) u32 {
        return std.mem.readInt(u32, self.take(4)[0..4], .little);
    }

    fn word64(self: *Reader) u64 {
        return std.mem.readInt(u64, self.take(8)[0..8], .little);
    }

    fn flag(self: *Reader) bool {
        const byte = self.take(1)[0];
        if (base.checks_cache_contents and byte > 1) corrupt();
        return byte == 1;
    }

    /// Debug builds: `count` records of at least `record_size` bytes each
    /// fit in the bytes left.
    fn expectCount(self: *const Reader, count: u32, record_size: usize) void {
        if (base.checks_cache_contents and count > (self.bytes.len - self.at) / record_size) corrupt();
    }
};

fn corrupt() noreturn {
    base.invariant("a Boxy object cache entry is not the one this compiler's encoder wrote", .{});
}

fn appendU32(bytes: *std.ArrayList(u8), allocator: Allocator, value: u32) Allocator.Error!void {
    var buffer: [4]u8 = undefined;
    std.mem.writeInt(u32, &buffer, value, .little);
    try bytes.appendSlice(allocator, &buffer);
}

fn appendU64(bytes: *std.ArrayList(u8), allocator: Allocator, value: u64) Allocator.Error!void {
    var buffer: [8]u8 = undefined;
    std.mem.writeInt(u64, &buffer, value, .little);
    try bytes.appendSlice(allocator, &buffer);
}

fn hashU32(hasher: *base.Sha256, value: u32) void {
    var buffer: [4]u8 = undefined;
    std.mem.writeInt(u32, &buffer, value, .little);
    hasher.update(&buffer);
}

/// Feed `bytes` with an explicit length, so no two different field splits
/// produce the same hash input.
fn hashLengthPrefixed(hasher: *base.Sha256, bytes: []const u8) void {
    var len_bytes: [8]u8 = undefined;
    std.mem.writeInt(u64, &len_bytes, bytes.len, .little);
    hasher.update(&len_bytes);
    hasher.update(bytes);
}

fn testInput() KeyInput {
    return .{ .object_input = @splat(7), .target = "x64glibc", .opt = "dev", .inline_expects = false };
}

test "a Boxy object key is a function of exactly its declared inputs" {
    const baseline = key(testInput());
    try std.testing.expectEqual(baseline.bytes, key(testInput()).bytes);

    var changed_module = testInput();
    changed_module.object_input = @splat(8);
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(changed_module).bytes));

    var with_platform = testInput();
    with_platform.hosted_bindings = @splat(9);
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(with_platform).bytes));
    var other_platform = testInput();
    other_platform.hosted_bindings = @splat(10);
    try std.testing.expect(!std.mem.eql(u8, &key(with_platform).bytes, &key(other_platform).bytes));

    var changed_target = testInput();
    changed_target.target = "arm64mac";
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(changed_target).bytes));

    var changed_opt = testInput();
    changed_opt.opt = "speed";
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(changed_opt).bytes));

    var changed_expects = testInput();
    changed_expects.inline_expects = true;
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(changed_expects).bytes));

    var run_root = testInput();
    run_root.run_image = true;
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(run_root).bytes));

    var test_unit = testInput();
    test_unit.expect_sites = true;
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(test_unit).bytes));

    var stack_checked = testInput();
    stack_checked.wasm_stack_checks = true;
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(stack_checked).bytes));

    // A length prefix keeps one field's tail from reading as the next's head.
    var moved_boundary = testInput();
    moved_boundary.target = "x64glibcde";
    moved_boundary.opt = "v";
    try std.testing.expect(!std.mem.eql(u8, &baseline.bytes, &key(moved_boundary).bytes));
}

test "a Boxy object entry round-trips through its bytes" {
    const allocator = std.testing.allocator;
    const conditions = [_]u32{ 3, 9 };
    var entry: Entry = .{
        .exports = &.{
            .{ .identity = @splat(1), .rc_borrowed_params = 5, .rc_ret_lenders = 1, .rc_read_only_params = 4, .rc_checked_params = 1, .rc_ret_unique_fields = 0, .rc_ret_borrowed = true, .rc_ret_unique = false, .may_leave_pending = true, .tail_carry = false, .rc_ret_conditions = &conditions, .rc_param_unread_slots = &.{ 2, 1, 0 }, .rc_outcomes = &.{ 0, 0, 1, 1 }, .nonescaping_fn_params = 6, .capture_reuse_fn_params = 2, .template = .some(6), .visible = true },
            .{ .identity = @splat(2), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 2, .rc_ret_borrowed = false, .rc_ret_unique = true, .may_leave_pending = false, .tail_carry = true, .rc_ret_conditions = &.{} },
            // A template the object names without emitting its worker.
            .{ .identity = @splat(9), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{}, .template = .some(11), .procedure = false },
        },
        .exports_digest = undefined,
        .hosted_symbols = &.{ "roc_fx_stdout_line", "roc_fx_stdin_line" },
        .link_root_symbols = &.{"roc__d3"},
        .app_export_symbols = &.{ "roc__main_for_host", "roc__d3" },
        .host_boundary_digests = &.{ @splat(7), @splat(8) },
        .expect_sites = &.{ .{ .module = @splat(4), .region_start = 10, .region_end = 30 }, .{ .module = @splat(5), .region_start = 2, .region_end = 3 } },
        .test_roots = &.{.{ .module = @splat(4), .root_index = 1, .symbol = 17 }},
        .pieces = "not really pieces",
        .function_metadata = "portable function descriptions",
        .code_locations = "where the code came from",
        .image = "an image",
    };
    entry.exports_digest = try exportRecordsDigest(allocator, entry.exports);
    const bytes = try encode(allocator, entry);
    defer allocator.free(bytes);
    const decoded = try decode(allocator, bytes);
    defer deinitEntry(allocator, decoded);
    try std.testing.expectEqualDeep(entry.exports, decoded.exports);
    try std.testing.expectEqual(entry.exports_digest, decoded.exports_digest);
    try std.testing.expectEqualDeep(entry.hosted_symbols, decoded.hosted_symbols);
    try std.testing.expectEqualDeep(entry.link_root_symbols, decoded.link_root_symbols);
    try std.testing.expectEqualDeep(entry.app_export_symbols, decoded.app_export_symbols);
    try std.testing.expectEqualDeep(entry.host_boundary_digests, decoded.host_boundary_digests);
    try std.testing.expectEqualDeep(entry.expect_sites, decoded.expect_sites);
    try std.testing.expectEqualDeep(entry.test_roots, decoded.test_roots);
    try std.testing.expectEqualStrings(entry.pieces, decoded.pieces);
    try std.testing.expectEqualStrings(entry.function_metadata, decoded.function_metadata);
    try std.testing.expectEqualStrings(entry.code_locations, decoded.code_locations);
    try std.testing.expectEqualStrings(entry.image, decoded.image);
    try std.testing.expectEqual(@as(usize, 0), (file_offset + bytes.len - entry.image.len) % image_alignment);

    // Needs lists round-trip with the rest of their export record.
    const needs_records: []const ExportRecord = &.{.{ .identity = @splat(3), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{}, .table_needs = "a needs list" }};
    const needs_entry: Entry = .{
        .exports = needs_records,
        .exports_digest = try exportRecordsDigest(allocator, needs_records),
        .hosted_symbols = &.{},
        .pieces = "",
    };
    const needs_bytes = try encode(allocator, needs_entry);
    defer allocator.free(needs_bytes);
    const needs_decoded = try decode(allocator, needs_bytes);
    defer deinitEntry(allocator, needs_decoded);
    try std.testing.expectEqualDeep(needs_entry.exports, needs_decoded.exports);
}

test "an export records digest is a function of the records in identity order" {
    const allocator = std.testing.allocator;
    const first: ExportRecord = .{ .identity = @splat(1), .rc_borrowed_params = 1, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{}, .visible = true };
    var second = first;
    second.identity = @splat(2);
    const baseline = try exportRecordsDigest(allocator, &.{ first, second });
    try std.testing.expectEqual(baseline, try exportRecordsDigest(allocator, &.{ second, first }));
    inline for (.{ "rc_borrowed_params", "rc_ret_lenders", "rc_read_only_params", "rc_checked_params", "rc_ret_unique_fields" }) |field| {
        var changed = second;
        @field(changed, field) ^= 1;
        try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    }
    inline for (.{ "rc_ret_borrowed", "rc_ret_unique", "may_leave_pending", "tail_carry" }) |field| {
        var changed = second;
        @field(changed, field) = !@field(changed, field);
        try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    }
    var changed = second;
    changed.identity = @splat(3);
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.rc_ret_conditions = &.{1};
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.rc_param_unread_slots = &.{ 0, 1, 0 };
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.rc_outcomes = &.{ 1, 1 };
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.nonescaping_fn_params = 1;
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.capture_reuse_fn_params = 1;
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    changed = second;
    changed.table_needs = "needs";
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{first})));
    // Where a template lies in its module, and any record no other unit
    // reads, are no part of the digest.
    changed = second;
    changed.template = .some(9);
    try std.testing.expectEqual(baseline, try exportRecordsDigest(allocator, &.{ first, changed }));
    var private = second;
    private.identity = @splat(4);
    private.visible = false;
    try std.testing.expectEqual(baseline, try exportRecordsDigest(allocator, &.{ first, second, private }));
    private.rc_borrowed_params = 7;
    try std.testing.expectEqual(baseline, try exportRecordsDigest(allocator, &.{ first, private, second }));
    changed = second;
    changed.visible = false;
    try std.testing.expect(!std.mem.eql(u8, &baseline, &try exportRecordsDigest(allocator, &.{ first, changed })));
}

test "a hosted bindings digest is a function of the bindings in order" {
    const a: [32]u8 = @splat(1);
    const bindings = [_]HostedBindingInput{
        .{ .target_module = a, .target_def = 3, .symbol = "roc_fx_line" },
        .{ .target_module = a, .target_def = 4, .symbol = "roc_fx_read" },
    };
    const baseline = hostedBindingsDigest(&bindings);
    try std.testing.expectEqual(baseline, hostedBindingsDigest(&bindings));
    const reordered = [_]HostedBindingInput{ bindings[1], bindings[0] };
    try std.testing.expect(!std.mem.eql(u8, &baseline, &hostedBindingsDigest(&reordered)));
    var renamed = bindings;
    renamed[0].symbol = "roc_fx_line2";
    try std.testing.expect(!std.mem.eql(u8, &baseline, &hostedBindingsDigest(&renamed)));
    try std.testing.expect(!std.mem.eql(u8, &baseline, &hostedBindingsDigest(bindings[0..1])));
}

fn decodeEntryWithOversizedExportCount() Allocator.Error!void {
    const gpa = std.testing.allocator;
    const encoded = try encode(gpa, .{ .exports = &.{}, .exports_digest = try exportRecordsDigest(gpa, &.{}), .hosted_symbols = &.{}, .pieces = "pieces" });
    defer gpa.free(encoded);
    const damaged = try gpa.dupe(u8, encoded);
    defer gpa.free(damaged);
    std.mem.writeInt(u32, damaged[magic.len + @sizeOf(u32) + 32 ..][0..4], std.math.maxInt(u32), .little);
    _ = try decode(gpa, damaged);
}

test "Debug builds reject a Boxy object entry whose count exceeds the bytes behind it" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    try base.death_test.expectPanic("Boxy object cache entry is not the one this compiler's encoder wrote", decodeEntryWithOversizedExportCount, .{});
}

fn decodeInvalidScopeTemplateRecord(invalid: ExportRecord) Allocator.Error!void {
    const gpa = std.testing.allocator;
    const invalid_records: []const ExportRecord = &.{invalid};
    const invalid_bytes = try encode(gpa, .{ .exports = invalid_records, .exports_digest = try exportRecordsDigest(gpa, invalid_records), .hosted_symbols = &.{}, .pieces = "" });
    defer gpa.free(invalid_bytes);
    _ = try decode(gpa, invalid_bytes);
}

test "Debug builds reject a procedure-less Boxy object export record that is visible or locates no template" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    for ([_]ExportRecord{
        .{ .identity = @splat(9), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{}, .template = .some(11), .visible = true, .procedure = false },
        .{ .identity = @splat(9), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{}, .procedure = false },
    }) |invalid| {
        try base.death_test.expectPanic("Boxy object cache entry is not the one this compiler's encoder wrote", decodeInvalidScopeTemplateRecord, .{invalid});
    }
}

test "an export record with no conditions, outcomes or needs takes exactly its minimum size" {
    const gpa = std.testing.allocator;
    const empty = try encode(gpa, .{ .exports = &.{}, .exports_digest = try exportRecordsDigest(gpa, &.{}), .hosted_symbols = &.{}, .pieces = "" });
    defer gpa.free(empty);
    const records: []const ExportRecord = &.{.{ .identity = @splat(4), .rc_borrowed_params = 0, .rc_ret_lenders = 0, .rc_read_only_params = 0, .rc_checked_params = 0, .rc_ret_unique_fields = 0, .rc_ret_borrowed = false, .rc_ret_unique = false, .may_leave_pending = false, .tail_carry = false, .rc_ret_conditions = &.{} }};
    const one = try encode(gpa, .{ .exports = records, .exports_digest = try exportRecordsDigest(gpa, records), .hosted_symbols = &.{}, .pieces = "" });
    defer gpa.free(one);
    try std.testing.expectEqual(@as(usize, min_export_record_size), one.len - empty.len);
}

test "a unit's pieces entry is keyed apart from its image entry" {
    const first = Key{ .bytes = @splat(3) };
    const second = Key{ .bytes = @splat(4) };
    try std.testing.expectEqual(piecesKey(first), piecesKey(first));
    try std.testing.expect(!std.mem.eql(u8, &first.bytes, &piecesKey(first).bytes));
    try std.testing.expect(!std.mem.eql(u8, &piecesKey(first).bytes, &piecesKey(second).bytes));
}

test "an entry encoded in parts is the entry encoded whole, with its image borrowed" {
    const gpa = std.testing.allocator;
    const image = try gpa.alignedAlloc(u8, .@"16", 48);
    defer gpa.free(image);
    for (image, 0..) |*byte, index| byte.* = @truncate(index);
    const entry: Entry = .{ .exports = &.{}, .exports_digest = try exportRecordsDigest(gpa, &.{}), .hosted_symbols = &.{"hosted"}, .pieces = "", .code_locations = "lines", .image = image };
    const parts = try encodeParts(gpa, entry);
    defer parts.deinit(gpa);
    try std.testing.expectEqual(image.ptr, parts.image.ptr);
    const whole = try encode(gpa, entry);
    defer gpa.free(whole);
    var streamed: std.Io.Writer.Allocating = .init(gpa);
    defer streamed.deinit();
    try Encoded.write(&parts, &streamed.writer);
    try std.testing.expectEqualSlices(u8, whole, streamed.written());
    const decoded = try decode(gpa, whole);
    defer deinitEntry(gpa, decoded);
    try std.testing.expectEqualSlices(u8, image, decoded.image);
    try std.testing.expectEqualStrings("lines", decoded.code_locations);
}

test "a Boxy object export digest is persisted independently of its code payload" {
    const allocator = std.testing.allocator;
    const digest = try exportRecordsDigest(allocator, &.{});
    for ([_][]const u8{ "first code payload", "different code payload" }) |payload| {
        const bytes = try encode(allocator, .{ .exports = &.{}, .exports_digest = digest, .hosted_symbols = &.{}, .pieces = payload });
        defer allocator.free(bytes);
        const entry = try decodeView(allocator, bytes);
        defer deinitEntryView(allocator, entry);
        try std.testing.expectEqual(digest, entry.exports_digest);
        try std.testing.expectEqualStrings(payload, entry.pieces);
    }
}

test "a Boxy object export digest round-trip releases every failed allocation" {
    const Scenario = struct {
        fn run(allocator: Allocator) (DecodeError || error{TestExpectedEqual})!void {
            const records: []const ExportRecord = &.{.{
                .identity = @splat(1),
                .rc_borrowed_params = 1,
                .rc_ret_lenders = 2,
                .rc_read_only_params = 3,
                .rc_checked_params = 5,
                .rc_ret_unique_fields = 4,
                .rc_ret_borrowed = true,
                .rc_ret_unique = false,
                .may_leave_pending = true,
                .tail_carry = true,
                .rc_ret_conditions = &.{ 3, 9 },
                .rc_param_unread_slots = &.{ 0, 1, 1 },
                .rc_outcomes = &.{ 0, 2 },
                .nonescaping_fn_params = 3,
                .capture_reuse_fn_params = 1,
                .table_needs = "table needs",
            }};
            const digest = try exportRecordsDigest(allocator, records);
            const bytes = try encode(allocator, .{ .exports = records, .exports_digest = digest, .hosted_symbols = &.{"hosted"}, .pieces = "pieces" });
            defer allocator.free(bytes);
            const entry = try decode(allocator, bytes);
            defer deinitEntry(allocator, entry);
            try std.testing.expectEqual(digest, entry.exports_digest);
            try std.testing.expectEqualDeep(records, entry.exports);
        }
    };
    var deterministic = @import("collections").DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), Scenario.run, .{});
}

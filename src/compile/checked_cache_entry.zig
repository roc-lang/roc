//! Combined typing and finalized checked-module cache envelope.
const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const cache_versioning = @import("cache_versioning.zig");
const ModuleEnv = can.ModuleEnv;
const CheckedArtifact = check.CheckedArtifact;
const CompactWriter = collections.CompactWriter;
const Allocator = std.mem.Allocator;
pub const CacheData = @import("cache_module.zig").CacheModule.CacheData;

/// Serialized metadata owns an allocation or borrows the checked mapping.
pub const Metadata = struct {
    bytes: []align(16) const u8,
    owned: bool,
    pub fn deinit(self: Metadata, allocator: Allocator) void {
        if (self.owned) allocator.free(self.bytes);
    }
};

/// Exact typing inputs owned until the scheduled checking worker finishes.
pub const Context = struct {
    allocator: Allocator,
    key: CheckedArtifact.CheckedModuleArtifactKey,
    scope: check.CheckingDependencies.Scope,
    owner_envs: []const *const ModuleEnv,
    cached: ?CacheData = null,
    pub fn deinit(self: *Context) void {
        if (self.cached) |data| data.deinit(self.allocator);
        self.scope.deinit();
        self.allocator.free(self.owner_envs);
        self.allocator.destroy(self);
    }
};

/// Byte prefix identifying the checked-module cache envelope format.
pub const checked_module_cache_magic = "roc-mod-cache-v14";

// The envelope identifies the typing-addressed entry and its full finalized
// snapshot independently. Aligned bodies hold the environment once, publication
// metadata, the finalized artifact, then its reports. The lengths the file
// records at both ends, checked before this envelope is read, are the only
// check a release build makes; Debug builds also check the version, the
// identities and each body's bounds (design.md "Cache storage"). Never hash
// or recursively scan the payload for integrity. Atomic replacement leaves
// readers' mappings intact.
const checked_module_cache_header_fields_len: usize = checked_module_cache_magic.len + 32 + 32 + 8 + 8 + 32 + 32 + 8 + 8;

/// Header size including padding that aligns the first serialized body.
pub const checked_module_cache_header_len: usize = std.mem.alignForward(usize, checked_module_cache_header_fields_len, CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits());

/// Zero bytes after a body so the following serialized body is aligned.
pub fn checkedModuleCacheEnvPadding(env_len: usize) usize {
    return std.mem.alignForward(usize, env_len, CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) - env_len;
}

/// Zero-filled buffer for writing alignment padding between serialized bodies.
pub const checked_module_cache_zero_padding: [CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()]u8 = @splat(0);

/// The cache entry kinds written in the checked-module envelope.
pub const CheckedEnvelopeEntry = enum {
    checked_module,
    platform_pairing,

    fn versioned(comptime self: CheckedEnvelopeEntry) cache_versioning.Entry {
        return switch (self) {
            .checked_module => .checked_module,
            .platform_pairing => .platform_pairing,
        };
    }
};

/// A decoded checked-module cache entry's relocatable env and artifact bodies.
pub const CheckedModuleCacheBodies = struct {
    complete_key: CheckedArtifact.CheckedModuleArtifactKey,
    metadata_body: []const u8,
    env_body: []const u8,
    artifact_body: []const u8,
    reports_body: []const u8,
    pin_validation_hash: [32]u8,
};

/// Write the fixed-size checked-module cache header into the first
/// `checked_module_cache_header_len` bytes of `dest`. The caller gathers the
/// relocatable bodies (env blob then artifact blob) into `dest` after the header.
pub fn writeCheckedModuleCacheHeader(
    comptime entry: CheckedEnvelopeEntry,
    dest: []u8,
    key: check.CheckedArtifact.CheckedModuleArtifactKey,
    env_len: usize,
    artifact_len: usize,
    reports_len: usize,
    pin_validation_hash: [32]u8,
) void {
    writeTypedHeader(entry, dest, key, key, env_len, 0, artifact_len, reports_len, pin_validation_hash);
}

/// Write the envelope header with separate storage and completed-module keys.
/// `dest` must hold the full header; the caller writes the aligned env, metadata
/// and artifact bodies after it.
pub fn writeTypedHeader(
    comptime entry: CheckedEnvelopeEntry,
    dest: []u8,
    storage_key: CheckedArtifact.CheckedModuleArtifactKey,
    complete_key: CheckedArtifact.CheckedModuleArtifactKey,
    env_len: usize,
    metadata_len: usize,
    artifact_len: usize,
    reports_len: usize,
    pin_validation_hash: [32]u8,
) void {
    var offset: usize = 0;
    @memcpy(dest[offset..][0..checked_module_cache_magic.len], checked_module_cache_magic);
    offset += checked_module_cache_magic.len;
    @memcpy(dest[offset..][0..32], &cache_versioning.entryVersionHash(entry.versioned()));
    offset += 32;
    @memcpy(dest[offset..][0..32], &storage_key.bytes);
    offset += 32;
    std.mem.writeInt(u64, dest[offset..][0..8], env_len, .little);
    offset += 8;
    std.mem.writeInt(u64, dest[offset..][0..8], artifact_len, .little);
    offset += 8;
    @memcpy(dest[offset..][0..32], &pin_validation_hash);
    offset += 32;
    @memcpy(dest[offset..][0..32], &complete_key.bytes);
    offset += 32;
    std.mem.writeInt(u64, dest[offset..][0..8], metadata_len, .little);
    offset += 8;
    std.mem.writeInt(u64, dest[offset..][0..8], reports_len, .little);
    offset += 8;
    @memset(dest[offset..checked_module_cache_header_len], 0);
}

/// The bodies of a checked-module envelope, as slices borrowed from `bytes`.
/// The cache identity that named the file is the compiler's compatibility and
/// `key`, so the envelope's version, storage key and body lengths are the
/// ones its writer recorded; Debug builds check them (design.md "Cache
/// storage"). Bytes after the last body are not the envelope's concern.
pub fn decodeCheckedCacheEnvelope(
    comptime entry: CheckedEnvelopeEntry,
    key: check.CheckedArtifact.CheckedModuleArtifactKey,
    bytes: []const u8,
) CheckedModuleCacheBodies {
    if (base.checks_cache_contents) checkEnvelope(entry, key, bytes);
    var offset: usize = checked_module_cache_magic.len + 32 + 32;
    const env_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset += 8;
    const artifact_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset += 8;
    const pin_validation_hash = bytes[offset..][0..32].*;
    offset += 32;
    const complete_key: CheckedArtifact.CheckedModuleArtifactKey = .{ .bytes = bytes[offset..][0..32].* };
    offset += 32;
    const metadata_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset += 8;
    const reports_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset = checked_module_cache_header_len;

    const env_body = bytes[offset..][0..env_len];
    offset += env_len + checkedModuleCacheEnvPadding(env_len);
    const metadata_body = bytes[offset..][0..metadata_len];
    offset += metadata_len + checkedModuleCacheEnvPadding(metadata_len);
    const artifact_body = bytes[offset..][0..artifact_len];
    offset += artifact_len + if (reports_len == 0) 0 else checkedModuleCacheEnvPadding(artifact_len);
    const reports_body = bytes[offset..][0..reports_len];

    return .{
        .complete_key = complete_key,
        .metadata_body = metadata_body,
        .env_body = env_body,
        .artifact_body = artifact_body,
        .reports_body = reports_body,
        .pin_validation_hash = pin_validation_hash,
    };
}

/// Debug builds: the envelope's magic, version and storage key are its
/// writer's, and every body lies inside `bytes`.
fn checkEnvelope(
    comptime entry: CheckedEnvelopeEntry,
    key: check.CheckedArtifact.CheckedModuleArtifactKey,
    bytes: []const u8,
) void {
    if (!envelopeValid(entry, key, bytes)) base.invariant("a checked cache entry's envelope is not the one its writer recorded for key {x}", .{&key.bytes});
}

fn envelopeValid(
    comptime entry: CheckedEnvelopeEntry,
    key: check.CheckedArtifact.CheckedModuleArtifactKey,
    bytes: []const u8,
) bool {
    if (bytes.len < checked_module_cache_header_len) return false;
    var offset: usize = 0;
    if (!std.mem.eql(u8, bytes[offset..][0..checked_module_cache_magic.len], checked_module_cache_magic)) return false;
    offset += checked_module_cache_magic.len;
    if (!std.mem.eql(u8, bytes[offset..][0..32], &cache_versioning.entryVersionHash(entry.versioned()))) return false;
    offset += 32;
    if (!std.mem.eql(u8, bytes[offset..][0..32], &key.bytes)) return false;
    offset += 32;
    const env_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;
    offset += 8;
    const artifact_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;
    offset += 8 + 32 + 32;
    const metadata_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;
    offset += 8;
    const reports_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;

    const remaining = bytes.len - checked_module_cache_header_len;
    if (env_len > remaining) return false;
    const env_padding = checkedModuleCacheEnvPadding(env_len);
    if (env_padding > remaining - env_len) return false;
    const after_env = remaining - env_len - env_padding;
    if (metadata_len > after_env) return false;
    const metadata_padding = checkedModuleCacheEnvPadding(metadata_len);
    if (metadata_padding > after_env - metadata_len) return false;
    const after_metadata = after_env - metadata_len - metadata_padding;
    if (artifact_len > after_metadata) return false;
    const artifact_padding = if (reports_len == 0) 0 else checkedModuleCacheEnvPadding(artifact_len);
    if (artifact_padding > after_metadata - artifact_len) return false;
    return reports_len <= after_metadata - artifact_len - artifact_padding;
}

/// Decode a checked-module envelope. Debug builds check that its env and
/// artifact bodies hold their serialized headers. Returned body slices
/// borrow `bytes`.
pub fn decodeCheckedModuleCacheEntry(key: CheckedArtifact.CheckedModuleArtifactKey, bytes: []const u8) CheckedModuleCacheBodies {
    const bodies = decodeCheckedCacheEnvelope(.checked_module, key, bytes);
    if (base.checks_cache_contents) {
        if (bodies.env_body.len < @sizeOf(ModuleEnv.Serialized) or
            bodies.artifact_body.len < @sizeOf(CheckedArtifact.CheckedModuleArtifact.Serialized) or
            (bodies.reports_body.len != 0 and bodies.reports_body.len < @sizeOf(check.CheckedReports.Serialized)))
        {
            base.invariant("a checked cache entry's bodies are shorter than their headers for key {x}", .{&key.bytes});
        }
    }
    return bodies;
}

/// Restore only typing. The finalized artifact body is deliberately untouched.
/// The restored environment is relocated in place inside the cached entry and
/// solved further by checking, so it takes the entry over from `context`.
pub fn restoreTyping(context: *Context, env: *ModuleEnv) Allocator.Error!?check.CheckingReuse {
    const data = context.cached orelse return null;
    const bodies = decodeCheckedModuleCacheEntry(context.key, data.data());
    const encoded: *const check.CheckingReuse.Serialized = @ptrCast(@alignCast(bodies.metadata_body.ptr));
    if (base.checks_cache_contents) {
        if (bodies.metadata_body.len < @sizeOf(check.CheckingReuse.Serialized)) base.invariant("a checked cache entry's typing metadata body is shorter than its header", .{});
        check.validateSerialized(check.CheckingReuse.Serialized, encoded, bodies.metadata_body.len) catch base.invariant("a checked cache entry's typing metadata fails validation", .{});
    }
    const metadata = encoded.deserialize(@intFromPtr(encoded));
    // The typing key does not name the regions its stored diagnostics read
    // in other modules, so an entry whose sources have since shifted is a miss.
    if (!metadata.outcome.sourcesMatch(&context.scope)) return null;
    const serialized: *const ModuleEnv.Serialized = @ptrCast(@alignCast(bodies.env_body.ptr));
    if (base.checks_cache_contents) serialized.validate(bodies.env_body.len) catch base.invariant("a checked cache entry's module environment fails validation", .{});
    var cached = try serialized.deserializeInPlace(@intFromPtr(serialized), env.gpa, env.common.source, env.module_name, .writable);
    errdefer cached.deinit();
    // The restored env replaces `env` over the same source, whose digest the
    // entry's key hashed.
    if (base.checks_cache_contents and !cached.source_digest.eql(env.source_digest)) base.invariant("a checked cache entry records another source digest than the one its key hashed", .{});
    metadata.bindReferences(&cached, &context.scope) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.IncompatibleReferences => {
            cached.deinit();
            return null;
        },
    };
    try check.CheckingDependencies.bindOwners(&cached, &context.scope);
    cached.qualified_module_name = env.qualified_module_name;
    cached.source_path = env.source_path;
    cached.source_md5 = env.source_md5;
    cached.staged_source_map = env.staged_source_map;
    // The metadata returned below also reads the entry, which lives as
    // long as the environment.
    cached.loaded_entry = data.intoLoadedEntry();
    context.cached = null;
    env.deinit();
    env.* = cached;
    return metadata;
}

/// Serialize publication inputs only; the entry's env body owns solved types.
pub fn captureMetadata(allocator: Allocator, checker: *const check.Check, scope: *const check.CheckingDependencies.Scope) Allocator.Error!Metadata {
    var arena = @import("base").SingleThreadArena.init(allocator);
    defer arena.deinit();
    const output = try check.CheckingReuse.fromChecker(arena.allocator(), checker, scope);
    var writer = CompactWriter.init();
    const serialized = try writer.appendAlloc(arena.allocator(), check.CheckingReuse.Serialized);
    try serialized.serialize(&output, arena.allocator(), &writer);
    const bytes = try allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
    _ = writer.writeToBuffer(bytes) catch unreachable; // bytes has the writer's exact total length
    return .{ .bytes = bytes, .owned = true };
}

//! Coordinator for the actor-based compilation model.
//!
//! The Coordinator owns shared mutable compilation state. Frontend workers
//! return owned results; after the frontend barrier, post-check callbacks may
//! additionally retain private mutable caches on their exclusive worker lane.
//! This eliminates races by design:
//! - Single-threaded state mutations (no locks needed for state)
//! - Worker-lane state is never accessed by overlapping callbacks
//! - Communication happens via bounded channels
//!
//! Architecture:
//! ```
//!                     ┌─────────────────────────────────────────────────────┐
//!                     │                    COORDINATOR                       │
//!                     │  - Owns all mutable state (modules, phases, deps)   │
//!                     │  - Single-threaded: no races by design              │
//!                     │  - Receives results, updates state, dispatches work │
//!                     └───────────────────────┬─────────────────────────────┘
//!                                             │
//!                          ┌──────────────────┼──────────────────┐
//!                          │                  │                  │
//!                     ┌────▼─────┐      ┌─────▼─────┐     ┌──────▼────────┐
//!                     │  Task    │      │  Result   │     │   Shared      │
//!                     │  Queue   │      │  Channel  │     │   Read-Only   │
//!                     │ (inject) │      │  (MPSC)   │     │   (Builtins)  │
//!                     └────┬─────┘      └─────▲─────┘     └───────────────┘
//!                          │                  │
//!         ┌────────────────┼──────────────────┼────────────────┐
//!         │                │                  │                │
//!    ┌────▼────┐      ┌────▼────┐        ┌────┴────┐      ┌────▼────┐
//!    │ Worker  │      │ Worker  │   ...  │ Worker  │      │ Worker  │
//!    │  Arena  │      │  Arena  │        │  Arena  │      │  Arena  │
//!    └─────────┘      └─────────┘        └─────────┘      └─────────┘
//! ```

const backend = @import("backend");
const std = @import("std");
const builtin = @import("builtin");
const threading = @import("threading.zig");
const can = @import("can");
const check = @import("check");
const parse = @import("parse");
const reporting = @import("reporting");
const eval = @import("eval");
const lir = @import("lir");
const base = @import("base");
const collections = @import("collections");
const build_options = @import("build_options");
const compiler_identity = @import("compiler_identity");

const CIR = can.CIR;

const messages = @import("messages.zig");
const channel = @import("channel.zig");
const compile_package = @import("compile_package.zig");
const compile_build = @import("compile_build.zig");
const module_discovery = @import("module_discovery.zig");
const cache_manager_mod = @import("cache_manager.zig");
const boxy_unit = @import("boxy_unit.zig");
const boxy_interface = @import("boxy_interface.zig");
const boxy_object_cache = @import("boxy_object_cache.zig");
const cache_versioning = @import("cache_versioning.zig");
const cache_key_mod = @import("cache_key.zig");
const canonicalized_cache_entry = @import("canonicalized_cache_entry.zig");
const package_source = @import("package_source.zig");
const package_identity = @import("package_identity.zig");
const compiler_platforms = @import("compiler_platforms.zig");
const watch_inputs = @import("watch_inputs.zig");
const post_check_executor = base.post_check_task_executor;
const CacheManager = cache_manager_mod.CacheManager;
const CacheConfig = @import("cache_config.zig").CacheConfig;
const CacheDirError = @import("cache_config.zig").CacheDirError;
const CacheStats = @import("cache_config.zig").CacheStats;
const app_header_mod = @import("app_header.zig");
const roc_target = @import("roc_target");

// Compile-time flag for build tracing - enabled via `zig build -Dtrace-build`
const trace_build = if (@hasDecl(build_options, "trace_build")) build_options.trace_build else false;

const Allocator = std.mem.Allocator;
const ModuleEnv = can.ModuleEnv;
const CompactWriter = collections.CompactWriter;
const Report = reporting.Report;
const AST = parse.AST;
const BuiltinModules = eval.BuiltinModules;

const WorkerTask = messages.WorkerTask;
const WorkerResult = messages.WorkerResult;
const ModuleId = messages.ModuleId;
const ParseTask = messages.ParseTask;
const DiscoveredParse = messages.DiscoveredParse;
const CanonicalizeTask = messages.CanonicalizeTask;
const CanonicalizeImport = messages.CanonicalizeImport;
const TypeCheckTask = messages.TypeCheckTask;
const PlatformRequirementSurface = messages.PlatformRequirementSurface;
const ParsedResult = messages.ParsedResult;
const CanonicalizedResult = messages.CanonicalizedResult;

/// Operational errors returned before the frontend can be considered complete.
pub const CoordinatorError = messages.WorkerOperationError || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound, Canceled };
const TypeCheckWorkerError = Allocator.Error || compile_package.TypeCheckModuleError;
const CheckedModuleCacheRunError = CoordinatorError || eval.BuiltinModules.InitError || Allocator.Error || std.Thread.SpawnError || Coordinator.AppDiscoveryError || compile_package.PublishError || PatternExtractionRegionStatsError || error{
    UnsupportedBuiltinAnnotationOnly,
    BuiltinLowLevelAnnotationMustBeFunction,
    LowLevelOperationsNotFound,
    TestUnexpectedResult,
};
const OverwriteFilesUnderDirError = @import("artifact_store.zig").Error || Allocator.Error || std.Io.Dir.OpenError || std.Io.Dir.SelectiveWalker.Error || CoreCtx.WriteError;
const CorruptCheckedModuleCacheError = @import("artifact_store.zig").Error || Allocator.Error || std.Io.Dir.OpenError || std.Io.Dir.SelectiveWalker.Error || CoreCtx.ReadError || CoreCtx.WriteError || error{FileNotFound};
const TypeCheckedResult = messages.TypeCheckedResult;
const DiscoveredLocalImport = messages.DiscoveredLocalImport;
const DiscoveredExternalImport = messages.DiscoveredExternalImport;

const Channel = channel.Channel;
const CoreCtx = @import("ctx").CoreCtx;
const Mode = compile_package.Mode;

/// Allocators available while executing one worker task.
///
/// `module` and `result` allocations may outlive the task and cross back to the
/// coordinator. `scratch` allocations must not escape the task; worker threads
/// reset this arena after each task completes.
const WorkerTaskAllocators = struct {
    module: Allocator,
    result: Allocator,
    scratch: Allocator,
};

/// Threading features aren't available when targeting WebAssembly
const is_freestanding = threading.is_freestanding;
const threads_available = !is_freestanding;
const Thread = threading.Thread;

fn pathIsWithinRoot(candidate: []const u8, root: []const u8) bool {
    if (!std.mem.startsWith(u8, candidate, root)) return false;
    if (candidate.len == root.len) return true;
    if (std.fs.path.isSep(candidate[root.len])) return true;
    return root.len > 0 and std.fs.path.isSep(root[root.len - 1]);
}

/// Compare filesystem path spelling exactly, except that Windows defines `/`
/// and `\` as equivalent separators. Component spelling remains byte-exact so
/// case mismatches are still rejected on case-insensitive filesystems.
fn pathsHaveExactSpelling(a: []const u8, b: []const u8) bool {
    if (a.len != b.len) return false;
    for (a, b) |a_byte, b_byte| {
        if (a_byte == b_byte) continue;
        if (builtin.os.tag == .windows and std.fs.path.isSep(a_byte) and std.fs.path.isSep(b_byte)) continue;
        return false;
    }
    return true;
}

const CheckedModuleArtifact = check.CheckedArtifact.CheckedModuleArtifact;
const CheckedArtifact = check.CheckedArtifact;
const canonical = check.CanonicalNames;

fn destroyCheckedArtifact(artifact: *CheckedModuleArtifact, retain_module_env: bool) void {
    const allocator = artifact.owningAllocator();
    if (retain_module_env) {
        artifact.deinitRetainingModuleEnv(allocator);
    } else {
        artifact.deinit(allocator);
    }
    allocator.destroy(artifact);
}

const OwnedSemanticModuleData = struct {
    module_env: *ModuleEnv,
    checked_artifact: ?*CheckedModuleArtifact = null,

    fn deinit(self: *OwnedSemanticModuleData) void {
        if (self.checked_artifact) |artifact| {
            destroyCheckedArtifact(artifact, false);
            self.checked_artifact = null;
        }
    }

    /// Free `module_env` when no artifact owns it.
    fn freeBareEnv(self: *OwnedSemanticModuleData) void {
        const env = self.module_env;
        const env_alloc = env.gpa;
        const source = env.common.source;
        env.deinit();
        env_alloc.destroy(env);
        if (source.len > 0) env_alloc.free(@constCast(source));
    }
};

/// A superseded checked artifact whose published module id can still appear in
/// another artifact's exact dependency scope.
pub const RetiredCheckedArtifact = struct {
    artifact: *CheckedModuleArtifact,
    retain_module_env: bool,

    /// Release the retired artifact and its optionally retained module state.
    pub fn deinit(self: *RetiredCheckedArtifact) void {
        destroyCheckedArtifact(self.artifact, self.retain_module_env);
        self.artifact = undefined;
    }
};

/// Thread-safe allocator for worker-thread allocations and shared coordinator
/// buffers (channels, per-package maps) in multi-threaded mode.
const thread_safe_allocator: Allocator = base.defaultGpa();

const StageTimer = if (threads_available) std.Io.Timestamp else void;

fn startStageTimer(io: std.Io) ?StageTimer {
    if (comptime !threads_available) return null;
    return std.Io.Timestamp.now(io, .awake);
}

fn readStageTimer(io: std.Io, timer: *?StageTimer) u64 {
    if (comptime !threads_available) return 0;
    if (timer.*) |active| {
        const elapsed = active.untilNow(io, .awake).nanoseconds;
        return if (elapsed > 0) @intCast(elapsed) else 0;
    }
    return 0;
}

const checked_cache_entry = @import("checked_cache_entry.zig");
const checked_module_cache_header_len = checked_cache_entry.checked_module_cache_header_len;
const checked_module_cache_zero_padding = checked_cache_entry.checked_module_cache_zero_padding;
const checkedModuleCacheEnvPadding = checked_cache_entry.checkedModuleCacheEnvPadding;
const checkedModuleCacheBodyPadding = checked_cache_entry.checkedModuleCacheEnvPadding;
const writeCheckedModuleCacheHeader = checked_cache_entry.writeCheckedModuleCacheHeader;
const decodeCheckedCacheEnvelope = checked_cache_entry.decodeCheckedCacheEnvelope;
const decodeCheckedModuleCacheEntry = checked_cache_entry.decodeCheckedModuleCacheEntry;

fn checkedModuleCacheTestKey(byte: u8) check.CheckedArtifact.CheckedModuleArtifactKey {
    var key = check.CheckedArtifact.CheckedModuleArtifactKey{};
    @memset(&key.bytes, byte);
    return key;
}

test "combined checked cache keeps typing and evaluated identities distinct" {
    const typing_key = checkedModuleCacheTestKey(1);
    const complete_key = checkedModuleCacheTestKey(2);
    const env_len = @sizeOf(ModuleEnv.Serialized);
    const metadata_len = @sizeOf(check.CheckingReuse.Serialized);
    const artifact_len = @sizeOf(CheckedArtifact.CheckedModuleArtifact.Serialized);
    const size = checked_module_cache_header_len + env_len + checkedModuleCacheEnvPadding(env_len) + metadata_len + checkedModuleCacheEnvPadding(metadata_len) + artifact_len;
    const bytes = try std.testing.allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, size);
    defer std.testing.allocator.free(bytes);
    @memset(bytes, 0);
    checked_cache_entry.writeTypedHeader(.checked_module, bytes[0..checked_module_cache_header_len], typing_key, complete_key, env_len, metadata_len, artifact_len, 0, @splat(0));
    const bodies = decodeCheckedModuleCacheEntry(typing_key, bytes);
    try std.testing.expectEqualSlices(u8, &complete_key.bytes, &bodies.complete_key.bytes);
    try std.testing.expectEqual(metadata_len, bodies.metadata_body.len);
}

test "combined checked cache aligns publication inputs and finalized reports independently" {
    const typing_key = checkedModuleCacheTestKey(3);
    const complete_key = checkedModuleCacheTestKey(4);
    const env_len = @sizeOf(ModuleEnv.Serialized) + 1;
    const metadata_len = @sizeOf(check.CheckingReuse.Serialized) + 1;
    const artifact_len = @sizeOf(CheckedArtifact.CheckedModuleArtifact.Serialized) + 1;
    const reports_len = @sizeOf(check.CheckedReports.Serialized);
    const metadata_offset = checked_module_cache_header_len + env_len + comptime checkedModuleCacheBodyPadding(env_len);
    const artifact_offset = metadata_offset + metadata_len + comptime checkedModuleCacheBodyPadding(metadata_len);
    const reports_offset = artifact_offset + artifact_len + comptime checkedModuleCacheBodyPadding(artifact_len);
    const bytes = try std.testing.allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, reports_offset + reports_len);
    defer std.testing.allocator.free(bytes);
    @memset(bytes, 0);
    checked_cache_entry.writeTypedHeader(.checked_module, bytes[0..checked_module_cache_header_len], typing_key, complete_key, env_len, metadata_len, artifact_len, reports_len, @splat(5));
    const bodies = decodeCheckedModuleCacheEntry(typing_key, bytes);
    try std.testing.expectEqualSlices(u8, &complete_key.bytes, &bodies.complete_key.bytes);
    try std.testing.expectEqual(metadata_len, bodies.metadata_body.len);
    try std.testing.expectEqual(artifact_len, bodies.artifact_body.len);
    try std.testing.expectEqual(reports_len, bodies.reports_body.len);
    try std.testing.expectEqual(metadata_offset, @intFromPtr(bodies.metadata_body.ptr) - @intFromPtr(bytes.ptr));
    try std.testing.expectEqual(artifact_offset, @intFromPtr(bodies.artifact_body.ptr) - @intFromPtr(bytes.ptr));
    try std.testing.expectEqual(reports_offset, @intFromPtr(bodies.reports_body.ptr) - @intFromPtr(bytes.ptr));
    try std.testing.expectEqualSlices(u8, &@as([32]u8, @splat(5)), &bodies.pin_validation_hash);
}

test "checked module cache header decodes the bodies it describes" {
    const key = checkedModuleCacheTestKey(0xAB);
    const env_len = @sizeOf(ModuleEnv.Serialized);
    const artifact_len = @sizeOf(check.CheckedArtifact.CheckedModuleArtifact.Serialized);
    const total_len = checked_module_cache_header_len + env_len + comptime checkedModuleCacheBodyPadding(env_len) + artifact_len;

    var entry: [total_len]u8 = undefined;
    @memset(&entry, 0);
    writeCheckedModuleCacheHeader(.checked_module, entry[0..checked_module_cache_header_len], key, env_len, artifact_len, 0, @splat(0));

    const bodies = decodeCheckedModuleCacheEntry(key, &entry);
    try std.testing.expectEqual(@as(usize, env_len), bodies.env_body.len);
    try std.testing.expectEqual(@as(usize, artifact_len), bodies.artifact_body.len);
    try std.testing.expectEqual(@as(usize, 0), bodies.reports_body.len);
    const alignment = CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits();
    try std.testing.expect(std.mem.isAligned(@intFromPtr(bodies.env_body.ptr) - @intFromPtr(&entry), alignment));
    try std.testing.expect(std.mem.isAligned(@intFromPtr(bodies.artifact_body.ptr) - @intFromPtr(&entry), alignment));

    // Bytes past the bodies are not the envelope's concern: the lengths the
    // file records at both ends are what reject a file longer than it was
    // written.
    var extra_byte: [total_len + 1]u8 = undefined;
    @memcpy(extra_byte[0..total_len], &entry);
    extra_byte[total_len] = 0;
    try std.testing.expectEqual(@as(usize, artifact_len), decodeCheckedModuleCacheEntry(key, &extra_byte).artifact_body.len);

    var pairing_entry = entry;
    writeCheckedModuleCacheHeader(.platform_pairing, pairing_entry[0..checked_module_cache_header_len], key, env_len, artifact_len, 0, @splat(0));
    try std.testing.expectEqual(@as(usize, artifact_len), decodeCheckedCacheEnvelope(.platform_pairing, key, &pairing_entry).artifact_body.len);
}

fn decodePairingEnvelopeAsCheckedModule() error{}!void {
    const key = checkedModuleCacheTestKey(0xAB);
    const env_len = @sizeOf(ModuleEnv.Serialized);
    const artifact_len = @sizeOf(check.CheckedArtifact.CheckedModuleArtifact.Serialized);
    var entry: [checked_module_cache_header_len + env_len + checkedModuleCacheBodyPadding(env_len) + artifact_len]u8 = @splat(0);
    writeCheckedModuleCacheHeader(.platform_pairing, entry[0..checked_module_cache_header_len], key, env_len, artifact_len, 0, @splat(0));
    _ = decodeCheckedModuleCacheEntry(key, &entry);
}

test "Debug builds reject a checked cache envelope of another entry kind" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    try base.death_test.expectPanic("checked cache entry's envelope is not the one its writer recorded", decodePairingEnvelopeAsCheckedModule, .{});
}

test "checked module cache header places a reports body after the aligned artifact body" {
    const key = checkedModuleCacheTestKey(0xCD);
    const env_len = @sizeOf(ModuleEnv.Serialized);
    const artifact_len = @sizeOf(check.CheckedArtifact.CheckedModuleArtifact.Serialized) + 1;
    const reports_len = @sizeOf(check.CheckedReports.Serialized);
    const reports_offset = checked_module_cache_header_len + env_len + comptime checkedModuleCacheBodyPadding(env_len) + artifact_len + checkedModuleCacheBodyPadding(artifact_len);
    const total_len = reports_offset + reports_len;

    var entry: [total_len]u8 = undefined;
    @memset(&entry, 0);
    writeCheckedModuleCacheHeader(.checked_module, entry[0..checked_module_cache_header_len], key, env_len, artifact_len, reports_len, @splat(0));

    const bodies = decodeCheckedModuleCacheEntry(key, &entry);
    try std.testing.expectEqual(@as(usize, artifact_len), bodies.artifact_body.len);
    try std.testing.expectEqual(@as(usize, reports_len), bodies.reports_body.len);
    try std.testing.expectEqual(@as(usize, reports_offset), @intFromPtr(bodies.reports_body.ptr) - @intFromPtr(&entry));
}

const canonicalized_module_cache_magic = "roc-can-cache-v1";
const canonicalized_module_entry_version_hash: [32]u8 = cache_versioning.entryVersionHash(.canonicalized_module);

// Header: magic, composite entry-version hash (32), canonicalized-module cache
// key (32), env-blob length (u64), and parse-stage-record length (u64). The two
// length-prefixed bodies follow. The entry-version hash is
// `cache_versioning.entryVersionHash(.canonicalized_module)`, so a stale
// envelope or body is rejected by one admission check.
//
// The header's length is a multiple of the 16-byte serialization alignment, so
// the env blob that follows it is 16-byte aligned wherever the entry itself is,
// which both the memory mapping and the aligned heap-read path guarantee.
const canonicalized_module_cache_header_len: usize = canonicalized_module_cache_magic.len + 32 + 32 + 8 + 8;

comptime {
    if (canonicalized_module_cache_header_len % CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits() != 0) {
        @compileError("canonicalized cache header must keep the env blob serialization-aligned");
    }
}

/// A decoded canonicalized-module cache entry's two bodies.
const CanonicalizedModuleCacheBodies = struct {
    /// The serialized `ModuleEnv` canonicalization produced.
    env_body: []const u8,
    /// The encoded parse-stage record (diagnostics and import inventory).
    parse_record_body: []const u8,
};

/// Write the fixed-size canonicalized-module cache header into the first
/// `canonicalized_module_cache_header_len` bytes of `dest`.
fn writeCanonicalizedModuleCacheHeader(
    dest: []u8,
    key: [32]u8,
    env_len: usize,
    parse_record_len: usize,
) void {
    var offset: usize = 0;
    @memcpy(dest[offset..][0..canonicalized_module_cache_magic.len], canonicalized_module_cache_magic);
    offset += canonicalized_module_cache_magic.len;
    @memcpy(dest[offset..][0..32], &canonicalized_module_entry_version_hash);
    offset += 32;
    @memcpy(dest[offset..][0..32], &key);
    offset += 32;
    std.mem.writeInt(u64, dest[offset..][0..8], env_len, .little);
    offset += 8;
    std.mem.writeInt(u64, dest[offset..][0..8], parse_record_len, .little);
}

/// The bodies of a canonicalized-module entry, borrowed from `bytes`. The
/// cache identity that named the file is the compiler's compatibility and
/// `key`, so its header is the one its writer recorded; Debug builds check it
/// (design.md "Cache storage").
fn decodeCanonicalizedModuleCacheEntry(
    key: [32]u8,
    bytes: []const u8,
) CanonicalizedModuleCacheBodies {
    if (base.checks_cache_contents and !canonicalizedEnvelopeValid(key, bytes)) {
        Coordinator.coordinatorInvariant("a canonicalized cache entry's envelope is not the one its writer recorded", .{});
    }
    var offset: usize = canonicalized_module_cache_magic.len + 32 + 32;
    const env_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset += 8;
    const parse_record_len: usize = @intCast(std.mem.readInt(u64, bytes[offset..][0..8], .little));
    offset += 8;
    return .{
        .env_body = bytes[offset..][0..env_len],
        .parse_record_body = bytes[offset + env_len ..][0..parse_record_len],
    };
}

fn canonicalizedEnvelopeValid(key: [32]u8, bytes: []const u8) bool {
    if (bytes.len < canonicalized_module_cache_header_len) return false;
    var offset: usize = 0;
    if (!std.mem.eql(u8, bytes[offset..][0..canonicalized_module_cache_magic.len], canonicalized_module_cache_magic)) return false;
    offset += canonicalized_module_cache_magic.len;
    if (!std.mem.eql(u8, bytes[offset..][0..32], &canonicalized_module_entry_version_hash)) return false;
    offset += 32;
    if (!std.mem.eql(u8, bytes[offset..][0..32], &key)) return false;
    offset += 32;
    const env_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;
    offset += 8;
    const parse_record_len = std.math.cast(usize, std.mem.readInt(u64, bytes[offset..][0..8], .little)) orelse return false;
    offset += 8;
    const remaining = bytes.len - offset;
    if (env_len > remaining or parse_record_len > remaining - env_len) return false;
    return env_len >= @sizeOf(ModuleEnv.Serialized) and
        @intFromPtr(bytes.ptr + offset) % CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits() == 0 and
        env_len % CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits() == 0;
}

const canonicalized_test_record_len: usize = 12;
const canonicalized_test_env_len = std.mem.alignForward(usize, @sizeOf(ModuleEnv.Serialized), CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits());
const canonicalized_test_entry_len = canonicalized_module_cache_header_len + canonicalized_test_env_len + canonicalized_test_record_len;

fn canonicalizedTestEntry(key: [32]u8) Allocator.Error![]align(16) u8 {
    const entry = try std.testing.allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, canonicalized_test_entry_len);
    @memset(entry, 0);
    writeCanonicalizedModuleCacheHeader(entry[0..canonicalized_module_cache_header_len], key, canonicalized_test_env_len, canonicalized_test_record_len);
    return entry;
}

test "canonicalized module cache header decodes the bodies it describes" {
    const key: [32]u8 = @splat(0x5C);
    const entry = try canonicalizedTestEntry(key);
    defer std.testing.allocator.free(entry);
    const bodies = decodeCanonicalizedModuleCacheEntry(key, entry);
    try std.testing.expectEqual(canonicalized_test_env_len, bodies.env_body.len);
    try std.testing.expectEqual(canonicalized_test_record_len, bodies.parse_record_body.len);
    try std.testing.expectEqual(canonicalized_module_cache_header_len, @intFromPtr(bodies.env_body.ptr) - @intFromPtr(entry.ptr));
}

fn decodeCanonicalizedEntryUnderAnotherKey() Allocator.Error!void {
    const entry = try canonicalizedTestEntry(@splat(0x5C));
    defer std.testing.allocator.free(entry);
    _ = decodeCanonicalizedModuleCacheEntry(@splat(0x5D), entry);
}

test "Debug builds reject a canonicalized cache envelope written for another key" {
    if (!base.checks_cache_contents) return error.SkipZigTest;
    try base.death_test.expectPanic("canonicalized cache entry's envelope is not the one its writer recorded", decodeCanonicalizedEntryUnderAnotherKey, .{});
}

/// Allocators for a worker thread. Each worker has its own instance.
/// This ensures thread-safe allocations without contention.
///
/// Design rationale:
/// - `gpa`: For data that can outlive a task (ModuleEnv, source, ASTs, reports,
///   worker result payloads). In MT mode, this is smp_allocator for thread
///   safety. Data allocated here is freed during module/result cleanup.
/// - `arena_impl`: For temporary allocations within a task. Reset between tasks
///   to reduce allocation pressure.
pub const WorkerAllocators = struct {
    /// General purpose allocator for long-lived data and worker results.
    /// In multi-threaded mode, this is smp_allocator for thread safety.
    gpa: Allocator,

    /// Underlying arena implementation. Each worker (and the inline path) owns
    /// its own `WorkerAllocators`, so this arena is never touched concurrently.
    arena_impl: base.SingleThreadArena,

    /// Type-erased post-check state tied to this physical worker rather than to
    /// any individual lowering coordinator.
    post_check_lane_state: post_check_executor.LaneState,

    pub fn init(backing: Allocator) WorkerAllocators {
        return .{
            .gpa = backing,
            .arena_impl = base.SingleThreadArena.init(backing),
            .post_check_lane_state = post_check_executor.LaneState.init(backing),
        };
    }

    pub fn deinit(self: *WorkerAllocators) void {
        self.post_check_lane_state.deinit();
        self.arena_impl.deinit();
    }

    /// Release a finished task's scratch. The worker keeps none of it: the
    /// backing allocator decides how much freed memory stays ready for reuse,
    /// so idle capacity is bounded in one place for every worker together
    /// rather than once per worker.
    pub fn resetArena(self: *WorkerAllocators) void {
        _ = self.arena_impl.reset(.free_all);
    }

    pub fn taskAllocators(self: *WorkerAllocators) WorkerTaskAllocators {
        return .{
            .module = self.gpa,
            .result = self.gpa,
            .scratch = self.arena_impl.allocator(),
        };
    }
};

/// Module compilation phase
pub const Phase = enum {
    /// Initial phase: needs parsing
    Parse,
    /// Queued for parsing (prevents double-enqueue)
    Parsing,
    /// Parsed, queued for canonicalization. Canonicalization reads no other
    /// module, so this phase is entered as soon as the parse result is
    /// handled, without waiting for any import.
    Canonicalize,
    /// Canonicalized, waiting for every direct import to publish its
    /// interface before type checking.
    WaitingOnImports,
    /// Canonicalized app root whose imports are complete, waiting on the
    /// platform's checked requires surface.
    WaitingOnPlatformRequirements,
    /// Imports ready, needs type checking
    TypeCheck,
    /// Type checked except for what needs every import to be completely
    /// checked, which one still is not.
    WaitingToFinish,
    /// Terminal; `ModuleState.completion` records success or failure.
    Done,
};

/// Terminal outcome of a module compilation.
///
/// Phase progress and dependency readiness are deliberately separate: a failed
/// module is terminal for coordinator accounting, but its partial `ModuleEnv`
/// is never a valid semantic input to a dependent module.
pub const Completion = enum {
    pending,
    succeeded,
    failed,
};

/// Readiness of one semantic dependency. An unresolved import is intentionally
/// distinct from a failed module: a name that denotes no module is a
/// diagnostic the import-resolution drain reports, so its dependents still
/// reach type checking, while a known failed module makes every dependent fail
/// without consuming its partial semantic state.
const DependencyReadiness = enum {
    unresolved,
    waiting,
    succeeded,
    failed,
};

/// A source spelling and its normalized package-local graph destination.
pub const LocalImportEdge = struct {
    import_name: []const u8,
    module_id: ModuleId,
};

/// State of a single module within a package
pub const ModuleState = struct {
    typing_storage_key: ?CheckedArtifact.CheckedModuleArtifactKey = null,
    typing_metadata: ?checked_cache_entry.Metadata = null,
    /// Work performed for this module during its current checking task.
    inference_runs: u32 = 0,
    checking_cache_hits: u32 = 0,
    checking_work: compile_package.CheckingWork = .{},
    checking_interfaces_built: u32 = 0,
    checked_artifacts_published: u32 = 0,
    /// Module name (e.g., "Main", "Foo")
    name: []const u8,
    /// Package-qualified module name (e.g., "pf.Foo"). Workspace information
    /// that every environment installed for this module borrows as its
    /// `qualified_module_name`; no cache entry carries it.
    qualified_name: []const u8,
    /// Filesystem path to the .roc file
    path: []const u8,
    /// Source-relative import base override for materialized modules.
    source_dir_override: ?[]const u8 = null,
    /// Raw source file state observed by the parse worker before normalization.
    source_file_state: ?watch_inputs.State = null,
    /// Its package's role, assigned from package discovery.
    module_role: ModuleEnv.ModuleRole,
    /// Top-level names that package metadata requires as compile-time roots.
    explicit_root_ident_names: []const []const u8 = &.{},
    /// Post-canonicalization validation this module receives.
    validation: can.Can.Validation = .checking,
    /// Declared source pin from the parse/canonicalization producer.
    has_source_version_pin: bool = false,
    /// Whether this module's source has syntax errors, so later stages work
    /// from a parse that recovered past them.
    has_syntax_errors: bool = false,
    /// Whether registering this module's imports let it proceed to
    /// canonicalization. A dependency can still fail it afterwards.
    imports_registered: bool = false,
    /// Owned semantic module payload. Earlier phases populate only `module_env`;
    /// type checking later fills in the checked artifact.
    semantic: ?OwnedSemanticModuleData = null,
    /// Requirement surface exposed once a platform root's check completes
    /// with a published artifact; borrows the platform's checked env.
    platform_requirement_surface: ?PlatformRequirementSurface = null,
    pending_evaluation: ?*messages.PendingEvaluationState = null,
    /// A cached artifact this compilation reopened to evaluate roots no
    /// earlier compilation demanded: how many requested roots were
    /// unevaluated when it was reopened.
    reopened_unevaluated: ?usize = null,
    /// Cached AST from parsing (owned, null after canonicalization)
    cached_ast: ?*AST,
    /// Current compilation phase
    phase: Phase,
    /// Explicit terminal outcome. `.succeeded` means all semantic data required
    /// by dependents, including the module content identity, was produced.
    completion: Completion,
    /// Whether the module's importers can start checking. Its own check can
    /// still be running.
    interface_ready: bool = false,
    /// The modules in reach of this module's check, set when it is scheduled.
    owner_envs: []const *const ModuleEnv = &.{},
    /// The check of a module that is `.WaitingToFinish`.
    module_check: ?*compile_package.ModuleCheck = null,
    /// Local imports (module IDs within same package)
    imports: std.ArrayList(LocalImportEdge),
    /// External imports (qualified names like "pf.Stdout")
    external_imports: std.ArrayList(ExternalImportEdge),
    /// Import identities that import resolution rejected for this module.
    /// Recorded once, where the rejection is reported, and replayed to
    /// canonicalization as explicit rejected outcomes. A rejected import never
    /// appears in `imports` or `external_imports`: it names no module, so it
    /// has no dependency edge and no environment.
    rejected_imports: std.ArrayList(RejectedImport),
    /// Modules that depend on this one (for waking dependents)
    dependents: std.ArrayList(ModuleId),
    /// Modules in other packages whose external imports select this one.
    external_dependents: std.ArrayList(ModuleRef),
    /// Diagnostic reports
    reports: std.ArrayList(Report),
    /// The reports of the checked cache entry this module was loaded from,
    /// borrowed from that entry, which the module's checked artifact keeps
    /// alive. Evaluation that reopens the module continues from them.
    cached_reports: check.CheckedReports = .{},
    /// Minimum dependency depth from root, or `unreached_depth` while no
    /// module the root reaches imports it.
    depth: u32,
    /// Whether the import edges reach this module from a root the
    /// coordinator has marked (`Coordinator.markReachableFromRoots`). Every
    /// edge added from a marked module marks its target, so marks stay
    /// exact until an edge is removed, which clears every mark.
    reachable_from_roots: bool = false,
    /// Accumulated compile time for this module (parse + canonicalize + type-check)
    compile_time_ns: u64,
    /// Time this build spent type checking this module and publishing its
    /// checked artifact, excluding compile-time evaluation run inside the check.
    type_check_ns: u64 = 0,

    /// The `depth` of a module the root does not reach: deeper than every
    /// reached module, so ordering by depth puts it last and a smaller depth
    /// always replaces it. Relaxing through it saturates (`+|`), so it never
    /// lowers a depth.
    pub const unreached_depth: u32 = std.math.maxInt(u32);

    pub fn init(name: []const u8, qualified_name: []const u8, path: []const u8, module_role: ModuleEnv.ModuleRole) ModuleState {
        return .{
            .module_role = module_role,
            .name = name,
            .qualified_name = qualified_name,
            .path = path,
            .cached_ast = null,
            .phase = .Parse,
            .completion = .pending,
            .imports = std.ArrayList(LocalImportEdge).empty,
            .external_imports = std.ArrayList(ExternalImportEdge).empty,
            .rejected_imports = std.ArrayList(RejectedImport).empty,
            .dependents = std.ArrayList(ModuleId).empty,
            .external_dependents = std.ArrayList(ModuleRef).empty,
            .reports = std.ArrayList(Report).empty,
            .depth = unreached_depth,
            .compile_time_ns = 0,
        };
    }

    pub fn moduleEnv(self: *ModuleState) ?*ModuleEnv {
        if (self.semantic) |*semantic| {
            if (semantic.checked_artifact) |artifact| return artifact.moduleEnv();
            return semantic.module_env;
        }
        return null;
    }

    pub fn checkedArtifact(self: *ModuleState) ?*check.CheckedArtifact.CheckedModuleArtifact {
        if (self.semantic) |*semantic| {
            if (semantic.checked_artifact) |artifact| return artifact;
        }
        return null;
    }

    pub fn semanticData(self: *ModuleState) ?compile_package.SemanticModuleData {
        const env = self.moduleEnv() orelse return null;
        return .{
            .env = env,
            .checked_artifact = self.checkedArtifact(),
        };
    }

    /// The output of a module that completed successfully, or null for a module
    /// that is pending or completed with failure. Successful completion is only
    /// reached after the module's checked artifact is installed.
    pub fn checkedModule(self: *ModuleState) ?compile_package.CheckedModuleData {
        if (!self.completedSuccessfully()) return null;
        const artifact = self.checkedArtifact() orelse
            base.invariant("compile.coordinator.ModuleState.checkedModule successful module {s} had no checked artifact", .{self.name});
        return .{
            .env = artifact.moduleEnv(),
            .checked_artifact = artifact,
        };
    }

    pub fn completedSuccessfully(self: *const ModuleState) bool {
        return self.phase == .Done and self.completion == .succeeded;
    }

    /// Whether an importer can read this module's interface.
    fn interfacePublished(self: *const ModuleState) bool {
        return switch (self.completion) {
            .pending => self.interface_ready,
            .succeeded => self.phase == .Done,
            .failed => false,
        };
    }

    /// How far this module is for an importer waiting to start its check.
    fn interfaceReadiness(self: *const ModuleState) DependencyReadiness {
        return switch (self.completion) {
            .pending => if (self.interface_ready) .succeeded else .waiting,
            .succeeded => .succeeded,
            .failed => .failed,
        };
    }

    fn completedWithFailure(self: *const ModuleState) bool {
        return self.phase == .Done and self.completion == .failed;
    }

    fn replaceModuleEnv(self: *ModuleState, env: *ModuleEnv) void {
        if (self.semantic) |*semantic| {
            semantic.module_env = env;
        } else {
            self.semantic = .{
                .module_env = env,
                .checked_artifact = null,
            };
        }
    }

    pub fn canonicalSourceDir(self: *const ModuleState) []const u8 {
        return self.source_dir_override orelse (std.fs.path.dirname(self.path) orelse "");
    }

    fn replaceCheckedArtifact(
        self: *ModuleState,
        artifact: *CheckedModuleArtifact,
        retired_artifacts: *std.ArrayList(RetiredCheckedArtifact),
        allocator: Allocator,
    ) Allocator.Error!void {
        if (self.semantic) |*semantic| {
            if (semantic.checked_artifact) |existing| {
                try retired_artifacts.append(allocator, .{
                    .artifact = existing,
                    .retain_module_env = @intFromPtr(existing.moduleEnv()) == @intFromPtr(artifact.moduleEnv()),
                });
            }
            semantic.checked_artifact = artifact;
            return;
        }
        base.invariant("compile.coordinator.ModuleState.replaceCheckedArtifact missing module env for {s}", .{self.name});
    }

    fn replaceWithPairedCheckedArtifact(
        self: *ModuleState,
        artifact: *CheckedModuleArtifact,
        retired_artifacts: *std.ArrayList(RetiredCheckedArtifact),
        allocator: Allocator,
    ) Allocator.Error!void {
        if (self.semantic) |*semantic| {
            if (semantic.checked_artifact) |existing| {
                try retired_artifacts.append(allocator, .{
                    .artifact = existing,
                    .retain_module_env = true,
                });
            }
            semantic.checked_artifact = artifact;
            return;
        }
        base.invariant("compile.coordinator.ModuleState.replaceWithPairedCheckedArtifact missing semantic state for {s}", .{self.name});
    }

    pub fn deinit(self: *ModuleState, gpa: Allocator) void {
        if (self.typing_metadata) |metadata| metadata.deinit(self.moduleEnv().?.gpa);
        if (self.module_check) |module_check| module_check.abandon();
        gpa.free(self.owner_envs);
        if (comptime trace_build) {
            std.debug.print("[MOD DEINIT] {s}: starting, semantic={}, ast={}\n", .{
                self.name,
                if (self.semantic != null) @as(u8, 1) else @as(u8, 0),
                if (self.cached_ast != null) @as(u8, 1) else @as(u8, 0),
            });
        }
        // Free cached AST if present.
        if (self.cached_ast) |ast| {
            if (comptime trace_build) {
                std.debug.print("[MOD DEINIT] {s}: freeing ast\n", .{self.name});
            }
            ast.deinit();
        }

        if (self.pending_evaluation) |state| state.deinit();
        if (self.semantic) |*semantic| {
            if (semantic.checked_artifact != null) {
                // The checked artifact owns the ModuleEnv after publication.
                semantic.deinit();
            } else {
                // IMPORTANT: env stores its own allocator (env.gpa) which was used to create it.
                // We must use env.gpa for cleanup, not the passed-in gpa, because in multi-threaded
                // mode, env.gpa is smp_allocator while gpa is the coordinator's allocator.
                if (comptime trace_build) {
                    std.debug.print("[MOD DEINIT] {s}: freeing env\n", .{self.name});
                }
                semantic.freeBareEnv();
            }
        }
        for (self.explicit_root_ident_names) |name| gpa.free(name);
        gpa.free(self.explicit_root_ident_names);

        if (comptime trace_build) {
            std.debug.print("[MOD DEINIT] {s}: freeing imports\n", .{self.name});
        }
        for (self.imports.items) |edge| gpa.free(edge.import_name);
        self.imports.deinit(gpa);
        for (self.external_imports.items) |edge| {
            gpa.free(edge.import_name);
        }
        self.external_imports.deinit(gpa);
        for (self.rejected_imports.items) |imp| {
            gpa.free(imp.import_name);
        }
        self.rejected_imports.deinit(gpa);
        self.dependents.deinit(gpa);
        self.external_dependents.deinit(gpa);
        for (self.reports.items) |*rep| {
            rep.deinit();
        }
        self.reports.deinit(gpa);
        if (comptime trace_build) {
            std.debug.print("[MOD DEINIT] {s}: freeing path and name\n", .{self.name});
        }
        if (self.source_dir_override) |source_dir| gpa.free(source_dir);
        gpa.free(self.path);
        gpa.free(self.qualified_name);
        gpa.free(self.name);
    }
};

/// Exact source selected by one public package module name.
pub const PublicModuleTarget = struct {
    /// Owned `logical_module` or `logical_module.nested_type` spelling.
    /// Keeping both spellings in one allocation leaves room for the exact CIR
    /// selector without making this structure larger than its old two-slice
    /// representation.
    source_target: []u8,
    logical_module_len: usize,
    selection: Selection,

    pub const Selection = union(enum) {
        whole_module,
        unresolved_nested_type,
        /// Stable exact declaration selected from the completed source CIR.
        type_decl: CIR.Statement.Idx,
        /// The completed source module defines no exposed type by this name.
        /// The header that selected it and every import of it report that.
        missing_nested_type,
    };

    pub fn logicalModule(self: PublicModuleTarget) []const u8 {
        return self.source_target[0..self.logical_module_len];
    }

    pub fn unresolvedNestedType(self: PublicModuleTarget) ?[]const u8 {
        if (self.selection != .unresolved_nested_type) return null;
        std.debug.assert(self.source_target.len > self.logical_module_len + 1);
        std.debug.assert(self.source_target[self.logical_module_len] == '.');
        return self.source_target[self.logical_module_len + 1 ..];
    }
};

/// An import that import resolution rejected.
const RejectedImport = struct {
    /// The exact source spelling of the import.
    import_name: []const u8,
    /// Whether it was rejected because the module's source file does not exist.
    source_is_missing: bool = false,
};

const ImportSourcePathProblem = union(enum) {
    /// No file exists at this path, which is borrowed from
    /// `PackageState.import_source_outcomes`.
    source_not_found: []const u8,
    not_public,
    incorrect_spelling,
    outside_package,
    /// The logical module already registered for the same canonical source
    /// file. Borrowed from `PackageState.physical_module_paths`.
    physical_alias: []const u8,
};

const ImportSourceKey = struct {
    logical_name: []const u8,
    path: []const u8,

    const Context = struct {
        pub fn hash(_: Context, key: ImportSourceKey) u64 {
            var hasher = std.hash.Wyhash.init(0);
            hasher.update(key.logical_name);
            hasher.update(&.{0});
            hasher.update(key.path);
            return hasher.final();
        }

        pub fn eql(_: Context, a: ImportSourceKey, b: ImportSourceKey) bool {
            return std.mem.eql(u8, a.logical_name, b.logical_name) and std.mem.eql(u8, a.path, b.path);
        }
    };
};

const ImportSourceOutcomes = std.HashMapUnmanaged(
    ImportSourceKey,
    ?ImportSourcePathProblem,
    ImportSourceKey.Context,
    std.hash_map.default_max_load_percentage,
);

/// State of a package in the workspace
pub const PackageState = struct {
    /// The package source root, canonicalized once by the first import
    /// source-path validation that needs it.
    const CanonicalSourceRoot = union(enum) { path: []const u8, unavailable };
    canonical_source_root: ?CanonicalSourceRoot = null,
    /// Outcome of validating each (logical module, source path) pair. A module
    /// imported by many modules reaches validation once per import edge, and
    /// validation reads the filesystem, so each pair is validated once.
    import_source_outcomes: ImportSourceOutcomes = .empty,
    /// The path of each imported source file of this package that does not
    /// exist, borrowed from `import_source_outcomes`. No module is registered
    /// for one, and it is still an input of the build: creating the file
    /// changes the result.
    missing_import_sources: std.ArrayList([]const u8) = .empty,
    /// Package name (alias in workspace)
    name: []const u8,
    /// Root directory for the package
    root_dir: []const u8,
    /// Exact package root file read during dependency discovery.
    root_file: ?[]const u8,
    /// Source URL data when this package came from a URL bundle.
    url: ?package_source.UrlSource,
    /// The role of every module of this package.
    module_role: ModuleEnv.ModuleRole = .user,
    /// All modules in this package
    modules: std.ArrayList(ModuleState),
    /// Module name -> module ID lookup
    module_names: std.StringHashMap(ModuleId),
    /// Public package name -> exact source module and optional nested type.
    public_module_targets: std.StringHashMap(PublicModuleTarget),
    /// Pointers into the immutable map above, sorted by logical source module.
    /// Built once when public-module registration closes.
    public_module_targets_by_source: []*PublicModuleTarget,
    /// Whether the package header's complete public module map was registered.
    public_modules_ready: bool,
    /// Directory entries beneath the package root, cached with their exact spelling.
    source_entries: ?[]CoreCtx.FileEntry,
    /// Canonical source path -> logical module path, for physical-alias rejection.
    physical_module_paths: std.StringHashMap([]const u8),
    /// Number of modules that have not reached a terminal outcome.
    remaining_modules: usize,
    /// Root module ID (the module that starts the build)
    root_module_id: ?ModuleId,
    /// Package shorthands (alias -> target package name)
    shorthands: std.StringHashMap([]const u8),

    pub fn init(_: Allocator, name: []const u8, root_dir: []const u8, url: ?package_source.UrlSource) PackageState {
        return .{
            .name = name,
            .root_dir = root_dir,
            .root_file = null,
            .url = url,
            .modules = std.ArrayList(ModuleState).empty,
            .module_names = std.StringHashMap(ModuleId).init(thread_safe_allocator),
            .public_module_targets = std.StringHashMap(PublicModuleTarget).init(thread_safe_allocator),
            .public_module_targets_by_source = &.{},
            .public_modules_ready = false,
            .source_entries = null,
            .physical_module_paths = std.StringHashMap([]const u8).init(thread_safe_allocator),
            .remaining_modules = 0,
            .root_module_id = null,
            .shorthands = std.StringHashMap([]const u8).init(thread_safe_allocator),
        };
    }

    pub fn deinit(self: *PackageState, gpa: Allocator) void {
        if (self.canonical_source_root) |root| switch (root) {
            .path => |path| gpa.free(path),
            .unavailable => {},
        };
        var outcome_it = self.import_source_outcomes.keyIterator();
        while (outcome_it.next()) |key| {
            gpa.free(key.logical_name);
            gpa.free(key.path);
        }
        self.import_source_outcomes.deinit(gpa);
        self.missing_import_sources.deinit(gpa);
        if (comptime trace_build) {
            std.debug.print("[PKG DEINIT] {s}: deiniting {} modules\n", .{ self.name, self.modules.items.len });
        }
        for (self.modules.items, 0..) |*mod, i| {
            if (comptime trace_build) {
                std.debug.print("[PKG DEINIT] {s}: deinit module {} ({s})\n", .{ self.name, i, mod.name });
            }
            mod.deinit(gpa);
        }
        self.modules.deinit(gpa);
        if (comptime trace_build) {
            std.debug.print("[PKG DEINIT] {s}: modules done, deiniting names\n", .{self.name});
        }
        self.module_names.deinit();

        var public_it = self.public_module_targets.iterator();
        while (public_it.next()) |entry| {
            gpa.free(entry.key_ptr.*);
            gpa.free(entry.value_ptr.source_target);
        }
        if (self.public_module_targets_by_source.len > 0) gpa.free(self.public_module_targets_by_source);
        self.public_module_targets.deinit();

        if (self.source_entries) |entries| {
            for (entries) |entry| gpa.free(entry.path);
            gpa.free(entries);
        }
        var physical_it = self.physical_module_paths.iterator();
        while (physical_it.next()) |entry| {
            gpa.free(entry.key_ptr.*);
            gpa.free(entry.value_ptr.*);
        }
        self.physical_module_paths.deinit();

        if (comptime trace_build) {
            std.debug.print("[PKG DEINIT] {s}: names done, deiniting shorthands\n", .{self.name});
        }
        var sh_it = self.shorthands.iterator();
        while (sh_it.next()) |entry| {
            gpa.free(entry.key_ptr.*);
            gpa.free(entry.value_ptr.*);
        }
        self.shorthands.deinit();

        if (comptime trace_build) {
            std.debug.print("[PKG DEINIT] {s}: freeing name and root_dir\n", .{self.name});
        }
        if (self.url) |*url| url.deinit(gpa);
        if (self.root_file) |root_file| gpa.free(root_file);
        gpa.free(self.name);
        gpa.free(self.root_dir);
        if (comptime trace_build) {
            std.debug.print("[PKG DEINIT] done\n", .{});
        }
    }

    pub fn setRootFile(self: *PackageState, gpa: Allocator, root_file: []const u8) Allocator.Error!void {
        const owned_root_file = try gpa.dupe(u8, root_file);
        if (self.root_file) |old_root_file| gpa.free(old_root_file);
        self.root_file = owned_root_file;
    }

    /// Ensure a module exists, creating it if necessary
    pub fn ensureModule(self: *PackageState, gpa: Allocator, name: []const u8, path: []const u8) Allocator.Error!ModuleId {
        if (self.module_names.get(name)) |id| {
            return id;
        }

        const id: ModuleId = @intCast(self.modules.items.len);
        const owned_name = try gpa.dupe(u8, name);
        errdefer gpa.free(owned_name);
        const owned_qualified_name = try std.fmt.allocPrint(gpa, "{s}.{s}", .{ self.name, name });
        errdefer gpa.free(owned_qualified_name);
        const owned_path = try gpa.dupe(u8, path);
        errdefer gpa.free(owned_path);

        try self.modules.append(gpa, ModuleState.init(owned_name, owned_qualified_name, owned_path, self.module_role));
        errdefer _ = self.modules.pop();
        try self.module_names.put(owned_name, id);

        return id;
    }

    /// Get module state by ID
    pub fn getModule(self: *PackageState, id: ModuleId) ?*ModuleState {
        if (id >= self.modules.items.len) return null;
        return &self.modules.items[id];
    }

    /// Get module ID by name
    pub fn getModuleId(self: *PackageState, name: []const u8) ?ModuleId {
        return self.module_names.get(name);
    }

    /// Resolve a package consumer's public name to its internal logical module.
    pub fn getPublicModuleId(self: *PackageState, name: []const u8) ?ModuleId {
        const target = self.public_module_targets.get(name) orelse return null;
        return self.module_names.get(target.logicalModule());
    }

    pub fn getPublicModuleTarget(self: *const PackageState, name: []const u8) ?PublicModuleTarget {
        return self.public_module_targets.get(name);
    }

    pub fn addPublicModule(
        self: *PackageState,
        gpa: Allocator,
        name: []const u8,
        target: []const u8,
        nested_type: ?[]const u8,
    ) Allocator.Error!void {
        if (self.public_modules_ready) {
            base.invariant("cannot add public module '{s}' after registration closed", .{name});
        }
        if (self.public_module_targets.contains(name)) return;
        const owned_name = try gpa.dupe(u8, name);
        errdefer gpa.free(owned_name);
        const owned_source_target = if (nested_type) |nested|
            try std.fmt.allocPrint(gpa, "{s}.{s}", .{ target, nested })
        else
            try gpa.dupe(u8, target);
        errdefer gpa.free(owned_source_target);
        try self.public_module_targets.put(owned_name, .{
            .source_target = owned_source_target,
            .logical_module_len = target.len,
            .selection = if (nested_type != null)
                .unresolved_nested_type
            else
                .whole_module,
        });
    }

    pub fn finishPublicModules(self: *PackageState, gpa: Allocator) Allocator.Error!void {
        if (self.public_modules_ready) {
            base.invariant("cannot close public module registration twice for package '{s}'", .{self.name});
        }
        const targets = try gpa.alloc(*PublicModuleTarget, self.public_module_targets.count());
        errdefer gpa.free(targets);

        var index: usize = 0;
        var target_it = self.public_module_targets.iterator();
        while (target_it.next()) |entry| : (index += 1) {
            targets[index] = entry.value_ptr;
        }
        std.mem.sort(*PublicModuleTarget, targets, {}, struct {
            fn lessThan(_: void, a: *PublicModuleTarget, b: *PublicModuleTarget) bool {
                return std.mem.order(u8, a.logicalModule(), b.logicalModule()) == .lt;
            }
        }.lessThan);

        self.public_module_targets_by_source = targets;
        self.public_modules_ready = true;
    }

    /// The public module `name`, once its interface is published. Its checked
    /// artifact is there once it is completely checked.
    fn getPublishedSemanticData(self: *PackageState, name: []const u8) ?compile_package.SemanticModuleData {
        const id = self.getPublicModuleId(name) orelse return null;
        const mod = &self.modules.items[id];
        if (!mod.interfacePublished()) return null;
        return mod.semanticData();
    }
};

/// Entry directories of the coordinator's caches, resolved from the cache
/// configuration once per coordinator. A null directory is one the
/// configuration names no location for: every store into it records a store
/// failure and every probe of it a miss.
const CacheEntryDirs = struct {
    checked: ?[]u8 = null,
    canonicalized: ?[]u8 = null,
    platform_pairing: ?[]u8 = null,

    fn resolve(allocator: Allocator, cache_manager: ?*CacheManager) Allocator.Error!CacheEntryDirs {
        const manager = cache_manager orelse return .{};
        if (!manager.config.enabled) return .{};
        var dirs: CacheEntryDirs = .{};
        errdefer dirs.deinit(allocator);
        dirs.checked = manager.config.getCheckedArtifactCacheDir(allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.NoHomeDirectory, error.RelativeXdgCacheHome => null,
        };
        dirs.canonicalized = manager.config.getCanonicalizedModuleCacheDir(allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.NoHomeDirectory, error.RelativeXdgCacheHome => null,
        };
        dirs.platform_pairing = manager.config.getPlatformPairingCacheDir(allocator) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.NoHomeDirectory, error.RelativeXdgCacheHome => null,
        };
        return dirs;
    }

    fn deinit(self: *CacheEntryDirs, allocator: Allocator) void {
        if (self.checked) |dir| allocator.free(dir);
        if (self.canonicalized) |dir| allocator.free(dir);
        if (self.platform_pairing) |dir| allocator.free(dir);
        self.* = .{};
    }
};

/// A reference to a module in a specific package. Package states live for
/// the coordinator's lifetime at stable addresses, so a reference reaches its
/// module without a package-name lookup.
pub const ModuleRef = struct {
    pkg: *PackageState,
    module_id: ModuleId,

    fn module(self: ModuleRef) *ModuleState {
        return self.pkg.getModule(self.module_id) orelse
            Coordinator.coordinatorInvariant("module reference named missing module {d} in package '{s}'", .{ self.module_id, self.pkg.name });
    }
};

/// A package-qualified import (`pf.Stdout`) a module registered, with the
/// module it resolved to when the import was discovered.
pub const ExternalImportEdge = struct {
    /// Owned import spelling.
    import_name: []const u8,
    /// Null when the qualifier or public name selects no module, which the
    /// import-resolution drain reports.
    target: ?ExternalImportTarget,
};

/// The module and public target an external import selects. Public targets
/// are immutable once their package's public module map is registered, which
/// precedes every external import of that package.
pub const ExternalImportTarget = struct {
    module: ModuleRef,
    public_target: *const PublicModuleTarget,
};

/// One module a compile-time evaluation finalizes.
const PreparedModuleEntry = struct {
    pkg: *PackageState,
    mod: *ModuleState,
};

/// Each import or platform requirement names an identity, not a particular
/// artifact's constant store. Point it at the last prepared artifact of that
/// identity and chain each artifact to its predecessor in package order.
/// Post-order then completes all their stores before any importer, without
/// expanding every incoming edge once per copy.
const PreparedModuleGraph = struct {
    entries: []const PreparedModuleEntry,
    by_key: *const std.AutoHashMap([32]u8, usize),
    previous: []const ?usize,

    fn orderModules(gpa: Allocator, entries: []const PreparedModuleEntry, order: []usize) Allocator.Error!void {
        var indices = std.AutoHashMap([32]u8, usize).init(gpa);
        defer indices.deinit();
        const previous = try gpa.alloc(?usize, entries.len);
        defer gpa.free(previous);
        for (entries, 0..) |entry, index| {
            const key = entry.mod.checkedArtifact().?.key.bytes;
            previous[index] = if (try indices.fetchPut(key, index)) |prior| prior.value else null;
        }
        try dependencyPostOrder(gpa, PreparedModuleGraph{ .entries = entries, .by_key = &indices, .previous = previous }, order);
    }

    fn nodeCount(self: PreparedModuleGraph) usize {
        return self.entries.len;
    }

    fn edgeCount(self: PreparedModuleGraph, node: usize) usize {
        const artifact = self.entries[node].mod.checkedArtifact().?;
        const dependencies = artifact.direct_import_module_keys.items().len + artifact.platform_required_bindings.bindings.items().len;
        return dependencies + @intFromBool(self.previous[node] != null);
    }

    fn edge(self: PreparedModuleGraph, node: usize, edge_index: usize) ?usize {
        const artifact = self.entries[node].mod.checkedArtifact().?;
        const imports = artifact.direct_import_module_keys.items();
        if (edge_index < imports.len) return self.by_key.get(imports[edge_index].bytes);
        const bindings = artifact.platform_required_bindings.bindings.items();
        const binding_index = edge_index - imports.len;
        if (binding_index < bindings.len) return self.by_key.get(bindings[binding_index].app_value.artifact.bytes);
        return self.previous[node];
    }
};

/// Fill `order` with every node of the acyclic `graph`, each after all of the
/// nodes its edges reach: a depth-first post-order that starts from the nodes
/// in index order and follows each node's edges in edge order. The pending
/// path lives on an explicit frame stack (design.md "Stack Safety").
fn dependencyPostOrder(gpa: Allocator, graph: anytype, order: []usize) Allocator.Error!void {
    const node_count = graph.nodeCount();
    std.debug.assert(order.len == node_count);
    const Visit = enum { unseen, visiting, complete };
    const visits = try gpa.alloc(Visit, node_count);
    defer gpa.free(visits);
    @memset(visits, .unseen);
    const Frame = struct { node: usize, next_edge: usize };
    var frames = std.ArrayList(Frame).empty;
    defer frames.deinit(gpa);
    var emitted: usize = 0;
    for (0..node_count) |start| {
        if (visits[start] == .complete) continue;
        visits[start] = .visiting;
        try frames.append(gpa, .{ .node = start, .next_edge = 0 });
        while (frames.items.len != 0) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.next_edge < graph.edgeCount(frame.node)) {
                const dependency = graph.edge(frame.node, frame.next_edge);
                frame.next_edge += 1;
                const target = dependency orelse continue;
                switch (visits[target]) {
                    .complete => {},
                    .visiting => Coordinator.coordinatorInvariant("prepared checked module dependency cycle", .{}),
                    .unseen => {
                        visits[target] = .visiting;
                        try frames.append(gpa, .{ .node = target, .next_edge = 0 });
                    },
                }
                continue;
            }
            order[emitted] = frame.node;
            emitted += 1;
            visits[frame.node] = .complete;
            frames.items.len -= 1;
        }
    }
    std.debug.assert(emitted == node_count);
}

const DependencyPostOrderTestGraph = struct {
    edges: []const []const ?usize,

    fn nodeCount(self: DependencyPostOrderTestGraph) usize {
        return self.edges.len;
    }

    fn edgeCount(self: DependencyPostOrderTestGraph, node: usize) usize {
        return self.edges[node].len;
    }

    fn edge(self: DependencyPostOrderTestGraph, node: usize, edge_index: usize) ?usize {
        return self.edges[node][edge_index];
    }
};

test "dependency post-order follows edges in order and emits each node after its dependencies" {
    const gpa = std.testing.allocator;
    // 0 -> [3, absent, 1], 1 -> [2, 3], 2 -> [], 3 -> [2], 4 -> [0], 5 -> []
    const edges = [_][]const ?usize{
        &.{ 3, null, 1 },
        &.{ 2, 3 },
        &.{},
        &.{2},
        &.{0},
        &.{},
    };
    var order: [edges.len]usize = undefined;
    try dependencyPostOrder(gpa, DependencyPostOrderTestGraph{ .edges = &edges }, &order);
    try std.testing.expectEqualSlices(usize, &.{ 2, 3, 1, 0, 4, 5 }, &order);
}

test "issue 13662: every artifact precedes importers and platform requirements of its identity" {
    const gpa = std.testing.allocator;
    // Both packages have Reader and Tables. A imports Reader (and an
    // already completed module X); B reaches Reader through a binding.
    const keys = "artbrt";
    const imports = [_][]const u8{ "xr", "t", "", "", "t", "" };
    var entries: [keys.len]PreparedModuleEntry = undefined;
    var modules: [keys.len]ModuleState = undefined;
    var artifacts: [keys.len]CheckedModuleArtifact = undefined;
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    for (keys, imports, &entries, &modules, &artifacts) |key, deps, *entry, *mod, *artifact| {
        artifact.key = .{ .bytes = @splat(key) };
        artifact.direct_import_module_keys = .{};
        artifact.platform_required_bindings = .{};
        for (deps) |dep| _ = try artifact.direct_import_module_keys.append(arena.allocator(), .{ .bytes = @splat(dep) });
        mod.semantic = .{ .module_env = undefined, .checked_artifact = artifact };
        entry.* = .{ .pkg = undefined, .mod = mod };
    }
    var binding: CheckedArtifact.PlatformRequiredBinding = undefined;
    binding.app_value.artifact = artifacts[1].key.digest();
    _ = try artifacts[3].platform_required_bindings.bindings.append(arena.allocator(), binding);

    var order: [keys.len]usize = undefined;
    try PreparedModuleGraph.orderModules(gpa, &entries, &order);
    try std.testing.expectEqualSlices(usize, &.{ 2, 5, 1, 4, 0, 3 }, &order);
    // Visit the platform binding before either reader has been reached.
    std.mem.swap(PreparedModuleEntry, &entries[0], &entries[3]);
    try PreparedModuleGraph.orderModules(gpa, &entries, &order);
    try std.testing.expectEqualSlices(usize, &.{ 2, 5, 1, 4, 0, 3 }, &order);
}

fn dependencyPostOrderOnSmallStack(edges: []const []const ?usize, order: []usize, result: *Allocator.Error!void) void {
    result.* = dependencyPostOrder(std.testing.allocator, DependencyPostOrderTestGraph{ .edges = edges }, order);
}

test "dependency post-order of a deep dependency chain runs on a small stack" {
    const gpa = std.testing.allocator;
    const depth = 200_000;
    const edge_storage = try gpa.alloc(?usize, depth);
    defer gpa.free(edge_storage);
    const edges = try gpa.alloc([]const ?usize, depth);
    defer gpa.free(edges);
    // Node i depends on node i + 1, so the walk from node 0 is `depth` deep.
    for (edges, 0..) |*node_edges, node| {
        if (node + 1 == depth) {
            node_edges.* = &.{};
        } else {
            edge_storage[node] = node + 1;
            node_edges.* = edge_storage[node .. node + 1];
        }
    }
    const order = try gpa.alloc(usize, depth);
    defer gpa.free(order);
    var result: Allocator.Error!void = {};
    const thread = try std.Thread.spawn(.{ .stack_size = 64 * 1024 }, dependencyPostOrderOnSmallStack, .{ edges, order, &result });
    thread.join();
    try result;
    for (order, 0..) |node, position| try std.testing.expectEqual(depth - 1 - position, node);
}

/// One post-check session's state on the coordinator
/// (`messages.PostCheckSession`).
/// One open post-check session: the tasks its owner submitted that no
/// thread has taken yet, and the completions delivered and not yet received.
/// A box outlives its sessions: a token for a task the owner ran itself can
/// still be in the worker channel when the session ends, and a worker
/// finding the box's queue empty just moves on.
const SessionBox = struct {
    tasks: Channel(post_check_executor.Task),
    completions: Channel(post_check_executor.Completion),
    /// The work the session's owner was doing when it began, if it recorded
    /// any, for the crash context of the threads running its tasks.
    frame: ?base.ice_context.Frame = null,
    /// The coordinator to wake when a worker finishes one of the session's
    /// tasks (`Coordinator.wakeFrontendLoop`): set for the module-object
    /// scheduler's session, whose completions the frontend loop takes.
    wakes: ?*Coordinator = null,

    fn deinit(self: *SessionBox) void {
        self.tasks.deinit();
        self.completions.deinit();
    }
};

/// How deep sessions nest on one thread: a thread waiting in a session runs
/// that session's tasks itself, and such a task may wait in a session of its
/// own. Every depth has a lane of its own, so a task never shares lane state
/// or scratch with the task waiting under it.
const max_lane_depth = 4;

/// A thread's lanes, one per session nesting depth, each created when first
/// used.
const ThreadLanes = struct {
    backing: Allocator,
    /// The thread's index: a worker's id, or the worker count for the
    /// coordinating thread.
    index: usize,
    /// Whether these are a worker thread's lanes, which outlive every
    /// session the worker serves; the coordinating thread's belong to one
    /// coordinator, and another coordinator on that thread replaces them.
    worker: bool,
    depth: usize = 0,
    allocs: [max_lane_depth]?WorkerAllocators = .{ null, null, null, null },

    fn init(backing: Allocator, index: usize, worker: bool) ThreadLanes {
        return .{ .backing = backing, .index = index, .worker = worker };
    }

    fn deinit(self: *ThreadLanes) void {
        for (&self.allocs) |*slot| if (slot.*) |*allocs| {
            allocs.deinit();
            slot.* = null;
        };
    }

    fn at(self: *ThreadLanes, depth: usize) *WorkerAllocators {
        if (self.allocs[depth] == null) self.allocs[depth] = WorkerAllocators.init(self.backing);
        return &self.allocs[depth].?;
    }

    fn laneId(self: *const ThreadLanes, depth: usize) usize {
        return self.index * max_lane_depth + depth;
    }
};

/// The lanes of the thread running this code, once it has any: workers set
/// theirs when they start, the coordinating thread when it first uses the
/// executor.
threadlocal var thread_lanes: ?*ThreadLanes = null;

/// Whether this thread is a worker, whose results reach the coordinator
/// through its result channel. A task run on the coordinating thread hands
/// its early results to `Coordinator.inline_early_results` instead.
threadlocal var delivers_through_result_channel: bool = false;

/// The lowering of the module objects compile-time evaluation links against.
pub const BoxyObjectLowering = struct {
    target: roc_target.RocTarget,
    config: lir.CheckedPipeline.TargetConfig,
    opt: []const u8,
    inline_expects: bool,
    /// The export interface table the units record their exports in, when
    /// the build's link lowers its root unit against the same table; the
    /// scheduler owns one otherwise.
    interfaces: ?*eval.CompileTimeFinalization.ExportInterfaces = null,
    /// Whether the build's link reads every unit's object, so a unit the
    /// link needs is built as soon as its module is checked.
    links: bool = false,
    /// Whether that link composes the units' pieces (rather than placing
    /// their unit images with a fast dev link), so the units decode them.
    link_reads_pieces: bool = false,
    /// The unit entries the compiler carries in its binary.
    embedded: boxy_unit.EmbeddedUnits = .none,
};

/// The module objects of a `.boxy` compilation, each restored from the
/// per-module cache or compiled whole and filed there as soon as the module
/// can have one (design.md "Caching Under `.boxy`"). A module can have an
/// object once every compile-time root of its own is complete: the object
/// restores their stored values, which the other objects of a link read
/// through it. Its unit lowers once the units of its dependencies are done
/// (`Coordinator.unitDependencyKeys`: its imports, and every module its
/// lowering sees outside its import closure), since its calls compile
/// against their export interfaces. The units run on the post-check
/// executor in their own session, alongside checking, the compile-time
/// evaluations, and one another; a module's evaluation waits only for the
/// objects of its dependency closure, and `roc build` links the objects
/// this compilation built or restored without restoring them again.
const BoxyObjects = struct {
    coordinator: *Coordinator,
    lowering: BoxyObjectLowering,
    /// The cache the units are restored from and filed in; null under
    /// `--no-cache`, where they serve only this compilation.
    manager: ?*CacheManager,
    digests: boxy_interface.Digests,
    interfaces: *eval.CompileTimeFinalization.ExportInterfaces,
    owned_interfaces: ?eval.CompileTimeFinalization.ExportInterfaces,
    arena: std.heap.ArenaAllocator = .init(std.heap.page_allocator),
    /// Each module whose object is known, by checked key.
    records: std.AutoHashMapUnmanaged([32]u8, Record) = .empty,
    /// The units offered and not yet known, by module.
    units: std.AutoHashMapUnmanaged([32]u8, *UnitTask) = .empty,
    /// The units waiting for each module's object: its dependents among the
    /// units whose dependencies are not all known. Keep the checked artifact,
    /// not its task: another dependency may rule the task out before this one
    /// settles.
    waiting: std.AutoHashMapUnmanaged([32]u8, std.ArrayList(*const Artifact)) = .empty,
    /// Units whose dependencies are all known, not submitted yet.
    ready: std.ArrayList(*UnitTask) = .empty,
    /// The compile-time programs the evaluation asked to build, not
    /// submitted yet (`BoxyObjectSource.submit`).
    programs: std.ArrayList(post_check_executor.Task) = .empty,
    /// The programs submitted and not yet finished, by task id.
    program_ids: std.AutoHashMapUnmanaged(usize, void) = .empty,
    /// The programs finished and not yet taken by the evaluation.
    program_completions: std.ArrayList(post_check_executor.Completion) = .empty,
    /// Modules declaring hosted functions, offered while no checked platform
    /// module bound them. They are offered again when one is checked.
    unbound_hosted: std.ArrayList(*const Artifact) = .empty,
    /// Settled program inputs for this naming epoch (`closureKnown`).
    closures_known: std.AutoHashMapUnmanaged([32]u8, enum { objects, shared }) = .empty,
    /// Each module's dependencies (`Coordinator.unitDependencyKeys`), a
    /// function of its checked module and its imports', owned by `arena`.
    dependencies: std.AutoHashMapUnmanaged([32]u8, []const [32]u8) = .empty,
    /// Completed immutable import closures, owned by `arena` for this naming epoch.
    object_sets: std.AutoHashMapUnmanaged([32]u8, eval.CompileTimeFinalization.BoxyObjectSet) = .empty,
    /// The pieces of every object recorded with its pieces, kept for the
    /// compilation.
    owned_pieces: std.ArrayList(*backend.dev.UnitPieces.Pieces) = .empty,
    /// The pieces of the latest object recorded for each module, by module
    /// key, when it was recorded with them.
    pieces: std.AutoHashMapUnmanaged([32]u8, *backend.dev.UnitPieces.Pieces) = .empty,
    /// The unit image of the latest object recorded for each module, for a
    /// target that `boxy_unit.producesImage`, by module key.
    images: std.AutoHashMapUnmanaged([32]u8, boxy_unit.Image) = .empty,
    /// Images of objects a later record of their module replaced: loaded
    /// code may still name symbols in them, so they are kept for the
    /// compilation too.
    replaced_images: std.ArrayList(boxy_unit.Image) = .empty,
    session: post_check_executor.Session,
    first_error: ?Error = null,
    /// Whether a task finished since `progress` last reported, whichever
    /// call took its completion. A finished task can make a program waiting
    /// on the evaluation's loop runnable, with nothing left in flight.
    finished_since_progress: bool = false,
    /// Whether `settleNames` ran.
    names_settled: bool = false,
    /// Whether `settleNames` started over under the link's names.
    names_restarted: bool = false,

    const Object = eval.CompileTimeFinalization.BoxyObject;
    const Artifact = CheckedArtifact.CheckedModuleArtifact;
    const Error = eval.CompileTimeFinalization.FinalizeError;

    /// A module's object, once known: null for a module with none of its
    /// own.
    const Record = struct {
        object: ?Object,
        /// The object's key in the per-module cache.
        key: boxy_object_cache.Key = undefined,
        /// Whether the object was restored from the cache rather than built.
        restored: bool = false,
    };

    fn init(coordinator: *Coordinator, lowering: BoxyObjectLowering, manager: ?*CacheManager) Error!BoxyObjects {
        // The module objects are built during compile-time evaluation, so
        // their lowering, code generation, and cache writes count toward it.
        var unit_lowering = lowering;
        unit_lowering.config.timing = &coordinator.ctfe_timing.lowering;
        var self: BoxyObjects = .{
            .coordinator = coordinator,
            .lowering = unit_lowering,
            .manager = manager,
            .digests = .{ .gpa = coordinator.gpa, .io = coordinator.roc_ctx.std_io, .names = .{}, .embedded = lowering.embedded },
            .interfaces = undefined,
            .owned_interfaces = if (lowering.interfaces == null) .init(coordinator.gpa, coordinator.roc_ctx.std_io) else null,
            .session = try coordinator.postCheckExecutor().begin(),
        };
        self.interfaces = lowering.interfaces orelse &self.owned_interfaces.?;
        return self;
    }

    /// Point the borrowed table at this scheduler's own, once it has its
    /// final address.
    fn bindOwnedInterfaces(self: *BoxyObjects) void {
        if (self.owned_interfaces) |*owned| self.interfaces = owned;
    }

    fn deinit(self: *BoxyObjects) void {
        const gpa = self.coordinator.gpa;
        // A session that still has tasks out is torn down with the
        // coordinator, whose workers have stopped.
        if (self.session.outstanding == 0) self.session.end();
        var units = self.units.valueIterator();
        while (units.next()) |task| task.*.destroy(gpa);
        self.units.deinit(gpa);
        var lists = self.waiting.valueIterator();
        while (lists.next()) |list| list.deinit(gpa);
        self.waiting.deinit(gpa);
        self.ready.deinit(gpa);
        self.programs.deinit(gpa);
        self.program_ids.deinit(gpa);
        self.program_completions.deinit(gpa);
        self.unbound_hosted.deinit(gpa);
        self.closures_known.deinit(gpa);
        self.dependencies.deinit(gpa);
        self.object_sets.deinit(gpa);
        for (self.owned_pieces.items) |pieces| {
            pieces.deinit();
            gpa.destroy(pieces);
        }
        self.owned_pieces.deinit(gpa);
        self.pieces.deinit(gpa);
        var images = self.images.valueIterator();
        while (images.next()) |image| image.deinit(gpa);
        self.images.deinit(gpa);
        for (self.replaced_images.items) |image| image.deinit(gpa);
        self.replaced_images.deinit(gpa);
        self.records.deinit(gpa);
        if (self.owned_interfaces) |*owned| owned.deinit();
        self.digests.deinit();
        self.arena.deinit();
    }

    fn source(self: *BoxyObjects) eval.CompileTimeFinalization.BoxyObjectSource {
        return .{
            .context = self,
            .ready = objectsReady,
            .objects = objectSet,
            .completed = moduleCompleted,
            .submit = submitProgram,
            .takeCompletion = takeProgramCompletion,
            .abort = abortPrograms,
            .progress = progress,
            .interfaces = self.interfaces,
            .names = &self.digests.names,
            .target = self.lowering.config,
        };
    }

    /// `artifact`'s object with the cache key `key`, when this compilation
    /// built or restored it.
    pub fn objectWithKey(self: *const BoxyObjects, artifact: *const Artifact, key: boxy_object_cache.Key) ?Record {
        const known = self.records.get(artifact.key.bytes) orelse return null;
        if (known.object == null or !std.mem.eql(u8, &known.key.bytes, &key.bytes)) return null;
        return known;
    }

    /// The unit image of `artifact`'s recorded object, for a target that
    /// `boxy_unit.producesImage`.
    pub fn imageOf(self: *const BoxyObjects, artifact: *const Artifact) ?boxy_unit.Image {
        return self.images.get(artifact.key.bytes);
    }

    /// The pieces of `artifact`'s recorded object, when it was recorded
    /// with them (`BoxyObjectLowering.link_reads_pieces`, or a host that
    /// loads pieces).
    pub fn piecesOf(self: *const BoxyObjects, artifact: *const Artifact) ?*const backend.dev.UnitPieces.Pieces {
        return self.pieces.get(artifact.key.bytes);
    }

    /// Whether the program evaluating `module`'s roots can choose between
    /// linking its imports' objects and shared lowering.
    fn objectsReady(context: *anyopaque, module: *const Artifact) Error!bool {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        if (self.first_error) |err| return err;
        if (self.closures_known.contains(module.key.bytes)) return true;
        try self.offerClosure(module);
        const known = try self.closureKnown(module);
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: objects for {s}: {s}, {d} known, {d} units in progress, {d} ready\n", .{ module.moduleEnvConst().module_name, if (known) "ready" else "waiting", self.records.count(), self.units.count(), self.ready.items.len });
        return known;
    }

    /// The objects of `module`'s dependency closure
    /// (`Coordinator.unitDependencyKeys`), dependencies first, for the
    /// compile-time program evaluating `module`'s roots, once `objectsReady`
    /// found them known.
    fn objectSet(context: *anyopaque, module: *const Artifact) Error!?eval.CompileTimeFinalization.BoxyObjectSet {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        if (self.closures_known.get(module.key.bytes).? == .shared) return null;
        if (self.object_sets.get(module.key.bytes)) |known| return known;
        var ordered = std.ArrayList(Object).empty;
        var visited = std.AutoHashMapUnmanaged([32]u8, *const Artifact).empty;
        defer visited.deinit(self.coordinator.gpa);
        const builtin_artifact = &self.coordinator.builtin_modules.checked_artifact;
        if (!try self.visit(builtin_artifact, &visited, &ordered)) return null;
        const dependency_keys = try self.dependenciesOf(module);
        for (dependency_keys) |key| {
            const imported = self.coordinator.checkedArtifactByKey(.{ .bytes = key }) orelse return null;
            if (!try self.visit(imported, &visited, &ordered)) return null;
        }
        const result = eval.CompileTimeFinalization.BoxyObjectSet{
            .objects = ordered.items,
            .views = try self.withEveryObjectsModule(try self.viewsOf(module), visited),
        };
        try self.object_sets.put(self.coordinator.gpa, module.key.bytes, result);
        return result;
    }

    /// `module`'s roots are complete: its object can be built, and its
    /// importers' evaluations may need it.
    fn moduleCompleted(context: *anyopaque, module: *const Artifact) Error!void {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        if (self.waiting.contains(module.key.bytes) or self.linkNeeds(module)) try self.offer(module);
    }

    fn viewsOf(self: *BoxyObjects, module: *const Artifact) Allocator.Error![]const CheckedArtifact.ImportedModuleView {
        const views = try self.coordinator.collectImportedArtifactViews(self.coordinator.gpa, module);
        defer self.coordinator.gpa.free(views);
        return try self.arena.allocator().dupe(CheckedArtifact.ImportedModuleView, views);
    }

    /// `views`, and a view of every module whose object runs: a failure in
    /// that object's code is reported against its module, which a private
    /// import of an import leaves out of `views`.
    fn withEveryObjectsModule(self: *BoxyObjects, views: []const CheckedArtifact.ImportedModuleView, visited: std.AutoHashMapUnmanaged([32]u8, *const Artifact)) Error![]const CheckedArtifact.ImportedModuleView {
        const arena = self.arena.allocator();
        var all = std.ArrayList(CheckedArtifact.ImportedModuleView).empty;
        try all.appendSlice(arena, views);
        var present = std.AutoHashMapUnmanaged([32]u8, void).empty;
        defer present.deinit(self.coordinator.gpa);
        for (views) |view| try present.put(self.coordinator.gpa, view.key.bytes, {});
        var artifacts = visited.valueIterator();
        while (artifacts.next()) |artifact| {
            if (!present.contains(artifact.*.key.bytes)) try all.append(arena, CheckedArtifact.importedView(artifact.*));
        }
        return all.items;
    }

    /// Append the known objects of `artifact` and its dependencies
    /// (`Coordinator.unitDependencyKeys`) to `ordered`, dependencies first.
    /// False when one has no object of its own.
    fn visit(self: *BoxyObjects, artifact: *const Artifact, visited: *std.AutoHashMapUnmanaged([32]u8, *const Artifact), ordered: *std.ArrayList(Object)) Error!bool {
        const gpa = self.coordinator.gpa;
        const entry = try visited.getOrPut(gpa, artifact.key.bytes);
        if (entry.found_existing) return true;
        entry.value_ptr.* = artifact;
        const known = self.records.get(artifact.key.bytes) orelse Coordinator.coordinatorInvariant("a compile-time program's import closure was not known when its objects were gathered", .{});
        const object = known.object orelse return false;
        const dependency_keys = try self.dependenciesOf(artifact);
        for (dependency_keys) |key| {
            const imported = self.coordinator.checkedArtifactByKey(.{ .bytes = key }) orelse return false;
            if (!try self.visit(imported, visited, ordered)) return false;
        }
        try ordered.append(self.arena.allocator(), object);
        return true;
    }

    const Availability = enum { pending, available, unavailable };

    fn availability(self: *const BoxyObjects, key: [32]u8) Availability {
        const known = self.records.getPtr(key) orelse return .pending;
        return if (known.object != null) .available else .unavailable;
    }

    /// A standalone object implies its dependencies have objects too. Only
    /// the module's own dependencies (`Coordinator.unitDependencyKeys`,
    /// with Builtin) need checking. One negative record selects shared
    /// lowering even if another input is still pending.
    fn closureKnown(self: *BoxyObjects, module: *const Artifact) Allocator.Error!bool {
        var inputs = self.availability(self.coordinator.builtin_modules.checked_artifact.key.bytes);
        const dependency_keys = try self.dependenciesOf(module);
        for (dependency_keys) |key| {
            if (inputs == .unavailable) break;
            switch (self.availability(key)) {
                .available => {},
                .pending => inputs = .pending,
                .unavailable => inputs = .unavailable,
            }
        }
        try self.closures_known.put(self.coordinator.gpa, module.key.bytes, switch (inputs) {
            .available => .objects,
            .unavailable => .shared,
            .pending => return false,
        });
        return true;
    }

    /// The module whose hosted section binds `artifact`'s hosted functions.
    fn platformOf(self: *BoxyObjects, artifact: *const Artifact) ?CheckedArtifact.ImportedModuleView {
        if (artifact.hosted_procs.procs.items().len == 0) return null;
        var packages = self.coordinator.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*mod| {
                const candidate = mod.checkedArtifact() orelse continue;
                if (candidate.module_identity.kind == .platform) return CheckedArtifact.importedView(candidate);
            }
        }
        return null;
    }

    /// Everything a unit's build reads, gathered on the coordinating thread
    /// so the build itself touches no state another build shares.
    const Prepared = struct {
        unit: boxy_unit.Unit,

        fn deinit(self: Prepared, gpa: Allocator) void {
            gpa.free(self.unit.views);
        }

        fn build(self: Prepared) Error!boxy_unit.Built {
            if (comptime eval.CompileTimeFinalization.compilerHostMustUseInterpreterForCtfe()) {
                Coordinator.coordinatorInvariant("a host that interprets compile-time evaluation built a Boxy object", .{});
            }
            return boxy_unit.restoreOrBuild(self.unit) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                else => Coordinator.coordinatorInvariant("a module's object failed to compile for compile-time evaluation: {s}", .{@errorName(err)}),
            };
        }
    };

    /// Whether `artifact` can have an object: never (a platform module with
    /// requirements is lowered at its app's types), not yet (a root of its
    /// own still to evaluate, or hosted functions no checked platform module
    /// binds while checking continues), or now.
    fn eligibility(self: *BoxyObjects, artifact: *const Artifact) enum { never, later, now } {
        if (artifact.platform_type_inputs.requirements.items().len != 0) return .never;
        if (Coordinator.unevaluatedRequestCount(artifact, .boxy) != 0) return .later;
        if (artifact.hosted_procs.procs.items().len != 0 and self.coordinator.hostedPlanFor(artifact) == null and self.platformOf(artifact) == null) {
            return if (self.coordinator.frontend_complete) .never else .later;
        }
        return .now;
    }

    /// `artifact`'s unit, which `eligibility` admitted.
    fn prepare(self: *BoxyObjects, artifact: *const Artifact) Error!Prepared {
        const gpa = self.coordinator.gpa;
        const bindings = try self.coordinator.libraryHostedBindings(artifact, self.arena.allocator());
        const views = try self.coordinator.collectImportedArtifactViews(gpa, artifact);
        errdefer gpa.free(views);
        var config = self.lowering.config;
        config.boxy_unit = .{ .imports = self.interfaces, .root = false, .names = &self.digests.names, .hosted_bindings = bindings };
        // The unit's ARC and code generation run their waves on the same
        // pool, whichever thread runs the unit.
        config.post_check_executor = self.coordinator.postCheckExecutor();
        config.checked_module_state = if (artifact.evaluation_state == .finalized) .complete else .checking_finalization;
        // Compile-time evaluation loads what this host loads
        // (`boxy_object_code`); a link that composes pieces reads them too.
        const want_pieces = eval.CompileTimeFinalization.boxy_object_code == .pieces or self.lowering.link_reads_pieces;
        return .{ .unit = .{
            .gpa = gpa,
            .artifact = artifact,
            .views = views,
            .target = self.lowering.target,
            .config = config,
            .interfaces = self.interfaces,
            .cache_manager = self.manager,
            .key = undefined,
            .want_pieces = want_pieces,
            .want_image = eval.CompileTimeFinalization.boxy_object_code == .image,
            .embedded = self.lowering.embedded,
        } };
    }

    /// Admit `prepared`'s unit and its import closure to the digests, on
    /// the coordinating thread, before the unit's task keys it from them.
    fn admitUnit(self: *BoxyObjects, prepared: *const Prepared) Error!void {
        try self.addToDigests(&self.coordinator.builtin_modules.checked_artifact);
        try self.addToDigests(prepared.unit.artifact);
    }

    /// Key `prepared`'s unit, on the lane running it. A key reads what the
    /// unit's imports recorded, which they had by the time the unit was
    /// ready, and the unit's own part of its digests, hashed here.
    fn keyUnit(self: *BoxyObjects, prepared: *Prepared) Error!void {
        const CtfeTiming = eval.CompileTimeFinalization.Timing;
        const started = CtfeTiming.startStep(&self.coordinator.ctfe_timing);
        const unit = &prepared.unit;
        try self.digests.ensurePrepared(unit.artifact);
        unit.key = try boxy_unit.libraryKey(self.coordinator.gpa, &self.digests, unit.artifact, unit.config.boxy_unit.?.hosted_bindings, self.lowering.opt, self.lowering.inline_expects, self.lowering.target, false, false);
        if (CtfeTiming.detailOf(&self.coordinator.ctfe_timing)) |timing| {
            const elapsed: u64 = @intCast(@max(0, CtfeTiming.startStep(timing) - started));
            timing.steps_ns[@backingInt(CtfeTiming.Step.unit_keys)].add(elapsed);
            unit.key_ns = elapsed;
        }
    }

    /// Give the digests `artifact` and its import closure, which checking
    /// finished before anything keys them.
    fn addToDigests(self: *BoxyObjects, artifact: *const Artifact) Error!void {
        if (!try self.digests.add(artifact)) return;
        for (artifact.direct_import_module_keys.items()) |key| {
            const imported = self.coordinator.checkedArtifactByKey(key.digest()) orelse continue;
            try self.addToDigests(imported);
        }
    }

    /// Keep `built` as `artifact`'s object, in the arena.
    fn record(self: *BoxyObjects, artifact: *const Artifact, built: boxy_unit.Built) Error!Object {
        const gpa = self.coordinator.gpa;
        const arena = self.arena.allocator();
        // A host whose units carry images loads them; every other host
        // composes the pieces (`boxy_object_code`).
        std.debug.assert(boxy_unit.producesImage(self.lowering.target) == (eval.CompileTimeFinalization.boxy_object_code == .image));
        // The image and the pieces become the compilation's once stored;
        // until then a failure releases them with the rest of `built`.
        var code_stored = false;
        errdefer if (!code_stored) {
            if (built.image) |image| image.deinit(gpa);
            if (built.pieces) |pieces| {
                pieces.deinit();
                gpa.destroy(pieces);
            }
        };
        defer built.deinitKeepingCode(gpa);
        try self.owned_pieces.ensureUnusedCapacity(gpa, 1);
        try self.replaced_images.ensureUnusedCapacity(gpa, 1);
        try self.pieces.ensureUnusedCapacity(gpa, 1);
        try self.images.ensureUnusedCapacity(gpa, 1);
        const code: @FieldType(Object, "code") = switch (eval.CompileTimeFinalization.boxy_object_code) {
            .image => image: {
                const image = built.image orelse Coordinator.coordinatorInvariant("a compile-time evaluation unit was built without its image", .{});
                break :image .{ .image = .{ .bytes = image.bytes, .code_locations = image.code_locations, .function_metadata = image.function_metadata } };
            },
            .pieces => .{ .pieces = built.pieces orelse Coordinator.coordinatorInvariant("a compile-time evaluation unit was built without its pieces", .{}) },
        };
        try self.digests.recordExportsDigest(artifact, built.exports_digest);
        const symbols = try arena.alloc([]const u8, built.hosted_symbols.len);
        for (built.hosted_symbols, symbols) |symbol, *copy| copy.* = try arena.dupe(u8, symbol);
        code_stored = true;
        if (built.image) |image| {
            const entry = self.images.getOrPutAssumeCapacity(artifact.key.bytes);
            if (entry.found_existing) self.replaced_images.appendAssumeCapacity(entry.value_ptr.*);
            entry.value_ptr.* = image;
        }
        if (built.pieces) |pieces| {
            self.owned_pieces.appendAssumeCapacity(pieces);
            self.pieces.putAssumeCapacity(artifact.key.bytes, pieces);
        }
        return .{ .module = artifact.key.bytes, .code = code, .hosted_symbols = symbols };
    }

    /// One unit's build as a post-check task.
    const UnitTask = struct {
        objects: *BoxyObjects,
        artifact: *const Artifact,
        prepared: Prepared,
        /// The dependencies whose objects are not known yet.
        remaining: u32,
        outcome: union(enum) { pending, failed: Error, done: boxy_unit.Built } = .pending,
        /// Under detailed timing, when the unit was offered and when its
        /// last import's object became known.
        offered_ns: i64 = 0,
        ready_ns: i64 = 0,

        fn run(context: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
            const self: *UnitTask = @ptrCast(@alignCast(context));
            if (lir.CheckedPipeline.Timing.detailOf(self.prepared.unit.config.timing)) |timing| {
                const started = lir.CheckedPipeline.Timing.startDetail(timing);
                self.prepared.unit.import_wait_ns = @intCast(@max(0, self.ready_ns - self.offered_ns));
                self.prepared.unit.queue_wait_ns = @intCast(@max(0, started - self.ready_ns));
            }
            self.outcome = if (self.keyAndBuild()) |built| .{ .done = built } else |err| .{ .failed = err };
            return null;
        }

        fn markReady(self: *UnitTask) void {
            self.ready_ns = lir.CheckedPipeline.Timing.startDetail(self.prepared.unit.config.timing);
        }

        fn keyAndBuild(self: *UnitTask) Error!boxy_unit.Built {
            try self.objects.keyUnit(&self.prepared);
            return try self.prepared.build();
        }

        fn destroy(self: *UnitTask, gpa: Allocator) void {
            switch (self.outcome) {
                .pending, .failed => {},
                .done => |built| built.deinit(gpa),
            }
            self.prepared.deinit(gpa);
            gpa.destroy(self);
        }
    };

    /// Build `artifact`'s object once its dependencies' are known
    /// (`Coordinator.unitDependencyKeys`), if it can have one now. A module
    /// that cannot have one yet is offered again when it can; one that never
    /// can is known to have none.
    fn offer(self: *BoxyObjects, artifact: *const Artifact) Error!void {
        const gpa = self.coordinator.gpa;
        if (self.records.contains(artifact.key.bytes) or self.units.contains(artifact.key.bytes)) return;
        const eligible = self.eligibility(artifact);
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: offer {s}: {s}\n", .{ artifact.moduleEnvConst().module_name, @tagName(eligible) });
        switch (eligible) {
            .never => return self.noObject(artifact),
            .later => {
                if (artifact.hosted_procs.procs.items().len != 0) try self.unbound_hosted.append(gpa, artifact);
                return;
            },
            .now => {},
        }
        const offered_ns = lir.CheckedPipeline.Timing.startDetail(self.lowering.config.timing);
        var remaining: u32 = 0;
        const dependency_keys = try self.dependenciesOf(artifact);
        for (dependency_keys) |key| {
            const imported = self.checkedDependency(key);
            try self.offer(imported);
            switch (self.availability(key)) {
                .available => continue,
                .unavailable => return self.noObject(artifact),
                .pending => {},
            }
            const waiting = try self.waiting.getOrPut(gpa, key);
            if (!waiting.found_existing) waiting.value_ptr.* = .empty;
            try waiting.value_ptr.append(gpa, artifact);
            remaining += 1;
        }
        // A recursive offer may have settled a previously registered import.
        if (remaining != 0 and self.records.contains(artifact.key.bytes)) return;
        const task = try gpa.create(UnitTask);
        {
            errdefer gpa.destroy(task);
            task.* = .{ .objects = self, .artifact = artifact, .prepared = try self.prepare(artifact), .remaining = remaining, .offered_ns = offered_ns };
            errdefer task.prepared.deinit(gpa);
            try self.units.put(gpa, artifact.key.bytes, task);
        }
        if (task.remaining == 0) {
            task.markReady();
            try self.ready.append(gpa, task);
        }
        try self.submitReady();
    }

    /// Offer the dependency closure of `module`, which the compile-time
    /// program evaluating its roots runs against.
    fn offerClosure(self: *BoxyObjects, module: *const Artifact) Error!void {
        try self.offer(&self.coordinator.builtin_modules.checked_artifact);
        const dependency_keys = try self.dependenciesOf(module);
        for (dependency_keys) |key| {
            try self.offer(self.checkedDependency(key));
        }
    }

    /// `artifact`'s dependencies (`Coordinator.unitDependencyKeys`),
    /// computed once.
    fn dependenciesOf(self: *BoxyObjects, artifact: *const Artifact) Allocator.Error![]const [32]u8 {
        if (self.dependencies.get(artifact.key.bytes)) |known| return known;
        const gpa = self.coordinator.gpa;
        const keys = try self.coordinator.unitDependencyKeys(gpa, artifact);
        defer gpa.free(keys);
        try self.dependencies.ensureUnusedCapacity(gpa, 1);
        const kept = try self.arena.allocator().dupe([32]u8, keys);
        self.dependencies.putAssumeCapacity(artifact.key.bytes, kept);
        return kept;
    }

    fn checkedDependency(self: *BoxyObjects, key: [32]u8) *const Artifact {
        return self.coordinator.checkedArtifactByKey(.{ .bytes = key }) orelse Coordinator.coordinatorInvariant("a Boxy unit references an unpublished checked module", .{});
    }

    /// Whether this compilation links `artifact`'s object as the scheduler
    /// builds it. A run links nothing, and a build of another target links
    /// objects of its own.
    fn linkNeeds(self: *const BoxyObjects, artifact: *const Artifact) bool {
        return self.lowering.links and self.coordinator.rootSees(artifact);
    }

    /// Fix the link's module names now that checking has named every module
    /// of it. Units started during checking name each module by what the
    /// module alone says; when two modules turn out to share that name, those
    /// units named workers the link cannot tell apart, so everything starts
    /// over under the link's names. A cache entry of the old names stays
    /// valid under its own key.
    fn settleNames(self: *BoxyObjects) Error!void {
        if (self.names_settled) return;
        self.names_settled = true;
        var settled = try self.coordinator.boxyLinkDigests();
        errdefer settled.deinit();
        if (settled.names.content_named.count() == 0) {
            settled.deinit();
            return;
        }
        try self.waitUntil({}, nothingRunning);
        self.names_restarted = true;
        if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: restarting under the link's names: {d} modules share a name, {d} objects and {d} units discarded\n", .{ settled.names.content_named.count(), self.records.count(), self.units.count() });
        const gpa = self.coordinator.gpa;
        self.digests.deinit();
        self.digests = settled;
        var units = self.units.valueIterator();
        while (units.next()) |task| task.*.destroy(gpa);
        self.units.clearRetainingCapacity();
        var lists = self.waiting.valueIterator();
        while (lists.next()) |list| list.deinit(gpa);
        self.waiting.clearRetainingCapacity();
        self.ready.clearRetainingCapacity();
        self.records.clearRetainingCapacity();
        self.closures_known.clearRetainingCapacity();
        self.object_sets.clearRetainingCapacity();
        self.interfaces.clear();
    }

    /// Offer every checked module the program's root sees, and every one a
    /// unit waits for, that is not known or in progress yet.
    fn offerPending(self: *BoxyObjects) Error!void {
        var locations = self.coordinator.checked_artifact_index.valueIterator();
        while (locations.next()) |location| {
            const artifact = location.module().checkedArtifact().?;
            if (self.records.contains(artifact.key.bytes) or self.units.contains(artifact.key.bytes)) continue;
            if (self.waiting.contains(artifact.key.bytes) or self.linkNeeds(artifact)) try self.offer(artifact);
        }
    }

    /// Offer again the modules whose hosted functions no checked platform
    /// module bound when they were offered.
    fn offerUnboundHosted(self: *BoxyObjects) Error!void {
        const gpa = self.coordinator.gpa;
        var unbound = self.unbound_hosted;
        self.unbound_hosted = .empty;
        defer unbound.deinit(gpa);
        for (unbound.items) |artifact| try self.offer(artifact);
    }

    /// Build the compile-time program `program` on the session, as soon as
    /// it has a worker for it.
    fn submitProgram(context: *anyopaque, program: post_check_executor.Task) Error!void {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        const gpa = self.coordinator.gpa;
        try self.program_ids.put(gpa, program.id, {});
        errdefer _ = self.program_ids.remove(program.id);
        try self.programs.append(gpa, program);
        try self.submitReady();
    }

    /// The evaluation is leaving with an error. Its program tasks borrow its
    /// root graph, module list and image set, so none may outlive it. Drop work
    /// not submitted and join the session without allocating bookkeeping or
    /// publishing a completed unit. UnitTask outcomes remain owned by `units`
    /// for deinit.
    fn abortPrograms(context: *anyopaque, reason: Error) void {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        if (self.first_error == null) self.first_error = reason;
        self.programs.clearRetainingCapacity();
        while (self.session.outstanding != 0) _ = self.session.receive();
        self.program_ids.clearRetainingCapacity();
        self.program_completions.clearRetainingCapacity();
    }

    /// A finished program's completion, if one is filed.
    fn takeProgramCompletion(context: *anyopaque) Error!?post_check_executor.Completion {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        try self.drain();
        if (self.first_error) |err| return err;
        return self.program_completions.pop();
    }

    /// Whether a unit or program finished since the last call, through
    /// whichever call recorded it; otherwise wait for the next one to
    /// finish, running queued units and programs on this thread meanwhile.
    /// False when none finished and none is running: nothing the evaluation
    /// waits for will happen.
    fn progress(context: *anyopaque) Error!bool {
        const self: *BoxyObjects = @ptrCast(@alignCast(context));
        try self.drain();
        if (self.first_error) |err| return err;
        if (self.finished_since_progress) {
            self.finished_since_progress = false;
            return true;
        }
        if (self.session.outstanding == 0) return false;
        try self.complete(self.session.receive());
        return true;
    }

    /// Submit the programs the evaluation waits for, then ready units, as
    /// many as the executor takes. While checking continues, one worker is
    /// left to it.
    fn submitReady(self: *BoxyObjects) Error!void {
        const workers = self.session.executor.worker_count;
        const limit = if (self.coordinator.frontend_complete) workers else @max(1, workers - 1);
        while (self.programs.items.len != 0 and self.first_error == null and self.session.canSubmit() and self.session.outstanding < limit) {
            const program = self.programs.pop().?;
            if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: building a compile-time program ({d} tasks in progress)\n", .{self.session.outstanding + 1});
            self.session.submit(program) catch |err| {
                self.programs.appendAssumeCapacity(program);
                return err;
            };
        }
        while (self.ready.items.len != 0 and self.first_error == null and self.session.canSubmit() and self.session.outstanding < limit) {
            const task = self.ready.pop().?;
            try self.admitUnit(&task.prepared);
            if (base.dev_diagnostics.isSet(.trace_boxy_work)) std.debug.print("boxy-work: building {s} ({d} units in progress)\n", .{ task.artifact.moduleEnvConst().module_name, self.session.outstanding + 1 });
            self.session.submit(.{ .id = @intFromPtr(task), .context = task, .run = UnitTask.run }) catch |err| {
                self.ready.appendAssumeCapacity(task);
                return err;
            };
        }
    }

    /// Record the completions filed with the scheduler's session, without
    /// waiting for or running anything.
    fn drain(self: *BoxyObjects) Error!void {
        while (self.session.tryReceive()) |completion| try self.complete(completion);
    }

    fn complete(self: *BoxyObjects, completion: post_check_executor.Completion) Error!void {
        const gpa = self.coordinator.gpa;
        self.finished_since_progress = true;
        if (self.program_ids.remove(completion.id)) {
            try self.program_completions.append(gpa, completion);
            try self.submitReady();
            return;
        }
        const task: *UnitTask = @ptrFromInt(completion.id);
        defer task.destroy(gpa);
        const artifact = task.artifact;
        if (!self.units.remove(artifact.key.bytes)) Coordinator.coordinatorInvariant("a module's object build completed for a module with no unit", .{});
        switch (task.outcome) {
            .pending => Coordinator.coordinatorInvariant("a module's object build completed without an outcome", .{}),
            .failed => |err| {
                if (self.first_error == null) self.first_error = err;
                return;
            },
            .done => |built| {
                task.outcome = .pending;
                eval.CompileTimeFinalization.Timing.addCount(&self.coordinator.ctfe_timing, if (built.restored) .units_restored else .units_built, 1);
                const object = try self.record(artifact, built);
                try self.records.put(gpa, artifact.key.bytes, .{ .object = object, .key = task.prepared.unit.key, .restored = built.restored });
            },
        }
        try self.release(artifact.key.bytes);
        try self.submitReady();
    }

    /// A negative result settles importers immediately. Their other reverse
    /// edges still name valid artifacts, but no longer have a unit to notify.
    fn noObject(self: *BoxyObjects, artifact: *const Artifact) Allocator.Error!void {
        const gpa = self.coordinator.gpa;
        if (!try self.recordNoObject(artifact)) return;
        const entry = self.waiting.fetchRemove(artifact.key.bytes) orelse return;
        var work = entry.value;
        defer work.deinit(gpa);
        while (work.pop()) |dependent| {
            if (!try self.recordNoObject(dependent)) continue;
            if (self.units.fetchRemove(dependent.key.bytes)) |unit| unit.value.destroy(gpa);
            if (self.waiting.fetchRemove(dependent.key.bytes)) |next| {
                var list = next.value;
                defer list.deinit(gpa);
                try work.appendSlice(gpa, list.items);
            }
        }
    }

    fn recordNoObject(self: *BoxyObjects, artifact: *const Artifact) Allocator.Error!bool {
        const entry = try self.records.getOrPut(self.coordinator.gpa, artifact.key.bytes);
        if (entry.found_existing) {
            std.debug.assert(entry.value_ptr.object == null);
            return false;
        }
        entry.value_ptr.* = .{ .object = null };
        return true;
    }

    /// Ready the remaining units waiting for a newly available object.
    fn release(self: *BoxyObjects, module: [32]u8) Allocator.Error!void {
        const gpa = self.coordinator.gpa;
        const entry = self.waiting.fetchRemove(module) orelse return;
        var list = entry.value;
        defer list.deinit(gpa);
        for (list.items) |artifact| {
            const dependent = self.units.get(artifact.key.bytes) orelse continue;
            dependent.remaining -= 1;
            if (dependent.remaining == 0) {
                dependent.markReady();
                try self.ready.append(gpa, dependent);
            }
        }
    }

    /// Record completions until `done` holds of `context`, waiting for each
    /// next one and running queued tasks on this thread meanwhile.
    fn waitUntil(self: *BoxyObjects, context: anytype, comptime done: fn (*BoxyObjects, @TypeOf(context)) bool) Error!void {
        while (true) {
            try self.drain();
            if (self.first_error) |err| return err;
            if (done(self, context)) return;
            if (self.session.outstanding == 0) Coordinator.coordinatorInvariant("a module's object waits for an import no unit builds", .{});
            try self.complete(self.session.receive());
        }
    }

    fn nothingRunning(self: *BoxyObjects, _: void) bool {
        return self.session.outstanding == 0;
    }

    fn nothingInProgress(self: *BoxyObjects, _: void) bool {
        return self.units.count() == 0 and self.program_ids.count() == 0;
    }

    /// Wait for every unit offered so far.
    pub fn waitAll(self: *BoxyObjects) Error!void {
        try self.waitUntil({}, nothingInProgress);
    }
};

/// The modules a build diagrams every top-level `expect` of (design.md "Expect
/// Failure Diagrams"). Every other module diagrams its `expect!`s.
pub const ExpectDiagramDemand = union(enum) {
    effectful,
    every,
    /// These modules, which the caller keeps for the build. The build starts
    /// from them: it compiles them and what they import, and no module that
    /// only imports them.
    modules: *const Modules,

    /// Modules by path.
    pub const Modules = std.StringArrayHashMapUnmanaged(Module);

    /// A module an earlier build of the same root compiled.
    pub const Module = struct {
        /// The package it belongs to, as the build names it.
        package: []const u8,
        /// Its name in that package.
        name: []const u8,
    };

    /// A dependency has no top-level `expect` to diagram, so its cache entries
    /// do not depend on what the command diagrams.
    fn ofModule(self: ExpectDiagramDemand, module: *const ModuleState) ModuleEnv.ExpectDiagrams {
        if (module.module_role == .dependency) return .effectful;
        return switch (self) {
            .effectful => .effectful,
            .every => .every,
            .modules => |modules| if (modules.contains(module.path)) .every else .effectful,
        };
    }
};

/// What a build does once the platform's root module is checked. The module
/// is lent for the call, which the coordinator's thread makes.
pub const PlatformCheckedObserver = struct {
    context: *anyopaque,
    observe: *const fn (context: *anyopaque, platform: *const check.CheckedArtifact.CheckedModuleArtifact) void,
};

/// Coordinator manages all compilation state and coordinates workers
pub const Coordinator = struct {
    gpa: Allocator,
    mode: Mode,
    max_threads: usize,
    target: roc_target.RocTarget,

    /// All packages in the workspace
    packages: std.StringHashMap(*PackageState),

    /// Result channel from workers to coordinator
    result_channel: Channel(WorkerResult),

    /// Task channel for workers (ring buffer with proper synchronization)
    task_channel: Channel(WorkerTask),

    /// Worker threads
    workers: std.ArrayList(Thread),
    /// Persistent lane used when the executor runs inline. Keeping it on the
    /// coordinator gives lane-local state the same lifetime in both modes.
    inline_worker_allocs: WorkerAllocators,
    /// The modules each published interface names.
    interface_owners: compile_package.InterfaceOwners = .{},
    /// Results a task running on this thread delivered before its own result
    /// (see `deliverEarlyResult`). `handleResult` handles them first.
    inline_early_results: std.ArrayList(WorkerResult) = .empty,

    /// Number of tasks queued or being processed by workers, frontend and
    /// post-check tasks alike (atomic for thread safety)
    inflight: std.atomic.Value(usize),

    /// Set by shutdown() to tell workers to stop promptly instead of draining
    /// remaining tasks from the channel.
    shutting_down: std.atomic.Value(bool),

    /// Set by a worker thread when it runs out of memory while producing a
    /// result (e.g. constructing a failure report). Worker threads have a
    /// `void` signature and cannot return errors, so they record the OOM here;
    /// the coordinator loop observes it and aborts the build with
    /// `error.OutOfMemory` instead of hanging or silently dropping the failure.
    worker_oom: std.atomic.Value(bool),

    /// The post-check sessions the worker channels serve
    /// (`messages.PostCheckSession`). Every completion names its session,
    /// and whichever consumer takes it off the result channel files it with
    /// that session, so the Boxy unit scheduler's session stays open while
    /// the general session is borrowed and released around it, and while
    /// the frontend loop still consumes its own results.
    /// The coordinating thread's lanes for the post-check tasks it runs
    /// while waiting in a session. They live in their own allocation, so the
    /// thread's `thread_lanes` names them wherever this coordinator is moved,
    /// and teardown recognizes and clears it.
    coordinator_lanes: *ThreadLanes,
    /// Every session box allocated, for teardown, and the ones no session
    /// uses now.
    all_session_boxes: Channel(*SessionBox),
    free_session_boxes: Channel(*SessionBox),
    /// Set only after the frontend coordinator loop has drained every
    /// frontend task and result.
    frontend_complete: bool,
    /// Whether the frontend loop waits for worker results, so a worker that
    /// finishes a task of the module-object scheduler's session wakes it
    /// (`wakeFrontendLoop`).
    frontend_waits_for_results: std.atomic.Value(bool) = .init(false),
    /// Set by checked-program finalization: whether it published a program,
    /// which requires a checked app root.
    checked_program: bool = false,
    runtime_lowering: ?compile_build.RuntimeLoweringConfig = null,
    /// The strategy whose compile-time evaluator completes every module's
    /// compile-time roots: `.boxy` under `--specialize=no`, `.lss`
    /// otherwise (design.md "Caching Under `.boxy`"). It is part of each
    /// checked module's cache identity.
    specialization_strategy: base.SpecializationStrategy,
    /// The lowering of the module objects a `.boxy` compile-time evaluation
    /// links against, and the host target they are compiled for.
    boxy_object_lowering: ?BoxyObjectLowering = null,
    /// The compilation's module objects, once it has one to build.
    boxy_objects: ?BoxyObjects = null,
    /// The compile-time evaluation this compilation runs while checking
    /// continues (design.md "Evaluation During Checking"), once every module
    /// of the build is known.
    early_evaluation: ?*eval.CompileTimeFinalization.EarlyEvaluation = null,
    /// Whether the compilation evaluates while checking continues. Only a
    /// test turns it off, to compare the cache entries both orders write.
    evaluate_during_checking: bool = true,
    /// What the build's module set says about which modules that evaluation
    /// can take, fixed once every module is known.
    early_plan: ?EarlyPlan = null,
    /// Where the evaluation during checking reports for modules no
    /// evaluation of this compilation completes.
    early_reports: EarlyReportDestinations = .{},
    debug_observer: ?eval.CompileTimeFinalization.DebugObserver = null,
    /// Instrumentation only: reads each compile-time program the
    /// compilation lowers.
    compile_time_program_observer: ?eval.CompileTimeFinalization.CompileTimeProgramObserver = null,
    /// Keep compile-time evaluation artifacts so tests can compare them
    /// with the code emitted by a build.
    keep_compile_time_artifacts: bool = false,
    /// The producer of value-form compile-time roots. Only a test changes
    /// it, to compare the checked-value writer with the evaluator.
    value_form_roots: eval.CompileTimeFinalization.Options.ValueFormRoots = .write,
    /// The checked modules whose `expect`s are the developer's own tests, in
    /// the order their test roots join compile-time evaluation. Every command
    /// that checks the program evaluates the same tests' compile-time work.
    program_test_modules: []const CheckedArtifact.CheckedModuleArtifactKey = &.{},
    program_session: ?eval.CompileTimeFinalization.ProgramSession = null,

    /// Total modules remaining across all packages
    total_remaining: usize,

    /// The package identity for the current app root, when this coordinator is
    /// compiling an app. This is role metadata; package identity itself still
    /// comes from package_identity.zig.
    app_package_name: ?[]const u8,
    /// The package whose root module is the file the compiler was pointed at,
    /// whatever kind of package that is. See `markRootPackage`.
    root_package_name: ?[]const u8,
    /// True when the build's root is not an app, recorded explicitly so the
    /// hosted transform never has to guess whether an app exists.
    app_package_absent: bool,
    /// The package holding the file the compiler was pointed at, when that file
    /// is not its package's root module. See `markTargetedModule`.
    targeted_module_package: ?[]const u8,
    /// The module for that file, paired with the package name above.
    targeted_module_id: ?ModuleId,

    /// Shared read-only builtin modules
    builtin_modules: *const BuiltinModules,

    /// I/O abstraction for reading sources and other filesystem/stdio operations.
    roc_ctx: CoreCtx,

    /// Compiler version for cache keys
    compiler_version: []const u8,
    /// Human release/nightly version for source header pins, separate from
    /// the embedder's cache namespace above.
    source_pin_version: ?[]const u8 = null,
    /// The user's file for an entry module the CLI compiles from a staged
    /// copy (a default app), so crash reports name the user's file.
    staged_entry: ?StagedEntry = null,

    /// Optional cache manager for transparent checked-module disk caching.
    cache_manager: ?*CacheManager,

    /// Entry directories of the caches `cache_manager` holds, resolved once.
    cache_entry_dirs: CacheEntryDirs,

    /// Exact-key index for checked artifacts published during this build. This
    /// does not own artifacts; it points at the module storage that owns them.
    checked_artifact_index: std.AutoHashMap([32]u8, ModuleRef),
    hosted_header: ?@import("hosted_header.zig").Plan = null,

    /// Checked artifacts that have been replaced but may still be referenced by
    /// `ImportedModuleView`s already handed to worker threads.
    retired_checked_artifacts: std.ArrayList(RetiredCheckedArtifact),

    /// Whether to run hosted compiler transformation after canonicalization.
    /// Set to true for executable platform builds where platform modules need hosted lambdas.
    enable_hosted_transform: bool,
    /// Whether to retain exact source byte states for watch-mode refreshes.
    track_watch_inputs: bool,
    /// The modules this build diagrams every top-level `expect` of.
    expect_diagram_demand: ExpectDiagramDemand = .effectful,
    /// Whether the root package's modules record what their derived methods
    /// need, for a caller that reads the package's API.
    record_derived_needs: bool = false,
    /// Set by an embedder that abandons builds whose result it no longer
    /// needs (the LSP, when a newer edit arrives). The coordinator reads it
    /// between units of work and returns `error.Canceled` once it is set.
    cancel_request: ?*const std.atomic.Value(bool) = null,
    /// Name of the registered platform package, set via markPlatformPackage.
    /// App-root type checks wait for this package's root module to finish
    /// checking, so platform existence comes from explicit registration data
    /// rather than probing names or canonicalization progress.
    platform_root_package_name: ?[]const u8 = null,
    /// Shown the platform's root module as soon as it is checked, before the
    /// app is.
    platform_checked_observer: ?PlatformCheckedObserver = null,

    /// Timing accumulators
    total_parse_ns: u64,
    total_canonicalize_ns: u64,
    total_canonicalize_diag_ns: u64,
    total_typecheck_ns: u64,
    total_typecheck_diag_ns: u64,
    ctfe_timing: eval.CompileTimeFinalization.Timing,
    /// Compile-time evaluation performed inside individual module checks.
    module_ctfe_timing: eval.CompileTimeFinalization.Timing,
    /// Wall time spent in `finishCheckedProgram`.
    program_finalization_ns: u64 = 0,
    /// Whether per-module compile-time lowering collects fine-grained timings.
    detailed_lowering_timing: bool = false,
    /// Whether checked-artifact publication times each of its steps.
    detailed_publication_timing: bool = false,

    /// Build statistics
    cache_hits: u32,
    cache_misses: u32,
    /// Modules whose canonicalization output was loaded from the
    /// canonicalized-module cache instead of being parsed and canonicalized.
    canonicalized_cache_hits: u32 = 0,
    /// Modules this build parsed and canonicalized.
    canonicalized_cache_misses: u32 = 0,
    modules_compiled: u32,
    checking_interfaces_built: u32 = 0,
    /// Source publications of the parametric platform. Session composition
    /// consumes its checked output without publishing another module.
    platform_root_publish_count: u32 = 0,
    platform_pairing_count: u32 = 0,
    /// Module compile time tracking (min/max/sum for computing avg)
    module_time_min_ns: u64,
    module_time_max_ns: u64,
    module_time_sum_ns: u64,

    /// Get allocator for worker thread operations.
    /// In multi-threaded mode, returns smp_allocator (per-thread freelists
    /// backed by a shared global pool, designed for SMP workloads). In
    /// single-threaded mode, returns gpa for better performance.
    pub fn getWorkerAllocator(self: *const Coordinator) Allocator {
        return workerAllocatorFor(self.gpa, self.mode);
    }

    /// The allocator a coordinator created with `gpa` and `mode` gives its
    /// workers for module environments and results. Anything handed to a
    /// worker task as if the task had allocated it, such as a
    /// `DiscoveredParse`, is allocated with this.
    pub fn workerAllocatorFor(gpa: Allocator, mode: Mode) Allocator {
        return if (threads_available and mode == .multi_threaded)
            thread_safe_allocator
        else
            gpa;
    }

    /// Initialize a `Coordinator`.
    ///
    /// `compiler_version` is a cache-key discriminant—it is incorporated
    /// into the keys used by `cache_manager` so that artifacts from
    /// different compiler versions (or different consumer wrappers) stay
    /// segregated. Embedders should pass a stable string that changes
    /// whenever their consumer's compile semantics could change, e.g.
    /// `"my-embedder@1.2.3+roc@" ++ compiler_identity.compiler_compatibility_id`.
    /// Mismatching across runs causes cache misses, not corruption.
    /// Set `source_pin_version` before starting the coordinator when the
    /// embedding compiler reports a human release/nightly version for header
    /// pin warnings; that display version is a separate validation input.
    pub fn init(
        gpa: Allocator,
        mode: Mode,
        max_threads: usize,
        target: roc_target.RocTarget,
        builtin_modules: *const BuiltinModules,
        compiler_version: []const u8,
        cache_manager: ?*CacheManager,
        roc_ctx: CoreCtx,
        specialization_strategy: base.SpecializationStrategy,
    ) Allocator.Error!Coordinator {
        // Both channels use smp_allocator in multi-threaded mode because their
        // buffers may be grown (task_channel) or accessed from worker threads.
        // smp_allocator is thread-safe and avoids the per-allocation mmap/munmap
        // serialization on the kernel VM lock that page_allocator incurs.
        const channel_allocator = if (threads_available) thread_safe_allocator else gpa;
        const worker_allocator = workerAllocatorFor(gpa, mode);
        const initial_task_capacity = 256;
        var cache_entry_dirs = try CacheEntryDirs.resolve(gpa, cache_manager);
        errdefer cache_entry_dirs.deinit(gpa);
        const coordinator_lanes = try gpa.create(ThreadLanes);
        errdefer gpa.destroy(coordinator_lanes);
        coordinator_lanes.* = ThreadLanes.init(worker_allocator, max_threads, false);
        return .{
            .gpa = gpa,
            .mode = mode,
            .max_threads = max_threads,
            .target = target,
            .packages = std.StringHashMap(*PackageState).init(gpa),
            .result_channel = try Channel(WorkerResult).init(channel_allocator, channel.DEFAULT_CAPACITY, roc_ctx.std_io),
            .task_channel = try Channel(WorkerTask).init(channel_allocator, initial_task_capacity, roc_ctx.std_io),
            .workers = std.ArrayList(Thread).empty,
            .inline_worker_allocs = WorkerAllocators.init(worker_allocator),
            .inflight = std.atomic.Value(usize).init(0),
            .shutting_down = std.atomic.Value(bool).init(false),
            .worker_oom = std.atomic.Value(bool).init(false),
            .coordinator_lanes = coordinator_lanes,
            .all_session_boxes = try Channel(*SessionBox).init(channel_allocator, 64, roc_ctx.std_io),
            .free_session_boxes = try Channel(*SessionBox).init(channel_allocator, 64, roc_ctx.std_io),
            .frontend_complete = false,
            .specialization_strategy = specialization_strategy,
            .total_remaining = 0,
            .app_package_name = null,
            .root_package_name = null,
            .app_package_absent = false,
            .targeted_module_package = null,
            .targeted_module_id = null,
            .builtin_modules = builtin_modules,
            .roc_ctx = roc_ctx,
            .compiler_version = compiler_version,
            .cache_manager = cache_manager,
            .cache_entry_dirs = cache_entry_dirs,
            .checked_artifact_index = std.AutoHashMap([32]u8, ModuleRef).init(gpa),
            .retired_checked_artifacts = std.ArrayList(RetiredCheckedArtifact).empty,
            .enable_hosted_transform = false,
            .track_watch_inputs = false,
            .platform_root_package_name = null,
            .total_parse_ns = 0,
            .total_canonicalize_ns = 0,
            .total_canonicalize_diag_ns = 0,
            .total_typecheck_ns = 0,
            .total_typecheck_diag_ns = 0,
            .ctfe_timing = eval.CompileTimeFinalization.Timing.init(roc_ctx.std_io),
            .module_ctfe_timing = eval.CompileTimeFinalization.Timing.init(roc_ctx.std_io),
            .cache_hits = 0,
            .cache_misses = 0,
            .canonicalized_cache_hits = 0,
            .canonicalized_cache_misses = 0,
            .modules_compiled = 0,
            .module_time_min_ns = std.math.maxInt(u64),
            .module_time_max_ns = 0,
            .module_time_sum_ns = 0,
        };
    }

    pub fn deinit(self: *Coordinator) void {
        if (comptime trace_build) {
            std.debug.print("[COORD DEINIT] starting shutdown...\n", .{});
        }
        // Stop workers
        self.shutdown();
        self.traceTypeKeyMemory("teardown");
        for (self.inline_early_results.items) |*early| early.discard(self.getWorkerAllocator());
        self.inline_early_results.deinit(self.gpa);
        self.interface_owners.deinit(self.gpa);
        self.inline_worker_allocs.deinit();

        if (comptime trace_build) {
            std.debug.print("[COORD DEINIT] shutdown done, freeing packages...\n", .{});
        }

        // A successful frontend consumed every frontend task/result, and a
        // unit scheduler that ran to the end received every completion.
        // Only aborted compilations need to drain channels; the normal path
        // takes no locks.
        if (!self.frontend_complete) {
            const payload_alloc = self.getWorkerAllocator();
            while (self.task_channel.tryRecv()) |task| {
                switch (task) {
                    .parse => |t| if (t.discovered) |discovered| discovered.deinit(),
                    .post_check => {},
                    .canonicalize => |t| {
                        t.cached_ast.deinit();
                    },
                    .type_check => |t| {
                        if (t.typing_context) |context| context.deinit();
                        payload_alloc.free(t.imported_envs);
                        payload_alloc.free(t.deferred_imports);
                        payload_alloc.free(t.missing_public_types);
                        payload_alloc.free(t.imported_artifacts);
                        payload_alloc.free(t.available_artifacts);
                        payload_alloc.free(t.explicit_roots);
                        switch (t.part) {
                            .whole, .bodies => {},
                            .finish => |module_check| module_check.destroy(),
                        }
                    },
                }
            }
            while (self.result_channel.tryRecv()) |result| {
                var discarded = result;
                discarded.discard(payload_alloc);
            }
        }
        if (self.boxy_objects) |*objects| objects.deinit();
        self.boxy_objects = null;
        if (self.hosted_header) |*plan| plan.deinit();
        // The workers stopped, so no program build borrows the evaluation's
        // modules any more.
        if (self.early_evaluation) |early| early.destroy();
        self.early_evaluation = null;
        if (self.early_plan) |*plan| plan.deinit(self.gpa);
        self.early_plan = null;
        self.early_reports.deinit(self.gpa);
        while (self.all_session_boxes.tryRecv()) |box| {
            box.deinit();
            self.sessionBoxAllocator().destroy(box);
        }
        self.all_session_boxes.deinit();
        self.free_session_boxes.deinit();
        if (thread_lanes == self.coordinator_lanes) thread_lanes = null;
        self.coordinator_lanes.deinit();
        self.gpa.destroy(self.coordinator_lanes);

        if (self.program_session) |*session| session.deinit();
        self.program_session = null;

        // Free packages
        // Note: ModuleEnv stores its own allocator (env.gpa), so deinit will use the correct
        // allocator for each env. In multi-threaded mode, this is smp_allocator.
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (comptime trace_build) {
                std.debug.print("[COORD DEINIT] deinit package {s}\n", .{entry.key_ptr.*});
            }
            entry.value_ptr.*.deinit(self.gpa);
            if (comptime trace_build) {
                std.debug.print("[COORD DEINIT] package deinit done, now destroying\n", .{});
            }
            self.gpa.destroy(entry.value_ptr.*);
            if (comptime trace_build) {
                std.debug.print("[COORD DEINIT] package destroyed\n", .{});
            }
        }
        if (comptime trace_build) {
            std.debug.print("[COORD DEINIT] all packages done, calling packages.deinit()\n", .{});
        }
        self.packages.deinit();

        if (comptime trace_build) {
            std.debug.print("[COORD DEINIT] packages done\n", .{});
        }

        // Free task channel
        self.task_channel.deinit();

        self.checked_artifact_index.deinit();
        self.cache_entry_dirs.deinit(self.gpa);

        for (self.retired_checked_artifacts.items) |*retired| {
            retired.deinit();
        }
        self.retired_checked_artifacts.deinit(self.gpa);

        self.result_channel.deinit();
        self.workers.deinit(self.gpa);
    }

    pub fn setDetailedLoweringTiming(self: *Coordinator, enabled: bool) void {
        self.detailed_lowering_timing = enabled;
        if (enabled) {
            self.ctfe_timing.lowering.enableDetail();
            self.module_ctfe_timing.lowering.enableDetail();
        }
    }

    pub fn setWatchInputTracking(self: *Coordinator, enabled: bool) void {
        self.track_watch_inputs = enabled;
    }

    /// Record which registered package is the app's platform. App-root type
    /// checks wait for this package's root module to finish checking, so the
    /// requirement surface always comes from a completed platform check.
    pub fn markPlatformPackage(self: *Coordinator, package_name: []const u8) void {
        self.platform_root_package_name = package_name;
    }

    fn hostedPlanFor(self: *Coordinator, artifact: *const CheckedArtifact.CheckedModuleArtifact) ?ModuleRef {
        if (artifact.hosted_procs.procs.items().len == 0 or self.hosted_header == null or artifact.module_identity.kind == .platform) return null;
        const ref = self.checked_artifact_index.get(artifact.key.bytes) orelse return null;
        const platform = self.platform_root_package_name orelse return null;
        if (!std.mem.eql(u8, ref.pkg.name, platform)) return null;
        return ref;
    }

    /// The ordinary library ABI, shared by test, evaluation and link tasks.
    pub fn libraryHostedBindings(self: *Coordinator, artifact: *const CheckedArtifact.CheckedModuleArtifact, arena: Allocator) Allocator.Error!?[]const CheckedArtifact.UnitHostedBinding {
        if (artifact.hosted_procs.procs.items().len == 0) return null;
        if (self.hostedPlanFor(artifact)) |ref| return try self.hosted_header.?.bindings(ref.module().name, artifact);
        if (self.findRootModule(.platform)) |root| {
            if (root.mod.checkedArtifact()) |platform| return try boxy_unit.checkedHostedBindings(arena, artifact, CheckedArtifact.importedView(platform));
        }
        return null;
    }

    pub fn markAppPackage(self: *Coordinator, package_name: []const u8) void {
        self.app_package_name = package_name;
    }

    /// Record the build's root package: the one whose root module is the file
    /// the compiler was pointed at (or the `main.roc` that supplied its
    /// dependency graph), whether that package is an app, a package, a
    /// platform, or a plain module. Its root module is an entry module; see
    /// `isEntryModule`.
    pub fn markRootPackage(self: *Coordinator, package_name: []const u8) void {
        self.root_package_name = package_name;
    }

    /// Record the module for the file the compiler was pointed at, for builds
    /// where that file is not the root of its package: `roc test --main`, and
    /// a checked file whose owning `main.roc` supplied the dependency graph.
    ///
    /// The build's root is then the `main.roc` that names the packages, while
    /// this is the file the user asked about. Both are the user's own files
    /// rather than anything a dependency ships, so both count as entry modules
    /// for `isEntryModule`.
    pub fn markTargetedModule(self: *Coordinator, package_name: []const u8, module_id: ModuleId) void {
        self.targeted_module_package = package_name;
        self.targeted_module_id = module_id;
    }

    /// Record that this build has no app package (its root is a platform,
    /// package, or plain module). The hosted transform consumes this as
    /// explicit data: with no app to exclude, every module takes the
    /// transform.
    pub fn markNoAppPackage(self: *Coordinator) void {
        self.app_package_absent = true;
    }

    /// Get the allocator to use for module data.
    /// - In multi-threaded mode: smp_allocator (per-thread freelists)
    /// - In single-threaded mode: gpa (better performance)
    pub fn getModuleAllocator(self: *Coordinator) std.mem.Allocator {
        return if (threads_available and self.mode == .multi_threaded)
            thread_safe_allocator
        else
            self.gpa;
    }

    fn allocateCheckedArtifact(artifact: CheckedModuleArtifact) Allocator.Error!*CheckedModuleArtifact {
        const allocator = artifact.owningAllocator();
        const owned = try allocator.create(CheckedModuleArtifact);
        owned.* = artifact;
        return owned;
    }

    pub fn ensurePackage(self: *Coordinator, name: []const u8, root_dir: []const u8) Allocator.Error!*PackageState {
        return self.ensurePackageWithUrl(name, root_dir, null);
    }

    /// Create or get a package.
    pub fn ensurePackageWithUrl(
        self: *Coordinator,
        name: []const u8,
        root_dir: []const u8,
        url: ?package_source.UrlSourceView,
    ) Allocator.Error!*PackageState {
        if (self.packages.get(name)) |pkg| {
            if (pkg.url == null) {
                if (url) |url_view| {
                    pkg.url = try package_source.UrlSource.init(self.gpa, url_view);
                }
            }
            return pkg;
        }

        const pkg = try self.gpa.create(PackageState);
        errdefer self.gpa.destroy(pkg);

        const owned_name = try self.gpa.dupe(u8, name);
        const owned_root_dir = self.gpa.dupe(u8, root_dir) catch |err| {
            self.gpa.free(owned_name);
            return err;
        };
        var package_initialized = false;
        errdefer if (!package_initialized) {
            self.gpa.free(owned_name);
            self.gpa.free(owned_root_dir);
        };

        var package_url = if (url) |url_view| try package_source.UrlSource.init(self.gpa, url_view) else null;
        errdefer if (package_url) |*url_source| url_source.deinit(self.gpa);

        pkg.* = PackageState.init(self.gpa, owned_name, owned_root_dir, package_url);
        package_initialized = true;
        package_url = null;
        errdefer pkg.deinit(self.gpa);

        try self.packages.put(pkg.name, pkg);
        return pkg;
    }

    /// Get a package by name
    pub fn getPackage(self: *Coordinator, name: []const u8) ?*PackageState {
        return self.packages.get(name);
    }

    /// Options for `discoverAppFromPath`.
    pub const AppDiscoveryOptions = struct {
        /// Path to the app `.roc` file, accessible via the configured Io.
        entry_path: []const u8,
        /// Optional override for the app module's `source_dir_override`.
        source_dir_override: ?[]const u8 = null,
    };

    pub const AppDiscoveryError = error{
        InvalidPlatformPath,
        InvalidPackageHeader,
        AbsolutePlatformPath,
        UnsupportedPlatformSpec,
        UnsupportedPackageSpec,
    } || app_header_mod.Error || package_identity.PackageIdentityError;

    fn registerPublicModulesFromRoot(
        self: *Coordinator,
        pkg: *PackageState,
        root_file: []const u8,
    ) AppDiscoveryError!void {
        var source = try self.roc_ctx.readFile(root_file, self.gpa);
        source = base.source_utils.normalizeLineEndingsRealloc(self.gpa, source) catch |err| {
            self.gpa.free(source);
            return err;
        };
        defer self.gpa.free(source);

        var common = try base.CommonEnv.init(self.gpa, source);
        defer common.deinit(self.gpa);
        const ast = try parse.file(self.gpa, &common);
        defer ast.deinit();

        if (ast.tokenize_had_errors or ast.tokenize_diagnostics.items.len != 0) return error.SourceTokenizationFailed;

        const file = ast.store.getFile();
        const header = ast.store.getHeader(file.header);
        const exposes, const surface_kind: module_discovery.PublicSurfaceKind = if (header == .package)
            .{ header.package.exposes, .package }
        else if (header == .platform)
            .{ header.platform.exposes, .platform }
        else
            return error.InvalidPackageHeader;
        var public_surface = module_discovery.extractPublicSurface(ast, exposes, surface_kind, self.gpa) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.ImportEscapesPackageRoot => return error.InvalidPackageHeader,
        };
        defer public_surface.deinit(self.gpa);
        for (public_surface.modules.items) |module| {
            try pkg.addPublicModule(self.gpa, module.name, module.target, module.nested_type);
        }
        try pkg.finishPublicModules(self.gpa);
    }

    /// Read an app `.roc` file's header, register the app + platform +
    /// non-platform packages, and enqueue the app's parse task. After this
    /// returns, call `start()`, `coordinatorLoop()`, then `finishCheckedProgram()`.
    ///
    /// Only relative paths (`./...`, `../...`) are supported for the platform
    /// spec and non-platform packages—URL specs return
    /// `error.UnsupportedPlatformSpec` or `error.UnsupportedPackageSpec`.
    /// Embedders that need URL pre-resolution (downloading + caching) should
    /// call `compile.app_header.parseAppHeader` themselves, resolve URLs to
    /// local paths through their own policy, and register packages via
    /// `ensurePackage` / `registerInlinePackage`. See
    /// `buildLirImageWithCoordinator` in `src/cli/main.zig` for a
    /// worked example of the URL-aware path.
    ///
    /// `arena` holds strings extracted from the header (qualifiers, specs).
    pub fn discoverAppFromPath(
        self: *Coordinator,
        arena: Allocator,
        opts: AppDiscoveryOptions,
    ) AppDiscoveryError!void {
        const app_dir = std.fs.path.dirname(opts.entry_path) orelse ".";

        const app_identity = try package_identity.packageIdentityFor(
            self.gpa,
            self.roc_ctx,
            .{ .local_path = opts.entry_path },
        );
        defer self.gpa.free(app_identity);

        const app_pkg = try self.ensurePackage(app_identity, app_dir);
        self.markAppPackage(app_pkg.name);
        const app_module_name = base.module_path.getModuleName(opts.entry_path);
        const app_module_id = try app_pkg.ensureModule(self.gpa, app_module_name, opts.entry_path);
        if (opts.source_dir_override) |source_dir| {
            app_pkg.modules.items[app_module_id].source_dir_override = try self.gpa.dupe(u8, source_dir);
        }
        app_pkg.root_module_id = app_module_id;
        app_pkg.modules.items[app_module_id].depth = 0;
        app_pkg.remaining_modules += 1;
        self.total_remaining += 1;

        // Allocate the root report destination before parsing its header. No
        // platform or import metadata is consumed until tokenization succeeds.
        const header_info = app_header_mod.parseAppHeaderReporting(
            self.roc_ctx,
            self.gpa,
            arena,
            opts.entry_path,
            &app_pkg.modules.items[app_module_id].reports,
        ) catch |err| {
            try self.completeModulesWithFailure(&.{.{ .pkg = app_pkg, .module_id = app_module_id }});
            return err;
        };

        switch (header_info.platform_ref) {
            .none => {},
            .path_or_url => |platform_spec| {
                if (std.fs.path.isAbsolute(platform_spec)) {
                    return error.AbsolutePlatformPath;
                }
                if (!isRelativeSpec(platform_spec)) {
                    return error.UnsupportedPlatformSpec;
                }
                const platform_main_path = try std.fs.path.join(arena, &.{ app_dir, platform_spec });
                const platform_dir = std.fs.path.dirname(platform_main_path) orelse return error.InvalidPlatformPath;

                try self.registerPlatformPackage(app_pkg, platform_dir, platform_main_path, header_info.platform_qualifier, .{ .local_path = platform_main_path });
            },
            .compiler_owned => |platform| {
                const materialized = compiler_platforms.materialize(self.gpa, self.roc_ctx, null, platform) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    else => return error.UnsupportedPlatformSpec,
                };
                defer self.gpa.free(materialized.root_file);
                defer self.gpa.free(materialized.root_dir);
                try self.registerPlatformPackage(app_pkg, materialized.root_dir, materialized.root_file, header_info.platform_qualifier, .{ .compiler_owned_platform = platform });
            },
        }

        for (header_info.non_platform_packages) |entry| {
            if (!isRelativeSpec(entry.spec)) {
                return error.UnsupportedPackageSpec;
            }
            const pkg_main_path = try std.fs.path.join(arena, &.{ app_dir, entry.spec });
            const pkg_dir = std.fs.path.dirname(pkg_main_path) orelse ".";
            _ = try self.registerInlinePackageWithRootFile(pkg_main_path, pkg_dir, app_pkg, entry.shorthand);
        }

        try self.enqueueParseTask(app_pkg.name, app_module_id);
    }

    /// Register the platform package, wire the app's shorthand for it, ensure
    /// the platform's main module, and enqueue its parse task.
    fn registerPlatformPackage(
        self: *Coordinator,
        app_pkg: *PackageState,
        platform_dir: []const u8,
        platform_main_path: []const u8,
        qualifier: ?[]const u8,
        provenance: package_identity.PackageProvenance,
    ) AppDiscoveryError!void {
        const platform_identity = try package_identity.packageIdentityFor(self.gpa, self.roc_ctx, provenance);
        defer self.gpa.free(platform_identity);

        const pf_pkg = try self.ensurePackage(platform_identity, platform_dir);
        self.markPlatformPackage(pf_pkg.name);
        try self.registerPublicModulesFromRoot(pf_pkg, platform_main_path);

        if (qualifier) |qual| {
            try app_pkg.shorthands.put(
                try self.gpa.dupe(u8, qual),
                try self.gpa.dupe(u8, pf_pkg.name),
            );
        }

        const pf_module_id = try pf_pkg.ensureModule(self.gpa, "main", platform_main_path);
        pf_pkg.root_module_id = pf_module_id;
        pf_pkg.modules.items[pf_module_id].depth = 1;
        pf_pkg.remaining_modules += 1;
        self.total_remaining += 1;
        try self.enqueueParseTask(pf_pkg.name, pf_module_id);
    }

    /// Register a non-platform package and (optionally) wire a shorthand on
    /// the app package that resolves to it. Useful for embedders that have
    /// pre-resolved URL packages to local paths. Callers using this lower-level
    /// entry point must add every header-declared public module to the returned
    /// package and call `finishPublicModules` before compilation starts.
    ///
    /// Returns the new (or existing) package state.
    pub fn registerInlinePackage(
        self: *Coordinator,
        package_identity_value: []const u8,
        package_root_dir: []const u8,
        app_pkg: ?*PackageState,
        shorthand_on_app: ?[]const u8,
    ) package_identity.PackageIdentityError!*PackageState {
        const pkg = try self.ensurePackage(package_identity_value, package_root_dir);
        if (app_pkg) |a| {
            if (shorthand_on_app) |sh| {
                try a.shorthands.put(
                    try self.gpa.dupe(u8, sh),
                    try self.gpa.dupe(u8, pkg.name),
                );
            }
        }
        return pkg;
    }

    pub fn registerInlinePackageWithRootFile(
        self: *Coordinator,
        package_root_file: []const u8,
        package_root_dir: []const u8,
        app_pkg: ?*PackageState,
        shorthand_on_app: ?[]const u8,
    ) AppDiscoveryError!*PackageState {
        const identity = try package_identity.packageIdentityFor(self.gpa, self.roc_ctx, .{ .local_path = package_root_file });
        defer self.gpa.free(identity);
        const pkg = try self.registerInlinePackage(identity, package_root_dir, app_pkg, shorthand_on_app);
        try self.registerPublicModulesFromRoot(pkg, package_root_file);
        return pkg;
    }

    fn isRelativeSpec(spec: []const u8) bool {
        return std.mem.startsWith(u8, spec, "./") or std.mem.startsWith(u8, spec, "../");
    }

    /// Return the published checked artifact for a package root module.
    pub fn rootCheckedArtifact(self: *Coordinator, package_name: []const u8) *const check.CheckedArtifact.CheckedModuleArtifact {
        const pkg = self.packages.get(package_name) orelse base.invariant("compile.coordinator.rootCheckedArtifact missing package {s}", .{package_name});
        const root_id = pkg.root_module_id orelse base.invariant("compile.coordinator.rootCheckedArtifact missing root module for package {s}", .{package_name});
        const root_mod = pkg.getModule(root_id) orelse base.invariant("compile.coordinator.rootCheckedArtifact root id out of range for package {s}", .{package_name});
        return root_mod.checkedArtifact() orelse base.invariant("compile.coordinator.rootCheckedArtifact missing checked artifact for package {s}", .{package_name});
    }

    /// Collect published checked artifacts available to post-check lowering.
    pub fn collectImportedArtifactViews(
        self: *Coordinator,
        allocator: Allocator,
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
        // `module_ids` holds each key once and never the root's or the
        // builtin module's (`LoweringVisibility`), so no view repeats.
        const visible = root_artifact.lowering_visibility.module_ids.items();
        var views = try std.ArrayList(check.CheckedArtifact.ImportedModuleView).initCapacity(allocator, visible.len + 1);
        errdefer views.deinit(allocator);

        const builtin_artifact = &self.builtin_modules.checked_artifact;
        if (!std.mem.eql(u8, &builtin_artifact.key.bytes, &root_artifact.key.bytes)) {
            views.appendAssumeCapacity(check.CheckedArtifact.importedView(builtin_artifact));
        }

        for (visible) |key| {
            std.debug.assert(!std.mem.eql(u8, &key.bytes, &root_artifact.key.bytes));
            std.debug.assert(!std.mem.eql(u8, &key.bytes, &builtin_artifact.key.bytes));
            if (rootRelationContainsArtifact(root_artifact, key)) continue;
            const artifact = self.checkedArtifactByKey(key) orelse coordinatorInvariant("lowering visibility references unavailable checked artifact", .{});
            views.appendAssumeCapacity(check.CheckedArtifact.importedView(artifact));
        }

        return try views.toOwnedSlice(allocator);
    }

    /// The modules whose objects `artifact`'s unit, and a compile-time
    /// program of its roots, are built against directly (design.md
    /// "Per-Module Output"), by checked key, each once: its direct imports,
    /// and every other module its lowering sees
    /// (`collectImportedArtifactViews`) that its import closure does not
    /// hold. A lowering names workers only of modules it sees, and a seen
    /// module of the import closure is a dependency of a dependency, which
    /// every user of this set already waits for. A module sees a module
    /// outside its import closure when a type reaches it without an import:
    /// an app's entrypoint takes its platform's requirement types, so the
    /// app's lowering names the workers of the modules declaring them. The
    /// caller owns the result.
    pub fn unitDependencyKeys(
        self: *Coordinator,
        allocator: Allocator,
        artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]const [32]u8 {
        var keys = std.ArrayList([32]u8).empty;
        errdefer keys.deinit(allocator);
        var import_closure = std.AutoHashMapUnmanaged([32]u8, void).empty;
        defer import_closure.deinit(allocator);
        var pending = std.ArrayList([32]u8).empty;
        defer pending.deinit(allocator);
        for (artifact.direct_import_module_keys.items()) |key| {
            if ((try import_closure.getOrPut(allocator, key.bytes)).found_existing) continue;
            try keys.append(allocator, key.bytes);
            try pending.append(allocator, key.bytes);
        }
        while (pending.pop()) |key| {
            const imported = self.checkedArtifactByKey(.{ .bytes = key }) orelse base.invariant("compile.coordinator missing direct dependency checked artifact", .{});
            for (imported.direct_import_module_keys.items()) |next| {
                if ((try import_closure.getOrPut(allocator, next.bytes)).found_existing) continue;
                try pending.append(allocator, next.bytes);
            }
        }
        for (artifact.lowering_visibility.module_ids.items()) |key| {
            if (std.mem.eql(u8, &key.bytes, &artifact.key.bytes)) continue;
            if (rootRelationContainsArtifact(artifact, key)) continue;
            if ((try import_closure.getOrPut(allocator, key.bytes)).found_existing) continue;
            try keys.append(allocator, key.bytes);
        }
        return try keys.toOwnedSlice(allocator);
    }

    fn collectTypecheckAvailableArtifactViewsSeeded(
        self: *Coordinator,
        allocator: Allocator,
        imported_artifacts: []const check.CheckedArtifact.PublishImportArtifact,
        extra_seed_views: []const check.CheckedArtifact.ImportedModuleView,
    ) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
        var views = std.ArrayList(check.CheckedArtifact.ImportedModuleView).empty;
        errdefer views.deinit(allocator);

        // Most modules are reached along many dependencies, so a dependency
        // waits as its key and its view is made for the first one visited.
        const Pending = union(enum) {
            seed: *const check.CheckedArtifact.ImportedModuleView,
            dependency: check.CheckedArtifact.ModuleId,
        };
        var pending = std.ArrayList(Pending).empty;
        defer pending.deinit(allocator);

        var seen = std.AutoHashMap(check.CheckedArtifact.CheckedModuleDigest, void).init(allocator);
        defer seen.deinit();

        for (imported_artifacts) |*imported| {
            try pending.append(allocator, .{ .seed = &imported.view });
        }

        for (extra_seed_views) |*seed_view| {
            try pending.append(allocator, .{ .seed = seed_view });
        }

        while (pending.pop()) |next| {
            const key = switch (next) {
                .seed => |view| view.key.digest(),
                .dependency => |key| key,
            };
            if ((try seen.getOrPut(key)).found_existing) continue;

            const view = switch (next) {
                .seed => |view| view.*,
                .dependency => check.CheckedArtifact.importedView(self.checkedArtifactByKey(key) orelse
                    base.invariant("compile.coordinator missing dependency checked artifact", .{})),
            };
            try views.append(allocator, view);

            for (view.direct_import_module_keys) |dependency_key| {
                const dependency = dependency_key.digest();
                if (!seen.contains(dependency)) try pending.append(allocator, .{ .dependency = dependency });
            }
            for (view.public_api_dependencies.type_owner_artifacts.items()) |dependency| {
                if (!seen.contains(dependency)) try pending.append(allocator, .{ .dependency = dependency });
            }
        }

        return try views.toOwnedSlice(allocator);
    }

    fn rootRelationContainsArtifact(
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
        key: check.CheckedArtifact.ModuleId,
    ) bool {
        for (root_artifact.platform_required_bindings.bindings.items()) |binding| {
            if (std.mem.eql(u8, &binding.app_value.artifact.bytes, &key.bytes)) return true;
        }
        return false;
    }

    fn coordinatorInvariant(comptime message: []const u8, args: anytype) noreturn {
        base.invariant("compile.coordinator invariant violated: " ++ message, args);
    }

    /// Diagnostic source-key owner sweep. Individual owners are locked; this
    /// is a sequential snapshot, not a process-wide allocation high-water mark.
    pub fn traceTypeKeyMemory(self: *Coordinator, phase: []const u8) void {
        if (!base.dev_diagnostics.isSet(.trace_boxy_work)) return;
        if (self.builtin_modules.checked_artifact.checked_types.sealed_keys) |keys| keys.traceMemory(phase);
        var packages = self.packages.iterator();
        while (packages.next()) |entry| {
            for (entry.value_ptr.*.modules.items) |*mod| {
                const artifact = mod.checkedArtifact() orelse continue;
                if (artifact.checked_types.sealed_keys) |keys| keys.traceMemory(phase);
            }
        }
        for (self.retired_checked_artifacts.items) |retired| {
            if (retired.artifact.checked_types.sealed_keys) |keys| keys.traceMemory(phase);
        }
    }

    /// Finish the immutable platform's independent compile-time work, then
    /// compose its checked metadata with the app's recorded requirement solutions.
    /// App evaluation and the pairing's dependent roots share runtime lowering.
    /// Checked user errors remain explicit crash facts throughout finalization.
    pub fn finishCheckedProgram(self: *Coordinator, mode: compile_build.PostCheckPublicationMode) CoordinatorError!void {
        errdefer self.shutdown();
        var finalization_timer = startStageTimer(self.roc_ctx.std_io);
        defer self.program_finalization_ns += readStageTimer(self.roc_ctx.std_io, &finalization_timer);
        if (!self.frontend_complete) coordinatorInvariant("checked program finalization preceded frontend completion", .{});
        try self.checkCancelRequest();
        // Every program the evaluation during checking started finishes
        // before any other evaluation shares the scheduler's session.
        if (self.early_evaluation) |early| try early.finish();
        self.checked_program = mode == .executable_artifacts and self.appRootChecked();
        if (self.checked_program and self.findRootModule(.platform) != null) {
            const platform_root = self.findRootModule(.platform).?;
            const platform = platform_root.mod.checkedArtifact().?;
            if (platform.evaluation_state == .prepared) {
                if (platform.root_requests.compile_time_schedule.items().len == 0) {
                    // No evaluator is needed to finish this parametric module.
                    // App checking and runtime roots still share one program.
                    var stores = std.ArrayList(PendingStore).empty;
                    defer stores.deinit(self.gpa);
                    var report_arena = base.SingleThreadArena.init(self.gpa);
                    defer report_arena.deinit();
                    try self.commitPreparedModule(platform_root.mod, &stores, report_arena.allocator());
                    try self.writePendingStores(stores.items);
                } else {
                    const runtime = self.runtime_lowering;
                    self.runtime_lowering = null;
                    defer self.runtime_lowering = runtime;
                    try self.evaluatePreparedModules(false, platform.key, null, null);
                    if (self.program_session) |*session| session.deinit();
                    self.program_session = null;
                }
            }
            try self.prepareExecutableArtifacts();
            try self.evaluateProgram(platform, self.executableRootCheckedArtifact());
        } else {
            // Only a compilation that publishes executable artifacts has a
            // program: `roc check`, `roc build` and `roc run` all do.
            const program_root = if (self.checked_program) self.executableRootCheckedArtifact() else null;
            try self.evaluateProgram(null, program_root);
        }
        self.traceTypeKeyMemory("postcheck");
    }

    /// Evaluate the checked program and its compile-time demands.
    fn evaluateProgram(
        self: *Coordinator,
        extra_cached: ?*const CheckedArtifact.CheckedModuleArtifact,
        program_root: ?*const CheckedArtifact.CheckedModuleArtifact,
    ) CoordinatorError!void {
        return self.evaluatePreparedModules(true, null, extra_cached, program_root);
    }

    fn checkCancelRequest(self: *const Coordinator) error{Canceled}!void {
        const request = self.cancel_request orelse return;
        if (request.load(.acquire)) return error.Canceled;
    }

    /// Whether the last checked-program finalization published a program.
    pub fn hasCheckedProgram(self: *const Coordinator) bool {
        return self.checked_program;
    }

    /// Whether the app root finished checking. A root that failed (for
    /// example as a dependent of a module whose source was rejected) has no
    /// checked artifact, so the build has no program; every checked module
    /// still finishes its independent compile-time work and every report is
    /// still emitted.
    pub fn appRootChecked(self: *Coordinator) bool {
        const app_root = self.findRootModule(.app) orelse self.findRootModule(.default_app) orelse return false;
        return app_root.mod.checkedArtifact() != null;
    }

    /// Whether a package's root module is an app or default app whose
    /// module environment exists.
    pub fn hasAppRoot(self: *Coordinator) bool {
        return self.findRootModule(.app) != null or self.findRootModule(.default_app) != null;
    }

    fn prepareExecutableArtifacts(self: *Coordinator) compile_package.PublishError!void {
        const app_root = self.findRootModule(.app) orelse self.findRootModule(.default_app) orelse return;
        const platform_root = self.findRootModule(.platform) orelse return;
        const app = app_root.mod.checkedArtifact().?;
        const platform = platform_root.mod.checkedArtifact().?;
        if (self.tryLoadCachedPlatformPairing(platform, app)) |loaded| {
            var paired = loaded.artifact;
            const paired_ptr = allocateCheckedArtifact(paired) catch |err| {
                paired.deinitRetainingModuleEnv(self.gpa);
                return err;
            };
            var owned = true;
            errdefer if (owned) destroyCheckedArtifact(paired_ptr, true);
            self.unregisterCheckedArtifact(platform_root.mod);
            try platform_root.mod.replaceWithPairedCheckedArtifact(paired_ptr, &self.retired_checked_artifacts, self.gpa);
            owned = false;
            try self.registerCheckedArtifact(platform_root.pkg, platform_root.mod);
            // The pairing's evaluation reports, rendered as the compilation
            // that stored them rendered them when it committed the pairing.
            platform_root.mod.cached_reports = loaded.reports;
            try check.module_reports.appendStored(
                self.gpa,
                &platform_root.mod.reports,
                platform_root.mod.moduleEnv().?,
                &platform_root.mod.cached_reports,
                platform_root.mod.path,
                &.{},
                null,
            );
            return;
        }
        self.platform_pairing_count += 1;
        var available = std.ArrayList(CheckedArtifact.ImportedModuleView).empty;
        defer available.deinit(self.gpa);
        // The index holds each key once and never the builtin module's, so
        // only the platform's own key needs skipping.
        try available.ensureTotalCapacity(self.gpa, self.checked_artifact_index.count() + 1);
        available.appendAssumeCapacity(CheckedArtifact.importedView(&self.builtin_modules.checked_artifact));
        var artifacts = self.checked_artifact_index.iterator();
        while (artifacts.next()) |entry| {
            if (std.mem.eql(u8, entry.key_ptr, &platform.key.bytes)) continue;
            const artifact = self.checkedArtifactByKey(.{ .bytes = entry.key_ptr.* }).?;
            available.appendAssumeCapacity(CheckedArtifact.importedView(artifact));
        }
        var paired = try CheckedArtifact.pairCheckedPlatform(self.gpa, platform, app, available.items, self.builtin_modules.checked_artifact.key.digest());
        var paired_owned = true;
        errdefer if (paired_owned) paired.deinitRetainingModuleEnv(self.gpa);
        const state = try self.gpa.create(messages.PendingEvaluationState);
        var state_owned = true;
        errdefer if (state_owned) self.gpa.destroy(state);
        var problems = try platform.evaluation_diagnostics.instantiate(self.gpa);
        errdefer if (state_owned) problems.deinit();
        var display_names = try platform.evaluation_diagnostics.instantiateImportMapping(self.gpa);
        errdefer if (state_owned) display_names.deinit();
        state.* = .{
            .allocator = self.gpa,
            .problems = problems,
            .import_mapping = display_names,
            .imported_envs = &.{},
            .reported_problem_count = 0,
        };
        const paired_ptr = try allocateCheckedArtifact(paired);
        paired_owned = false;
        var pointer_owned = true;
        errdefer if (pointer_owned) destroyCheckedArtifact(paired_ptr, true);
        self.unregisterCheckedArtifact(platform_root.mod);
        try platform_root.mod.replaceWithPairedCheckedArtifact(paired_ptr, &self.retired_checked_artifacts, self.gpa);
        pointer_owned = false;
        platform_root.mod.cached_reports = .{};
        platform_root.mod.pending_evaluation = state;
        state_owned = false;
        try self.registerCheckedArtifact(platform_root.pkg, platform_root.mod);
    }

    pub fn hasUserErrors(self: *const Coordinator) bool {
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                for (mod.reports.items) |rep| {
                    if (rep.severity.isError()) return true;
                }
            }
        }
        return false;
    }

    /// The name a package goes by in timing output: the app's shorthand for
    /// it, else the alphabetically first shorthand any package gives it,
    /// else its registered name (a URL for downloaded packages).
    fn packageTimingLabel(self: *const Coordinator, package_name: []const u8) []const u8 {
        if (self.app_package_name) |app_package_name| {
            if (std.mem.eql(u8, app_package_name, package_name)) return "app";
            if (self.packages.get(app_package_name)) |app_pkg| {
                if (shorthandFor(app_pkg, package_name)) |shorthand| return shorthand;
            }
        }
        var best: ?[]const u8 = null;
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const shorthand = shorthandFor(entry.value_ptr.*, package_name) orelse continue;
            if (best == null or std.mem.order(u8, shorthand, best.?) == .lt) best = shorthand;
        }
        return best orelse package_name;
    }

    /// The alphabetically first shorthand `pkg` declares for `package_name`.
    fn shorthandFor(pkg: *const PackageState, package_name: []const u8) ?[]const u8 {
        var best: ?[]const u8 = null;
        var shorthand_it = pkg.shorthands.iterator();
        while (shorthand_it.next()) |shorthand| {
            if (!std.mem.eql(u8, shorthand.value_ptr.*, package_name)) continue;
            const alias = shorthand.key_ptr.*;
            if (best == null or std.mem.order(u8, alias, best.?) == .lt) best = alias;
        }
        return best;
    }

    /// Return timing totals for frontend checking and post-check evaluation.
    pub fn getTimingInfo(self: *const Coordinator) compile_package.TimingInfo {
        var all_compile_time = eval.CompileTimeFinalization.Timing.init(self.roc_ctx.std_io);
        all_compile_time.addSnapshot(self.ctfe_timing.snapshot());
        all_compile_time.addSnapshot(self.module_ctfe_timing.snapshot());
        var slowest_type_checks: compile_package.SlowestTypeChecks = .{};
        var checking_work: compile_package.CheckingWork = .{};
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            const label = self.packageTimingLabel(pkg.name);
            for (pkg.modules.items) |*mod| {
                checking_work.add(mod.checking_work);
                if (mod.type_check_ns == 0) continue;
                slowest_type_checks.offer(label, mod.name, mod.type_check_ns);
            }
        }
        return .{
            .tokenize_parse_ns = self.total_parse_ns,
            .canonicalize_ns = self.total_canonicalize_ns,
            .canonicalize_diagnostics_ns = self.total_canonicalize_diag_ns,
            .type_checking_ns = self.total_typecheck_ns,
            .checking_work = checking_work,
            .check_diagnostics_ns = self.total_typecheck_diag_ns,
            .module_compile_time_evaluation_ns = self.module_ctfe_timing.snapshot().total_ns,
            .program_finalization_ns = self.program_finalization_ns,
            .compile_time_evaluation = self.ctfe_timing.snapshot(),
            .compile_time_counters = all_compile_time.snapshot(),
            .slowest_type_checks = slowest_type_checks,
        };
    }

    /// One entry yielded by `ReportIter`—a single diagnostic with the package
    /// and module it came from. Pointers borrow from the Coordinator's storage.
    /// The report may be appended to in place (e.g. to attach notes), but
    /// reports must not be added or removed while iterating.
    pub const ReportEntry = struct {
        package_name: []const u8,
        module_name: []const u8,
        report: *Report,
    };

    /// Iterator over every report from every module in every package.
    /// Borrows from `Coordinator` storage—do not add or remove reports
    /// while iterating.
    pub const ReportIter = struct {
        pkg_it: std.StringHashMap(*PackageState).Iterator,
        cur_pkg: ?*PackageState = null,
        module_idx: usize = 0,
        report_idx: usize = 0,

        pub fn next(self: *ReportIter) ?ReportEntry {
            while (true) {
                if (self.cur_pkg) |pkg| {
                    if (self.module_idx < pkg.modules.items.len) {
                        const mod = &pkg.modules.items[self.module_idx];
                        if (self.report_idx < mod.reports.items.len) {
                            const report = &mod.reports.items[self.report_idx];
                            self.report_idx += 1;
                            return .{
                                .package_name = pkg.name,
                                .module_name = mod.name,
                                .report = report,
                            };
                        }
                        self.module_idx += 1;
                        self.report_idx = 0;
                        continue;
                    }
                }
                const entry = self.pkg_it.next() orelse return null;
                self.cur_pkg = entry.value_ptr.*;
                self.module_idx = 0;
                self.report_idx = 0;
            }
        }
    };

    /// Iterate over every diagnostic produced during compilation.
    pub fn iterReports(self: *const Coordinator) ReportIter {
        return .{ .pkg_it = self.packages.iterator() };
    }

    pub fn executableRootCheckedArtifact(self: *Coordinator) *const check.CheckedArtifact.CheckedModuleArtifact {
        if (self.findRootModule(.platform)) |platform_root| {
            if (platform_root.mod.checkedArtifact()) |artifact| {
                if (artifact.checking_context_identity.platform_app_relation != null or
                    artifact.root_requests.requests.items().len > 0 or
                    artifact.provided_exports.exports.items().len > 0)
                {
                    return artifact;
                }
            }
        }
        return self.appRootCheckedArtifact();
    }

    pub fn appRootCheckedArtifact(self: *Coordinator) *const check.CheckedArtifact.CheckedModuleArtifact {
        const app_package_name = self.app_package_name orelse base.invariant("compile.coordinator.appRootCheckedArtifact called before markAppPackage", .{});
        return self.rootCheckedArtifact(app_package_name);
    }

    pub fn collectRelationArtifactViews(
        self: *Coordinator,
        allocator: Allocator,
        root_artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
        var views = std.ArrayList(check.CheckedArtifact.ImportedModuleView).empty;
        errdefer views.deinit(allocator);

        for (root_artifact.platform_required_bindings.bindings.items()) |binding| {
            const artifact = self.checkedArtifactByKey(binding.app_value.artifact) orelse base.invariant("compile.coordinator.collectRelationArtifactViews missing app artifact for platform relation", .{});
            try appendImportedArtifactViewIfMissing(&views, allocator, root_artifact.key, artifact);
        }

        return try views.toOwnedSlice(allocator);
    }

    const RootModuleRef = struct {
        pkg: *PackageState,
        mod: *ModuleState,
    };

    fn findRootModule(self: *Coordinator, kind: ModuleEnv.ModuleKind.Tag) ?RootModuleRef {
        var pkg_iter = self.packages.iterator();
        while (pkg_iter.next()) |entry| {
            const pkg = entry.value_ptr.*;
            const root_id = pkg.root_module_id orelse continue;
            const mod = pkg.getModule(root_id) orelse continue;
            const env = mod.moduleEnv() orelse continue;
            if (moduleKindTag(env.module_kind) == kind) return .{ .pkg = pkg, .mod = mod };
        }
        return null;
    }

    fn moduleKindTag(kind: ModuleEnv.ModuleKind) ModuleEnv.ModuleKind.Tag {
        return switch (kind) {
            .type_module => .type_module,
            .default_app => .default_app,
            .app => .app,
            .package => .package,
            .platform => .platform,
            .hosted => .hosted,
            .module => .module,
            .malformed => .malformed,
        };
    }

    pub fn checkedArtifactByKey(
        self: *Coordinator,
        key: check.CheckedArtifact.ModuleId,
    ) ?*const check.CheckedArtifact.CheckedModuleArtifact {
        if (std.mem.eql(u8, &self.builtin_modules.checked_artifact.key.bytes, &key.bytes)) {
            return &self.builtin_modules.checked_artifact;
        }

        const location = self.checked_artifact_index.get(key.bytes) orelse {
            for (self.retired_checked_artifacts.items) |retired| {
                if (std.mem.eql(u8, &retired.artifact.key.bytes, &key.bytes)) return retired.artifact;
            }
            return null;
        };
        const mod = location.module();
        const artifact = mod.checkedArtifact() orelse base.invariant("compile.coordinator checked artifact registry points at unpublished module {s}:{d}", .{ location.pkg.name, location.module_id });
        if (!std.mem.eql(u8, &artifact.key.bytes, &key.bytes)) {
            base.invariant("compile.coordinator checked artifact registry returned stale key for {s}:{d}", .{ location.pkg.name, location.module_id });
        }
        return artifact;
    }

    fn unregisterCheckedArtifact(self: *Coordinator, mod: *ModuleState) void {
        const artifact = mod.checkedArtifact() orelse return;
        const owner = self.checked_artifact_index.getPtr(artifact.key.bytes) orelse return;
        if (owner.module() != mod) return;

        // The module name participates in the checked identity and is
        // unique within each package. Only its namesakes can still own it.
        var replacement: ?ModuleRef = null;
        var packages = self.packages.valueIterator();
        while (packages.next()) |package| {
            const pkg = package.*;
            if (pkg == owner.pkg) continue;
            const id = pkg.getModuleId(mod.name) orelse continue;
            const candidate = pkg.getModule(id).?.checkedArtifact() orelse continue;
            if (!candidate.key.eql(artifact.key)) continue;
            if (replacement == null or std.mem.lessThan(u8, pkg.name, replacement.?.pkg.name)) {
                replacement = .{ .pkg = pkg, .module_id = id };
            }
        }
        if (replacement) |ref| {
            owner.* = ref;
        } else {
            _ = self.checked_artifact_index.remove(artifact.key.bytes);
        }
    }

    fn registerCheckedArtifact(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
    ) Allocator.Error!void {
        if (mod.checkedArtifact() == null) return;
        try self.checked_artifact_index.ensureUnusedCapacity(1);
        self.registerReservedCheckedArtifact(pkg, mod);
    }

    /// `registerCheckedArtifact` for a module that has an artifact, after the
    /// index reserved room for it. The first package in finalization order
    /// supplies the view, regardless of worker completion or cache hits.
    fn registerReservedCheckedArtifact(self: *Coordinator, pkg: *PackageState, mod: *ModuleState) void {
        const artifact = mod.checkedArtifact().?;
        const entry = self.checked_artifact_index.getOrPutAssumeCapacity(artifact.key.bytes);
        if (!entry.found_existing or std.mem.lessThan(u8, pkg.name, entry.value_ptr.pkg.name)) {
            const module_id = pkg.getModuleId(mod.name) orelse
                coordinatorInvariant("could not locate checked artifact module {s} in package {s}", .{ mod.name, pkg.name });
            std.debug.assert(pkg.getModule(module_id).? == mod);
            entry.value_ptr.* = .{ .pkg = pkg, .module_id = module_id };
        }
    }

    fn appendImportedArtifactViewIfMissing(
        views: *std.ArrayList(check.CheckedArtifact.ImportedModuleView),
        allocator: Allocator,
        root_key: check.CheckedArtifact.CheckedModuleArtifactKey,
        artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    ) Allocator.Error!void {
        if (std.mem.eql(u8, &artifact.key.bytes, &root_key.bytes)) return;
        for (views.items) |view| {
            if (std.mem.eql(u8, &view.key.bytes, &artifact.key.bytes)) return;
        }
        try views.append(allocator, check.CheckedArtifact.importedView(artifact));
    }

    /// Start the coordinator and spawn worker threads (for multi-threaded mode).
    /// max_threads <= 1 is treated as single-threaded (inline execution); callers
    /// that want auto-detection should resolve 0 to the CPU count before init.
    pub fn start(self: *Coordinator) (Allocator.Error || std.Thread.SpawnError)!void {
        if (self.mode == .single_threaded or self.max_threads <= 1) return;
        if (comptime !is_freestanding) {
            const n = if (self.max_threads == 0) base.cpu_count.workerCount() else self.max_threads;

            try self.workers.ensureTotalCapacity(self.gpa, n);
            var i: usize = 0;
            while (i < n) : (i += 1) {
                const th = std.Thread.spawn(.{ .stack_size = base.stack_budget.spawnStackSize() }, workerThread, .{ self, i }) catch |err| {
                    // A partially started pool must not outlive a failed start.
                    self.shutdown();
                    return err;
                };
                self.workers.appendAssumeCapacity(th);
            }
        }
    }

    /// Shutdown workers and wait for them to complete.
    ///
    /// Coordinator lifecycle and post-check session methods are single-owner;
    /// callers must not race shutdown against session begin or submission.
    /// Workers stop promptly: they finish their current task but do not
    /// pick up additional queued work.
    pub fn shutdown(self: *Coordinator) void {
        if (!threads_available) return;
        // Signal workers to stop before closing channels, so workers that
        // are between recv() calls see the flag and exit instead of
        // processing more buffered tasks.
        self.shutting_down.store(true, .release);

        // Close both channels to wake any workers blocked in recv()/send()
        self.result_channel.close();
        self.task_channel.close();

        // Wait for workers to finish
        for (self.workers.items) |w| {
            w.join();
        }
        self.workers.clearRetainingCapacity();
        // The coordinating thread's lanes go with the workers': lane state
        // is destroyed with the pool.
        if (thread_lanes == self.coordinator_lanes) thread_lanes = null;
        self.coordinator_lanes.deinit();
    }

    /// Enqueue a task for processing
    pub fn enqueueTask(self: *Coordinator, task: WorkerTask) Allocator.Error!void {
        if (comptime trace_build) {
            switch (task) {
                .parse => |t| std.debug.print("[COORD] ENQUEUE parse: pkg={s} module={s}\n", .{ t.package_name, t.module_name }),
                .canonicalize => |t| std.debug.print("[COORD] ENQUEUE canonicalize: pkg={s} module={s}\n", .{ t.package_name, t.module_name }),
                .type_check => |t| std.debug.print("[COORD] ENQUEUE type_check: pkg={s} module={s}\n", .{ t.package_name, t.module_name }),
                .post_check => {},
            }
        }
        // Increment inflight BEFORE sending to the channel. This ensures there is
        // no window where a worker could recv, execute, and the coordinator could
        // process the result (decrementing inflight) before we increment here.
        // Only do this when workers are actually running (same guard as start() and
        // the multi-threaded branch in coordinatorLoop). When max_threads <= 1 the
        // coordinator processes tasks inline and the single-threaded path never
        // decrements inflight, so incrementing here would make isComplete() hang.
        const has_workers = threads_available and self.mode == .multi_threaded and self.max_threads > 1;
        if (has_workers) {
            _ = self.inflight.fetchAdd(1, .monotonic);
        }
        // A check that only has to finish holds its whole checker until it
        // does, so it goes ahead of every check that has not started.
        const finishes_check = task == .type_check and task.type_check.part == .finish;
        const sent = if (finishes_check) self.task_channel.sendGrowableFirst(task) else self.task_channel.sendGrowable(task);
        sent catch |err| switch (err) {
            error.Closed => {
                if (has_workers) {
                    _ = self.inflight.fetchSub(1, .monotonic);
                }
                base.invariant("{s}", .{"task channel closed while enqueueing compiler work"});
            },
            error.OutOfMemory => {
                if (has_workers) {
                    _ = self.inflight.fetchSub(1, .monotonic);
                }
                return error.OutOfMemory;
            },
        };
    }

    /// Enqueue a parse task for a module
    pub fn enqueueParseTask(self: *Coordinator, pkg_name: []const u8, module_id: ModuleId) Allocator.Error!void {
        try self.enqueueParseTaskWith(pkg_name, module_id, null);
    }

    /// Enqueue the parse task of a module whose source dependency discovery
    /// already parsed; the task takes ownership of `discovered`.
    pub fn enqueueDiscoveredParseTask(self: *Coordinator, pkg_name: []const u8, module_id: ModuleId, discovered: DiscoveredParse) Allocator.Error!void {
        try self.enqueueParseTaskWith(pkg_name, module_id, discovered);
    }

    fn enqueueParseTaskWith(self: *Coordinator, pkg_name: []const u8, module_id: ModuleId, discovered: ?DiscoveredParse) Allocator.Error!void {
        errdefer if (discovered) |parsed| parsed.deinit();
        const pkg = self.packages.get(pkg_name) orelse {
            if (discovered) |parsed| parsed.deinit();
            return;
        };
        const mod = pkg.getModule(module_id) orelse {
            if (discovered) |parsed| parsed.deinit();
            return;
        };
        if (discovered) |parsed| {
            if (!std.mem.eql(u8, parsed.path, mod.path)) {
                base.invariant("discovered parse of {s} handed to module at {s}", .{ parsed.path, mod.path });
            }
        }

        mod.phase = .Parsing;

        try self.enqueueTask(.{
            .parse = .{
                .package_name = pkg.name, // Use pkg's owned name, not the passed-in reference
                .module_id = module_id,
                .module_name = mod.name,
                .path = mod.path,
                .source_dir = mod.canonicalSourceDir(),
                .package_root = if (pkg.root_module_id) |root_id|
                    if (pkg.getModule(root_id).?.source_dir_override) |source_root| source_root else pkg.root_dir
                else
                    pkg.root_dir,
                .module_role = mod.module_role,
                .depth = mod.depth,
                .validation = mod.validation,
                .expect_diagrams = self.expect_diagram_demand.ofModule(mod),
                .derived_needs_recording = self.derivedNeedsRecording(pkg),
                .is_entry_module = self.isEntryModule(pkg, module_id),
                .discovered = discovered,
            },
        });
    }

    /// Main coordinator loop - unified for single and multi-threaded modes
    pub fn coordinatorLoop(self: *Coordinator) CoordinatorError!void {
        errdefer self.shutdown();
        self.frontend_waits_for_results.store(true, .release);
        defer self.frontend_waits_for_results.store(false, .release);
        var iterations_without_progress: u32 = 0;

        while (!self.isComplete()) {
            // A worker thread ran out of memory while producing a result. It
            // cannot return the error itself, so it recorded the OOM here.
            if (self.worker_oom.load(.acquire)) return error.OutOfMemory;
            try self.checkCancelRequest();

            var made_progress = false;

            if (!threads_available or self.mode == .single_threaded or self.max_threads <= 1) {
                // Single-threaded: process tasks inline
                if (self.task_channel.tryRecv()) |task| {
                    const result = try self.executeTaskInline(task, self.inline_worker_allocs.taskAllocators());
                    self.inline_worker_allocs.resetArena();
                    try self.handleResult(result);
                    made_progress = true;
                }
            } else {
                // Multi-threaded: wait for a worker's result while a frontend
                // task is out. Every event the loop reacts to arrives as a
                // result: a task's result, a wake for a completion of the
                // module-object scheduler's session (`wakeFrontendLoop`), or a
                // wake from a worker that ran out of memory. A cancel request
                // is a flag its embedder sets without waking anyone, so a
                // cancellable compilation waits at most 10 ms at a time to
                // read it.
                const next_result = self.result_channel.tryRecv() orelse blk: {
                    if (self.frontendInflight() == 0) break :blk null;
                    if (self.cancel_request != null) break :blk self.result_channel.recvTimeout(10_000_000);
                    break :blk self.result_channel.recv();
                };
                if (next_result) |result| {
                    _ = self.inflight.fetchSub(1, .monotonic);
                    try self.handleResult(result);
                    made_progress = true;
                }
            }

            // If no progress was made, try to unblock modules waiting on external imports
            if (!made_progress) {
                if (try self.tryUnblockAllWaiting()) {
                    made_progress = true;
                } else if (self.frontendInflight() == 0 and (self.hasWorkers() or self.task_channel.isEmpty())) {
                    if (try self.resolveImportCycles()) made_progress = true;
                }
            }

            try self.advanceEarlyEvaluation();

            if (made_progress) {
                iterations_without_progress = 0;
            } else if (self.frontendInflight() > 0) {
                // A worker is still processing a task or has one queued.
                // `inflight` is incremented in enqueueTask before the task is
                // sent to the channel, so it covers both "queued" and
                // "executing". The wall-clock stuck check below would
                // false-positive on overloaded CI when a worker is merely
                // slow, so don't advance the counter while inflight > 0.
                iterations_without_progress = 0;
            } else {
                iterations_without_progress += 1;
                if (iterations_without_progress > 1000) {
                    if (comptime !threading.is_freestanding) {
                        const task_count = self.task_channel.len();
                        std.debug.print("Coordinator stuck: remaining={}, tasks={}, inflight={}\n", .{
                            self.total_remaining,
                            task_count,
                            self.inflight.load(.acquire),
                        });
                        // Print package/module states with detailed diagnostics
                        var pkg_it = self.packages.iterator();
                        while (pkg_it.next()) |entry| {
                            const pkg = entry.value_ptr.*;
                            std.debug.print("  Package {s}: remaining={}, modules={}\n", .{
                                pkg.name,
                                pkg.remaining_modules,
                                pkg.modules.items.len,
                            });
                            for (pkg.modules.items, 0..) |mod, i| {
                                std.debug.print("    Module {}: {s} phase=.{s} ext_imports={}\n", .{
                                    i,
                                    mod.name,
                                    @tagName(mod.phase),
                                    mod.external_imports.items.len,
                                });
                                // For non-Done modules, print additional diagnostics
                                if (mod.phase != .Done) {
                                    // Print local imports and their status
                                    if (mod.imports.items.len > 0) {
                                        std.debug.print("      local_imports ({}):", .{mod.imports.items.len});
                                        for (mod.imports.items) |edge| {
                                            if (pkg.getModule(edge.module_id)) |imp_mod| {
                                                std.debug.print(" {s}(.{s})", .{ imp_mod.name, @tagName(imp_mod.phase) });
                                            } else {
                                                std.debug.print(" <invalid id={}>", .{edge.module_id});
                                            }
                                        }
                                        std.debug.print("\n", .{});
                                    }
                                    // Print external imports and their readiness
                                    if (mod.external_imports.items.len > 0) {
                                        std.debug.print("      ext_imports ({}):", .{mod.external_imports.items.len});
                                        for (mod.external_imports.items) |edge| {
                                            const ready = externalEdgeReadiness(edge) != .waiting;
                                            std.debug.print(" {s}(ready={})", .{ edge.import_name, ready });
                                        }
                                        std.debug.print("\n", .{});
                                    }
                                }
                            }
                        }
                        std.debug.print("\n", .{});
                    }
                    base.invariant("{s}", .{"Coordinator stuck in infinite loop"});
                }
            }
        }
        self.frontend_complete = true;
        self.traceTypeKeyMemory("frontend");
    }

    /// Run only after all frontend tasks have released the worker pool. Imported
    /// prepared metadata was sufficient for checking; values now finalize in
    /// the explicit checked-module dependency order before cache publication.
    /// Finalize the prepared modules. `program_root` is the checked root of
    /// the program being compiled, when there is one: its entrypoint roots
    /// join compile-time evaluation in every command, so every command
    /// evaluates the same program.
    fn evaluatePreparedModules(
        self: *Coordinator,
        replay_cached_debug: bool,
        dependency_root: ?CheckedArtifact.CheckedModuleArtifactKey,
        extra_cached: ?*const CheckedArtifact.CheckedModuleArtifact,
        program_root: ?*const CheckedArtifact.CheckedModuleArtifact,
    ) CoordinatorError!void {
        const Entry = PreparedModuleEntry;
        var dependencies = std.AutoHashMap([32]u8, void).init(self.gpa);
        defer dependencies.deinit();
        if (dependency_root) |root_key| {
            var pending = std.ArrayList(CheckedArtifact.CheckedModuleArtifactKey).empty;
            defer pending.deinit(self.gpa);
            try pending.append(self.gpa, root_key);
            while (pending.pop()) |key| {
                const entry = try dependencies.getOrPut(key.bytes);
                if (entry.found_existing) continue;
                const artifact = self.checkedArtifactByKey(key.digest()).?;
                try pending.appendSlice(self.gpa, artifact.direct_import_module_keys.items());
            }
        }
        // A finalized artifact whose requested roots earlier compilations
        // left unevaluated joins this evaluation, which evaluates them
        // against that same checked artifact
        // (design.md "Every Requested Root Is Evaluated").
        var reopen = self.packages.iterator();
        while (reopen.next()) |package| {
            const reopen_pkg = package.value_ptr.*;
            for (reopen_pkg.modules.items) |*mod| {
                if (mod.pending_evaluation != null) continue;
                const artifact = mod.checkedArtifact() orelse continue;
                if (artifact.evaluation_state != .finalized or !artifact.hasUnevaluatedRequests(self.specialization_strategy)) continue;
                if (dependency_root != null and !dependencies.contains(artifact.key.bytes)) continue;
                // The platform-alone pass completed every demanded value.
                // A different strategy can still need its function form.
                if (artifact.hasUnboundPlatformRequirements()) {
                    for (artifact.root_requests.compile_time_schedule.items()) |request_order| {
                        const request = artifact.root_requests.requests.items()[request_order];
                        const root = artifact.compile_time_roots.root(request.compile_time_root.get().?);
                        if (root.needsEvaluation(self.specialization_strategy) and root.boxy_value == null and
                            (root.payload == .pending or root.payload == .unevaluated))
                        {
                            coordinatorInvariant("platform awaiting its app relation left compile-time roots unevaluated", .{});
                        }
                    }
                }
                const state = try self.reopenedEvaluationState(reopen_pkg, mod);
                errdefer state.deinit();
                try artifact.reopenForEvaluation(self.specialization_strategy);
                mod.pending_evaluation = state;
                mod.reopened_unevaluated = unevaluatedRequestCount(artifact, self.specialization_strategy);
            }
        }
        var entries = std.ArrayList(Entry).empty;
        defer entries.deinit(self.gpa);
        var packages = self.packages.iterator();
        while (packages.next()) |package| {
            const pkg = package.value_ptr.*;
            for (pkg.modules.items) |*mod| {
                if (mod.pending_evaluation != null and
                    (dependency_root == null or dependencies.contains(mod.checkedArtifact().?.key.bytes)))
                    try entries.append(self.gpa, .{ .pkg = pkg, .mod = mod });
            }
        }
        std.mem.sort(Entry, entries.items, {}, struct {
            fn lessThan(_: void, a: Entry, b: Entry) bool {
                const package_order = std.mem.order(u8, a.pkg.name, b.pkg.name);
                if (package_order != .eq) return package_order == .lt;
                return std.mem.lessThan(u8, a.mod.name, b.mod.name);
            }
        }.lessThan);
        const order = try self.gpa.alloc(usize, entries.items.len);
        defer self.gpa.free(order);
        try PreparedModuleGraph.orderModules(self.gpa, entries.items, order);
        var ordered_modules = std.ArrayList(eval.CompileTimeFinalization.ProgramModule).empty;
        defer ordered_modules.deinit(self.gpa);
        try ordered_modules.ensureTotalCapacity(self.gpa, order.len);
        for (order) |index| {
            const entry = entries.items[index];
            ordered_modules.appendAssumeCapacity(.{
                .module = entry.mod.checkedArtifact().?,
                .problem_store = &entry.mod.pending_evaluation.?.problems,
            });
        }
        var cached_debug_modules = std.ArrayList(*const CheckedArtifact.CheckedModuleArtifact).empty;
        defer cached_debug_modules.deinit(self.gpa);
        var cached_artifacts = self.checked_artifact_index.iterator();
        while (cached_artifacts.next()) |entry| {
            const artifact = self.checkedArtifactByKey(.{ .bytes = entry.key_ptr.* }).?;
            if (replay_cached_debug and artifact.evaluation_state == .finalized and artifact.compile_time_debug.entries.items().len != 0)
                try cached_debug_modules.append(self.gpa, artifact);
        }
        if (extra_cached) |artifact| {
            // A reopened composition replays its stored observations as one
            // of the modules this evaluation finalizes.
            if (artifact.evaluation_state == .finalized and artifact.compile_time_debug.entries.items().len != 0) try cached_debug_modules.append(self.gpa, artifact);
        }
        // An explicit runtime root set (a command that names its own roots,
        // such as `roc test`) is its own program. Every other command
        // evaluates the program its checked root declares.
        const explicit_runtime = if (self.runtime_lowering) |config| config.explicit_roots != null else false;
        // A compilation that pairs its app with the platform evaluates the
        // program's tests with it; the pre-pairing pass evaluates the
        // platform's own modules only.
        const test_modules = if (dependency_root == null) self.program_test_modules else &.{};
        if (ordered_modules.items.len == 0 and cached_debug_modules.items.len == 0 and program_root == null and test_modules.len == 0 and !explicit_runtime) return;

        // With no program, the first module in the explicit evaluation order
        // is the checked-program ownership anchor. Qualified requests retain
        // each root's actual checked module identity independently.
        const root = if (explicit_runtime)
            self.runtime_lowering.?.root_module orelse program_root orelse self.executableRootCheckedArtifact()
        else if (program_root) |program|
            program
        else if (ordered_modules.items.len != 0)
            ordered_modules.items[0].module
        else if (test_modules.len != 0)
            self.checkedArtifactByKey(test_modules[0].digest()) orelse coordinatorInvariant("program test module has no checked module data", .{})
        else
            cached_debug_modules.items[0];
        const relations = try self.collectRelationArtifactViews(self.gpa, root);
        defer self.gpa.free(relations);
        var imports = std.ArrayList(CheckedArtifact.ImportedModuleView).empty;
        defer imports.deinit(self.gpa);
        // The index holds each key once and never the builtin module's, so
        // only the root's own key needs skipping.
        try imports.ensureTotalCapacity(self.gpa, self.checked_artifact_index.count() + 1);
        try appendImportedArtifactViewIfMissing(&imports, self.gpa, root.key, &self.builtin_modules.checked_artifact);
        var artifacts = self.checked_artifact_index.iterator();
        while (artifacts.next()) |entry| {
            if (std.mem.eql(u8, entry.key_ptr, &root.key.bytes)) continue;
            const artifact = self.checkedArtifactByKey(.{ .bytes = entry.key_ptr.* }).?;
            if (rootRelationContainsArtifact(root, artifact.key.digest())) continue;
            imports.appendAssumeCapacity(CheckedArtifact.importedView(artifact));
        }
        std.mem.sort(CheckedArtifact.ImportedModuleView, imports.items, {}, struct {
            fn lessThan(_: void, a: CheckedArtifact.ImportedModuleView, b: CheckedArtifact.ImportedModuleView) bool {
                return std.mem.lessThan(u8, &a.key.bytes, &b.key.bytes);
            }
        }.lessThan);
        // The program's entrypoint roots, with everything any runtime
        // consumer of them materializes, whatever the command.
        const entrypoint_requests = if (!explicit_runtime and program_root != null)
            try lir.CheckedPipeline.selectPlatformEntrypointRoots(self.gpa, root.root_requests.runtimeRequests())
        else
            &.{};
        defer if (!explicit_runtime and program_root != null) self.gpa.free(entrypoint_requests);
        // Runtime entrypoints and compile-time discovery are distinct demands.
        // Tests are executable roots only when an explicit test consumer names
        // them; build/check retain their literal-validation obligations below.
        var discovery_requests = std.ArrayList(CheckedArtifact.RootRequest).empty;
        defer discovery_requests.deinit(self.gpa);
        var discovery_sources = std.ArrayList(CheckedArtifact.ModuleId).empty;
        defer discovery_sources.deinit(self.gpa);
        var program_requests = std.ArrayList(CheckedArtifact.RootRequest).empty;
        defer program_requests.deinit(self.gpa);
        var program_sources = std.ArrayList(CheckedArtifact.ModuleId).empty;
        defer program_sources.deinit(self.gpa);
        if (!explicit_runtime) {
            try program_requests.appendSlice(self.gpa, entrypoint_requests);
            try program_sources.appendNTimes(self.gpa, root.key.digest(), entrypoint_requests.len);
            for (test_modules) |key| {
                const artifact = self.checkedArtifactByKey(key.digest()) orelse
                    coordinatorInvariant("program test module has no checked module data", .{});
                for (artifact.root_requests.requests.items()) |request| {
                    // An expect reading a platform requirement runs only once
                    // the platform has its app; until then it demands nothing.
                    if (request.kind != .test_expect or request.requires_pairing) continue;
                    try discovery_requests.append(self.gpa, request);
                    try discovery_sources.append(self.gpa, key.digest());
                }
            }
        }
        const program_roots: lir.CheckedPipeline.RootRequestSet = if (explicit_runtime)
            self.runtime_lowering.?.explicit_roots.?
        else
            .{
                .requests = program_requests.items,
                .source_modules = program_sources.items,
                .include_provided_data_exports = true,
                .include_internal_static_data = true,
            };
        const runtime_roots: lir.CheckedPipeline.RootRequestSet = if (self.runtime_lowering) |config| config.explicit_roots orelse .{
            .requests = entrypoint_requests,
            .include_provided_data_exports = config.include_provided_data_exports,
            .include_internal_static_data = config.include_internal_static_data,
        } else .{};
        var options = compile_package.compileTimeFinalizationOptions(self.max_threads, &self.roc_ctx, &self.ctfe_timing, self.specialization_strategy);
        options.post_check_executor = self.postCheckExecutor();
        if (try self.boxyObjects()) |objects| {
            options.boxy_objects = objects.source();
            if (self.frontend_complete) try objects.settleNames();
            // Every module the root sees whose roots the cache already
            // completed can have its object built now.
            if (self.checked_program) try objects.offerPending();
        }
        options.cancel_request = self.cancel_request;
        options.keep_artifacts = self.keep_compile_time_artifacts;
        options.value_form_roots = self.value_form_roots;
        options.cached_debug_modules = cached_debug_modules.items;
        if (self.runtime_lowering) |config| {
            const configured = config.compile_time_discovery_roots;
            try discovery_requests.appendSlice(self.gpa, configured.requests);
            if (configured.source_modules.len == 0) {
                try discovery_sources.appendNTimes(self.gpa, root.key.digest(), configured.requests.len);
            } else {
                try discovery_sources.appendSlice(self.gpa, configured.source_modules);
            }
        }
        options.discovery_roots = .{ .requests = discovery_requests.items, .source_modules = discovery_sources.items };
        options.defer_debug_replay = !replay_cached_debug;
        options.debug_observer = self.debug_observer;
        options.compile_time_program_observer = self.compile_time_program_observer;
        var runtime_target: ?lir.CheckedPipeline.TargetConfig = if (self.runtime_lowering) |config| config.target else null;
        // An explicitly empty test execution subset has no runtime consumer.
        // Checking still finalizes every pending compile-time obligation.
        if (explicit_runtime and runtime_roots.requests.len == 0 and
            !runtime_roots.include_provided_data_exports and !runtime_roots.include_internal_static_data and
            runtime_roots.layout_requests.len == 0 and runtime_roots.static_data_requests.len == 0) runtime_target = null;
        if (runtime_target) |*target| target.post_check_executor = self.postCheckExecutor();
        var unfinalized = UnfinalizedReportDestinations{ .coordinator = self, .program_root = root.key.digest() };
        defer unfinalized.deinit();
        options.unfinalized_reports = .{ .context = &unfinalized, .module = UnfinalizedReportDestinations.module };
        // The program evaluation completes every module the evaluation
        // during checking took, so it replays and persists that
        // evaluation's observations and reports where it reported.
        if (dependency_root == null) if (self.early_evaluation) |early| {
            options.early_evaluation = early;
            if (self.boxy_objects.?.names_restarted) early.resetImages();
            try unfinalized.adopt(&self.early_reports);
        };
        const lowering_set: lir.CheckedPipeline.CheckedModuleSet = .{ .root = CheckedArtifact.loweringViewWithRelations(root, relations), .imports = imports.items };
        std.debug.assert(self.program_session == null);
        self.program_session = try eval.CompileTimeFinalization.finalizeProgram(
            self.gpa,
            ordered_modules.items,
            lowering_set,
            program_roots,
            runtime_roots,
            runtime_target,
            options,
        );
        // The objects are read by the link and filed by this evaluation;
        // committing the modules below writes what the units read.
        const CtfeTiming = eval.CompileTimeFinalization.Timing;
        if (dependency_root == null) if (self.early_evaluation) |early| {
            early.destroy();
            self.early_evaluation = null;
        };
        const units_wait_started = CtfeTiming.startStep(&self.ctfe_timing);
        if (self.boxy_objects) |*objects| {
            if (dependency_root != null) {
                // Platform-only evaluation can leave app units waiting for
                // roots evaluated after pairing. Join the readers currently
                // running before publishing values; queued units resume in
                // program evaluation, which joins every unit below.
                try objects.waitUntil({}, BoxyObjects.nothingRunning);
            } else {
                try objects.waitAll();
            }
        }
        CtfeTiming.finishStep(&self.ctfe_timing, units_wait_started, .units_wait);
        var stores = std.ArrayList(PendingStore).empty;
        defer stores.deinit(self.gpa);
        var report_arena = base.SingleThreadArena.init(self.gpa);
        defer report_arena.deinit();
        const commit_started = CtfeTiming.startStep(&self.ctfe_timing);
        for (entries.items) |entry| try self.commitPreparedModule(entry.mod, &stores, report_arena.allocator());
        CtfeTiming.finishStep(&self.ctfe_timing, commit_started, .module_commit);
        const cache_writes_started = CtfeTiming.startStep(&self.ctfe_timing);
        try self.writePendingStores(stores.items);
        CtfeTiming.finishStep(&self.ctfe_timing, cache_writes_started, .cache_writes);
        try unfinalized.commit();
    }

    fn cacheEnabled(self: *const Coordinator) bool {
        const manager = self.cache_manager orelse return false;
        return manager.config.enabled;
    }

    /// The roots a compilation under `strategy` has yet to evaluate
    /// (`CheckedModuleArtifact.hasUnevaluatedRequests`).
    fn unevaluatedRequestCount(artifact: *const CheckedArtifact.CheckedModuleArtifact, strategy: base.SpecializationStrategy) usize {
        var count: usize = 0;
        for (artifact.root_requests.compile_time_schedule.items()) |request_order| {
            const request = artifact.root_requests.requests.items()[request_order];
            const root = request.compile_time_root.get() orelse continue;
            if (artifact.compile_time_roots.root(root).needsEvaluation(strategy)) count += 1;
        }
        return count;
    }

    /// The evaluation state of a cached module this compilation reopens: its
    /// entry's problems, which it already reported, and the imports and
    /// display names its reports render with, so the reports it adds and the
    /// entry it writes again are those of one uninterrupted evaluation. A
    /// pairing's reports render without imports, as when it was composed.
    fn reopenedEvaluationState(self: *Coordinator, pkg: *PackageState, mod: *ModuleState) Allocator.Error!*messages.PendingEvaluationState {
        const state = try UnfinalizedReportDestinations.newState(self);
        errdefer state.deinit();
        if (mod.checkedArtifact().?.pairing_arena == null) state.imported_envs = try self.buildTypecheckImportedEnvs(pkg, mod, self.gpa);
        const stored = &mod.cached_reports;
        if (stored.isEmpty()) return state;
        var problems = try stored.instantiateProblems(self.gpa);
        errdefer problems.deinit();
        var import_mapping = try stored.instantiateImportMapping(self.gpa);
        errdefer import_mapping.deinit();
        state.problems.deinit();
        state.problems = problems;
        state.import_mapping.deinit();
        state.import_mapping = import_mapping;
        state.reported_problem_count = problems.problems.items.len;
        state.checking = stored.*;
        return state;
    }

    /// Report destinations of the evaluation during checking for the modules
    /// its programs reach that no evaluation of this compilation completes,
    /// and for the Builtin module: one problem store each, held apart from
    /// the modules' evaluation states until the program evaluation adopts
    /// them (`UnfinalizedReportDestinations.adopt`), so the modules this
    /// compilation commits are exactly the ones it evaluates.
    const EarlyReportDestinations = struct {
        coordinator: ?*Coordinator = null,
        states: std.AutoArrayHashMapUnmanaged([32]u8, *messages.PendingEvaluationState) = .empty,

        fn module(context: *anyopaque, key: CheckedArtifact.ModuleId) Allocator.Error!eval.CompileTimeFinalization.ReportDestination {
            const self: *EarlyReportDestinations = @ptrCast(@alignCast(context));
            const coord = self.coordinator.?;
            const entry = try self.states.getOrPut(coord.gpa, key.bytes);
            if (!entry.found_existing) {
                entry.value_ptr.* = UnfinalizedReportDestinations.newState(coord) catch |err| {
                    self.states.swapRemoveAt(entry.index);
                    return err;
                };
            }
            const builtin_artifact = &coord.builtin_modules.checked_artifact;
            const artifact = if (builtin_artifact.key.digest().eql(key)) builtin_artifact else UnfinalizedReportDestinations.moduleState(coord, key).checkedArtifact().?;
            return .{ .module = artifact, .problem_store = &entry.value_ptr.*.problems };
        }

        fn deinit(self: *EarlyReportDestinations, gpa: Allocator) void {
            for (self.states.values()) |state| state.deinit();
            self.states.deinit(gpa);
        }
    };

    /// What decides which modules the evaluation during checking takes,
    /// read from the build's complete module set.
    const EarlyPlan = struct {
        /// Names more than one module of the build has, with the Builtin
        /// module's: such modules can be one checked identity under two
        /// packages, or be named in the link by their content identities,
        /// which only the finished link shows (`BoxyObjects.settleNames`).
        shared_names: std.StringHashMapUnmanaged(void) = .empty,
        /// The modules a platform-only evaluation completes before the
        /// program's when the build pairs an app with its platform: the
        /// platform root's import closure.
        platform_closure: std.AutoHashMapUnmanaged(*const ModuleState, void) = .empty,
        /// The platform root, when the build pairs an app with its platform.
        platform_root: ?*const ModuleState = null,
        /// Whether a platform-only evaluation can run, once the platform root
        /// is checked: when the platform root is prepared with compile-time
        /// requests of its own (`Coordinator.finishCheckedProgram`). The
        /// modules of `platform_closure`, and those seeing one, are taken
        /// only when it cannot.
        platform_pass: enum { undecided, possible, impossible } = .impossible,
        /// Eligible modules in or seeing `platform_closure`, waiting for the
        /// platform root to be checked.
        platform_waiters: std.ArrayList(*EarlyCandidate) = .empty,
        /// Modules whose checked result the plan has read.
        checked: std.AutoHashMapUnmanaged(*const ModuleState, void) = .empty,
        /// Modules with every compile-time root complete: restored complete
        /// from the checked cache, checked with none to evaluate, or
        /// completed by the evaluation during checking.
        complete: std.AutoHashMapUnmanaged(*const ModuleState, void) = .empty,
        /// The eligible modules waiting for each module to complete.
        waiters: std.AutoHashMapUnmanaged(*const ModuleState, std.ArrayList(*EarlyCandidate)) = .empty,
        /// Eligible modules whose seen modules are all complete, not taken
        /// yet.
        ready: std.ArrayList(*EarlyCandidate) = .empty,
        /// Every eligible module, for teardown.
        candidates: std.ArrayList(*EarlyCandidate) = .empty,

        fn deinit(self: *EarlyPlan, gpa: Allocator) void {
            self.shared_names.deinit(gpa);
            self.platform_closure.deinit(gpa);
            self.platform_waiters.deinit(gpa);
            self.checked.deinit(gpa);
            self.complete.deinit(gpa);
            var lists = self.waiters.valueIterator();
            while (lists.next()) |list| list.deinit(gpa);
            self.waiters.deinit(gpa);
            self.ready.deinit(gpa);
            for (self.candidates.items) |candidate| {
                gpa.free(candidate.views);
                gpa.destroy(candidate);
            }
            self.candidates.deinit(gpa);
        }
    };

    /// A module the evaluation during checking can take once every module
    /// its lowering sees is complete.
    const EarlyCandidate = struct {
        mod: *ModuleState,
        /// The views of the modules its lowering sees.
        views: []const CheckedArtifact.ImportedModuleView,
        /// Seen modules not complete yet.
        remaining: u32,
    };

    /// Whether every module of the build is known: every module is parsed,
    /// so every import is registered, and every import of another package
    /// names its module.
    fn everyModuleKnown(self: *Coordinator) bool {
        var packages = self.packages.iterator();
        while (packages.next()) |entry| {
            for (entry.value_ptr.*.modules.items) |*mod| {
                if (mod.phase == .Parse or mod.phase == .Parsing) return false;
                for (mod.external_imports.items) |edge| if (edge.target == null) return false;
            }
        }
        return true;
    }

    fn buildEarlyPlan(self: *Coordinator) Allocator.Error!EarlyPlan {
        var plan: EarlyPlan = .{};
        errdefer plan.deinit(self.gpa);
        var seen = std.StringHashMapUnmanaged(void).empty;
        defer seen.deinit(self.gpa);
        try seen.put(self.gpa, self.builtin_modules.builtin_module.env.module_name, {});
        var packages = self.packages.iterator();
        while (packages.next()) |entry| {
            for (entry.value_ptr.*.modules.items) |*mod| {
                if ((try seen.getOrPut(self.gpa, mod.name)).found_existing) try plan.shared_names.put(self.gpa, mod.name, {});
            }
        }
        const pairs = self.findRootModule(.platform) != null and (self.findRootModule(.app) != null or self.findRootModule(.default_app) != null);
        if (pairs) {
            const platform = self.findRootModule(.platform).?;
            plan.platform_root = platform.mod;
            plan.platform_pass = .undecided;
            var work = std.ArrayList(ModuleRef).empty;
            defer work.deinit(self.gpa);
            try work.append(self.gpa, .{ .pkg = platform.pkg, .module_id = platform.pkg.root_module_id.? });
            while (work.pop()) |ref| {
                const mod = ref.module();
                if ((try plan.platform_closure.getOrPut(self.gpa, mod)).found_existing) continue;
                for (mod.imports.items) |edge| try work.append(self.gpa, .{ .pkg = ref.pkg, .module_id = edge.module_id });
                for (mod.external_imports.items) |edge| try work.append(self.gpa, edge.target.?.module);
            }
        }
        return plan;
    }

    /// The evaluation during checking, once every module of the build is
    /// known, when the compilation has module objects to run it against.
    fn earlyEvaluation(self: *Coordinator) CoordinatorError!?*eval.CompileTimeFinalization.EarlyEvaluation {
        if (self.early_evaluation) |early| return early;
        if (self.frontend_complete or !self.evaluate_during_checking) return null;
        const objects = try self.boxyObjects() orelse return null;
        if (!self.everyModuleKnown()) return null;
        self.early_plan = try self.buildEarlyPlan();
        self.early_reports.coordinator = self;
        var options = compile_package.compileTimeFinalizationOptions(self.max_threads, &self.roc_ctx, &self.ctfe_timing, .boxy);
        options.post_check_executor = self.postCheckExecutor();
        options.boxy_objects = objects.source();
        options.cancel_request = self.cancel_request;
        options.value_form_roots = self.value_form_roots;
        options.debug_observer = self.debug_observer;
        options.compile_time_program_observer = self.compile_time_program_observer;
        options.unfinalized_reports = .{ .context = &self.early_reports, .module = EarlyReportDestinations.module };
        self.early_evaluation = try eval.CompileTimeFinalization.EarlyEvaluation.create(self.gpa, options);
        // The modules checked before every module was known.
        var packages = self.packages.iterator();
        while (packages.next()) |entry| {
            for (entry.value_ptr.*.modules.items) |*mod| {
                if (mod.checkedArtifact() != null) try self.earlyModuleChecked(mod);
            }
        }
        return self.early_evaluation;
    }

    /// Hand the evaluation during checking every module it can take now,
    /// and advance its programs, until neither makes progress.
    fn advanceEarlyEvaluation(self: *Coordinator) CoordinatorError!void {
        const early = try self.earlyEvaluation() orelse return;
        const plan = &self.early_plan.?;
        while (true) {
            while (plan.ready.pop()) |candidate| {
                if (try self.acceptEarlyModule(early, candidate)) try self.earlyModuleCompleted(candidate.mod);
            }
            if (!try early.step()) return;
            const completed = try early.takeCompleted();
            defer self.gpa.free(completed);
            for (completed) |artifact| {
                const location = self.checked_artifact_index.get(artifact.key.bytes) orelse
                    coordinatorInvariant("the evaluation during checking completed a module the coordinator does not hold", .{});
                try self.earlyModuleCompleted(location.module());
            }
        }
    }

    /// Read `mod`'s checked result into the plan: a module with every root
    /// complete releases the modules waiting for it, and an eligible module
    /// waits for the modules its lowering sees that are not complete.
    /// Eligible: not a root module, and neither it nor a module its lowering
    /// sees has platform requirements or a name another module shares; one
    /// in or seeing the platform root's import closure also waits for the
    /// platform root, and is taken only when no platform-only evaluation
    /// can run (`decidePlatformPass`). Its roots are read here, at checking,
    /// before any evaluation writes them.
    fn earlyModuleChecked(self: *Coordinator, mod: *ModuleState) CoordinatorError!void {
        const plan = &self.early_plan.?;
        if ((try plan.checked.getOrPut(self.gpa, mod)).found_existing) return;
        const artifact = mod.checkedArtifact().?;
        if (plan.platform_root == mod) try self.decidePlatformPass(artifact);
        if (!artifact.hasUnevaluatedRequests(.boxy)) return self.earlyModuleCompleted(mod);
        // A module restored from the checked cache with roots left is
        // reopened by the program evaluation.
        if (mod.pending_evaluation == null) return;
        if (self.moduleIsRoot(mod) or !earlyEligibleModule(plan, mod, artifact)) return;
        const views = try self.collectImportedArtifactViews(self.gpa, artifact);
        var views_owned = true;
        defer if (views_owned) self.gpa.free(views);
        const builtin_key = self.builtin_modules.checked_artifact.key.digest();
        var sees_platform = plan.platform_closure.contains(mod);
        for (views) |view| {
            if (view.key.digest().eql(builtin_key)) continue;
            const seen = self.seenModule(view);
            if (!earlyEligibleModule(plan, seen, seen.checkedArtifact().?)) return;
            if (plan.platform_closure.contains(seen)) sees_platform = true;
        }
        if (sees_platform and plan.platform_pass == .possible) return;
        try plan.candidates.ensureUnusedCapacity(self.gpa, 1);
        const candidate = try self.gpa.create(EarlyCandidate);
        candidate.* = .{ .mod = mod, .views = views, .remaining = 0 };
        plan.candidates.appendAssumeCapacity(candidate);
        views_owned = false;
        for (views) |view| {
            if (view.key.digest().eql(builtin_key)) continue;
            const seen = self.seenModule(view);
            if (plan.complete.contains(seen)) continue;
            const waiting = try plan.waiters.getOrPut(self.gpa, seen);
            if (!waiting.found_existing) waiting.value_ptr.* = .empty;
            try waiting.value_ptr.append(self.gpa, candidate);
            candidate.remaining += 1;
        }
        if (sees_platform and plan.platform_pass == .undecided) {
            try plan.platform_waiters.append(self.gpa, candidate);
            candidate.remaining += 1;
        }
        if (candidate.remaining == 0) try plan.ready.append(self.gpa, candidate);
    }

    /// Decide from the checked platform root whether a platform-only
    /// evaluation can run. When it cannot, the platform's modules are
    /// evaluated with the program's, exactly as during checking, so the
    /// modules waiting for the decision are released.
    fn decidePlatformPass(self: *Coordinator, platform: *const CheckedArtifact.CheckedModuleArtifact) Allocator.Error!void {
        const plan = &self.early_plan.?;
        const possible = platform.evaluation_state == .prepared and platform.root_requests.compile_time_schedule.items().len != 0;
        plan.platform_pass = if (possible) .possible else .impossible;
        defer plan.platform_waiters.clearRetainingCapacity();
        if (possible) return;
        for (plan.platform_waiters.items) |candidate| {
            candidate.remaining -= 1;
            if (candidate.remaining == 0) try plan.ready.append(self.gpa, candidate);
        }
    }

    fn seenModule(self: *Coordinator, view: CheckedArtifact.ImportedModuleView) *ModuleState {
        const location = self.checked_artifact_index.get(view.key.bytes) orelse
            coordinatorInvariant("a checked module's lowering sees a module the coordinator does not hold", .{});
        return location.module();
    }

    /// `mod` has every compile-time root complete: release the eligible
    /// modules waiting for it.
    fn earlyModuleCompleted(self: *Coordinator, mod: *ModuleState) Allocator.Error!void {
        const plan = &self.early_plan.?;
        if ((try plan.complete.getOrPut(self.gpa, mod)).found_existing) return;
        const entry = plan.waiters.fetchRemove(mod) orelse return;
        var list = entry.value;
        defer list.deinit(self.gpa);
        for (list.items) |candidate| {
            candidate.remaining -= 1;
            if (candidate.remaining == 0) try plan.ready.append(self.gpa, candidate);
        }
    }

    fn earlyEligibleModule(plan: *const EarlyPlan, mod: *const ModuleState, artifact: *const CheckedArtifact.CheckedModuleArtifact) bool {
        if (plan.shared_names.contains(mod.name)) return false;
        return artifact.platform_type_inputs.requirements.items().len == 0;
    }

    /// Hand `candidate` to the evaluation during checking, with the seen
    /// modules this compilation commits. Whether its roots are complete.
    fn acceptEarlyModule(
        self: *Coordinator,
        early: *eval.CompileTimeFinalization.EarlyEvaluation,
        candidate: *const EarlyCandidate,
    ) CoordinatorError!bool {
        const mod = candidate.mod;
        const views = candidate.views;
        var program_modules = std.ArrayList(eval.CompileTimeFinalization.ProgramModule).empty;
        defer program_modules.deinit(self.gpa);
        try program_modules.append(self.gpa, .{ .module = mod.checkedArtifact().?, .problem_store = &mod.pending_evaluation.?.problems });
        for (views) |view| {
            const location = self.checked_artifact_index.get(view.key.bytes) orelse continue;
            const seen = location.module();
            const state = seen.pending_evaluation orelse continue;
            try program_modules.append(self.gpa, .{ .module = seen.checkedArtifact().?, .problem_store = &state.problems });
        }
        return early.accept(program_modules.items, views);
    }

    /// Report destinations for checked modules whose finalization completed
    /// in an earlier compilation. A literal such a module owns can still be
    /// rejected by a specialization this program makes of it where no
    /// literal argument root of any module converts it at that type: an
    /// instantiation checking records no edge for, such as a platform's call
    /// of the app's procedure, a stored function value, or a target derived
    /// from a function's type (design.md "Literal Arguments"). The report
    /// joins that module's reports without touching its cached result, since
    /// every compilation that makes the specialization evaluates it again.
    ///
    /// The builtin module belongs to no package, so its reports render against
    /// its own source and join the reports of the program's root module.
    const UnfinalizedReportDestinations = struct {
        coordinator: *Coordinator,
        program_root: CheckedArtifact.ModuleId,
        modules: std.ArrayList(*ModuleState) = .empty,
        builtin_problems: ?*messages.PendingEvaluationState = null,

        fn newState(coord: *Coordinator) Allocator.Error!*messages.PendingEvaluationState {
            const state = try coord.gpa.create(messages.PendingEvaluationState);
            state.* = .{
                .allocator = coord.gpa,
                .problems = check.problem.Store.initEmpty(coord.gpa),
                .import_mapping = @import("types").import_mapping.ImportMapping.init(coord.gpa),
                .imported_envs = &.{},
                .reported_problem_count = 0,
            };
            return state;
        }

        fn moduleState(coord: *Coordinator, key: CheckedArtifact.ModuleId) *ModuleState {
            const location = coord.checked_artifact_index.get(key.bytes) orelse
                coordinatorInvariant("compile-time report named a checked module the coordinator does not hold", .{});
            return location.module();
        }

        fn module(context: *anyopaque, key: CheckedArtifact.ModuleId) Allocator.Error!eval.CompileTimeFinalization.ReportDestination {
            const self: *UnfinalizedReportDestinations = @ptrCast(@alignCast(context));
            const coord = self.coordinator;
            const builtin_artifact = &coord.builtin_modules.checked_artifact;
            if (builtin_artifact.key.digest().eql(key)) {
                if (self.builtin_problems == null) self.builtin_problems = try newState(coord);
                return .{ .module = builtin_artifact, .problem_store = &self.builtin_problems.?.problems };
            }
            const mod = moduleState(coord, key);
            if (mod.pending_evaluation == null) {
                const state = try newState(coord);
                mod.pending_evaluation = state;
                self.modules.append(coord.gpa, mod) catch |err| {
                    state.deinit();
                    mod.pending_evaluation = null;
                    return err;
                };
            }
            return .{ .module = mod.checkedArtifact().?, .problem_store = &mod.pending_evaluation.?.problems };
        }

        /// Take the destinations the evaluation during checking reported
        /// to, so this evaluation's reports to the same modules join them.
        fn adopt(self: *UnfinalizedReportDestinations, early: *EarlyReportDestinations) Allocator.Error!void {
            const coord = self.coordinator;
            try self.modules.ensureUnusedCapacity(coord.gpa, early.states.count());
            const builtin_key = coord.builtin_modules.checked_artifact.key.digest();
            var states = early.states.iterator();
            while (states.next()) |entry| {
                if (builtin_key.eql(.{ .bytes = entry.key_ptr.* })) {
                    std.debug.assert(self.builtin_problems == null);
                    self.builtin_problems = entry.value_ptr.*;
                    continue;
                }
                const mod = moduleState(coord, .{ .bytes = entry.key_ptr.* });
                // The evaluation during checking reports here only for a
                // module no evaluation of this compilation completes.
                std.debug.assert(mod.pending_evaluation == null);
                mod.pending_evaluation = entry.value_ptr.*;
                self.modules.appendAssumeCapacity(mod);
            }
            early.states.clearRetainingCapacity();
        }

        fn commit(self: *UnfinalizedReportDestinations) Allocator.Error!void {
            const coord = self.coordinator;
            if (self.builtin_problems) |state| {
                defer {
                    state.deinit();
                    self.builtin_problems = null;
                }
                const root_mod = moduleState(coord, self.program_root);
                var rb = try check.ReportBuilder.initEvaluation(
                    coord.gpa,
                    coord.builtin_modules.builtin_module.env,
                    &state.problems,
                    "Builtin.roc",
                    &.{},
                    &state.import_mapping,
                );
                defer rb.deinit();
                for (state.problems.problems.items) |problem| {
                    try root_mod.reports.append(coord.gpa, try rb.build(problem));
                }
            }
            while (self.modules.pop()) |mod| {
                const state = mod.pending_evaluation.?;
                defer {
                    state.deinit();
                    mod.pending_evaluation = null;
                }
                var rb = try check.ReportBuilder.initEvaluation(
                    coord.gpa,
                    mod.moduleEnv().?,
                    &state.problems,
                    mod.path,
                    state.imported_envs,
                    &state.import_mapping,
                );
                defer rb.deinit();
                for (state.problems.problems.items) |problem| {
                    try mod.reports.append(coord.gpa, try rb.build(problem));
                }
            }
        }

        fn deinit(self: *UnfinalizedReportDestinations) void {
            if (self.builtin_problems) |state| state.deinit();
            for (self.modules.items) |mod| {
                mod.pending_evaluation.?.deinit();
                mod.pending_evaluation = null;
            }
            self.modules.deinit(self.coordinator.gpa);
        }
    };

    /// A finalized module's checked entry, written by a worker after commit.
    const PendingStore = struct {
        coordinator: *Coordinator,
        mod: *ModuleState,
        artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
        reports: check.CheckedReports,
        fn run(context: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
            const self: *PendingStore = @ptrCast(@alignCast(context));
            self.coordinator.storeCheckedModuleInCache(self.mod, self.artifact, &self.reports);
            return null;
        }
    };

    /// Write every pending store, on the post-check workers where the
    /// coordinator has them. Only task acceptance can fail here; individual
    /// cache-write failures are recorded by PendingStore.run.
    fn writePendingStores(self: *Coordinator, stores: []PendingStore) Allocator.Error!void {
        if (stores.len == 0) return;
        if (self.hasWorkers()) {
            var session = try self.postCheckExecutor().begin();
            defer {
                // Accepted writers borrow stores until their callbacks finish,
                // including when a later submission fails.
                while (session.outstanding != 0) _ = session.receive();
                session.end();
            }
            var next: usize = 0;
            var received: usize = 0;
            while (received < stores.len) {
                while (next < stores.len and session.canSubmit()) : (next += 1) {
                    try session.submit(.{ .id = next, .context = &stores[next], .run = PendingStore.run });
                }
                _ = session.receive();
                received += 1;
            }
        } else {
            for (stores) |*store| _ = PendingStore.run(store, undefined);
        }
    }

    /// Whether any requested root of `artifact` is unevaluated under some
    /// specialization strategy, so a later compilation can reopen it.
    fn hasUnevaluatedRequestsUnderAnyStrategy(artifact: *const CheckedArtifact.CheckedModuleArtifact) bool {
        for (artifact.root_requests.compile_time_schedule.items()) |request_order| {
            const request = artifact.root_requests.requests.items()[request_order];
            const root = request.compile_time_root.get() orelse continue;
            const payload = artifact.compile_time_roots.root(root).payload;
            if (payload == .unevaluated or payload == .pending) return true;
        }
        return false;
    }

    /// Commit a finalized module and, when its checked entry can reproduce
    /// everything it reported, queue that entry's write. `report_arena` holds
    /// the queued entries' reports until they are written.
    fn commitPreparedModule(self: *Coordinator, mod: *ModuleState, stores: *std.ArrayList(PendingStore), report_arena: Allocator) CoordinatorError!void {
        const state = mod.pending_evaluation.?;
        const artifact = mod.checkedArtifact().?;
        try eval.CompileTimeFinalization.finishPendingExhaustiveness(artifact, &state.problems);
        artifact.evaluation_state = .finalized;
        try artifact.verifyComplete();

        const env = mod.moduleEnv().?;
        var rb = try check.ReportBuilder.initEvaluation(
            self.gpa,
            env,
            &state.problems,
            mod.path,
            state.imported_envs,
            &state.import_mapping,
        );
        defer rb.deinit();
        const problems = state.problems.problems.items;
        for (problems[state.reported_problem_count..]) |problem| {
            try mod.reports.append(self.gpa, try rb.build(problem));
        }
        if (artifact.hasUnboundPlatformRequirements()) {
            var diagnostics = try CheckedArtifact.EvaluationDiagnostics.fromStore(artifact.canonical_names.allocator, &state.problems);
            errdefer diagnostics.deinit(artifact.canonical_names.allocator);
            try diagnostics.setImportMapping(artifact.canonical_names.allocator, &state.import_mapping);
            artifact.evaluation_diagnostics.deinit(artifact.canonical_names.allocator);
            artifact.evaluation_diagnostics = diagnostics;
        }
        // A reopened cache entry is published again only when this
        // compilation evaluated roots it lacked.
        const evaluated_more = if (mod.reopened_unevaluated) |before| unevaluatedRequestCount(artifact, self.specialization_strategy) < before else true;
        mod.reopened_unevaluated = null;
        // The entry reproduces every report checking and evaluation added;
        // a problem it cannot reproduce (`unreproducible_reports`) keeps it
        // from being written. Evaluation reports
        // are stored only once no later compilation can reopen the entry, so
        // a hit never adds evaluation reports after stored ones in an order
        // a single evaluation would not produce.
        const checking_count = state.checking.checking_problem_count;
        const evaluation_reported = state.problems.problems.items.len != checking_count;
        const reproducible = !state.problems.unreproducible_reports and
            !(evaluation_reported and hasUnevaluatedRequestsUnderAnyStrategy(artifact));
        if (reproducible and evaluated_more and self.cacheEnabled()) {
            const reports: check.CheckedReports = if (state.problems.problems.items.len == 0)
                .{}
            else
                try check.CheckedReports.fromStore(report_arena, state.checking.outcome, @intCast(checking_count), &state.problems, &state.import_mapping);
            if (artifact.pairing_arena == null) {
                try stores.append(self.gpa, .{
                    .coordinator = self,
                    .mod = mod,
                    .artifact = artifact,
                    .reports = reports,
                });
            } else self.storePlatformPairingInCache(artifact, &reports);
        }
        state.deinit();
        mod.pending_evaluation = null;
    }

    /// Try to unblock all modules waiting on external imports
    /// Returns true if any module was unblocked
    fn tryUnblockAllWaiting(self: *Coordinator) Allocator.Error!bool {
        var any_unblocked = false;
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items, 0..) |*mod, idx| {
                if (mod.phase == .WaitingOnImports) {
                    const old_phase = mod.phase;
                    try self.tryUnblock(pkg, @intCast(idx));
                    if (mod.phase != old_phase) {
                        any_unblocked = true;
                    }
                }
            }
        }
        return any_unblocked;
    }

    /// Resolve every import cycle once no task is queued or running.
    ///
    /// Modules in an import cycle wait on each other, so they are still pending
    /// when the scheduler goes idle. By then every registered module has been
    /// parsed and has registered its imports, so each package's local import
    /// graph is complete, and its cycles are exactly the strongly connected
    /// components of its pending modules that contain an import edge. Deciding
    /// on the complete graph makes the outcome independent of the order in
    /// which modules were discovered and scheduled.
    ///
    /// Every import edge inside such a component is rejected the way import
    /// resolution rejects an import: each member reports the cycle and is
    /// checked with those imports bound as missing, while its other imports
    /// and every module that imports it proceed normally.
    fn resolveImportCycles(self: *Coordinator) Allocator.Error!bool {
        var resolved_any = false;
        var pkg_it = self.packages.iterator();
        while (pkg_it.next()) |entry| {
            if (try self.resolvePackageImportCycles(entry.value_ptr.*)) resolved_any = true;
        }
        return resolved_any;
    }

    /// Find the import cycles among one package's pending modules with an
    /// iterative Tarjan traversal, then reject the edges inside each cycle.
    fn resolvePackageImportCycles(self: *Coordinator, pkg: *PackageState) Allocator.Error!bool {
        const modules = pkg.modules.items;
        // Visit indices and cycle numbers are issued from one, so zero marks
        // an unvisited module.
        const unvisited: u32 = 0;

        const visit_index = try self.gpa.alloc(u32, modules.len);
        defer self.gpa.free(visit_index);
        @memset(visit_index, unvisited);
        const lowlink = try self.gpa.alloc(u32, modules.len);
        defer self.gpa.free(lowlink);
        var on_stack = try std.DynamicBitSetUnmanaged.initEmpty(self.gpa, modules.len);
        defer on_stack.deinit(self.gpa);

        const Frame = struct {
            module_id: ModuleId,
            next_edge: u32,
        };
        var frames = std.ArrayList(Frame).empty;
        defer frames.deinit(self.gpa);
        var component_stack = std.ArrayList(ModuleId).empty;
        defer component_stack.deinit(self.gpa);

        // Members of each cyclic component, stored contiguously and delimited
        // by `cycle_ends`.
        var cycle_members = std.ArrayList(ModuleId).empty;
        defer cycle_members.deinit(self.gpa);
        var cycle_ends = std.ArrayList(u32).empty;
        defer cycle_ends.deinit(self.gpa);

        var next_visit: u32 = 1;
        for (modules, 0..) |*root, root_index| {
            if (root.completion != .pending or visit_index[root_index] != unvisited) continue;

            visit_index[root_index] = next_visit;
            lowlink[root_index] = next_visit;
            next_visit += 1;
            on_stack.set(root_index);
            try component_stack.append(self.gpa, @intCast(root_index));
            try frames.append(self.gpa, .{ .module_id = @intCast(root_index), .next_edge = 0 });

            while (frames.items.len > 0) {
                const frame = &frames.items[frames.items.len - 1];
                const current = frame.module_id;
                const imports = modules[current].imports.items;
                if (frame.next_edge < imports.len) {
                    const target = imports[frame.next_edge].module_id;
                    frame.next_edge += 1;
                    if (modules[target].completion != .pending) continue;
                    if (visit_index[target] == unvisited) {
                        visit_index[target] = next_visit;
                        lowlink[target] = next_visit;
                        next_visit += 1;
                        on_stack.set(target);
                        try component_stack.append(self.gpa, target);
                        try frames.append(self.gpa, .{ .module_id = target, .next_edge = 0 });
                    } else if (on_stack.isSet(target)) {
                        lowlink[current] = @min(lowlink[current], visit_index[target]);
                    }
                    continue;
                }

                _ = frames.pop();
                if (frames.items.len > 0) {
                    const parent = frames.items[frames.items.len - 1].module_id;
                    lowlink[parent] = @min(lowlink[parent], lowlink[current]);
                }
                if (lowlink[current] != visit_index[current]) continue;

                const component_start = cycle_members.items.len;
                while (true) {
                    const member = component_stack.pop().?;
                    on_stack.unset(member);
                    try cycle_members.append(self.gpa, member);
                    if (member == current) break;
                }
                const is_cycle = cycle_members.items.len - component_start > 1 or
                    moduleImportsModule(&modules[current], current);
                if (is_cycle) {
                    try cycle_ends.append(self.gpa, @intCast(cycle_members.items.len));
                } else {
                    cycle_members.shrinkRetainingCapacity(component_start);
                }
            }
        }

        if (cycle_ends.items.len == 0) return false;

        // `visit_index` is no longer needed, so it records each cycle member's
        // cycle number, counted from one; every other module keeps
        // `unvisited` there.
        @memset(visit_index, unvisited);
        var members_start: u32 = 0;
        for (cycle_ends.items, 1..) |members_end, cycle_number| {
            for (cycle_members.items[members_start..members_end]) |member| visit_index[member] = @intCast(cycle_number);
            members_start = members_end;
        }

        for (cycle_members.items) |member| {
            try self.rejectImportsWithinCycle(pkg, member, visit_index);
        }
        for (cycle_members.items) |member| {
            try self.tryUnblock(pkg, member);
        }
        return true;
    }

    fn moduleImportsModule(mod: *const ModuleState, target: ModuleId) bool {
        for (mod.imports.items) |edge| {
            if (edge.module_id == target) return true;
        }
        return false;
    }

    /// Report the cycle on one of its members and turn that member's imports of
    /// modules in its own cycle into rejected imports.
    fn rejectImportsWithinCycle(
        self: *Coordinator,
        pkg: *PackageState,
        member_id: ModuleId,
        component_of: []const u32,
    ) Allocator.Error!void {
        const member = &pkg.modules.items[member_id];
        if (member.phase != .WaitingOnImports) {
            coordinatorInvariant(
                "import cycle member '{s}' was in phase {s}",
                .{ member.name, @tagName(member.phase) },
            );
        }
        const component = component_of[member_id];

        var rejected_names = std.ArrayList(u8).empty;
        defer rejected_names.deinit(self.gpa);
        var rejected_count: usize = 0;
        for (member.imports.items) |edge| {
            if (component_of[edge.module_id] != component) continue;
            if (rejected_count > 0) try rejected_names.appendSlice(self.gpa, ", ");
            try rejected_names.append(self.gpa, '`');
            try rejected_names.appendSlice(self.gpa, edge.import_name);
            try rejected_names.append(self.gpa, '`');
            rejected_count += 1;
        }
        try member.rejected_imports.ensureUnusedCapacity(self.gpa, rejected_count);

        const headline = if (rejected_count == 1)
            try std.fmt.allocPrint(
                self.gpa,
                "The import {s} leads back to this module through an import cycle. Cycles between modules are not allowed, so this import is unavailable.",
                .{rejected_names.items},
            )
        else
            try std.fmt.allocPrint(
                self.gpa,
                "The imports {s} lead back to this module through an import cycle. Cycles between modules are not allowed, so these imports are unavailable.",
                .{rejected_names.items},
            );
        defer self.gpa.free(headline);
        var report = try Report.init(self.gpa, "Import Cycle Detected", headline, .runtime_error, .source);
        errdefer report.deinit();
        try member.reports.append(self.gpa, report);

        var kept: usize = 0;
        for (member.imports.items) |edge| {
            if (component_of[edge.module_id] != component) {
                member.imports.items[kept] = edge;
                kept += 1;
                continue;
            }
            const target = &pkg.modules.items[edge.module_id];
            const dependent_index = std.mem.findScalar(ModuleId, target.dependents.items, member_id) orelse
                coordinatorInvariant(
                    "module '{s}' imported '{s}' without being its dependent",
                    .{ member.name, target.name },
                );
            _ = target.dependents.orderedRemove(dependent_index);
            member.rejected_imports.appendAssumeCapacity(.{ .import_name = edge.import_name });
        }
        member.imports.shrinkRetainingCapacity(kept);
        // Removing edges can leave a marked module unreachable; the next
        // `reachableFromRoots` marks again from the roots.
        self.clearReachableFromRoots();
    }

    /// Check if all work is complete.
    ///
    /// Thread-safety: This is only called from the coordinator thread.
    /// `total_remaining` is only mutated by the coordinator, so it's always fresh.
    /// `inflight` is incremented *before* a task enters the channel and decremented
    /// only when the coordinator processes the result, so there is no window where
    /// inflight is 0 while work is still pending. The `isEmpty` check is therefore
    /// redundant but kept as a defensive invariant.
    pub fn isComplete(self: *Coordinator) bool {
        // Post-check tasks run alongside the frontend; a frontend task in
        // the channel counts as in flight, and the inline path counts none.
        return self.total_remaining == 0 and self.frontendInflight() == 0 and (self.hasWorkers() or self.task_channel.isEmpty());
    }

    /// An entry module compiled from a staged copy of the user's file.
    pub const StagedEntry = struct {
        /// The staged copy's absolute path, as module tasks carry it.
        staged_path: []const u8,
        /// The user's file.
        user_path: []const u8,
        /// How the staged copy's lines map to the user's file.
        source_map: base.StagedSourceMap,
    };

    /// The path a crash report names for a module at `path`.
    fn crashReportPath(self: *const Coordinator, path: []const u8) []const u8 {
        const staged = self.staged_entry orelse return path;
        return if (std.mem.eql(u8, path, staged.staged_path)) staged.user_path else path;
    }

    /// The line map of a module at `path` when it is the staged entry.
    fn stagedSourceMap(self: *const Coordinator, path: []const u8) ?base.StagedSourceMap {
        const staged = self.staged_entry orelse return null;
        return if (std.mem.eql(u8, path, staged.staged_path)) staged.source_map else null;
    }

    /// Execute a task inline with explicit worker allocators.
    fn executeTaskInline(self: *Coordinator, task: WorkerTask, allocators: WorkerTaskAllocators) Allocator.Error!WorkerResult {
        switch (task) {
            .parse => |t| {
                const ice = base.ice_context.enter(.{ .phase = .parse, .module_name = t.module_name, .module_path = self.crashReportPath(t.path) });
                defer ice.leave();
                return self.executeParse(t, allocators);
            },
            .canonicalize => |t| {
                const ice = base.ice_context.enter(.{ .phase = .canonicalize, .module_name = t.module_name, .module_path = self.crashReportPath(t.path) });
                defer ice.leave();
                return self.executeCanonicalize(t, allocators);
            },
            .type_check => |t| {
                const ice = base.ice_context.enter(.{ .phase = .type_check, .module_name = t.module_name, .module_path = self.crashReportPath(t.path) });
                defer ice.leave();
                return self.executeTypeCheck(t, allocators);
            },
            .post_check => coordinatorInvariant("post-check tasks run through the post-check executor, never executeTaskInline", .{}),
        }
    }

    /// A stage-independent view over the persistent compilation workers.
    /// A session may be opened on any thread, a running task included; its
    /// owner runs the session's queued tasks itself while it waits for a
    /// completion none of the workers has delivered. A command that stops
    /// early shuts the coordinator down while workers still run tasks (the
    /// module objects a build no longer needs, say); a session such a task
    /// opens then has its owner run every one of its tasks.
    pub fn postCheckExecutor(self: *Coordinator) post_check_executor.Executor {
        if (self.shutting_down.load(.acquire)) {
            base.invariant("{s}", .{"post-check executor requested after the coordinator shut down"});
        }
        if (thread_lanes == null or !thread_lanes.?.worker) thread_lanes = self.coordinator_lanes;
        return .{
            .context = self,
            .worker_count = self.workerCount(),
            .lane_count = (self.max_threads + 1) * max_lane_depth,
            .beginFn = beginPostCheckSession,
            .submitFn = submitPostCheckTask,
            .receiveFn = receivePostCheckCompletion,
            .tryReceiveFn = tryReceivePostCheckCompletion,
            .endFn = endPostCheckSession,
        };
    }

    /// Whether worker threads run the tasks the coordinator enqueues; the
    /// coordinator thread runs them itself otherwise.
    fn hasWorkers(self: *const Coordinator) bool {
        return threads_available and self.mode == .multi_threaded and self.workers.items.len > 0;
    }

    /// The threads that take post-check tasks: the workers, or this thread.
    fn workerCount(self: *const Coordinator) usize {
        return if (self.hasWorkers()) self.workers.items.len else 1;
    }

    fn sessionBoxAllocator(self: *const Coordinator) Allocator {
        return if (threads_available) thread_safe_allocator else self.gpa;
    }

    fn beginPostCheckSession(context: *anyopaque) Allocator.Error!*anyopaque {
        const self: *Coordinator = @ptrCast(@alignCast(context));
        const box = self.free_session_boxes.tryRecv() orelse blk: {
            const allocator = self.sessionBoxAllocator();
            const box = try allocator.create(SessionBox);
            errdefer allocator.destroy(box);
            // A session has at most `worker_count` tasks out, so neither
            // channel fills.
            const capacity = self.workerCount() + 1;
            box.* = .{
                .tasks = try Channel(post_check_executor.Task).init(allocator, capacity, self.roc_ctx.std_io),
                .completions = undefined,
            };
            errdefer box.tasks.deinit();
            box.completions = try Channel(post_check_executor.Completion).init(allocator, capacity, self.roc_ctx.std_io);
            errdefer box.completions.deinit();
            self.all_session_boxes.sendGrowable(box) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.Closed => base.invariant("{s}", .{"a post-check session began after the coordinator's boxes closed"}),
            };
            break :blk box;
        };
        box.frame = base.ice_context.innermost();
        return box;
    }

    fn submitPostCheckTask(context: *anyopaque, handle: *anyopaque, task: post_check_executor.Task) Allocator.Error!void {
        const self: *Coordinator = @ptrCast(@alignCast(context));
        const box: *SessionBox = @ptrCast(@alignCast(handle));
        if (!self.hasWorkers()) {
            box.tasks.send(task) catch base.invariant("{s}", .{"a post-check session's task queue refused a task within its window"});
            return;
        }
        // Reserve under the wake queue's lock before accepting the task. An
        // older token can take the task as soon as it is queued, so nothing
        // after that point may fail. Workers release the wake queue's lock
        // before taking the session queue's lock; this is the same lock order.
        var wake = self.task_channel.reserveSendGrowable() catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            // Shutdown closed the workers' queue while the task that owns
            // this session was still running, so its owner runs the tasks.
            error.Closed => {
                box.tasks.send(task) catch base.invariant("{s}", .{"a post-check session's task queue refused a task within its window"});
                return;
            },
        };
        defer wake.deinit();
        // The session window guarantees room in this preallocated queue.
        box.tasks.send(task) catch base.invariant("{s}", .{"a post-check session's task queue refused a task within its window"});
        wake.commit(.{ .post_check = box });
    }

    /// Run `task` of `box` on this thread, on the lane of the current
    /// nesting depth, and deliver its completion.
    fn runSessionTask(box: *SessionBox, task: post_check_executor.Task) void {
        const lanes = thread_lanes orelse base.invariant("{s}", .{"a post-check task ran on a thread without lanes"});
        if (lanes.depth == max_lane_depth) base.invariant("{s}", .{"post-check sessions nested deeper than a thread's lanes"});
        const depth = lanes.depth;
        lanes.depth += 1;
        defer lanes.depth -= 1;
        const allocs = lanes.at(depth);
        const ice = if (box.frame) |frame| base.ice_context.enter(frame) else null;
        defer if (ice) |guard| guard.leave();
        const lane_id = lanes.laneId(depth);
        const value = task.run(task.context, .{
            .id = lane_id,
            .allocator = allocs.taskAllocators().module,
            .scratch = allocs.taskAllocators().scratch,
            .lane_state = &allocs.post_check_lane_state,
        });
        allocs.resetArena();
        box.completions.send(.{ .id = task.id, .worker_id = lane_id, .value = value }) catch base.invariant("{s}", .{"a post-check session's completions refused a completion within its window"});
        if (box.wakes) |coordinator| if (lanes.worker) coordinator.wakeFrontendLoop();
    }

    /// Wake the frontend loop, while it waits for a worker's result, to take
    /// a completion of the module-object scheduler's session: a finished
    /// unit or compile-time program lets the evaluation during checking
    /// continue. The wake is a result like any other, counted in flight
    /// until the loop receives it; one a worker sends as the loop stops
    /// waiting is received by the loop's next run, if any.
    fn wakeFrontendLoop(self: *Coordinator) void {
        if (!self.frontend_waits_for_results.load(.acquire)) return;
        _ = self.inflight.fetchAdd(1, .monotonic);
        self.result_channel.send(.wake) catch {
            // Shutdown closed the channel, so nothing will receive it.
            _ = self.inflight.fetchSub(1, .monotonic);
        };
    }

    fn receivePostCheckCompletion(_: *anyopaque, handle: *anyopaque) post_check_executor.Completion {
        const box: *SessionBox = @ptrCast(@alignCast(handle));
        while (true) {
            if (box.completions.tryRecv()) |completion| return completion;
            // Nobody else submits to this session, so once its queue is
            // empty every task of it is running on another thread, which
            // delivers the completion this wait is for.
            if (box.tasks.tryRecv()) |task| {
                runSessionTask(box, task);
                continue;
            }
            return box.completions.recv() orelse base.invariant("{s}", .{"a post-check session's completions closed while a task was out"});
        }
    }

    fn tryReceivePostCheckCompletion(_: *anyopaque, handle: *anyopaque) ?post_check_executor.Completion {
        const box: *SessionBox = @ptrCast(@alignCast(handle));
        return box.completions.tryRecv();
    }

    fn endPostCheckSession(context: *anyopaque, handle: *anyopaque) void {
        const self: *Coordinator = @ptrCast(@alignCast(context));
        const box: *SessionBox = @ptrCast(@alignCast(handle));
        std.debug.assert(box.tasks.isEmpty() and box.completions.isEmpty());
        box.frame = null;
        box.wakes = null;
        self.free_session_boxes.sendGrowable(box) catch |err| switch (err) {
            // The box stays in `all_session_boxes` for teardown.
            error.OutOfMemory, error.Closed => {},
        };
    }

    /// The frontend tasks queued or running.
    fn frontendInflight(self: *const Coordinator) usize {
        return self.inflight.load(.acquire);
    }

    fn createOwnedSemanticResult(
        allocator: Allocator,
        env: *ModuleEnv,
        publication: messages.TypeCheckedPublication,
    ) Allocator.Error!*messages.OwnedSemanticModuleData {
        const semantic = try allocator.create(messages.OwnedSemanticModuleData);
        semantic.* = .{
            .module_env = env,
            .publication = publication,
        };
        return semantic;
    }

    fn appendReportOwned(allocator: Allocator, reports: *std.ArrayList(Report), report: Report) Allocator.Error!void {
        var owned = report;
        errdefer owned.deinit();
        try reports.append(allocator, owned);
    }

    /// Release worker-owned discovered-import lists that will not reach the
    /// coordinator.
    fn releaseDiscoveredImports(
        allocator: Allocator,
        local_imports: *std.ArrayList(DiscoveredLocalImport),
        external_imports: *std.ArrayList(DiscoveredExternalImport),
    ) void {
        for (local_imports.items) |imp| {
            allocator.free(imp.import_name);
            switch (imp.target) {
                .resolved => |resolved| {
                    allocator.free(resolved.module_name);
                    allocator.free(resolved.path);
                },
                .rejected => {},
            }
        }
        local_imports.deinit(allocator);
        local_imports.* = std.ArrayList(DiscoveredLocalImport).empty;
        for (external_imports.items) |imp| allocator.free(imp.import_name);
        external_imports.deinit(allocator);
        external_imports.* = std.ArrayList(DiscoveredExternalImport).empty;
    }

    fn destroyModuleEnvAndSource(env: *ModuleEnv) void {
        const env_alloc = env.gpa;
        const source = env.common.source;
        env.deinit();
        env_alloc.destroy(env);
        if (source.len > 0) env_alloc.free(@constCast(source));
    }

    fn sourceFileStateForParseReadError(err: error{ AccessDenied, FileNotFound, IoError, StreamTooLong }) watch_inputs.State {
        return switch (err) {
            error.FileNotFound => .missing,
            error.AccessDenied, error.IoError, error.StreamTooLong => .unreadable,
        };
    }

    /// Serialize `value` into `writer`, allocating all scratch from `arena_alloc`.
    /// `T.Serialized` is appended first as the relocation header, then `serialize`
    /// fills it and appends the rest as iovecs. The caller gathers `writer` into the
    /// final cache buffer once all bodies are built, so this never materializes the
    /// serialized body in its own allocation.
    fn serializeForCache(
        comptime T: type,
        value: *const T,
        writer: *CompactWriter,
        arena_alloc: Allocator,
    ) Allocator.Error!void {
        const serialized = try writer.appendAlloc(arena_alloc, T.Serialized);
        try serialized.serialize(value, arena_alloc, writer);
    }

    /// The digests of every checked module of this compilation, its link.
    /// Register the constant store of every checked module of this build
    /// with `index`, the images a link's constant pool places (design.md
    /// "Constant Pool").
    pub fn registerConstStores(self: *Coordinator, index: *check.ConstStore.ImageIndex) Allocator.Error!void {
        try index.addStore(&self.builtin_modules.checked_artifact.const_store);
        var packages = self.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*mod| {
                if (mod.checkedArtifact()) |artifact| try index.addStore(&artifact.const_store);
            }
        }
    }

    pub fn boxyLinkDigests(self: *Coordinator) Allocator.Error!boxy_interface.Digests {
        var artifacts = std.ArrayList(*const CheckedModuleArtifact).empty;
        defer artifacts.deinit(self.gpa);
        try artifacts.append(self.gpa, &self.builtin_modules.checked_artifact);
        var packages = self.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*mod| {
                if (mod.checkedArtifact()) |artifact| try artifacts.append(self.gpa, artifact);
            }
        }
        const embedded: boxy_unit.EmbeddedUnits = if (self.boxy_object_lowering) |lowering| lowering.embedded else .none;
        return try boxy_interface.Digests.init(self.gpa, self.roc_ctx.std_io, artifacts.items, embedded);
    }

    fn checkedModuleCacheKey(
        self: *Coordinator,
        env: *const ModuleEnv,
        imported_artifacts: []const check.CheckedArtifact.PublishImportArtifact,
        platform_requirement_context: ?check.CheckedArtifact.PlatformRequirementContextKey,
        explicit_roots: []const check.CheckedArtifact.ExplicitRootRequestInput,
        validation: can.Can.Validation,
    ) Allocator.Error!check.CheckedArtifact.CheckedModuleArtifactKey {
        return check.CheckedArtifact.checkedModuleKeyFromModuleEnv(
            self.gpa,
            env,
            .{
                .imports = imported_artifacts,
                .platform_requirement_context = platform_requirement_context,
                .explicit_roots = explicit_roots,
                .validation = validation,
            },
        );
    }

    /// The canonicalized-module cache key for one module's canonicalization
    /// inputs. Computed once, in the parse task, and carried through the parse
    /// result into the canonicalize task, so the key an entry is stored under
    /// is by construction the key the probe missed on.
    fn canonicalizedModuleCacheKey(
        self: *const Coordinator,
        source_digest: base.SourceDigest,
        module_name: []const u8,
        module_role: ModuleEnv.ModuleRole,
        validation: can.Can.Validation,
        expect_diagrams: ModuleEnv.ExpectDiagrams,
        derived_needs_recording: ModuleEnv.DerivedNeedsRecording,
        is_entry_module: bool,
    ) [32]u8 {
        return cache_key_mod.canonicalizedModuleCacheKey(.{
            .source_digest = source_digest,
            .module_basename = base.module_path.getModuleBasename(module_name),
            .is_entry_module = is_entry_module,
            .module_role = module_role,
            .validation = validation,
            .expect_diagrams = expect_diagrams,
            .derived_needs_recording = derived_needs_recording,
            .compiler_version = self.compiler_version,
            .entry_version_hash = canonicalized_module_entry_version_hash,
        }).bytes;
    }

    /// Store one module's canonicalization output under `cache_key`.
    ///
    /// Called from the canonicalize task, with the env exactly as
    /// canonicalization left it: before the file-import drain reads anything
    /// from disk, before the coordinator stamps the package-qualified display
    /// identity, and before the platform hosted transform. Those three are
    /// workspace or filesystem input, so none of them belongs in an entry this
    /// key names. A module with diagnostics is stored like any other: a warm
    /// cache must produce the same reports a cold one does.
    fn storeCanonicalizedModuleInCache(
        self: *Coordinator,
        task_allocs: WorkerTaskAllocators,
        cache_key: [32]u8,
        env: *const ModuleEnv,
        parse_record: canonicalized_cache_entry.ParseStageRecord,
    ) void {
        const manager = self.cache_manager orelse return;
        if (!manager.config.enabled) return;

        const scratch = task_allocs.scratch;
        const entries_dir = self.cache_entry_dirs.canonicalized orelse {
            manager.recordStoreFailureFor(.canonicalized);
            return;
        };

        var arena = base.SingleThreadArena.init(task_allocs.result);
        defer arena.deinit();
        const arena_alloc = arena.allocator();

        // The env body is padded to the serialization alignment so the
        // parse-stage record after it starts aligned and is read in place.
        var env_writer = CompactWriter.init();
        serializeForCache(ModuleEnv, env, &env_writer, arena_alloc) catch {
            manager.recordStoreFailureFor(.canonicalized);
            return;
        };
        env_writer.padToAlignment(arena_alloc, CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) catch {
            manager.recordStoreFailureFor(.canonicalized);
            return;
        };
        var record_writer = CompactWriter.init();
        canonicalized_cache_entry.write(parse_record, arena_alloc, &record_writer) catch {
            manager.recordStoreFailureFor(.canonicalized);
            return;
        };

        const env_len = env_writer.total_bytes;
        const record_len = record_writer.total_bytes;

        // Both bodies stream from their writers' borrowed columns; only the
        // header is materialized.
        var header: [canonicalized_module_cache_header_len]u8 = undefined;
        writeCanonicalizedModuleCacheHeader(&header, cache_key, env_len, record_len);

        const Entry = struct {
            header: []const u8,
            env: *const CompactWriter,
            record: *const CompactWriter,

            fn write(raw: *const anyopaque, destination: *std.Io.Writer) std.Io.Writer.Error!void {
                const entry: *const @This() = @ptrCast(@alignCast(raw));
                try destination.writeAll(entry.header);
                try entry.env.writeTo(destination);
                try entry.record.writeTo(destination);
            }
        };
        const entry = Entry{ .header = &header, .env = &env_writer, .record = &record_writer };
        manager.storeStreamIn(
            scratch,
            .canonicalized,
            cache_key,
            .{ .context = &entry, .write = Entry.write },
            header.len + env_len + record_len,
            entries_dir,
            env.module_name,
        );
    }

    fn resolvedDirectImportsHaveCheckedOutput(
        env: *const ModuleEnv,
        checked_imports: []const check.CheckedArtifact.PublishImportArtifact,
    ) bool {
        for (env.imports.imports.items(), 0..) |_, i| {
            const import_idx: CIR.Import.Idx = @fromBackingInt(@intCast(@as(u32, @intCast(i))));
            const resolved_module_idx = env.imports.getResolvedModule(import_idx) orelse continue;

            var found = false;
            for (checked_imports) |checked_import| {
                if (checked_import.module_idx == resolved_module_idx) {
                    found = true;
                    break;
                }
            }
            if (!found) return false;
        }

        return true;
    }

    fn storePlatformPairingInCache(self: *Coordinator, artifact: *const CheckedArtifact.CheckedModuleArtifact, reports: *const check.CheckedReports) void {
        const manager = self.cache_manager orelse return;
        if (!manager.config.enabled) return;
        const app_root = self.findRootModule(.app) orelse self.findRootModule(.default_app).?;
        const app = app_root.mod.checkedArtifact().?;
        const key = cache_key_mod.platformPairingCacheKey(artifact.key, app.key);
        const directory = self.cache_entry_dirs.platform_pairing orelse {
            manager.recordStoreFailure();
            return;
        };
        var arena = base.SingleThreadArena.init(manager.allocator);
        defer arena.deinit();
        const allocator = arena.allocator();
        var writer = CompactWriter.init();
        const header = writer.appendAlloc(allocator, CheckedArtifact.PlatformPairing.Serialized) catch {
            manager.recordStoreFailure();
            return;
        };
        header.serialize(artifact, allocator, &writer) catch {
            manager.recordStoreFailure();
            return;
        };
        var reports_writer = CompactWriter.init();
        if (!reports.isEmpty()) serializeForCache(check.CheckedReports, reports, &reports_writer, allocator) catch {
            manager.recordStoreFailure();
            return;
        };
        const artifact_len = writer.total_bytes;
        const reports_len = reports_writer.total_bytes;
        const artifact_padding = if (reports_len == 0) 0 else checkedModuleCacheBodyPadding(artifact_len);
        const bytes = allocator.alloc(u8, checked_module_cache_header_len + artifact_len + artifact_padding + reports_len) catch {
            manager.recordStoreFailure();
            return;
        };
        writeCheckedModuleCacheHeader(.platform_pairing, bytes[0..checked_module_cache_header_len], key, 0, artifact_len, reports_len, @splat(0));
        var offset: usize = checked_module_cache_header_len;
        _ = writer.writeToBuffer(bytes[offset..][0..artifact_len]) catch unreachable; // bytes was allocated with every body's length after the header
        offset += artifact_len;
        @memset(bytes[offset..][0..artifact_padding], 0);
        offset += artifact_padding;
        if (reports_len != 0) _ = reports_writer.writeToBuffer(bytes[offset..][0..reports_len]) catch unreachable; // bytes was allocated with every body's length after the header
        manager.storeFamilyBytes(.pairing, key.bytes, bytes, directory, artifact.moduleEnvConst().module_name);
    }

    /// A platform pairing loaded from its cache entry, with the reports its
    /// evaluation produced, which live in the pairing's arena.
    const CachedPlatformPairing = struct {
        artifact: CheckedArtifact.CheckedModuleArtifact,
        reports: check.CheckedReports,
    };

    fn tryLoadCachedPlatformPairing(self: *Coordinator, platform: *const CheckedArtifact.CheckedModuleArtifact, app: *const CheckedArtifact.CheckedModuleArtifact) ?CachedPlatformPairing {
        const manager = self.cache_manager orelse return null;
        if (!manager.config.enabled) return null;
        const directory = self.cache_entry_dirs.platform_pairing orelse return null;
        const key = cache_key_mod.platformPairingCacheKey(platform.key, app.key);
        const data = manager.loadFamilyMapped(manager.allocator, .checked, .pairing, key.bytes, directory) orelse return null;
        defer data.deinit(manager.allocator);
        const bodies = decodeCheckedCacheEnvelope(.platform_pairing, key, data.data());
        if (base.checks_cache_contents and (bodies.env_body.len != 0 or bodies.metadata_body.len != 0 or
            !std.mem.eql(u8, &bodies.complete_key.bytes, &key.bytes) or
            bodies.artifact_body.len < @sizeOf(CheckedArtifact.PlatformPairing.Serialized)))
        {
            coordinatorInvariant("a platform pairing cache entry's bodies are not a platform pairing's", .{});
        }
        const arena = self.gpa.create(base.SingleThreadArena) catch return null;
        arena.* = base.SingleThreadArena.init(self.gpa);
        var installed = false;
        defer if (!installed) {
            arena.deinit();
            self.gpa.destroy(arena);
        };
        const buffer = arena.allocator().alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, bodies.artifact_body.len) catch return null;
        @memcpy(buffer, bodies.artifact_body);
        const header: *const CheckedArtifact.PlatformPairing.Serialized = @ptrCast(buffer.ptr);
        if (base.checks_cache_contents) header.validate(buffer.len) catch coordinatorInvariant("a platform pairing cache entry's artifact body fails validation", .{});
        const reports = loadCachedReports(arena.allocator(), bodies.reports_body) catch return null;
        const platform_keys = platform.checked_types.sealed_keys orelse coordinatorInvariant("a platform was paired before its key slots were attached", .{});
        const synthesized_keys = CheckedArtifact.SynthesizedTypeKeys.create(platform_keys.allocator, platform_keys.io, header.typeRootCount(platform)) catch return null;
        const body_analyses = CheckedArtifact.BodyAnalyses.create(
            platform_keys.allocator,
            platform_keys.io,
            platform.moduleEnvConst(),
            platform.checked_procedure_templates.promoted.items(),
        ) catch {
            synthesized_keys.destroy();
            return null;
        };
        installed = true;
        return .{ .artifact = header.install(platform, arena, synthesized_keys, body_analyses), .reports = reports };
    }

    /// Relocate a cache entry's reports body. A body in a mapped or owned
    /// entry is relocated in place; `copy_into`, when given, receives a copy
    /// to relocate instead, for an entry released after loading.
    fn loadCachedReports(copy_into: ?Allocator, body: []const u8) Allocator.Error!check.CheckedReports {
        if (body.len == 0) return .{};
        const buffer = if (copy_into) |allocator| blk: {
            const owned = try allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, body.len);
            @memcpy(owned, body);
            break :blk owned;
        } else writableCacheBody(body);
        const serialized: *const check.CheckedReports.Serialized = @ptrCast(buffer.ptr);
        if (base.checks_cache_contents) {
            if (buffer.len < @sizeOf(check.CheckedReports.Serialized)) coordinatorInvariant("a cache entry's reports body is shorter than its header", .{});
            check.validateSerialized(check.CheckedReports.Serialized, serialized, buffer.len) catch coordinatorInvariant("a cache entry's reports body fails validation", .{});
        }
        return serialized.deserialize(@intFromPtr(buffer.ptr));
    }

    /// Write `artifact`'s checked entry. This reads none of the module's
    /// mutable state, so it runs on any thread.
    fn storeCheckedModuleInCache(self: *Coordinator, mod: *const ModuleState, artifact: *const check.CheckedArtifact.CheckedModuleArtifact, reports: *const check.CheckedReports) void {
        const manager = self.cache_manager orelse return;
        if (!manager.config.enabled) return;
        const storage_key = mod.typing_storage_key orelse return;
        const metadata = mod.typing_metadata orelse return;

        const entries_dir = self.cache_entry_dirs.checked orelse {
            manager.recordStoreFailure();
            return;
        };

        // The writers borrow live columns and retain only relocation headers.
        // Stream canonical bytes to the staging file before atomic publication;
        // no complete cache entry or scrubbed column is materialized in memory.
        var arena = base.SingleThreadArena.init(manager.allocator);
        defer arena.deinit();
        const arena_alloc = arena.allocator();

        var env_writer = CompactWriter.init();
        serializeForCache(ModuleEnv, artifact.moduleEnvConst(), &env_writer, arena_alloc) catch {
            manager.recordStoreFailure();
            return;
        };

        var artifact_writer = CompactWriter.init();
        serializeForCache(check.CheckedArtifact.CheckedModuleArtifact, artifact, &artifact_writer, arena_alloc) catch {
            manager.recordStoreFailure();
            return;
        };

        var reports_writer = CompactWriter.init();
        if (!reports.isEmpty()) serializeForCache(check.CheckedReports, reports, &reports_writer, arena_alloc) catch {
            manager.recordStoreFailure();
            return;
        };

        const env_len = env_writer.total_bytes;
        const artifact_len = artifact_writer.total_bytes;
        const reports_len = reports_writer.total_bytes;

        var header: [checked_module_cache_header_len]u8 = undefined;
        checked_cache_entry.writeTypedHeader(
            .checked_module,
            &header,
            storage_key,
            artifact.key,
            env_len,
            metadata.bytes.len,
            artifact_len,
            reports_len,
            canonicalized_cache_entry.pinValidationHash(mod.has_source_version_pin, self.source_pin_version),
        );
        const Entry = struct {
            header: []const u8,
            env: *const CompactWriter,
            env_padding: []const u8,
            metadata: []const u8,
            metadata_padding: []const u8,
            artifact: *const CompactWriter,
            artifact_padding: []const u8,
            reports: *const CompactWriter,

            fn write(raw: *const anyopaque, destination: *std.Io.Writer) std.Io.Writer.Error!void {
                const entry: *const @This() = @ptrCast(@alignCast(raw));
                try destination.writeAll(entry.header);
                try entry.env.writeTo(destination);
                try destination.writeAll(entry.env_padding);
                try destination.writeAll(entry.metadata);
                try destination.writeAll(entry.metadata_padding);
                try entry.artifact.writeTo(destination);
                try destination.writeAll(entry.artifact_padding);
                try entry.reports.writeTo(destination);
            }
        };
        const env_padding = checked_module_cache_zero_padding[0..checkedModuleCacheBodyPadding(env_len)];
        const metadata_padding = checked_module_cache_zero_padding[0..checkedModuleCacheBodyPadding(metadata.bytes.len)];
        const artifact_padding = checked_module_cache_zero_padding[0..if (reports_len == 0) 0 else checkedModuleCacheBodyPadding(artifact_len)];
        const entry = Entry{
            .header = &header,
            .env = &env_writer,
            .env_padding = env_padding,
            .metadata = metadata.bytes,
            .metadata_padding = metadata_padding,
            .artifact = &artifact_writer,
            .artifact_padding = artifact_padding,
            .reports = &reports_writer,
        };
        manager.storeStream(
            storage_key.bytes,
            .{ .context = &entry, .write = Entry.write },
            header.len + env_len + env_padding.len + metadata.bytes.len + metadata_padding.len + artifact_len + artifact_padding.len + reports_len,
            entries_dir,
            artifact.moduleEnvConst().module_name,
        );
    }

    fn tryLoadCachedCheckedModule(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        imported_artifacts: []const check.CheckedArtifact.PublishImportArtifact,
        platform_requirement_context: ?check.CheckedArtifact.PlatformRequirementContextKey,
        explicit_roots: []const check.CheckedArtifact.ExplicitRootRequestInput,
        typing_context: *checked_cache_entry.Context,
    ) bool {
        const manager = self.cache_manager orelse return false;
        if (!manager.config.enabled) return false;

        const current_env = mod.moduleEnv() orelse return false;
        // The canonicalize task read this module's file imports, so its
        // source-input identity is complete and the key below is exact.
        std.debug.assert(current_env.fileDependenciesSettled());
        if (!resolvedDirectImportsHaveCheckedOutput(current_env, imported_artifacts)) return false;
        const cache_key = self.checkedModuleCacheKey(current_env, imported_artifacts, platform_requirement_context, explicit_roots, mod.validation) catch {
            manager.recordMissFor(.checked);
            return false;
        };

        return self.installCachedCheckedArtifact(pkg, mod, cache_key, current_env, typing_context);
    }

    /// True when `mod` is the registered platform's root module.
    fn moduleIsPlatformRoot(self: *Coordinator, mod: *ModuleState) bool {
        const candidate = self.platformRootCandidate() orelse return false;
        return candidate.mod == mod;
    }

    /// Relocate a reusable checked artifact and its source environment in place
    /// inside the loaded cache entry. Cache misses or invalidations leave the
    /// module unchanged.
    fn installCachedCheckedArtifact(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        cache_key: check.CheckedArtifact.CheckedModuleArtifactKey,
        current_env: *ModuleEnv,
        typing_context: *checked_cache_entry.Context,
    ) bool {
        const manager = self.cache_manager orelse return false;
        if (!manager.config.enabled) return false;

        const entries_dir = self.cache_entry_dirs.checked orelse {
            manager.recordMissFor(.checked);
            return false;
        };

        // The installed env and artifact are allocated like the env they
        // replace, so the replaced env's source can move into the installed
        // storage, which frees it with the installed env's allocator.
        const module_alloc = current_env.gpa;

        // Load the entry as a copy-on-write mmap where the OS supports it, heap-read
        // otherwise. Both bodies start at 16-byte-aligned entry offsets, so they
        // are relocated in place: the installed env owns the whole entry (its
        // `loaded_entry`) and releases it when the module is torn down, and the
        // artifact aliases its body without owning it. Writes made while
        // relocating stay private to this process.
        const cache_data = manager.loadRawBytesMappedIn(module_alloc, .checked, typing_context.key.bytes, entries_dir) orelse return false;
        var entry_owned = true;
        defer if (entry_owned) cache_data.deinit(module_alloc);
        const entry = cache_data.data();

        const bodies = decodeCheckedModuleCacheEntry(typing_context.key, entry);
        if (base.checks_cache_contents) {
            // The typing key hashes the pin validation stamp.
            const expected_pin_validation = canonicalized_cache_entry.pinValidationHash(mod.has_source_version_pin, self.source_pin_version);
            if (!std.mem.eql(u8, &bodies.pin_validation_hash, &expected_pin_validation)) coordinatorInvariant("a checked cache entry records another pin validation stamp than its key hashed", .{});
            if (bodies.metadata_body.len < @sizeOf(check.CheckingReuse.Serialized)) coordinatorInvariant("a checked cache entry's typing metadata body is shorter than its header", .{});
        }
        // An entry filed under this typing key may hold the finalized
        // snapshot of another evaluation: checking reuses only its typing.
        if (!std.mem.eql(u8, &bodies.complete_key.bytes, &cache_key.bytes)) {
            typing_context.cached = cache_data;
            entry_owned = false;
            return false;
        }
        const env_buffer = writableCacheBody(bodies.env_body);
        const artifact_buffer = writableCacheBody(bodies.artifact_body);

        // A module that already has an artifact keeps its env alive in the
        // retired artifact, so only a module without one gives up its source.
        const old_had_artifact = mod.checkedArtifact() != null;
        const source = if (old_had_artifact)
            module_alloc.dupe(u8, current_env.common.source) catch {
                manager.recordInvalidationFor(.checked);
                return false;
            }
        else
            current_env.common.source;
        var source_owned = old_had_artifact;
        defer if (source_owned) module_alloc.free(source);

        const serialized_ptr: *ModuleEnv.Serialized = @ptrCast(@alignCast(env_buffer.ptr));
        if (base.checks_cache_contents) serialized_ptr.validate(env_buffer.len) catch coordinatorInvariant("a checked cache entry's module environment fails validation", .{});
        const cached_env = module_alloc.create(ModuleEnv) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        cached_env.* = serialized_ptr.deserializeInPlace(
            @intFromPtr(env_buffer.ptr),
            module_alloc,
            source,
            current_env.module_name,
            .sealed,
        ) catch {
            module_alloc.destroy(cached_env);
            manager.recordInvalidationFor(.checked);
            return false;
        };
        var cached_env_owned = true;
        defer if (cached_env_owned) {
            cached_env.deinit();
            module_alloc.destroy(cached_env);
        };
        // The cached env is installed over `source`, whose digest the entry's
        // key hashed.
        if (base.checks_cache_contents and !cached_env.source_digest.eql(current_env.source_digest)) coordinatorInvariant("a checked cache entry records another source digest than its key hashed", .{});

        // Restore the environment's runtime interner and method tables for
        // import checking and diagnostics. The checked columns remain frozen.
        check.TypedCIR.prepareRuntimeEnv(module_alloc, cached_env) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        // Identical modules in different packages share this entry, so the
        // package-qualified name comes from the module being installed.
        cached_env.qualified_module_name = mod.qualified_name;
        cached_env.staged_source_map = current_env.staged_source_map;

        const artifact_serialized: *const check.CheckedArtifact.CheckedModuleArtifact.Serialized = @ptrCast(@alignCast(artifact_buffer.ptr));
        if (base.checks_cache_contents) {
            if (!std.mem.eql(u8, &artifact_serialized.key.bytes, &cache_key.bytes)) coordinatorInvariant("a checked cache entry's artifact names another key", .{});
            artifact_serialized.validateLayout(artifact_buffer.len) catch coordinatorInvariant("a checked cache entry's artifact body fails validation", .{});
        }
        const cached_reports = loadCachedReports(null, bodies.reports_body) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };

        // Reserve everything publication needs, so nothing after the artifact
        // takes ownership of the entry and source can fail.
        const artifact_ptr = module_alloc.create(CheckedModuleArtifact) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        var artifact_ptr_owned = true;
        defer if (artifact_ptr_owned) module_alloc.destroy(artifact_ptr);
        if (old_had_artifact) {
            self.retired_checked_artifacts.ensureUnusedCapacity(self.gpa, 1) catch {
                manager.recordInvalidationFor(.checked);
                return false;
            };
        }
        self.checked_artifact_index.ensureUnusedCapacity(1) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        const semantic = &(mod.semantic orelse
            coordinatorInvariant("checked cache install for module '{s}' without semantic state", .{mod.name}));
        const sealed_keys = check.CheckedArtifact.SealedTypeKeys.create(module_alloc, self.roc_ctx.std_io, cached_env) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        var sealed_keys_owned = true;
        defer if (sealed_keys_owned) sealed_keys.destroy();
        const synthesized_keys = check.CheckedArtifact.SynthesizedTypeKeys.create(module_alloc, self.roc_ctx.std_io, @intCast(artifact_serialized.checked_types.roots.len)) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        var synthesized_keys_owned = true;
        defer if (synthesized_keys_owned) synthesized_keys.destroy();
        const body_analyses = check.CheckedArtifact.BodyAnalyses.create(
            module_alloc,
            self.roc_ctx.std_io,
            cached_env,
            artifact_serialized.checked_procedure_templates.promoted.deserialize(@intFromPtr(artifact_buffer.ptr)),
        ) catch {
            manager.recordInvalidationFor(.checked);
            return false;
        };
        var body_analyses_owned = true;
        defer if (body_analyses_owned) body_analyses.destroy();

        // Transform E: the artifact's sub-stores alias `artifact_buffer` and the
        // freshly relocated env is injected as its storage. Cross-artifact
        // references are content-addressed `CheckedModuleArtifactKey`s already baked
        // into the blob; a cache hit implies matching imports (the key incorporates
        // `direct_import_module_keys`), so they resolve against the current build's
        // `available_artifacts` DAG exactly as a freshly published artifact would.
        artifact_ptr.* = artifact_serialized.deserializeStatic(
            artifact_buffer,
            module_alloc,
            .{ .cached_entry = cached_env },
        );
        cached_env.loaded_entry = cache_data.intoLoadedEntry();
        artifact_ptr.checked_types.attachSealedTypes(cached_env, sealed_keys, synthesized_keys);
        artifact_ptr.body_analyses = body_analyses;
        sealed_keys_owned = false;
        synthesized_keys_owned = false;
        body_analyses_owned = false;
        entry_owned = false;
        source_owned = false;
        cached_env_owned = false;
        artifact_ptr_owned = false;

        const old_env = current_env;
        const old_env_alloc = old_env.gpa;
        self.unregisterCheckedArtifact(mod);
        if (semantic.checked_artifact) |existing| {
            self.retired_checked_artifacts.appendAssumeCapacity(.{
                .artifact = existing,
                .retain_module_env = @intFromPtr(existing.moduleEnv()) == @intFromPtr(artifact_ptr.moduleEnv()),
            });
        }
        if (mod.typing_metadata) |metadata| metadata.deinit(module_alloc);
        mod.typing_metadata = .{ .bytes = @alignCast(bodies.metadata_body), .owned = false };
        semantic.module_env = cached_env;
        semantic.checked_artifact = artifact_ptr;
        mod.cached_reports = cached_reports;
        self.registerReservedCheckedArtifact(pkg, mod);

        if (!old_had_artifact) {
            // The installed storage owns the replaced env's source.
            old_env.deinit();
            old_env_alloc.destroy(old_env);
        }

        return true;
    }

    /// A body of a loaded cache entry as the writable, aligned buffer its
    /// relocation writes into. The entry is a private mapping or a heap buffer
    /// this process owns, and every body starts at an aligned entry offset.
    fn writableCacheBody(body: []const u8) []align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8 {
        return @alignCast(@constCast(body));
    }

    /// Complete one module successfully and notify every dependency consumer.
    /// This is the only transition to `.completion = .succeeded`.
    fn completeModuleSuccessfully(
        self: *Coordinator,
        pkg: *PackageState,
        module_id: ModuleId,
    ) Allocator.Error!void {
        const mod = pkg.getModule(module_id) orelse
            coordinatorInvariant("successful completion named missing module {d} in package '{s}'", .{ module_id, pkg.name });
        if (mod.completion != .pending or mod.phase == .Done) {
            coordinatorInvariant(
                "module '{s}' in package '{s}' completed successfully from phase {s} with outcome {s}",
                .{ mod.name, pkg.name, @tagName(mod.phase), @tagName(mod.completion) },
            );
        }

        try self.recordPublishedInterface(pkg, mod);

        mod.phase = .Done;
        mod.completion = .succeeded;

        if (pkg.remaining_modules == 0 or self.total_remaining == 0) {
            coordinatorInvariant("successful completion counters were already zero for module '{s}'", .{mod.name});
        }
        pkg.remaining_modules -= 1;
        self.total_remaining -= 1;

        try self.wakeDependents(pkg, mod);
        // Apps wait only for the platform root (`appShouldWaitForPlatformRequirements`).
        if (self.moduleIsPlatformRoot(mod)) {
            if (self.platform_checked_observer) |observer| if (mod.checkedArtifact()) |platform| observer.observe(observer.context, platform);
            try self.wakeAppsWaitingOnPlatformRequirements();
        }
    }

    /// Record what importers of `mod` need to start, from the interface it
    /// published.
    fn recordPublishedInterface(self: *Coordinator, pkg: *PackageState, mod: *ModuleState) Allocator.Error!void {
        const env = mod.moduleEnv() orelse
            coordinatorInvariant("module '{s}' published an interface without a module environment", .{mod.name});
        if (env.module_role != .builtin) try self.interface_owners.record(self.gpa, env, mod.owner_envs);
        try self.resolvePublicTargetsForModule(pkg, mod);
    }

    /// A module's check goes on while its importers start.
    fn handleInterfaceReady(self: *Coordinator, result: *const messages.InterfaceReadyResult) Allocator.Error!void {
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for interface_ready result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for interface_ready result");
        if (mod.completedWithFailure()) return;
        try self.recordPublishedInterface(pkg, mod);
        mod.interface_ready = true;
        try self.wakeDependents(pkg, mod);
    }

    /// The rest of a module's check waits for its imports.
    fn handleBodiesChecked(self: *Coordinator, result: *messages.BodiesCheckedResult) Allocator.Error!void {
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for bodies_checked result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for bodies_checked result");
        if (mod.completedWithFailure()) return;
        mod.module_check = result.module_check.?;
        result.module_check = null;
        mod.phase = .WaitingToFinish;
        try self.tryFinishCheck(pkg, result.module_id, mod);
    }

    /// Resolve nested public selections exactly once, before any dependent can
    /// consume them. Declaration indices are stable within the module's CIR
    /// environment and avoid reconstructing qualified names in every importer.
    fn resolvePublicTargetsForModule(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
    ) Allocator.Error!void {
        const env = mod.moduleEnv() orelse
            coordinatorInvariant("successful module '{s}' had no module environment", .{mod.name});
        const published = can.ModuleView.imported(env);

        const targets = pkg.public_module_targets_by_source;
        var low: usize = 0;
        var high = targets.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (std.mem.order(u8, targets[mid].logicalModule(), mod.name) == .lt)
                low = mid + 1
            else
                high = mid;
        }

        for (targets[low..]) |target| {
            if (!std.mem.eql(u8, target.logicalModule(), mod.name)) break;
            switch (target.selection) {
                .unresolved_nested_type => {
                    const statement = publishedTypeDeclaration(published, target.source_target) orelse {
                        target.selection = .missing_nested_type;
                        continue;
                    };
                    target.source_target = try self.gpa.realloc(target.source_target, target.logical_module_len);
                    target.selection = .{ .type_decl = statement };
                },
                .whole_module => {
                    if (published.mainType()) |statement| {
                        target.selection = .{ .type_decl = statement };
                    }
                },
                .type_decl, .missing_nested_type => {},
            }
        }
    }

    /// The type declaration a module exposes under `qualified_name`.
    fn publishedTypeDeclaration(module: can.ModuleView, qualified_name: []const u8) ?can.CIR.Statement.Idx {
        const target = module.exposed(qualified_name) orelse return null;
        return @fromBackingInt(target.typeDeclNode() orelse return null);
    }

    /// Complete modules with failure and propagate that explicit outcome through
    /// the dependency graph. The worklist keeps arbitrarily deep import chains
    /// off the process stack. This is the only transition to
    /// `.completion = .failed`.
    fn completeModulesWithFailure(
        self: *Coordinator,
        initial: []const ModuleRef,
    ) Allocator.Error!void {
        var work = std.ArrayList(ModuleRef).empty;
        defer work.deinit(self.gpa);
        try work.appendSlice(self.gpa, initial);

        var next: usize = 0;
        while (next < work.items.len) : (next += 1) {
            const module_ref = work.items[next];
            const pkg = module_ref.pkg;
            const mod = module_ref.module();

            switch (mod.completion) {
                .failed => continue,
                .succeeded => coordinatorInvariant(
                    "dependency failure reached already-successful module '{s}' in package '{s}'",
                    .{ mod.name, pkg.name },
                ),
                .pending => {},
            }
            if (mod.phase == .Done) {
                coordinatorInvariant("terminal module '{s}' had pending completion outcome", .{mod.name});
            }

            mod.phase = .Done;
            mod.completion = .failed;
            if (mod.module_check) |module_check| module_check.abandon();
            mod.module_check = null;

            if (pkg.remaining_modules == 0 or self.total_remaining == 0) {
                coordinatorInvariant("failed completion counters were already zero for module '{s}'", .{mod.name});
            }
            pkg.remaining_modules -= 1;
            self.total_remaining -= 1;

            for (mod.dependents.items) |dependent_id| {
                try work.append(self.gpa, .{
                    .pkg = pkg,
                    .module_id = dependent_id,
                });
            }

            try work.appendSlice(self.gpa, mod.external_dependents.items);

            const is_platform_root = self.platform_root_package_name != null and
                std.mem.eql(u8, pkg.name, self.platform_root_package_name.?) and
                pkg.root_module_id != null and
                pkg.root_module_id.? == module_ref.module_id;
            if (is_platform_root) {
                if (self.app_package_name) |app_package_name| {
                    const app_pkg = self.packages.get(app_package_name) orelse
                        coordinatorInvariant("registered app package '{s}' was missing", .{app_package_name});
                    const app_root_id = app_pkg.root_module_id orelse
                        coordinatorInvariant("registered app package '{s}' had no root module", .{app_package_name});
                    try work.append(self.gpa, .{
                        .pkg = app_pkg,
                        .module_id = app_root_id,
                    });
                }
            }
        }
    }

    /// Report what a checked-cache hit's checking and evaluation reported, in
    /// the order and form the compilation that stored the entry reported it:
    /// the diagnostics import resolution recorded after canonicalization's
    /// `canonicalize_diagnostics`, then the entry's stored problems.
    fn replayCachedCheckedReports(
        self: *Coordinator,
        mod: *ModuleState,
        canonicalize_diagnostics: u32,
        imported_envs: []const *ModuleEnv,
        platform_requirement_source: ?check.report.PlatformRequirementSource,
    ) Allocator.Error!void {
        const env = mod.moduleEnv().?;
        try check.module_reports.appendCanonicalize(self.gpa, &mod.reports, env, canonicalize_diagnostics, mod.path);
        try check.module_reports.appendStored(self.gpa, &mod.reports, env, &mod.cached_reports, mod.path, imported_envs, platform_requirement_source);
    }

    fn finishCachedModule(self: *Coordinator, pkg: *PackageState, mod: *ModuleState) Allocator.Error!void {
        mod.checking_cache_hits += 1;
        mod.checking_work.artifact_hits += 1;
        const module_time = mod.compile_time_ns;
        if (module_time < self.module_time_min_ns) self.module_time_min_ns = module_time;
        if (module_time > self.module_time_max_ns) self.module_time_max_ns = module_time;
        self.module_time_sum_ns += module_time;

        try installPlatformRequirementSurface(mod);

        self.cache_hits += 1;
        const module_id = pkg.getModuleId(mod.name) orelse return;
        try self.completeModuleSuccessfully(pkg, module_id);
    }

    /// When a platform root finishes checking with a published artifact and a
    /// requires clause, expose its requirement surface for app-root checks.
    /// The surface borrows the platform's checked env—stable once the module
    /// is Done—and derives its cache-identity context from the published
    /// artifact, so the checker input and the cache key can never disagree.
    /// A platform whose check failed publishes no artifact and installs no
    /// surface; its own diagnostics gate the build instead.
    fn installPlatformRequirementSurface(mod: *ModuleState) Allocator.Error!void {
        const env = mod.moduleEnv() orelse return;
        if (moduleKindTag(env.module_kind) != .platform) return;
        if (env.requires_types.items().len == 0) return;
        const artifact = mod.checkedArtifact() orelse return;
        const context = try artifact.platformRequirementContextKey();
        mod.platform_requirement_surface = .{
            .env = env,
            .context = context,
            .path = mod.path,
        };
    }

    /// The package a worker result names, which the coordinator registered
    /// before scheduling any of its modules.
    fn registeredPackage(self: *Coordinator, package_name: []const u8, module_name: []const u8, comptime when: []const u8) *PackageState {
        return self.packages.get(package_name) orelse
            base.invariant("package '{s}' not found " ++ when ++ " (module={s})", .{ package_name, module_name });
    }

    /// The module `module_id` names in `pkg`, which the coordinator
    /// registered before handing out the id.
    fn registeredModule(pkg: *PackageState, package_name: []const u8, module_id: ModuleId, module_name: []const u8, comptime when: []const u8) *ModuleState {
        return pkg.getModule(module_id) orelse
            base.invariant("module id={} not found in package '{s}' " ++ when ++ " (module={s})", .{ module_id, package_name, module_name });
    }

    /// Handle a task's result, after any results the task delivered early
    /// while it ran on this thread.
    fn handleResult(self: *Coordinator, result: WorkerResult) CoordinatorError!void {
        while (self.inline_early_results.items.len != 0) {
            const early = self.inline_early_results.orderedRemove(0);
            self.handleOneResult(early) catch |err| {
                var unhandled = result;
                unhandled.discard(self.getWorkerAllocator());
                return err;
            };
        }
        try self.handleOneResult(result);
    }

    /// Deliver a result a task produces before its own result, so the
    /// coordinator acts on it while the task keeps running. The coordinator
    /// receives it before the task's own result: a worker sends both through
    /// the result channel in order, and a task run on the coordinating thread
    /// queues it for `handleResult`. `result_alloc` allocated the result.
    fn deliverEarlyResult(self: *Coordinator, result_alloc: Allocator, result: WorkerResult) Allocator.Error!void {
        var early = result;
        if (delivers_through_result_channel) {
            // The task is still running, so `inflight` cannot reach zero
            // here; the coordinator decrements it once per received result.
            _ = self.inflight.fetchAdd(1, .monotonic);
            self.result_channel.send(early) catch {
                // Shutdown closed the channel, so nothing will handle it.
                _ = self.inflight.fetchSub(1, .monotonic);
                early.discard(result_alloc);
            };
            return;
        }
        self.inline_early_results.append(self.gpa, early) catch |err| {
            early.discard(result_alloc);
            return err;
        };
    }

    /// Handle one result from a worker
    fn handleOneResult(self: *Coordinator, result: WorkerResult) CoordinatorError!void {
        // Make a mutable copy so we can deinit after handling
        var res = result;
        // Use worker allocator to match what workers used for allocation
        defer res.deinit(self.getWorkerAllocator());

        // Capture by pointer so handlers can clear reports to transfer ownership
        switch (res) {
            .parsed => |*r| try self.handleParsed(r),
            .cached_parse => |*r| try self.handleCachedParse(r),
            .canonicalized => |*r| try self.handleCanonicalized(r),
            .canonicalized_cached => |*r| try self.handleCanonicalizedCached(r),
            .interface_ready => |*r| try self.handleInterfaceReady(r),
            .bodies_checked => |*r| try self.handleBodiesChecked(r),
            .type_checked => |*r| try self.handleTypeChecked(r),
            .operation_failed => |r| return self.handleOperationFailed(r),
            .worker_oom => return error.OutOfMemory,
            .wake => {},
        }
        // The unit scheduler's completions arrive in its own session while
        // frontend tasks run; recording them releases the units waiting
        // for them.
        if (self.boxy_objects) |*objects| try objects.drain();
    }

    /// Handle a successful parse result
    fn handleParsed(self: *Coordinator, result: *ParsedResult) Allocator.Error!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] PARSED: pkg={s} module={s} result_reports={}\n", .{ result.package_name, result.module_name, result.reports.items.len });
        }
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for parsed result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for parsed result");

        if (comptime trace_build) {
            std.debug.print("[COORD] PARSED: mod.reports BEFORE: len={} cap={}\n", .{ mod.reports.items.len, mod.reports.capacity });
        }

        // Take ownership of module env and AST
        mod.source_file_state = result.source_file_state;
        mod.replaceModuleEnv(result.module_env);
        mod.cached_ast = result.cached_ast;
        mod.has_syntax_errors = result.cached_ast.hasErrors();

        // Update timing
        self.total_parse_ns += result.parse_ns;
        mod.compile_time_ns += result.parse_ns;

        // Append reports - we take ownership, so clear result.reports after copying
        for (result.reports.items) |rep| {
            try mod.reports.append(self.gpa, rep);
        }
        // Clear reports to transfer ownership - prevents double-free in WorkerResult.deinit
        result.reports.clearRetainingCapacity();

        if (comptime trace_build) {
            std.debug.print("[COORD] PARSED: mod.reports AFTER: len={} cap={}\n", .{ mod.reports.items.len, mod.reports.capacity });
        }

        // A source-policy failure is stronger than ordinary recoverable syntax
        // errors: no independent root or dependency metadata may be executed.
        if (result.cached_ast.source_rejected) {
            try self.completeModulesWithFailure(&.{.{ .pkg = pkg, .module_id = result.module_id }});
            return;
        }

        if (try self.registerDiscoveredImports(
            pkg,
            result.module_id,
            result.package_name,
            result.module_name,
            result.discovered_local_imports.items,
            result.discovered_external_imports.items,
            .of(&result.module_env.common),
        ) == .halted) return;

        // Canonicalization is a pure function of this module's own source, so
        // it is queued now rather than after the imports complete. The module
        // waits on its imports only once it is canonicalized.
        const mod_after_imports = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "after parse imports");
        try self.enqueueCanonicalizeTask(
            pkg,
            result.module_id,
            mod_after_imports,
            result.is_entry_module,
            result.canonicalized_cache_key,
        );
    }

    /// What registering a module's source-local imports decided about the
    /// module itself.
    const ImportRegistration = enum {
        /// The module's imports are registered and it may proceed.
        proceed,
        /// The module is finished for this build: it failed or was already
        /// complete.
        halted,
    };

    /// Register one module's discovered imports, enqueue the parses they
    /// require, and report the ones that name nothing this package can reach.
    ///
    /// This is the same work whether the module was just parsed or its
    /// canonicalization output was loaded from the canonicalized cache: the
    /// import inventory is source-local either way, and the graph edges it
    /// creates belong to this build, not to the cache entry.
    fn registerDiscoveredImports(
        self: *Coordinator,
        pkg: *PackageState,
        module_id: ModuleId,
        package_name: []const u8,
        module_name: []const u8,
        local_imports: []const DiscoveredLocalImport,
        external_imports: []const DiscoveredExternalImport,
        source: messages.SourceText,
    ) Allocator.Error!ImportRegistration {
        const mod = registeredModule(pkg, package_name, module_id, module_name, "registering imports");

        // A registered dependency (notably the platform root) may have failed
        // while this parse task was in flight. Retain the parsed source state for
        // diagnostics/watch inputs, but never revive the failed module.
        if (mod.completedWithFailure()) return .halted;

        // Imported modules are registered when their edge is scheduled, so for
        // them this reuses that edge's validation outcome. The package root has
        // no incoming edge, so this is where it is registered. A
        // source-dir override deliberately places that root outside the import
        // source tree and therefore has no physical identity in that tree.
        if (mod.source_dir_override == null) {
            if (try self.validateImportSourcePath(pkg, mod.name, mod.path)) |problem| {
                try self.appendInvalidImportReport(mod, mod.path, mod.name, problem);
                try self.completeModulesWithFailure(&.{.{
                    .pkg = pkg,
                    .module_id = module_id,
                }});
                return .halted;
            }
        }

        for (local_imports) |imp| {
            // Registering a sibling module can move this package's module
            // storage, so every iteration refetches the importing module.
            const importer = registeredModule(pkg, package_name, module_id, module_name, "registering local import");
            const resolved = switch (imp.target) {
                // The parse worker already reported why this import names no
                // module. Record it as a rejected edge so canonicalization
                // binds it as missing.
                .rejected => {
                    try self.recordRejectedImport(importer, imp.import_name, false);
                    continue;
                },
                .resolved => |resolved| resolved,
            };
            if (try self.validateImportSourcePath(pkg, resolved.module_name, resolved.path)) |problem| {
                try self.rejectImport(importer, source, imp.import_name, imp.region, resolved.module_name, problem);
                continue;
            }
            const child_id = try pkg.ensureModule(self.gpa, resolved.module_name, resolved.path);
            const current_mod = registeredModule(pkg, package_name, module_id, module_name, "after ensureModule");

            try current_mod.imports.append(self.gpa, .{
                .import_name = try self.gpa.dupe(u8, imp.import_name),
                .module_id = child_id,
            });
            if (current_mod.reachable_from_roots) try self.markReachableFromRoots(.{ .pkg = pkg, .module_id = child_id });

            const child = pkg.getModule(child_id).?;
            try child.dependents.append(self.gpa, module_id);
            const new_depth = current_mod.depth +| 1;
            if (new_depth < child.depth) {
                child.depth = new_depth;
            }

            if (child.phase == .Parse) {
                pkg.remaining_modules += 1;
                self.total_remaining += 1;
                try self.enqueueParseTask(package_name, child_id);
            }
        }

        for (external_imports) |ext_imp| {
            // Scheduling can register modules in the target package, which may
            // be this package, so the module pointer is refetched afterwards.
            const rejection = try self.scheduleExternalImport(package_name, ext_imp.import_name);
            const current_mod = registeredModule(pkg, package_name, module_id, module_name, "after scheduling external import");
            if (rejection) |invalid| {
                const logical_name = base.module_path.parseQualifiedImport(ext_imp.import_name).?.module;
                try self.rejectImport(current_mod, source, ext_imp.import_name, ext_imp.region, logical_name, invalid);
                continue;
            }
            const target = self.resolveExternalImport(pkg, ext_imp.import_name);
            const import_name = try self.gpa.dupe(u8, ext_imp.import_name);
            current_mod.external_imports.append(self.gpa, .{ .import_name = import_name, .target = target }) catch |err| {
                self.gpa.free(import_name);
                return err;
            };
            if (target) |selected| {
                try selected.module.module().external_dependents.append(self.gpa, .{ .pkg = pkg, .module_id = module_id });
                if (current_mod.reachable_from_roots) try self.markReachableFromRoots(selected.module);
            }
        }

        const mod_after_imports = registeredModule(pkg, package_name, module_id, module_name, "after registering imports");

        if (mod_after_imports.completion != .pending) return .halted;
        mod_after_imports.imports_registered = true;
        return .proceed;
    }

    /// Report why one of `mod`'s imports is rejected, and record the
    /// rejection. `source` is `mod`'s.
    fn rejectImport(
        self: *Coordinator,
        mod: *ModuleState,
        source: messages.SourceText,
        import_name: []const u8,
        region: base.Region,
        logical_name: []const u8,
        problem: ImportSourcePathProblem,
    ) Allocator.Error!void {
        switch (problem) {
            .source_not_found => |path| {
                try self.appendMissingImportReport(mod, source, import_name, region, path);
                try self.recordRejectedImport(mod, import_name, true);
            },
            .not_public, .incorrect_spelling, .outside_package, .physical_alias => {
                try self.appendInvalidImportReport(mod, import_name, logical_name, problem);
                try self.recordRejectedImport(mod, import_name, false);
            },
        }
    }

    /// Record that import resolution rejected `import_name` for this module.
    ///
    /// The rejection is a user diagnostic, not a module outcome: the module
    /// keeps its complete path through canonicalization and checking, and this
    /// entry is the explicit data canonicalization consumes to bind the import
    /// as missing.
    ///
    /// Each name arrives once. `module_discovery` hands the parse worker two
    /// import inventories, local and package-qualified; each is already unique
    /// by import name, and the two inventories name distinct source import
    /// identities. A rejection is therefore appended without rescanning what
    /// this module has already recorded.
    fn recordRejectedImport(
        self: *Coordinator,
        mod: *ModuleState,
        import_name: []const u8,
        source_is_missing: bool,
    ) Allocator.Error!void {
        const owned = try self.gpa.dupe(u8, import_name);
        errdefer self.gpa.free(owned);
        try mod.rejected_imports.append(self.gpa, .{ .import_name = owned, .source_is_missing = source_is_missing });
    }

    /// Report, at the import, that `import_name` names a module whose source
    /// file does not exist at `path`. `source` is the importing module's.
    fn appendMissingImportReport(
        self: *Coordinator,
        mod: *ModuleState,
        source: messages.SourceText,
        import_name: []const u8,
        region: base.Region,
        path: []const u8,
    ) Allocator.Error!void {
        var report = try Report.init(self.gpa, "Module Not Found", "", .runtime_error, .build);
        {
            errdefer report.deinit();
            try report.headline.addText("The module ");
            try report.headline.addInlineCode(try report.addOwnedString(import_name));
            try report.headline.addReflowingText(" was not found, because there is no file at ");
            try report.headline.addAnnotated(path, .path);
            try report.headline.addReflowingText(".");
            try addSourceRegionToReport(&report, source, region, mod.path);
        }
        try appendReportOwned(self.gpa, &mod.reports, report);
    }

    fn appendInvalidImportReport(
        self: *Coordinator,
        mod: *ModuleState,
        import_name: []const u8,
        logical_name: []const u8,
        problem: ImportSourcePathProblem,
    ) Allocator.Error!void {
        const title: []const u8, const headline = switch (problem) {
            .source_not_found => |path| coordinatorInvariant(
                "the missing source '{s}' was reported without the import that names it",
                .{path},
            ),
            .not_public => .{
                "Package Module Is Private",
                try std.fmt.allocPrint(
                    self.gpa,
                    "The package import `{s}` does not name a public module declared by that package.",
                    .{import_name},
                ),
            },
            .incorrect_spelling => .{
                "Import Path Case Mismatch",
                try std.fmt.allocPrint(
                    self.gpa,
                    "The import target `{s}` does not match the source directory-entry spelling exactly.",
                    .{import_name},
                ),
            },
            .outside_package => .{
                "Import Outside Package",
                try std.fmt.allocPrint(
                    self.gpa,
                    "The import target `{s}` resolves outside this package's source root.",
                    .{import_name},
                ),
            },
            .physical_alias => |existing| .{
                "Import Source Alias",
                try std.fmt.allocPrint(
                    self.gpa,
                    "The logical modules `{s}` and `{s}` resolve to the same source file.",
                    .{ existing, logical_name },
                ),
            },
        };
        defer self.gpa.free(headline);
        const report = try Report.init(self.gpa, title, headline, .runtime_error, .source);
        try mod.reports.append(self.gpa, report);
    }

    /// Validate the single source target selected by the parsed import. Each
    /// (logical module, path) pair is validated once per package; later edges
    /// reuse its outcome.
    fn validateImportSourcePath(
        self: *Coordinator,
        pkg: *PackageState,
        logical_name: []const u8,
        path: []const u8,
    ) Allocator.Error!?ImportSourcePathProblem {
        const key: ImportSourceKey = .{ .logical_name = logical_name, .path = path };
        if (pkg.import_source_outcomes.get(key)) |outcome| return outcome;

        const owned_name = try self.gpa.dupe(u8, logical_name);
        errdefer self.gpa.free(owned_name);
        const owned_path = try self.gpa.dupe(u8, path);
        errdefer self.gpa.free(owned_path);

        // The outcome can borrow the key's path.
        const outcome = try self.computeImportSourcePathProblem(pkg, logical_name, owned_path);
        const source_is_missing = if (outcome) |problem| problem == .source_not_found else false;
        if (source_is_missing) try pkg.missing_import_sources.ensureUnusedCapacity(self.gpa, 1);
        try pkg.import_source_outcomes.put(self.gpa, .{ .logical_name = owned_name, .path = owned_path }, outcome);
        if (source_is_missing) pkg.missing_import_sources.appendAssumeCapacity(owned_path);
        return outcome;
    }

    fn computeImportSourcePathProblem(
        self: *Coordinator,
        pkg: *PackageState,
        logical_name: []const u8,
        path: []const u8,
    ) Allocator.Error!?ImportSourcePathProblem {
        if (!self.roc_ctx.fileExists(path)) {
            // A module registered without an import is an entry the build was
            // given; its own parse task reads its source, or already holds it.
            if (pkg.module_names.contains(logical_name)) return null;
            if (self.roc_ctx.stat(path)) |_| {} else |err| switch (err) {
                error.FileNotFound => return .{ .source_not_found = path },
                // Something is there, or whether anything is cannot be told.
                // The parse task's read reports the I/O failure.
                error.AccessDenied, error.IoError => return null,
            }
        }

        const package_root = if (pkg.root_module_id) |root_id|
            pkg.getModule(root_id).?.source_dir_override orelse pkg.root_dir
        else
            pkg.root_dir;

        if (pkg.canonical_source_root == null) {
            pkg.canonical_source_root = if (self.roc_ctx.canonicalize(package_root, self.gpa)) |canonical_root|
                .{ .path = canonical_root }
            else |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.FileNotFound, error.AccessDenied, error.IoError => .unavailable,
            };
        }
        const canonical_root = switch (pkg.canonical_source_root.?) {
            .path => |root| root,
            .unavailable => return .outside_package,
        };
        const canonical_path = self.roc_ctx.canonicalize(path, self.gpa) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.FileNotFound => return null,
            error.AccessDenied, error.IoError => return .outside_package,
        };
        defer self.gpa.free(@constCast(canonical_path));

        if (!pathIsWithinRoot(canonical_path, canonical_root)) return .outside_package;

        const lexical_path = try std.fs.path.resolve(self.gpa, &.{path});
        defer self.gpa.free(lexical_path);
        if (!pathsHaveExactSpelling(canonical_path, lexical_path)) {
            if (pkg.source_entries == null) {
                pkg.source_entries = self.roc_ctx.listDir(package_root, self.gpa) catch |err| switch (err) {
                    error.OutOfMemory => return error.OutOfMemory,
                    error.FileNotFound, error.AccessDenied, error.IoError => return .outside_package,
                };
            }

            var has_exact_spelling = false;
            for (pkg.source_entries.?) |entry| {
                if (pathsHaveExactSpelling(entry.path, path)) {
                    has_exact_spelling = true;
                    break;
                }
            }
            if (!has_exact_spelling) return .incorrect_spelling;
        }

        if (pkg.physical_module_paths.get(canonical_path)) |existing| {
            if (!std.mem.eql(u8, existing, logical_name)) return .{ .physical_alias = existing };
            return null;
        }

        const owned_path = try self.gpa.dupe(u8, canonical_path);
        errdefer self.gpa.free(owned_path);
        const owned_name = try self.gpa.dupe(u8, logical_name);
        errdefer self.gpa.free(owned_name);
        try pkg.physical_module_paths.put(owned_path, owned_name);
        return null;
    }

    /// Handle a successful canonicalization result
    fn handleCanonicalized(self: *Coordinator, result: *CanonicalizedResult) (Allocator.Error || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound })!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] CANONICALIZED: pkg={s} module={s} result_reports={}\n", .{
                result.package_name,
                result.module_name,
                result.reports.items.len,
            });
        }
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for canonicalized result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for canonicalized result");

        if (comptime trace_build) {
            std.debug.print("[COORD] CANONICALIZED: mod.reports BEFORE: len={} cap={}\n", .{ mod.reports.items.len, mod.reports.capacity });
        }

        mod.has_source_version_pin = result.has_source_version_pin;
        try self.applyCanonicalizedModule(
            mod,
            result.package_name,
            result.module_env,
            &result.reports,
        );

        self.canonicalized_cache_misses += 1;

        // Update timing
        self.total_canonicalize_ns += result.canonicalize_ns;
        self.total_canonicalize_diag_ns += result.canonicalize_diagnostics_ns;
        mod.compile_time_ns += result.canonicalize_ns + result.canonicalize_diagnostics_ns;

        if (mod.completedWithFailure()) return;

        mod.phase = .WaitingOnImports;
        try self.tryUnblock(pkg, result.module_id);
    }

    /// Install one module's canonicalization output and the workspace
    /// information the coordinator stamps onto it.
    ///
    /// This is the same work whether canonicalization just ran or its output
    /// was loaded from the canonicalized cache: the package-qualified display
    /// identity and the platform hosted transform are workspace input applied
    /// after the cache boundary, never part of an entry.
    fn applyCanonicalizedModule(
        self: *Coordinator,
        mod: *ModuleState,
        package_name: []const u8,
        module_env: *ModuleEnv,
        reports: *std.ArrayList(Report),
    ) (Allocator.Error || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound })!void {
        // Take ownership of module env
        mod.replaceModuleEnv(module_env);

        if (mod.moduleEnv()) |env| {
            // The package-qualified display name is workspace information, so
            // the coordinator records it on the canonicalized environment.
            // Two modules with the same basename in different packages share a
            // bare display name; this name distinguishes them in diagnostics.
            // The bare `display_module_name_idx` is unchanged, and it keeps
            // any directory segments the logical module name carries.
            env.qualified_module_name = mod.qualified_name;
            // Like the display name, how a staged entry's lines map back to
            // the user's file is workspace information, never part of an entry.
            env.staged_source_map = self.stagedSourceMap(mod.path);

            if (can.BuiltinLowLevel.isBuiltinModule(env)) {
                try can.BuiltinLowLevel.apply(env);
            } else if (self.enable_hosted_transform) {
                // Only the platform package provides hosted functions, so only
                // its modules' annotation-only declarations become hosted
                // lambdas. Regular package/module dependencies may legitimately
                // contain annotation-only (unimplemented) declarations; turning
                // those into hosted lambdas would incorrectly make the
                // effectful-function-name check flag them as effects.
                const is_platform_pkg = self.platform_root_package_name != null and
                    std.mem.eql(u8, package_name, self.platform_root_package_name.?);
                if (is_platform_pkg) {
                    try can.HostedCompiler.replaceAnnoOnlyWithHosted(env);
                }
            }
        }

        // Append reports - we take ownership, so clear them after copying.
        for (reports.items) |rep| {
            try mod.reports.append(self.gpa, rep);
        }
        // Clear reports to transfer ownership - prevents double-free in WorkerResult.deinit
        reports.clearRetainingCapacity();

        if (comptime trace_build) {
            std.debug.print("[COORD] CANONICALIZED: mod ptr={} mod.reports AFTER: len={} cap={}\n", .{ @intFromPtr(mod), mod.reports.items.len, mod.reports.capacity });
            if (mod.reports.items.len > 0) {
                std.debug.print("[COORD] CANONICALIZED: mod.reports.items.ptr={}\n", .{@intFromPtr(mod.reports.items.ptr)});
            }
        }
    }

    /// Handle a canonicalized-module cache hit.
    ///
    /// The parse task produced this module's canonicalization output without
    /// parsing or canonicalizing, so the coordinator does exactly what it does
    /// for a parse result followed by a canonicalized result, in that order
    /// and through the same two helpers: register the source-local imports,
    /// then install the canonicalized environment and wait on those imports.
    fn handleCanonicalizedCached(
        self: *Coordinator,
        result: *messages.CanonicalizedCachedResult,
    ) (Allocator.Error || error{ UnsupportedBuiltinAnnotationOnly, BuiltinLowLevelAnnotationMustBeFunction, LowLevelOperationsNotFound })!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] CANONICALIZED (cached): pkg={s} module={s}\n", .{ result.package_name, result.module_name });
        }
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for cached canonicalized result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for cached canonicalized result");

        self.canonicalized_cache_hits += 1;
        mod.has_source_version_pin = result.has_source_version_pin;
        mod.source_file_state = result.source_file_state;
        mod.replaceModuleEnv(result.module_env);

        // The task's `cached_parse` result came first: it appended the parse
        // stage's reports and registered the imports, exactly as a parse
        // result does. A parse result that registration halted is never
        // canonicalized, so its cached canonicalization is not applied either.
        if (!mod.imports_registered) return;

        try self.applyCanonicalizedModule(
            mod,
            result.package_name,
            result.module_env,
            &result.canonicalize_reports,
        );

        if (mod.completedWithFailure()) return;

        mod.phase = .WaitingOnImports;
        try self.tryUnblock(pkg, result.module_id);
    }

    /// Handle the parse stage of a canonicalized-module cache hit, which the
    /// task delivered before loading the module's environment: the same
    /// report and import registration a parse result gets.
    fn handleCachedParse(self: *Coordinator, result: *messages.CachedParseResult) Allocator.Error!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] PARSED (cached): pkg={s} module={s}\n", .{ result.package_name, result.module_name });
        }
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for cached parse result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for cached parse result");

        for (result.reports.items) |rep| {
            try mod.reports.append(self.gpa, rep);
        }
        result.reports.clearRetainingCapacity();

        // A halted module is done; the task's own result finds it so.
        _ = try self.registerDiscoveredImports(
            pkg,
            result.module_id,
            result.package_name,
            result.module_name,
            result.discovered_local_imports.items,
            result.discovered_external_imports.items,
            result.source,
        );
    }

    fn platformRootCandidate(self: *Coordinator) ?RootModuleRef {
        const package_name = self.platform_root_package_name orelse return null;
        const pkg = self.packages.get(package_name) orelse return null;
        const root_id = pkg.root_module_id orelse return null;
        const mod = pkg.getModule(root_id) orelse return null;
        return .{ .pkg = pkg, .mod = mod };
    }

    fn platformRequirementSurfaceForApp(self: *Coordinator, mod: *ModuleState) ?PlatformRequirementSurface {
        const env = mod.moduleEnv() orelse return null;
        const kind = moduleKindTag(env.module_kind);
        if (kind != .app and kind != .default_app) return null;
        const platform_root = self.platformRootCandidate() orelse return null;
        // Checking the app copies platform-owned types into its store,
        // including types that only appear in `requires` signatures, so every
        // module the platform root was checked with is in the app's reach.
        var surface = platform_root.mod.platform_requirement_surface orelse return null;
        surface.owner_modules = platform_root.mod.owner_envs;
        return surface;
    }

    /// App roots wait for the registered platform's root module to finish
    /// checking successfully, so its requirement surface is final before the
    /// app is checked. Platform failure propagates to the app root instead of
    /// supplying a partial platform environment. Registration is
    /// the authority for whether a platform exists; canonicalization progress
    /// and package names are never consulted.
    fn appShouldWaitForPlatformRequirements(self: *Coordinator, mod: *ModuleState) bool {
        const env = mod.moduleEnv() orelse return false;
        const kind = moduleKindTag(env.module_kind);
        if (kind != .app and kind != .default_app) return false;
        const platform_root = self.platformRootCandidate() orelse return false;
        return switch (platform_root.mod.completion) {
            .pending => true,
            .succeeded => false,
            .failed => coordinatorInvariant(
                "failed platform root '{s}' reached app scheduling before failure propagation",
                .{platform_root.mod.name},
            ),
        };
    }

    fn wakeAppsWaitingOnPlatformRequirements(self: *Coordinator) Allocator.Error!void {
        var pkg_iter = self.packages.iterator();
        while (pkg_iter.next()) |entry| {
            const pkg = entry.value_ptr.*;
            for (pkg.modules.items, 0..) |*mod, module_id| {
                if (mod.phase != .WaitingOnPlatformRequirements) continue;
                if (self.appShouldWaitForPlatformRequirements(mod)) continue;
                try self.scheduleTypeCheckForCanonicalizedModule(pkg, @intCast(module_id), mod);
            }
        }
    }

    /// Whether every module `mod` imports is completely checked.
    fn importsCompletelyChecked(pkg: *PackageState, mod: *const ModuleState) bool {
        for (mod.imports.items) |edge| {
            if (!pkg.getModule(edge.module_id).?.completedSuccessfully()) return false;
        }
        for (mod.external_imports.items) |edge| {
            const target = edge.target orelse continue;
            if (!target.module.module().completedSuccessfully()) return false;
        }
        return true;
    }

    /// What finishing a module's check and publishing its artifact reads from
    /// completely checked modules.
    const CheckCompletion = struct {
        imported_artifacts: []const check.CheckedArtifact.PublishImportArtifact,
        available_artifacts: []const check.CheckedArtifact.ImportedModuleView,
        explicit_roots: []const check.CheckedArtifact.ExplicitRootRequestInput,

        const none = CheckCompletion{ .imported_artifacts = &.{}, .available_artifacts = &.{}, .explicit_roots = &.{} };

        fn deinit(self: CheckCompletion, allocator: Allocator) void {
            allocator.free(self.imported_artifacts);
            allocator.free(self.available_artifacts);
            allocator.free(self.explicit_roots);
        }
    };

    fn buildCheckCompletion(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        checks_requirements: bool,
        allocator: Allocator,
    ) Allocator.Error!CheckCompletion {
        const imported_artifacts = try self.buildTypecheckImportedArtifacts(pkg, mod, allocator);
        errdefer allocator.free(imported_artifacts);
        const explicit_roots = try buildExplicitRootRequests(mod, allocator);
        errdefer allocator.free(explicit_roots);

        // An app checked against its platform's requirements can name types
        // that only appear in `requires` signatures, so the availability walk
        // is seeded with the platform root's direct imports, in the root's
        // import order, and with the root's own artifact when it has one (a
        // diagnostic-only build publishes it during checking; an executable
        // build defers that publication). The walk's closure over their imports
        // and type owners makes each requirement owner available to
        // publication, including owners from external packages. The seeds are a
        // function of the platform's import graph alone: the app is scheduled
        // only after the platform root completed, so every module in that graph
        // has completed, and no seed depends on which other platform package
        // modules happen to have finished checking or the order in which they
        // were discovered.
        var platform_seeds = std.ArrayList(check.CheckedArtifact.ImportedModuleView).empty;
        defer platform_seeds.deinit(allocator);
        if (checks_requirements) {
            const platform_root = self.platformRootCandidate() orelse
                coordinatorInvariant("platform requirement surface has no registered platform root", .{});
            std.debug.assert(platform_root.mod.completion == .succeeded);
            const platform_artifacts = try self.buildTypecheckImportedArtifacts(platform_root.pkg, platform_root.mod, allocator);
            defer allocator.free(platform_artifacts);
            for (platform_artifacts) |platform_import| try platform_seeds.append(allocator, platform_import.view);
            if (platform_root.mod.checkedArtifact()) |platform_artifact| {
                try platform_seeds.append(allocator, check.CheckedArtifact.importedView(platform_artifact));
            }
        }
        return .{
            .imported_artifacts = imported_artifacts,
            .available_artifacts = try self.collectTypecheckAvailableArtifactViewsSeeded(allocator, imported_artifacts, platform_seeds.items),
            .explicit_roots = explicit_roots,
        };
    }

    /// Start a canonicalized module's check, every import having published its
    /// interface. When one is not completely checked yet, the check stops
    /// before what needs that and `tryFinishCheck` schedules the rest.
    fn scheduleTypeCheckForCanonicalizedModule(
        self: *Coordinator,
        pkg: *PackageState,
        module_id: ModuleId,
        mod: *ModuleState,
    ) Allocator.Error!void {
        const platform_surface = self.platformRequirementSurfaceForApp(mod);
        const platform_requirement_context: ?check.CheckedArtifact.PlatformRequirementContextKey = if (platform_surface) |surface| surface.context else null;

        const task_payload_alloc = self.getWorkerAllocator();
        const imported_envs = try self.buildTypecheckImportedEnvs(pkg, mod, task_payload_alloc);
        errdefer task_payload_alloc.free(imported_envs);

        // Each direct import computed its deep content identity before its own
        // check started; compute this module's before the cache-key probe and
        // before type-checking (the unifier consumes precomputed identities).
        try mod.moduleEnv().?.ensureContentIdentity(imported_envs);

        const owner_envs = try compile_package.buildCheckOwnerEnvs(
            self.gpa,
            imported_envs,
            &self.interface_owners,
            if (platform_surface) |surface| surface.checkerInput() else null,
        );
        self.gpa.free(mod.owner_envs);
        mod.owner_envs = owner_envs;

        // Canonicalization diagnostics are already replayed before admission.
        const canonicalize_diagnostics = mod.moduleEnv().?.diagnosticCount();

        const deferred_imports = try buildCanonicalizeImports(pkg, mod, task_payload_alloc);
        errdefer task_payload_alloc.free(deferred_imports);
        const missing_public_types = if (pkg.root_module_id == module_id)
            try buildMissingPublicTypes(pkg, task_payload_alloc)
        else
            &.{};
        errdefer task_payload_alloc.free(missing_public_types);

        const whole = importsCompletelyChecked(pkg, mod);
        const completion = if (whole) try self.buildCheckCompletion(pkg, mod, platform_surface != null, task_payload_alloc) else CheckCompletion.none;
        errdefer completion.deinit(task_payload_alloc);

        var typing_context: ?*checked_cache_entry.Context = null;
        errdefer if (typing_context) |context| context.deinit();
        if (self.cache_manager) |manager| if (manager.config.enabled) {
            // The entry's address covers the imports' digests.
            std.debug.assert(whole);
            var scope = try check.CheckingInterface.makeScope(task_payload_alloc, mod.moduleEnv().?, self.builtin_modules.builtin_module.env, imported_envs, owner_envs);
            errdefer scope.deinit();
            const context = try task_payload_alloc.create(checked_cache_entry.Context);
            errdefer task_payload_alloc.destroy(context);
            const missing_import_sources = try buildMissingImportSources(mod, task_payload_alloc);
            defer task_payload_alloc.free(missing_import_sources);
            const requirement_owner = if (platform_surface) |surface| scope.ordinal(surface.env.contentIdentityHash().?.*) else null;
            const key: CheckedArtifact.CheckedModuleArtifactKey = .{ .bytes = checkedEntryKey(CheckedArtifact.typingCacheKeyFromModuleEnv(mod.moduleEnv().?, scope.digest(), requirement_owner, completion.explicit_roots, mod.validation, canonicalized_cache_entry.pinValidationHash(mod.has_source_version_pin, self.source_pin_version), missing_public_types, missing_import_sources), self.specialization_strategy) };
            context.* = .{ .allocator = task_payload_alloc, .key = key, .scope = scope };
            typing_context = context;
            mod.typing_storage_key = key;
        };
        if (typing_context) |context| {
            if (self.tryLoadCachedCheckedModule(pkg, mod, completion.imported_artifacts, platform_requirement_context, completion.explicit_roots, context)) {
                try self.replayCachedCheckedReports(mod, canonicalize_diagnostics, imported_envs, if (platform_surface) |surface| .{ .env = surface.env, .filename = surface.path } else null);
                try self.finishCachedModule(pkg, mod);
                task_payload_alloc.free(imported_envs);
                task_payload_alloc.free(deferred_imports);
                task_payload_alloc.free(missing_public_types);
                completion.deinit(task_payload_alloc);
                context.deinit();
                typing_context = null;
                return;
            }
        }

        mod.phase = .TypeCheck;
        try self.enqueueTask(.{
            .type_check = .{
                .package_name = pkg.name,
                .module_id = module_id,
                .module_name = mod.name,
                .path = mod.path,
                .module_env = mod.moduleEnv().?,
                .typing_context = typing_context,
                .imported_envs = imported_envs,
                .owner_envs = owner_envs,
                .part = if (whole) .whole else .bodies,
                .deferred_imports = deferred_imports,
                .missing_public_types = missing_public_types,
                .imported_artifacts = completion.imported_artifacts,
                .available_artifacts = completion.available_artifacts,
                .platform_requirements = platform_surface,
                .explicit_roots = completion.explicit_roots,
                .validation = mod.validation,
            },
        });
    }

    /// Schedule the rest of a module's check once every import is completely
    /// checked.
    fn tryFinishCheck(self: *Coordinator, pkg: *PackageState, module_id: ModuleId, mod: *ModuleState) Allocator.Error!void {
        if (!importsCompletelyChecked(pkg, mod)) return;
        const platform_surface = self.platformRequirementSurfaceForApp(mod);
        const task_payload_alloc = self.getWorkerAllocator();
        const completion = try self.buildCheckCompletion(pkg, mod, platform_surface != null, task_payload_alloc);
        errdefer completion.deinit(task_payload_alloc);
        const module_check = mod.module_check.?;

        mod.phase = .TypeCheck;
        try self.enqueueTask(.{
            .type_check = .{
                .package_name = pkg.name,
                .module_id = module_id,
                .module_name = mod.name,
                .path = mod.path,
                .module_env = mod.moduleEnv().?,
                .imported_envs = module_check.imported_envs,
                .owner_envs = mod.owner_envs,
                .part = .{ .finish = module_check },
                .deferred_imports = &.{},
                .imported_artifacts = completion.imported_artifacts,
                .available_artifacts = completion.available_artifacts,
                .platform_requirements = platform_surface,
                .explicit_roots = completion.explicit_roots,
                .validation = mod.validation,
            },
        });
        mod.module_check = null;
    }

    /// The public names a package root's header exposes whose selected nested
    /// type its module does not define. Every module a header exposure selects
    /// from is one of the root's imports, so each selection is settled here.
    fn buildMissingPublicTypes(
        pkg: *const PackageState,
        allocator: Allocator,
    ) Allocator.Error![]const []const u8 {
        var missing = std.ArrayList([]const u8).empty;
        errdefer missing.deinit(allocator);

        var target_it = pkg.public_module_targets.iterator();
        while (target_it.next()) |entry| {
            switch (entry.value_ptr.selection) {
                .missing_nested_type => try missing.append(allocator, entry.key_ptr.*),
                .whole_module, .type_decl, .unresolved_nested_type => {},
            }
        }
        std.mem.sort([]const u8, missing.items, {}, struct {
            fn lessThan(_: void, a: []const u8, b: []const u8) bool {
                return std.mem.order(u8, a, b) == .lt;
            }
        }.lessThan);
        return missing.toOwnedSlice(allocator);
    }

    /// The imports of `mod` whose source file does not exist, in import order.
    fn buildMissingImportSources(mod: *const ModuleState, allocator: Allocator) Allocator.Error![]const []const u8 {
        var missing = std.ArrayList([]const u8).empty;
        errdefer missing.deinit(allocator);
        for (mod.rejected_imports.items) |rejected| {
            if (rejected.source_is_missing) try missing.append(allocator, rejected.import_name);
        }
        return missing.toOwnedSlice(allocator);
    }

    fn buildExplicitRootRequests(
        mod: *ModuleState,
        allocator: Allocator,
    ) Allocator.Error![]const check.CheckedArtifact.ExplicitRootRequestInput {
        const env = mod.moduleEnv() orelse return &.{};
        if (mod.explicit_root_ident_names.len == 0) return &.{};

        var roots = std.ArrayList(check.CheckedArtifact.ExplicitRootRequestInput).empty;
        errdefer roots.deinit(allocator);

        for (mod.explicit_root_ident_names) |ident_name| {
            const def_idx = topLevelDefForIdentName(env, ident_name) orelse continue;
            try roots.append(allocator, .{
                .kind = .compile_time_constant,
                .source = .{ .def = def_idx },
                .abi = .compile_time,
                .exposure = .private,
            });
        }

        return try roots.toOwnedSlice(allocator);
    }

    fn topLevelDefForIdentName(env: *const ModuleEnv, ident_name: []const u8) ?CIR.Def.Idx {
        const ident = env.common.findIdent(ident_name) orelse return null;
        for (env.store.sliceDefs(env.top_level_value_defs)) |def_idx| {
            const def = env.store.getDef(def_idx);
            if (defPatternIdent(&env.store, def.pattern)) |pattern_ident| {
                if (pattern_ident.eql(ident)) return def_idx;
            }
        }
        return null;
    }

    fn defPatternIdent(store: *const CIR.NodeStore, pattern_idx: CIR.Pattern.Idx) ?base.Ident.Idx {
        const pattern = store.getPattern(pattern_idx);
        if (pattern == .assign) return pattern.assign.ident;
        if (pattern == .as) return pattern.as.ident;
        return null;
    }

    /// Handle a successful type-check result
    fn handleTypeChecked(self: *Coordinator, result: *TypeCheckedResult) CoordinatorError!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] TYPE_CHECKED: pkg={s} module={s} result_reports={}\n", .{ result.package_name, result.module_name, result.reports.items.len });
        }
        const pkg = self.registeredPackage(result.package_name, result.module_name, "for type_checked result");
        const mod = registeredModule(pkg, result.package_name, result.module_id, result.module_name, "for type_checked result");

        // Failure propagation can make an already-queued task irrelevant. The
        // result owns any newly produced checked artifact; WorkerResult.deinit
        // releases it while the module retains its original env.
        if (mod.completedWithFailure()) return;

        if (comptime trace_build) {
            std.debug.print("[COORD] TYPE_CHECKED: mod.reports BEFORE append: len={} cap={}\n", .{ mod.reports.items.len, mod.reports.capacity });
        }

        // Take ownership of semantic module data
        mod.replaceModuleEnv(result.semantic.module_env);
        const artifact = result.semantic.publication;
        self.unregisterCheckedArtifact(mod);
        const artifact_ptr = try allocateCheckedArtifact(artifact);
        var artifact_ptr_owned = true;
        errdefer if (artifact_ptr_owned) destroyCheckedArtifact(artifact_ptr, false);
        result.semantic.publication_owned = false;
        try mod.replaceCheckedArtifact(artifact_ptr, &self.retired_checked_artifacts, self.gpa);
        artifact_ptr_owned = false;
        try self.registerCheckedArtifact(pkg, mod);
        if (self.moduleIsPlatformRoot(mod)) self.platform_root_publish_count += 1;

        mod.cached_reports = .{};
        if (result.semantic.pending_evaluation) |state| {
            if (mod.pending_evaluation) |old| old.deinit();
            mod.pending_evaluation = state;
            result.semantic.pending_evaluation = null;
        }

        if (mod.typing_metadata) |metadata| metadata.deinit(mod.moduleEnv().?.gpa);
        mod.typing_metadata = result.semantic.typing_metadata;
        result.semantic.typing_metadata = null;

        // Append reports - we take ownership, so clear result.reports after copying
        for (result.reports.items) |rep| {
            try mod.reports.append(self.gpa, rep);
        }
        // Clear reports to transfer ownership - prevents double-free in WorkerResult.deinit
        result.reports.clearRetainingCapacity();

        if (comptime trace_build) {
            std.debug.print("[COORD] TYPE_CHECKED: mod.reports AFTER append: len={} cap={}\n", .{ mod.reports.items.len, mod.reports.capacity });
        }

        // Update timing
        self.total_typecheck_ns += result.type_check_ns;
        mod.checking_work.add(result.checking_work);
        self.total_typecheck_diag_ns += result.check_diagnostics_ns;
        mod.compile_time_ns += result.type_check_ns + result.check_diagnostics_ns;
        mod.type_check_ns = result.type_check_ns + result.check_diagnostics_ns;

        // Record per-module compile time for min/max/avg stats
        const module_time = mod.compile_time_ns;
        if (module_time < self.module_time_min_ns) self.module_time_min_ns = module_time;
        if (module_time > self.module_time_max_ns) self.module_time_max_ns = module_time;
        self.module_time_sum_ns += module_time;

        try installPlatformRequirementSurface(mod);

        // Update compile stats
        mod.checked_artifacts_published += 1;
        if (result.semantic.typing_reused) {
            self.cache_hits += 1;
            mod.checking_cache_hits += 1;
        } else {
            self.cache_misses += 1;
            self.modules_compiled += 1;
            mod.inference_runs += 1;
            self.checking_interfaces_built += 1;
            mod.checking_interfaces_built += 1;
        }

        try self.completeModuleSuccessfully(pkg, result.module_id);

        if (try self.boxyObjects()) |objects| {
            if (self.moduleIsPlatformRoot(mod)) try objects.offerUnboundHosted();
            // A compilation that links the objects it builds builds each one
            // as soon as the module can have one, while checking continues.
            // Only a module the program's roots can reach is built this
            // early: the root's exact visibility is known once the root is
            // checked. A root module waits for that too, since the program's
            // own root links no library object.
            if (objects.lowering.links and !self.moduleIsRoot(mod) and try self.reachableFromRoots(mod)) try objects.offer(artifact_ptr);
            // Every compilation's evaluation of this module's roots runs
            // against the objects of its import closure, which the checked
            // module names: they build while checking continues.
            if (eval.CompileTimeFinalization.evaluationLinksImportObjects(artifact_ptr, self.value_form_roots)) try objects.offerClosure(artifact_ptr);
        }
        if (self.early_plan != null) try self.earlyModuleChecked(mod);
        try self.advanceEarlyEvaluation();
    }

    /// The compilation's Boxy unit scheduler: with `--specialize=no`, a
    /// host that runs native code, and a reader for the objects beyond the
    /// evaluation they are built for: a cache to file them in, or this
    /// compilation's own link.
    fn boxyObjects(self: *Coordinator) CoordinatorError!?*BoxyObjects {
        if (self.boxy_objects) |*objects| return objects;
        if (comptime eval.CompileTimeFinalization.compilerHostMustUseInterpreterForCtfe()) return null;
        if (self.specialization_strategy != .boxy) return null;
        const lowering = self.boxy_object_lowering orelse return null;
        const manager = if (self.cacheEnabled()) self.cache_manager else null;
        if (manager == null and !lowering.links) return null;
        self.boxy_objects = try BoxyObjects.init(self, lowering, manager);
        self.boxy_objects.?.bindOwnedInterfaces();
        const box: *SessionBox = @ptrCast(@alignCast(self.boxy_objects.?.session.handle));
        box.wakes = self;
        return &self.boxy_objects.?;
    }

    /// Whether `mod` is the root package's root module or the platform's.
    fn moduleIsRoot(self: *Coordinator, mod: *ModuleState) bool {
        if (self.moduleIsPlatformRoot(mod)) return true;
        const pkg = self.packages.get(self.root_package_name orelse return false) orelse return false;
        return pkg.getModule(pkg.root_module_id orelse return false) == mod;
    }

    /// Whether the program's root sees `artifact` (its lowering
    /// visibility), which is what its link needs the object of. The root
    /// itself is the root unit, under its own key.
    fn rootSees(self: *Coordinator, artifact: *const CheckedArtifact.CheckedModuleArtifact) bool {
        if (!self.checked_program) return false;
        const root = self.executableRootCheckedArtifact();
        return root.lowering_visibility.contains(artifact.key.digest());
    }

    /// Whether `target` is reachable through import edges from the root
    /// package's root module or the platform root: every module the
    /// program's root will see is, and the edges are known as modules are
    /// canonicalized, before the root is checked.
    fn reachableFromRoots(self: *Coordinator, target: *const ModuleState) Allocator.Error!bool {
        const root_package_name = self.root_package_name orelse return false;
        if (self.packages.get(root_package_name)) |pkg| if (pkg.root_module_id) |root_id| try self.markReachableFromRoots(.{ .pkg = pkg, .module_id = root_id });
        if (self.platformRootCandidate()) |platform| {
            const platform_id = platform.pkg.root_module_id orelse coordinatorInvariant("platform root package has no root module", .{});
            try self.markReachableFromRoots(.{ .pkg = platform.pkg, .module_id = platform_id });
        }
        return target.reachable_from_roots;
    }

    /// Mark `first` and every module its import edges reach. Marked modules
    /// are not walked again, so marking over a whole build visits each
    /// module and edge once.
    fn markReachableFromRoots(self: *Coordinator, first: ModuleRef) Allocator.Error!void {
        if (first.module().reachable_from_roots) return;
        var work = std.ArrayList(ModuleRef).empty;
        defer work.deinit(self.gpa);
        try work.append(self.gpa, first);
        while (work.pop()) |ref| {
            const mod = ref.module();
            if (mod.reachable_from_roots) continue;
            for (mod.imports.items) |edge| try work.append(self.gpa, .{ .pkg = ref.pkg, .module_id = edge.module_id });
            for (mod.external_imports.items) |edge| {
                const resolved = edge.target orelse continue;
                try work.append(self.gpa, resolved.module);
            }
            // Marked only once every edge is queued, so a failed append
            // leaves no mark whose edges were not followed.
            mod.reachable_from_roots = true;
        }
    }

    fn clearReachableFromRoots(self: *Coordinator) void {
        var packages = self.packages.valueIterator();
        while (packages.next()) |pkg| {
            for (pkg.*.modules.items) |*mod| mod.reachable_from_roots = false;
        }
    }

    /// Preserve the operational failure for reporting and watch mode, then
    /// unwind the operation. No dependent module is scheduled or marked failed.
    fn handleOperationFailed(self: *Coordinator, failure: messages.WorkerOperationFailure) messages.WorkerOperationError!void {
        const pkg = self.packages.get(failure.package_name) orelse
            coordinatorInvariant("operational failure named missing package '{s}'", .{failure.package_name});
        const mod = pkg.getModule(failure.module_id) orelse
            coordinatorInvariant("operational failure named missing module {d}", .{failure.module_id});
        if (failure.source_file_state) |state| mod.source_file_state = state;
        const operation_error: messages.WorkerOperationError = switch (failure.cause) {
            .read_source => |err| err,
            .type_check => |err| err,
        };
        const title = switch (failure.cause) {
            .read_source => |err| switch (err) {
                error.FileNotFound => "File Not Found",
                else => "Parsing Failed",
            },
            .type_check => "Type Checking Failed",
        };
        const after = try std.fmt.allocPrint(self.gpa, ": {s}.", .{@errorName(operation_error)});
        defer self.gpa.free(after);
        const report = try Report.initWithPath(self.gpa, title, "", mod.path, after, .fatal, .build);
        try appendReportOwned(self.gpa, &mod.reports, report);
        return operation_error;
    }

    fn buildCanonicalizeImports(
        pkg: *PackageState,
        mod: *ModuleState,
        allocator: Allocator,
    ) Allocator.Error![]const CanonicalizeImport {
        var imports = std.ArrayList(CanonicalizeImport).empty;
        errdefer imports.deinit(allocator);

        for (mod.imports.items) |edge| {
            const imp_id = edge.module_id;
            const imp = pkg.getModule(imp_id) orelse
                coordinatorInvariant("module '{s}' named missing local import {d}", .{ mod.name, imp_id });
            if (!imp.interfacePublished()) {
                coordinatorInvariant(
                    "module '{s}' canonicalized with local import '{s}' in phase {s}, outcome {s}",
                    .{ mod.name, imp.name, @tagName(imp.phase), @tagName(imp.completion) },
                );
            }
            const env = imp.moduleEnv() orelse
                coordinatorInvariant("successful local import '{s}' had no module environment", .{imp.name});
            try imports.append(allocator, .{
                .import_name = edge.import_name,
                .resolution = .{ .available = .{ .module_env = env } },
            });
        }
        for (mod.external_imports.items) |edge| {
            const ext_name = edge.import_name;
            switch (externalEdgeReadiness(edge)) {
                .unresolved => continue,
                .succeeded => {
                    const target = edge.target.?;
                    const ext_env = target.module.module().moduleEnv() orelse
                        coordinatorInvariant("successful external import '{s}' had no module environment", .{ext_name});
                    const public_target = target.public_target.*;
                    const selected_type_decl: ?CIR.Statement.Idx = switch (public_target.selection) {
                        .type_decl => |statement| statement,
                        .whole_module => null,
                        .missing_nested_type => {
                            try imports.append(allocator, .{
                                .import_name = ext_name,
                                .resolution = .missing_public_type,
                            });
                            continue;
                        },
                        .unresolved_nested_type => coordinatorInvariant(
                            "successful external import '{s}' had an unresolved public nested type",
                            .{ext_name},
                        ),
                    };
                    try imports.append(allocator, .{
                        .import_name = ext_name,
                        .resolution = .{ .available = .{
                            .module_env = ext_env,
                            .selected_type_decl = selected_type_decl,
                        } },
                    });
                },
                .waiting, .failed => |readiness| coordinatorInvariant(
                    "module '{s}' canonicalized with external import '{s}' in state {s}",
                    .{ mod.name, ext_name, @tagName(readiness) },
                ),
            }
        }
        // Imports that resolution rejected are replayed with their recorded
        // outcome, so canonicalization binds them as missing instead of
        // treating an absent entry as an import it cannot judge.
        for (mod.rejected_imports.items) |rejected| {
            try imports.append(allocator, .{
                .import_name = rejected.import_name,
                .resolution = if (rejected.source_is_missing) .source_not_found else .rejected,
            });
        }

        return try imports.toOwnedSlice(allocator);
    }

    fn buildTypecheckImportedEnvs(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        allocator: Allocator,
    ) Allocator.Error![]const *ModuleEnv {
        return self.buildTypecheckImportedEnvsForEnv(pkg, mod, mod.moduleEnv().?, allocator);
    }

    /// The environment `mod`'s import named `import_name` was type-checked
    /// against: the compiler's Builtin module, the local module its import
    /// edge names, or the module it names in a dependency package. Null when
    /// that import did not resolve to a checked module.
    pub fn importedModuleEnv(self: *Coordinator, pkg: *PackageState, mod: *const ModuleState, import_name: []const u8) ?*ModuleEnv {
        if (can.CIR.Import.isCompilerBuiltinImportName(import_name)) return self.builtin_modules.builtin_module.env;
        if (localImportModuleId(mod, import_name)) |imp_id| {
            const imp = pkg.getModule(imp_id) orelse return null;
            return imp.moduleEnv();
        }
        return self.getExternalEnv(pkg.name, import_name);
    }

    /// What `mod`'s import named `import_name` selected, as canonicalization
    /// was told it. Null when that import did not resolve to a checked module.
    pub fn importedTarget(self: *Coordinator, pkg: *PackageState, mod: *const ModuleState, import_name: []const u8) ?can.ImportResolution.ResolvedImport.Available {
        const env = self.importedModuleEnv(pkg, mod, import_name) orelse return null;
        for (mod.external_imports.items) |edge| {
            if (!std.mem.eql(u8, edge.import_name, import_name)) continue;
            return switch ((edge.target orelse return null).public_target.selection) {
                .type_decl => |statement| .{ .module_env = env, .selected_type_decl = statement },
                .whole_module => .{ .module_env = env },
                .missing_nested_type, .unresolved_nested_type => null,
            };
        }
        return .{ .module_env = env };
    }

    fn localImportModuleId(mod: *const ModuleState, import_name: []const u8) ?ModuleId {
        for (mod.imports.items) |edge| {
            if (std.mem.eql(u8, edge.import_name, import_name)) return edge.module_id;
        }
        return null;
    }

    /// Index of `env` in the type-check environment list, appending it if this
    /// is the first import that names it. Registering by environment keeps the
    /// list one entry per source module, which is what `check.TypedCIR.Modules` keys on.
    fn resolveImportedEnvIndex(
        allocator: Allocator,
        imported_envs: *std.ArrayList(*ModuleEnv),
        env_indices: *std.AutoHashMapUnmanaged(*ModuleEnv, u32),
        env: *ModuleEnv,
    ) Allocator.Error!u32 {
        const entry = try env_indices.getOrPut(allocator, env);
        if (!entry.found_existing) {
            entry.value_ptr.* = @intCast(imported_envs.items.len);
            try imported_envs.append(allocator, env);
        }
        return entry.value_ptr.*;
    }

    fn buildTypecheckImportedEnvsForEnv(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        module_env: *ModuleEnv,
        allocator: Allocator,
    ) Allocator.Error![]const *ModuleEnv {
        const expected_capacity = 1 + mod.imports.items.len + mod.external_imports.items.len;
        var imported_envs = try std.ArrayList(*ModuleEnv).initCapacity(allocator, expected_capacity);
        errdefer imported_envs.deinit(allocator);

        // `imported_envs` is the list of distinct source modules this module is
        // checked against, so each environment appears exactly once and every
        // import that names it resolves to that one index. Several import names
        // can denote the same source module -- two nested types exposed from one
        // module (`Container.Request`/`Container.Response`) are imported under
        // separate names but share `Container`'s environment -- so identity here
        // is the environment, not the import name.
        var env_indices: std.AutoHashMapUnmanaged(*ModuleEnv, u32) = .empty;
        defer env_indices.deinit(allocator);

        try imported_envs.append(allocator, self.builtin_modules.builtin_module.env);
        try env_indices.put(allocator, self.builtin_modules.builtin_module.env, 0);
        module_env.imports.clearResolvedModules();

        const direct_imports = module_env.imports.imports.items();
        for (direct_imports, 0..) |str_idx, i| {
            const import_idx: can.CIR.Import.Idx = @fromBackingInt(@intCast(i));
            const import_name = module_env.getString(str_idx);

            if (can.CIR.Import.isCompilerBuiltinImportName(import_name)) {
                module_env.imports.setResolvedModule(import_idx, 0);
                continue;
            }

            if (localImportModuleId(mod, import_name)) |imp_id| {
                const imp = pkg.getModule(imp_id) orelse
                    coordinatorInvariant("module '{s}' named missing local import {d}", .{ mod.name, imp_id });
                if (!imp.interfacePublished()) {
                    coordinatorInvariant(
                        "module '{s}' type-checked with local import '{s}' in phase {s}, outcome {s}",
                        .{ mod.name, imp.name, @tagName(imp.phase), @tagName(imp.completion) },
                    );
                }
                const env = imp.moduleEnv() orelse
                    coordinatorInvariant("successful local import '{s}' had no module environment", .{imp.name});
                const resolved_module_idx = try resolveImportedEnvIndex(allocator, &imported_envs, &env_indices, env);
                module_env.imports.setResolvedModule(import_idx, resolved_module_idx);
                continue;
            }

            switch (self.externalImportReadiness(pkg.name, import_name)) {
                .unresolved => continue,
                .succeeded => {
                    const ext_env = self.getExternalEnv(pkg.name, import_name) orelse
                        coordinatorInvariant("successful external import '{s}' had no module environment", .{import_name});
                    const resolved_module_idx = try resolveImportedEnvIndex(allocator, &imported_envs, &env_indices, ext_env);
                    module_env.imports.setResolvedModule(import_idx, resolved_module_idx);
                },
                .waiting, .failed => |readiness| coordinatorInvariant(
                    "module '{s}' type-checked with external import '{s}' in state {s}",
                    .{ mod.name, import_name, @tagName(readiness) },
                ),
            }
        }

        module_env.imports.markUnresolvedImportsFailedBeforeChecking();

        if (builtin.mode == .debug) {
            for (mod.imports.items) |edge| {
                const imp = pkg.getModule(edge.module_id).?;
                std.debug.assert(imp.interfacePublished());
            }
        }

        return try imported_envs.toOwnedSlice(allocator);
    }

    fn buildTypecheckImportedArtifacts(
        self: *Coordinator,
        pkg: *PackageState,
        mod: *ModuleState,
        allocator: Allocator,
    ) Allocator.Error![]const check.CheckedArtifact.PublishImportArtifact {
        var imports = std.ArrayList(check.CheckedArtifact.PublishImportArtifact).empty;
        errdefer imports.deinit(allocator);
        var added_module_indices = collections.DenseMap(u32, void).init(allocator);
        defer added_module_indices.deinit();

        // buildTypecheckImportedEnvs always installs the compiler-owned Builtin
        // module at index 0, including while checking Builtin. Keep the artifact
        // input in exact lockstep with that environment input.
        try imports.append(allocator, .{
            .module_idx = 0,
            .key = self.builtin_modules.checked_artifact.key,
            .view = check.CheckedArtifact.importedView(&self.builtin_modules.checked_artifact),
        });

        const module_env = mod.moduleEnv().?;
        const direct_imports = module_env.imports.imports.items();
        for (direct_imports, 0..) |str_idx, i| {
            const import_idx: can.CIR.Import.Idx = @fromBackingInt(@intCast(i));
            const import_name = module_env.getString(str_idx);
            const resolved_module_idx = module_env.imports.getResolvedModule(import_idx) orelse continue;

            if (can.CIR.Import.isCompilerBuiltinImportName(import_name)) {
                std.debug.assert(resolved_module_idx == 0);
                continue;
            }

            if (added_module_indices.contains(resolved_module_idx)) continue;
            try added_module_indices.put(resolved_module_idx, {});

            if (localImportModuleId(mod, import_name)) |imp_id| {
                const imp = pkg.getModule(imp_id).?;
                const artifact = imp.checkedArtifact() orelse
                    coordinatorInvariant("type-check-ready local import '{s}' has no published checked artifact", .{import_name});
                try imports.append(allocator, .{
                    .module_idx = resolved_module_idx,
                    .key = artifact.key,
                    .view = check.CheckedArtifact.importedView(artifact),
                });
                continue;
            }

            const artifact = self.getExternalArtifact(pkg.name, import_name) orelse
                coordinatorInvariant("type-check-ready external import '{s}' has no published checked artifact", .{import_name});
            try imports.append(allocator, .{
                .module_idx = resolved_module_idx,
                .key = artifact.key,
                .view = check.CheckedArtifact.importedView(artifact),
            });
        }

        return try imports.toOwnedSlice(allocator);
    }

    /// Try to unblock a module waiting on imports
    fn tryUnblock(self: *Coordinator, pkg: *PackageState, module_id: ModuleId) Allocator.Error!void {
        const mod = pkg.getModule(module_id) orelse
            coordinatorInvariant("unblock named missing module {d} in package '{s}'", .{ module_id, pkg.name });
        if (mod.phase == .WaitingToFinish) return self.tryFinishCheck(pkg, module_id, mod);
        if (mod.phase != .WaitingOnImports) return;

        // Check local imports
        for (mod.imports.items) |edge| {
            const imp_id = edge.module_id;
            const imp = pkg.getModule(imp_id) orelse
                coordinatorInvariant("module '{s}' named missing local import {d}", .{ mod.name, imp_id });
            switch (imp.interfaceReadiness()) {
                .unresolved => unreachable, // a local import names a module of its package
                .waiting => {
                    if (comptime trace_build) {
                        std.debug.print("[COORD] UNBLOCK WAIT: pkg={s} module={s} waiting on local import {}\n", .{ pkg.name, mod.name, imp_id });
                    }
                    return;
                },
                .succeeded => {},
                .failed => {
                    try self.completeModulesWithFailure(&.{.{
                        .pkg = pkg,
                        .module_id = module_id,
                    }});
                    return;
                },
            }
        }

        // Check external imports
        for (mod.external_imports.items) |edge| {
            switch (externalEdgeReadiness(edge)) {
                .unresolved, .succeeded => {},
                .waiting => {
                    if (comptime trace_build) {
                        std.debug.print("[COORD] UNBLOCK WAIT: pkg={s} module={s} waiting on external {s}\n", .{ pkg.name, mod.name, edge.import_name });
                    }
                    return;
                },
                .failed => {
                    try self.completeModulesWithFailure(&.{.{
                        .pkg = pkg,
                        .module_id = module_id,
                    }});
                    return;
                },
            }
        }

        if (comptime trace_build) {
            std.debug.print("[COORD] UNBLOCK: pkg={s} module={s} imports complete\n", .{ pkg.name, mod.name });
        }

        if (self.appShouldWaitForPlatformRequirements(mod)) {
            mod.phase = .WaitingOnPlatformRequirements;
            return;
        }

        try self.scheduleTypeCheckForCanonicalizedModule(pkg, module_id, mod);
    }

    /// Queue this module's canonicalization.
    ///
    /// Canonicalization is a pure function of the module's own source, so this
    /// is reached straight from the parse result and depends on no other
    /// module's progress.
    fn enqueueCanonicalizeTask(
        self: *Coordinator,
        pkg: *PackageState,
        module_id: ModuleId,
        mod: *ModuleState,
        is_entry_module: bool,
        canonicalized_cache_key: [32]u8,
    ) Allocator.Error!void {
        if (comptime trace_build) {
            std.debug.print("[COORD] CANONICALIZE: pkg={s} module={s}\n", .{ pkg.name, mod.name });
        }

        mod.phase = .Canonicalize;
        try self.enqueueTask(.{
            .canonicalize = .{
                .package_name = pkg.name,
                .module_id = module_id,
                .module_name = mod.name,
                .path = mod.path,
                .source_dir = mod.canonicalSourceDir(),
                .module_env = mod.moduleEnv().?,
                .cached_ast = mod.cached_ast orelse
                    base.invariant("compile.coordinator.enqueueCanonicalizeTask missing cached AST for {s}", .{mod.name}),
                .depth = mod.depth,
                .validation = mod.validation,
                .expect_diagrams = self.expect_diagram_demand.ofModule(mod),
                .derived_needs_recording = self.derivedNeedsRecording(pkg),
                // The parse task keyed its cache probe on this flag, so it is
                // the flag canonicalization consumes; recomputing it here
                // could disagree with the key the entry is stored under.
                .is_entry_module = is_entry_module,
                .canonicalized_cache_key = canonicalized_cache_key,
            },
        });
        mod.cached_ast = null; // The queued task now owns the AST.
    }

    /// Whether this module is one of the build's entry modules: a file the
    /// compiler was pointed at, rather than one it reached by following
    /// imports.
    ///
    /// That is the root module of the build's root package, and—when the two
    /// differ—the file explicitly targeted while some owning `main.roc`
    /// supplied the dependency graph (`markTargetedModule`).
    ///
    /// Only those modules may be classified `default_app`, and so only they
    /// receive the synthetic `echo!` hosted lambda. Any other headerless
    /// module is a type module, whichever package it lives in, and a `main!`
    /// it defines is an ordinary top-level definition.
    ///
    /// This is the same shape as the `is_platform_pkg` gate on the hosted
    /// transform in `handleCanonicalized`, and for the same reason: a
    /// host-reaching capability must stay tied to the one package entitled to
    /// it instead of falling out of a file-local property that any dependency
    /// can satisfy.
    fn isEntryModule(self: *const Coordinator, pkg: *const PackageState, module_id: ModuleId) bool {
        if (self.targeted_module_package) |targeted_package| {
            if (std.mem.eql(u8, pkg.name, targeted_package) and self.targeted_module_id == module_id) {
                return true;
            }
        }
        const root_package_name = self.root_package_name orelse return false;
        if (!std.mem.eql(u8, pkg.name, root_package_name)) return false;
        const root_module_id = pkg.root_module_id orelse return false;
        return root_module_id == module_id;
    }

    /// Whether `pkg`'s modules record what their derived methods need: only
    /// the root package's do, so other packages' cache entries do not depend
    /// on whether the caller asks.
    fn derivedNeedsRecording(self: *const Coordinator, pkg: *const PackageState) ModuleEnv.DerivedNeedsRecording {
        if (!self.record_derived_needs) return .unrecorded;
        const root_package_name = self.root_package_name orelse return .unrecorded;
        return if (std.mem.eql(u8, pkg.name, root_package_name)) .recorded else .unrecorded;
    }

    /// Schedule an external import in its owning package
    /// Also registers the source module as a cross-package dependent of the target
    pub fn scheduleExternalImport(self: *Coordinator, source_pkg: []const u8, import_name: []const u8) Allocator.Error!?ImportSourcePathProblem {
        if (comptime trace_build) {
            std.debug.print("[COORD] SCHEDULE EXT IMPORT: from {s} importing {s}\n", .{ source_pkg, import_name });
        }

        // Parse "pf.Stdout" -> { .qualifier = "pf", .module = "Stdout" }
        const qualified = base.module_path.parseQualifiedImport(import_name) orelse return null;

        // Resolve shorthand to target package
        const source = self.packages.get(source_pkg) orelse {
            if (comptime trace_build) {
                std.debug.print("[COORD] SCHEDULE EXT IMPORT: source pkg {s} not found\n", .{source_pkg});
            }
            return null;
        };
        const target_pkg_name = source.shorthands.get(qualified.qualifier) orelse {
            if (comptime trace_build) {
                std.debug.print("[COORD] SCHEDULE EXT IMPORT: shorthand {s} not found in {s}\n", .{ qualified.qualifier, source_pkg });
            }
            return null;
        };

        // Get or create module in target package
        const target_pkg = self.packages.get(target_pkg_name) orelse {
            if (comptime trace_build) {
                std.debug.print("[COORD] SCHEDULE EXT IMPORT: target pkg {s} not found\n", .{target_pkg_name});
            }
            return null;
        };
        if (!target_pkg.public_modules_ready) {
            coordinatorInvariant("external import reached package '{s}' before its public module map was registered", .{target_pkg_name});
        }
        const public_target = target_pkg.getPublicModuleTarget(qualified.module) orelse return .not_public;
        const logical_module = public_target.logicalModule();
        const path = try self.resolveModulePath(target_pkg.root_dir, logical_module);
        defer self.gpa.free(path);

        if (try self.validateImportSourcePath(target_pkg, logical_module, path)) |problem| return problem;

        const module_id = try target_pkg.ensureModule(self.gpa, logical_module, path);
        const mod = target_pkg.getModule(module_id).?;

        if (comptime trace_build) {
            std.debug.print("[COORD] SCHEDULE EXT IMPORT: resolved to {s}:{} phase={}\n", .{ target_pkg_name, module_id, mod.phase });
        }

        // Queue parse if new
        if (mod.phase == .Parse) {
            target_pkg.remaining_modules += 1;
            self.total_remaining += 1;
            try self.enqueueParseTask(target_pkg_name, module_id);
        }
        return null;
    }

    /// The module an external import of `source` selects, resolved through
    /// the source package's shorthands and the target package's public modules.
    fn resolveExternalImport(self: *Coordinator, source: *PackageState, import_name: []const u8) ?ExternalImportTarget {
        const qualified = base.module_path.parseQualifiedImport(import_name) orelse return null;
        const target_pkg_name = source.shorthands.get(qualified.qualifier) orelse return null;
        const target_pkg = self.packages.get(target_pkg_name) orelse return null;
        const public_target = target_pkg.public_module_targets.getPtr(qualified.module) orelse return null;
        const module_id = target_pkg.module_names.get(public_target.logicalModule()) orelse return null;
        return .{
            .module = .{ .pkg = target_pkg, .module_id = module_id },
            .public_target = public_target,
        };
    }

    /// Start or finish every importer that `mod` was the last to hold back.
    fn wakeDependents(self: *Coordinator, pkg: *PackageState, mod: *const ModuleState) Allocator.Error!void {
        for (mod.dependents.items) |dep_id| {
            try self.tryUnblock(pkg, dep_id);
        }
        for (mod.external_dependents.items) |dependent| {
            try self.tryUnblock(dependent.pkg, dependent.module_id);
        }
    }

    fn externalEdgeReadiness(edge: ExternalImportEdge) DependencyReadiness {
        const target = edge.target orelse return .unresolved;
        return target.module.module().interfaceReadiness();
    }

    fn externalImportReadiness(self: *Coordinator, source_pkg: []const u8, import_name: []const u8) DependencyReadiness {
        const qualified = base.module_path.parseQualifiedImport(import_name) orelse return .unresolved;
        const source = self.packages.get(source_pkg) orelse return .unresolved;
        const target_pkg_name = source.shorthands.get(qualified.qualifier) orelse return .unresolved;
        const target_pkg = self.packages.get(target_pkg_name) orelse return .unresolved;
        const module_id = target_pkg.getPublicModuleId(qualified.module) orelse return .unresolved;
        const mod = target_pkg.getModule(module_id) orelse
            coordinatorInvariant("external import '{s}' resolved to missing module {d}", .{ import_name, module_id });

        return mod.interfaceReadiness();
    }

    /// Whether an external dependency has reached a terminal state, or cannot
    /// be resolved and must proceed for source diagnostics. Semantic consumers
    /// use `externalImportReadiness` so failure cannot be mistaken for success.
    pub fn isExternalReady(self: *Coordinator, source_pkg: []const u8, import_name: []const u8) bool {
        return self.externalImportReadiness(source_pkg, import_name) != .waiting;
    }

    /// Get the ModuleEnv for an external import
    pub fn getExternalEnv(self: *Coordinator, source_pkg: []const u8, import_name: []const u8) ?*ModuleEnv {
        const qualified = base.module_path.parseQualifiedImport(import_name) orelse return null;

        const source = self.packages.get(source_pkg) orelse return null;
        const target_pkg_name = source.shorthands.get(qualified.qualifier) orelse return null;
        const target_pkg = self.packages.get(target_pkg_name) orelse return null;

        return if (target_pkg.getPublishedSemanticData(qualified.module)) |semantic|
            semantic.env
        else
            null;
    }

    pub fn getExternalArtifact(self: *Coordinator, source_pkg: []const u8, import_name: []const u8) ?*const check.CheckedArtifact.CheckedModuleArtifact {
        const qualified = base.module_path.parseQualifiedImport(import_name) orelse return null;

        const source = self.packages.get(source_pkg) orelse return null;
        const target_pkg_name = source.shorthands.get(qualified.qualifier) orelse return null;
        const target_pkg = self.packages.get(target_pkg_name) orelse return null;

        return if (target_pkg.getPublishedSemanticData(qualified.module)) |semantic|
            semantic.checked_artifact
        else
            null;
    }

    /// Get build statistics for this compilation
    pub fn getBuildStats(self: *Coordinator) compile_build.BuildEnv.BuildStats {
        return .{
            .modules_total = self.cache_hits + self.modules_compiled,
            .cache_hits = self.cache_hits,
            .cache_misses = self.cache_misses,
            .canonicalized_cache_hits = self.canonicalized_cache_hits,
            .canonicalized_cache_misses = self.canonicalized_cache_misses,
            .canonicalized_cache_stores = if (self.cache_manager) |manager|
                manager.canonicalized_stores.load(.monotonic)
            else
                0,
            .modules_compiled = self.modules_compiled,
            .checking_interfaces_built = self.checking_interfaces_built,
            .module_time_min_ns = self.module_time_min_ns,
            .module_time_max_ns = self.module_time_max_ns,
            .module_time_sum_ns = self.module_time_sum_ns,
        };
    }

    /// Resolve a module name to a path
    fn resolveModulePath(self: *Coordinator, root_dir: []const u8, mod_name: []const u8) Allocator.Error![]const u8 {
        return self.resolveModulePathWithAllocator(root_dir, mod_name, self.gpa);
    }

    /// Resolve a module name to a path using a specific allocator
    fn resolveModulePathWithAllocator(_: *Coordinator, root_dir: []const u8, mod_name: []const u8, alloc: Allocator) Allocator.Error![]const u8 {
        // The relative path is a temporary of the join, so it starts on the stack.
        var rel_buffer: [256]u8 = undefined;
        var rel_state = std.heap.BufferFirstAllocator.init(&rel_buffer, alloc);
        const rel_alloc = rel_state.allocator();
        var rel = std.ArrayList(u8).empty;
        defer rel.deinit(rel_alloc);

        var it = std.mem.splitScalar(u8, mod_name, '/');
        var first = true;
        while (it.next()) |part| {
            if (!first) try rel.appendSlice(rel_alloc, std.fs.path.sep_str) else first = false;
            try rel.appendSlice(rel_alloc, part);
        }
        try rel.appendSlice(rel_alloc, ".roc");

        return try std.fs.path.join(alloc, &.{ root_dir, rel.items });
    }

    /// Execute a parse task (pure function)
    fn executeParse(self: *Coordinator, task: ParseTask, allocators: WorkerTaskAllocators) WorkerResult {
        return self.executeParseFallible(task, allocators) catch |err| switch (err) {
            error.OutOfMemory => WorkerResult{ .worker_oom = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
            } },
            error.AccessDenied,
            error.FileNotFound,
            error.IoError,
            error.StreamTooLong,
            => |e| WorkerResult{ .operation_failed = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .cause = .{ .read_source = e },
                .source_file_state = if (self.track_watch_inputs) sourceFileStateForParseReadError(e) else null,
            } },
        };
    }

    /// Show `region` of `source` in `report`, as the module's own
    /// diagnostics show their spans.
    fn addSourceRegionToReport(
        report: *Report,
        source: messages.SourceText,
        region: base.Region,
        filename: []const u8,
    ) Allocator.Error!void {
        const region_info = base.RegionInfo.position(source.text, source.line_starts, region.start.offset, region.end.offset) catch
            coordinatorInvariant("an import's region lies outside its module's source", .{});
        try report.document.addSourceRegion(
            region_info,
            .error_highlight,
            filename,
            source.text,
            source.line_starts,
        );
    }

    /// Normalize one parser-recorded local import into the discovered-import
    /// entry the coordinator registers, reporting an import that traverses
    /// above the package source root.
    ///
    /// The parser's spelling is source-local, but the module name and path it
    /// denotes are not: the name depends on the importing module's logical
    /// path and the path on the package root, neither of which is a
    /// canonicalization input. This is therefore run per build, from the parse
    /// task's own inputs, whether the module was parsed or loaded from the
    /// canonicalized cache.
    fn appendDiscoveredLocalImport(
        self: *Coordinator,
        worker_alloc: Allocator,
        scratch: Allocator,
        task: ParseTask,
        source: messages.SourceText,
        local_import: module_discovery.LocalImport,
        discovered: *std.ArrayList(DiscoveredLocalImport),
        reports: *std.ArrayList(Report),
    ) Allocator.Error!void {
        const owned_import_name = try worker_alloc.dupe(u8, local_import.import_name);
        errdefer worker_alloc.free(owned_import_name);
        const module_name = (try module_discovery.resolveLocalImportLogicalPath(scratch, task.module_name, local_import)) orelse {
            // The import names no module inside this package. Report it here
            // and carry the rejection as this import's resolution outcome;
            // the rest of the module still has a complete compilation.
            const report = try Report.init(
                worker_alloc,
                "Import Escapes Package Root",
                "This relative import traverses above the current package's source root.",
                .runtime_error,
                .source,
            );
            try appendReportOwned(worker_alloc, reports, report);
            try addSourceRegionToReport(
                &reports.items[reports.items.len - 1],
                source,
                local_import.region,
                task.path,
            );
            try discovered.append(worker_alloc, .{
                .import_name = owned_import_name,
                .target = .rejected,
                .region = local_import.region,
            });
            return;
        };
        const path = try self.resolveModulePathWithAllocator(task.package_root, module_name, worker_alloc);
        errdefer worker_alloc.free(path);
        const owned_name = try worker_alloc.dupe(u8, module_name);
        errdefer worker_alloc.free(owned_name);
        try discovered.append(worker_alloc, .{
            .import_name = owned_import_name,
            .target = .{ .resolved = .{
                .module_name = owned_name,
                .path = path,
            } },
            .region = local_import.region,
        });
    }

    /// Probe the canonicalized-module cache for this module's canonicalization
    /// output and, on a hit, produce the result the coordinator handles in
    /// place of a parse result followed by a canonicalized result.
    ///
    /// On a hit this task owns the loaded environment and `source_read.source`
    /// moves into it. On a miss (`null`) nothing is consumed and the caller
    /// parses as usual, so a cold, warm, or disabled cache runs the same
    /// pipeline over the same inputs.
    /// What probing the canonicalized-module cache produced.
    const CanonicalizedLoad = union(enum) {
        /// No usable entry: the module is parsed and canonicalized.
        miss,
        /// The task's own result, which owns the source the task read: the
        /// entry's environment, or the memory of a load that ran out of
        /// memory. The task already delivered the entry's parse stage as a
        /// `cached_parse` result.
        hit: WorkerResult,
    };

    fn tryLoadCanonicalizedModule(
        self: *Coordinator,
        task: ParseTask,
        task_allocs: WorkerTaskAllocators,
        cache_key: [32]u8,
        source_read: SourceRead,
    ) Allocator.Error!CanonicalizedLoad {
        const manager = self.cache_manager orelse return .miss;
        if (!manager.config.enabled) return .miss;

        const entries_dir = self.cache_entry_dirs.canonicalized orelse {
            manager.recordMissFor(.canonicalized);
            return .miss;
        };

        // The environment is relocated in place inside the entry, so the entry
        // lives as long as the environment: it is loaded with the environment's
        // allocator, and once the environment exists it owns the entry (its
        // `loaded_entry`) and releases it in `deinit`.
        const module_alloc = task_allocs.module;
        const cache_data = manager.loadRawBytesMappedIn(module_alloc, .canonicalized, cache_key, entries_dir) orelse return .miss;
        var entry_owned = true;
        defer if (entry_owned) cache_data.deinit(module_alloc);

        const bodies = decodeCanonicalizedModuleCacheEntry(cache_key, cache_data.data());

        // The parse stage is read first and delivered on its own, so the
        // coordinator registers this module's imports (scheduling their
        // parses) while the environment below is still being loaded.
        const parse_stage = self.readCanonicalizedParseRecord(task, task_allocs, bodies, source_read.source) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            // The key does not name the compiler version a source pin was
            // checked against, so an entry checked against another is a miss.
            error.SourcePinVersionChanged => {
                manager.recordMissFor(.canonicalized);
                return .miss;
            },
        };
        try self.deliverEarlyResult(task_allocs.result, .{ .cached_parse = .{
            .package_name = task.package_name,
            .module_id = task.module_id,
            .module_name = task.module_name,
            .discovered_local_imports = parse_stage.local_imports,
            .discovered_external_imports = parse_stage.external_imports,
            .reports = parse_stage.reports,
            .source = parse_stage.source,
        } });
        // The coordinator may be reading the source and the entry from here
        // on, so a load that cannot be completed hands their memory to the
        // coordinator, which releases it after handling the result above.
        entry_owned = false;
        var unfinished: messages.UnfinishedLoad = .{
            .allocator = module_alloc,
            .source = source_read.source,
            .entry = .{ .bytes = cache_data.intoLoadedEntry() },
        };
        return .{ .hit = self.finishCanonicalizedLoad(task, task_allocs, source_read, bodies, parse_stage.has_source_version_pin, &unfinished) catch |err| switch (err) {
            error.OutOfMemory => .{ .worker_oom = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .unfinished_load = unfinished,
            } },
        } };
    }

    /// Relocate a canonicalized-module cache hit's environment and produce the
    /// task's own result. On success that result owns everything `unfinished`
    /// names; on failure `unfinished` still does.
    fn finishCanonicalizedLoad(
        self: *Coordinator,
        task: ParseTask,
        task_allocs: WorkerTaskAllocators,
        source_read: SourceRead,
        bodies: CanonicalizedModuleCacheBodies,
        has_source_version_pin: bool,
        unfinished: *messages.UnfinishedLoad,
    ) Allocator.Error!WorkerResult {
        const module_alloc = task_allocs.module;
        const serialized: *const ModuleEnv.Serialized = @ptrCast(@alignCast(bodies.env_body.ptr));
        if (base.checks_cache_contents) {
            serialized.validate(bodies.env_body.len) catch coordinatorInvariant("a canonicalized cache entry's module environment fails validation", .{});
            // The key that named the entry hashes this read's source digest
            // and the module's role.
            if (!std.mem.eql(u8, &serialized.source_digest, &source_read.digest.bytes)) coordinatorInvariant("a canonicalized cache entry records another source digest than its key hashed", .{});
            if (serialized.module_role != task.module_role) coordinatorInvariant("a canonicalized cache entry records another module role than its key hashed", .{});
            if (serialized.expect_diagrams != task.expect_diagrams) coordinatorInvariant("a canonicalized cache entry diagrams other expects than its key hashed", .{});
            if (serialized.derived_needs_recording != task.derived_needs_recording) coordinatorInvariant("a canonicalized cache entry records derived methods' needs otherwise than its key hashed", .{});
        }

        const env = try module_alloc.create(ModuleEnv);
        env.* = serialized.deserializeInPlace(
            @intFromPtr(bodies.env_body.ptr),
            module_alloc,
            source_read.source,
            base.module_path.getModuleBasename(task.module_name),
            .writable,
        ) catch |err| {
            module_alloc.destroy(env);
            return err;
        };
        env.loaded_entry = unfinished.entry.bytes;
        unfinished.entry = .{ .env = env };
        // Read this module's `import "path" as name` file imports, exactly as
        // the canonicalize task does on a miss, so the module's source-input
        // identity is complete before the checked-module cache is probed.
        try can.resolveDeferredFileImports(env, .{ .read = .{ .ctx = self.roc_ctx, .source_dir = task.source_dir } });

        const worker_alloc = task_allocs.result;
        var canonicalize_reports = try std.ArrayList(Report).initCapacity(worker_alloc, 8);
        errdefer check.module_reports.deinit(worker_alloc, &canonicalize_reports);

        try check.module_reports.appendCanonicalize(worker_alloc, &canonicalize_reports, env, 0, task.path);

        return .{ .canonicalized_cached = .{
            .has_source_version_pin = has_source_version_pin,
            .package_name = task.package_name,
            .module_id = task.module_id,
            .module_name = task.module_name,
            .path = task.path,
            .source_file_state = source_read.file_state,
            .module_env = env,
            .canonicalize_reports = canonicalize_reports,
        } };
    }

    /// The reports and discovered imports a canonicalized-module cache
    /// entry's parse-stage record holds, owned by the result allocator.
    const CachedParseStage = struct {
        has_source_version_pin: bool,
        reports: std.ArrayList(Report),
        local_imports: std.ArrayList(DiscoveredLocalImport),
        external_imports: std.ArrayList(DiscoveredExternalImport),
        /// Borrows the task's source read and the entry's environment body.
        source: messages.SourceText,
    };

    /// Decode the parse-stage half of a canonicalized-module cache entry into
    /// the reports and discovered imports a parse result carries, without
    /// loading the entry's environment.
    fn readCanonicalizedParseRecord(
        self: *Coordinator,
        task: ParseTask,
        task_allocs: WorkerTaskAllocators,
        bodies: CanonicalizedModuleCacheBodies,
        source: []const u8,
    ) (Allocator.Error || error{SourcePinVersionChanged})!CachedParseStage {
        const worker_alloc = task_allocs.result;

        const record = canonicalized_cache_entry.View.init(bodies.parse_record_body);
        if (!canonicalized_cache_entry.pinValidationMatches(record.pin_validation, self.source_pin_version)) {
            return error.SourcePinVersionChanged;
        }

        // A diagnostic's or an import's report reads the source and its line
        // starts, from the common store the environment body begins with.
        // Only that store is viewed here.
        const serialized: *const ModuleEnv.Serialized = @ptrCast(@alignCast(bodies.env_body.ptr));
        if (base.checks_cache_contents and (record.diagnostics.len != 0 or record.local_imports.len != 0 or record.external_imports.len != 0))
            collections.validateSerializedRelocations(base.CommonEnv.Serialized, &serialized.common, bodies.env_body.len) catch
                coordinatorInvariant("a canonicalized cache entry's common store fails validation", .{});
        const common = serialized.common.deserializeInto(@intFromPtr(bodies.env_body.ptr), source);

        var stage: CachedParseStage = .{
            .has_source_version_pin = record.pin_validation != null,
            .reports = try std.ArrayList(Report).initCapacity(worker_alloc, 8),
            .local_imports = .empty,
            .external_imports = .empty,
            .source = .of(&common),
        };
        errdefer {
            releaseDiscoveredImports(worker_alloc, &stage.local_imports, &stage.external_imports);
            check.module_reports.deinit(worker_alloc, &stage.reports);
        }

        for (0..record.diagnostics.len) |i| {
            const resolved = record.diagnostic(i);
            const rep = try AST.resolvedDiagnosticToReport(resolved, &common, worker_alloc, task.path);
            try appendReportOwned(worker_alloc, &stage.reports, rep);
        }

        for (0..record.local_imports.len) |i| {
            const local_import = record.localImport(i);
            try self.appendDiscoveredLocalImport(
                worker_alloc,
                task_allocs.scratch,
                task,
                stage.source,
                .{
                    .import_name = local_import.import_name,
                    .base = local_import.base,
                    .parent_count = local_import.parent_count,
                    .region = local_import.region,
                },
                &stage.local_imports,
                &stage.reports,
            );
        }

        for (0..record.external_imports.len) |i| {
            const external_import = record.externalImport(i);
            const owned_name = try worker_alloc.dupe(u8, external_import.import_name);
            errdefer worker_alloc.free(owned_name);
            try stage.external_imports.append(worker_alloc, .{ .import_name = owned_name, .region = external_import.region });
        }

        return stage;
    }

    fn executeParseFallible(self: *Coordinator, task: ParseTask, task_allocs: WorkerTaskAllocators) (Allocator.Error || error{ AccessDenied, FileNotFound, IoError, StreamTooLong })!WorkerResult {
        var parse_timer = startStageTimer(self.roc_ctx.std_io);

        // The source is digested where it is read: here, or by the build
        // environment that read and parsed it ahead of this task. That digest
        // is the module's only hash of its source text; the key below, the
        // env, and every later identity read it.
        const source_read: SourceRead = if (task.discovered) |discovered| .{
            .source = @constCast(discovered.module_env.common.source),
            .digest = discovered.module_env.source_digest,
            .file_state = discovered.source_file_state,
        } else try self.readModuleSourceForParse(task.path, task_allocs.module);
        const src = source_read.source;

        // The stable key names this module's source, basename, entry-module
        // flag, role, validation mode, diagrammed expects, whether derived
        // methods' needs are recorded and compiler compatibility. A declared
        // source version pin carries its separate human-version validation
        // stamp in the entry. A hit checks that stamp, then skips parsing and
        // canonicalization entirely.
        const canonicalized_key = self.canonicalizedModuleCacheKey(
            source_read.digest,
            task.module_name,
            task.module_role,
            task.validation,
            task.expect_diagrams,
            task.derived_needs_recording,
            task.is_entry_module,
        );
        const cached_load = self.tryLoadCanonicalizedModule(task, task_allocs, canonicalized_key, source_read) catch |err| {
            if (task.discovered) |discovered| discovered.deinit() else task_allocs.module.free(src);
            return err;
        };
        // A hit moves `src` into the loaded environment; a miss leaves it to
        // the parse below.
        switch (cached_load) {
            .miss => {},
            .hit => |cached| {
                if (task.discovered) |discovered| _ = discovered.releaseKeepingSource();
                return cached;
            },
        }

        // Checked-module disk cache lookup happens after canonicalization, when
        // the coordinator has the exact module identity and import keys.

        const display_module_name = base.module_path.getModuleBasename(task.module_name);
        const parsed = if (task.discovered) |discovered|
            adoptDiscoveredParse(task, discovered, display_module_name)
        else
            try parseModuleSource(task, task_allocs, src, source_read.digest, display_module_name);
        const env = parsed.env;
        const parse_ast = parsed.ast;
        errdefer destroyModuleEnvAndSource(env);
        errdefer parse_ast.deinit();

        if (self.cache_manager) |manager| {
            try @import("source_inventory.zig").publishAst(task_allocs.scratch, manager, parse_ast, source_read.digest);
        }

        // The result payloads outlive this task, so they use the result
        // allocator. Only import-discovery intermediates use task scratch below.
        const worker_alloc = task_allocs.result;
        var reports = try std.ArrayList(Report).initCapacity(worker_alloc, 8);
        errdefer check.module_reports.deinit(worker_alloc, &reports);

        try check.module_reports.appendSyntax(worker_alloc, &reports, parse_ast, &env.common, task.path);

        var discovered_local_imports = std.ArrayList(DiscoveredLocalImport).empty;
        errdefer {
            for (discovered_local_imports.items) |imp| {
                worker_alloc.free(imp.import_name);
                switch (imp.target) {
                    .resolved => |resolved| {
                        worker_alloc.free(resolved.module_name);
                        worker_alloc.free(resolved.path);
                    },
                    .rejected => {},
                }
            }
            discovered_local_imports.deinit(worker_alloc);
        }
        const local_imports = try module_discovery.extractImportsFromDeclIndex(parse_ast, task_allocs.scratch);
        for (local_imports) |local_import| {
            try self.appendDiscoveredLocalImport(
                worker_alloc,
                task_allocs.scratch,
                task,
                .of(&env.common),
                local_import,
                &discovered_local_imports,
                &reports,
            );
        }

        var discovered_external_imports = std.ArrayList(DiscoveredExternalImport).empty;
        errdefer {
            for (discovered_external_imports.items) |imp| worker_alloc.free(imp.import_name);
            discovered_external_imports.deinit(worker_alloc);
        }
        const qualified_imports = try module_discovery.extractQualifiedImportsFromDeclIndex(parse_ast, task_allocs.scratch);
        for (qualified_imports) |qualified_import| {
            const owned_name = try worker_alloc.dupe(u8, qualified_import.import_name);
            errdefer worker_alloc.free(owned_name);
            try discovered_external_imports.append(worker_alloc, .{
                .import_name = owned_name,
                .region = qualified_import.region,
            });
        }

        return .{
            .parsed = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .path = task.path,
                .source_file_state = source_read.file_state,
                .module_env = env,
                .cached_ast = parse_ast,
                .discovered_local_imports = discovered_local_imports,
                .discovered_external_imports = discovered_external_imports,
                .reports = reports,
                .parse_ns = readStageTimer(self.roc_ctx.std_io, &parse_timer),
                .is_entry_module = task.is_entry_module,
                .canonicalized_cache_key = canonicalized_key,
            },
        };
    }

    const ParsedModule = struct {
        env: *ModuleEnv,
        ast: *AST,
    };

    /// Parse `src`, which this takes ownership of and whose digest is
    /// `source_digest`, into a new environment.
    fn parseModuleSource(
        task: ParseTask,
        task_allocs: WorkerTaskAllocators,
        src: []u8,
        source_digest: base.SourceDigest,
        display_module_name: []const u8,
    ) Allocator.Error!ParsedModule {
        // Create ModuleEnv using the long-lived module allocator.
        const module_alloc = task_allocs.module;
        const env = module_alloc.create(ModuleEnv) catch |err| {
            module_alloc.free(src);
            return err;
        };

        var env_initialized = false;
        errdefer {
            if (env_initialized) {
                destroyModuleEnvAndSource(env);
            } else {
                module_alloc.destroy(env);
                module_alloc.free(src);
            }
        }

        env.* = try ModuleEnv.initWithSourceDigest(module_alloc, src, source_digest);
        env_initialized = true;
        try env.initCIRFields(display_module_name);
        env.module_role = task.module_role;

        try env.common.calcLineStarts(module_alloc);

        // The AST outlives this task, so it uses the result allocator.
        const parse_ast = try parse.file(task_allocs.result, &env.common);
        parse_ast.store.emptyScratch();
        return .{ .env = env, .ast = parse_ast };
    }

    /// Take over the environment and AST that dependency discovery produced
    /// for this module the same way `parseModuleSource` produces them.
    fn adoptDiscoveredParse(task: ParseTask, discovered: DiscoveredParse, display_module_name: []const u8) ParsedModule {
        const env = discovered.module_env;
        if (!std.mem.eql(u8, env.module_name, display_module_name)) {
            base.invariant("discovered parse of {s} named {s}, not {s}", .{ discovered.path, env.module_name, display_module_name });
        }
        // The display name borrowed the discovered path, which is freed here.
        env.module_name = display_module_name;
        env.module_role = task.module_role;
        env.gpa.free(discovered.path);
        discovered.ast.store.emptyScratch();
        return .{ .env = env, .ast = discovered.ast };
    }

    /// Execute a canonicalize task (pure function)
    fn executeCanonicalize(self: *Coordinator, task: CanonicalizeTask, allocators: WorkerTaskAllocators) WorkerResult {
        return self.executeCanonicalizeFallible(task, allocators) catch |err| switch (err) {
            error.OutOfMemory => WorkerResult{ .worker_oom = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
            } },
        };
    }

    /// Build this module's parse-stage record from the AST that produced the
    /// canonicalized environment, and store both under the key the parse task
    /// missed on.
    ///
    /// The record holds what the parse stage produced and the env does not:
    /// the tokenizer and parser diagnostics, reduced to the byte region and
    /// token tag their reports render from, and the parser's own import
    /// inventory. A later hit renders and normalizes those exactly as this
    /// build's parse task did.
    fn storeCanonicalizedModuleFromAst(
        self: *Coordinator,
        task: CanonicalizeTask,
        task_allocs: WorkerTaskAllocators,
        env: *const ModuleEnv,
        ast: *AST,
    ) Allocator.Error!void {
        const manager = self.cache_manager orelse return;
        if (!manager.config.enabled) return;

        const scratch = task_allocs.scratch;

        var diagnostics = try std.ArrayList(AST.ResolvedDiagnostic).initCapacity(
            scratch,
            ast.tokenize_diagnostics.items.len + ast.parse_diagnostics.items.len,
        );
        for (ast.tokenize_diagnostics.items) |diagnostic| {
            diagnostics.appendAssumeCapacity(ast.resolveTokenizeDiagnostic(diagnostic));
        }
        for (ast.parse_diagnostics.items) |diagnostic| {
            diagnostics.appendAssumeCapacity(ast.resolveParseDiagnostic(diagnostic));
        }

        const parsed_local_imports = try module_discovery.extractImportsFromDeclIndex(ast, scratch);
        var local_imports = try std.ArrayList(canonicalized_cache_entry.LocalImport).initCapacity(scratch, parsed_local_imports.len);
        for (parsed_local_imports) |local_import| {
            local_imports.appendAssumeCapacity(.{
                .import_name = local_import.import_name,
                .base = local_import.base,
                .parent_count = local_import.parent_count,
                .region = local_import.region,
            });
        }

        const qualified_imports = try module_discovery.extractQualifiedImportsFromDeclIndex(ast, scratch);
        var external_imports = try std.ArrayList(canonicalized_cache_entry.ExternalImport).initCapacity(scratch, qualified_imports.len);
        for (qualified_imports) |qualified_import| {
            external_imports.appendAssumeCapacity(.{
                .import_name = qualified_import.import_name,
                .region = qualified_import.region,
            });
        }

        self.storeCanonicalizedModuleInCache(task_allocs, task.canonicalized_cache_key, env, .{
            .diagnostics = diagnostics.items,
            .local_imports = local_imports.items,
            .external_imports = external_imports.items,
            .pin_validation = canonicalized_cache_entry.pinValidationForAst(ast, self.source_pin_version),
        });
    }

    fn executeCanonicalizeFallible(self: *Coordinator, task: CanonicalizeTask, task_allocs: WorkerTaskAllocators) Allocator.Error!WorkerResult {
        var canonicalize_timer = startStageTimer(self.roc_ctx.std_io);

        const env = task.module_env;
        const ast = task.cached_ast;
        defer ast.deinit();

        try compile_package.canonicalizeModuleWithSiblings(
            self.roc_ctx,
            env,
            ast,
            self.builtin_modules.builtin_module.env,
            self.builtin_modules.builtin_indices,
            task.validation,
            task.expect_diagrams,
            task.derived_needs_recording,
            task.is_entry_module,
            self.source_pin_version,
        );

        // The module's canonicalization output is complete above, as a
        // function of this module's source alone, so this is where it is
        // stored: before the file imports below read anything from disk, and
        // before the coordinator stamps the workspace-owned display identity
        // and applies the platform hosted transform.
        try self.storeCanonicalizedModuleFromAst(task, task_allocs, env, ast);

        // What remains in this task is this module's `import "path" as name`
        // file imports: filesystem input that names no module, read here so
        // that the module's source-input identity -- which the coordinator's
        // checked-module cache probe keys on -- is complete before the module
        // leaves the task.
        try can.resolveDeferredFileImports(env, .{ .read = .{ .ctx = self.roc_ctx, .source_dir = task.source_dir } });

        const canonicalize_ns = readStageTimer(self.roc_ctx.std_io, &canonicalize_timer);

        var diagnostics_timer = startStageTimer(self.roc_ctx.std_io);
        const worker_alloc = task_allocs.result;
        var reports = try std.ArrayList(Report).initCapacity(worker_alloc, 8);
        errdefer check.module_reports.deinit(worker_alloc, &reports);

        try check.module_reports.appendCanonicalize(worker_alloc, &reports, env, 0, task.path);
        const diagnostics_ns = readStageTimer(self.roc_ctx.std_io, &diagnostics_timer);

        return .{
            .canonicalized = .{
                .has_source_version_pin = canonicalized_cache_entry.pinValidationForAst(ast, self.source_pin_version) != null,
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .path = task.path,
                .module_env = env,
                .discovered_local_imports = std.ArrayList(DiscoveredLocalImport).empty,
                .discovered_external_imports = std.ArrayList(DiscoveredExternalImport).empty,
                .reports = reports,
                .canonicalize_ns = canonicalize_ns,
                .canonicalize_diagnostics_ns = diagnostics_ns,
            },
        };
    }

    fn executeTypeCheck(self: *Coordinator, task: TypeCheckTask, allocators: WorkerTaskAllocators) WorkerResult {
        return self.executeTypeCheckFallible(task, allocators) catch |err| switch (err) {
            error.OutOfMemory => WorkerResult{ .worker_oom = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
            } },
            error.EmptyCode,
            error.Internal,
            error.RuntimeError,
            error.LockedMemoryLimitExceeded,
            error.MmapFailed,
            error.MprotectFailed,
            error.SystemResources,
            error.ThreadQuotaExceeded,
            error.Unexpected,
            error.UnsupportedPlatform,
            error.UnwindRegistrationFailed,
            error.VirtualAllocFailed,
            error.VirtualProtectFailed,
            error.FlushInstructionCacheFailed,
            => |e| WorkerResult{ .operation_failed = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .cause = .{ .type_check = e },
            } },
            error.Canceled => coordinatorInvariant("a module's type check canceled compile-time evaluation it was given no cancel request for", .{}),
        };
    }

    /// Tells the coordinator that a module being checked has published its
    /// interface.
    const InterfaceAnnouncement = struct {
        coordinator: *Coordinator,
        task: *const TypeCheckTask,
        allocator: Allocator,

        fn deliver(context: *anyopaque) Allocator.Error!void {
            const self: *InterfaceAnnouncement = @ptrCast(@alignCast(context));
            return self.coordinator.deliverEarlyResult(self.allocator, .{ .interface_ready = .{
                .package_name = self.task.package_name,
                .module_id = self.task.module_id,
                .module_name = self.task.module_name,
            } });
        }
    };

    fn executeTypeCheckFallible(self: *Coordinator, task: TypeCheckTask, task_allocs: WorkerTaskAllocators) TypeCheckWorkerError!WorkerResult {
        var check_timer = startStageTimer(self.roc_ctx.std_io);

        const env = task.module_env;
        const result_alloc = task_allocs.result;
        defer if (task.typing_context) |context| context.deinit();
        // A check that waits for its imports keeps its list of them.
        var keeps_imports = false;
        defer if (!keeps_imports) result_alloc.free(task.imported_envs);
        defer result_alloc.free(task.deferred_imports);
        defer result_alloc.free(task.missing_public_types);
        defer result_alloc.free(task.imported_artifacts);
        defer result_alloc.free(task.available_artifacts);
        defer result_alloc.free(task.explicit_roots);

        // The checked artifact can retain memory owned by the checker output.
        // Keep those allocations with the published result instead of the
        // task-local scratch arena, which is reset after the worker task.
        const check_alloc = result_alloc;
        var local_ctfe_timing = eval.CompileTimeFinalization.Timing.init(self.roc_ctx.std_io);
        if (self.detailed_lowering_timing) local_ctfe_timing.lowering.enableDetail();
        const ctfe_timing = &local_ctfe_timing;
        var ctfe_options = compile_package.compileTimeFinalizationOptions(self.max_threads, &self.roc_ctx, ctfe_timing, self.specialization_strategy);
        ctfe_options.value_form_roots = self.value_form_roots;
        const module_check = switch (task.part) {
            .finish => |module_check| module_check,
            .whole, .bodies => started: {
                var announcement = InterfaceAnnouncement{ .coordinator = self, .task = &task, .allocator = result_alloc };
                break :started try compile_package.ModuleCheck.start(check_alloc, self.roc_ctx.std_io, .{
                    .env = env,
                    .builtin_module_env = self.builtin_modules.builtin_module.env,
                    .imported_envs = task.imported_envs,
                    .owner_envs = task.owner_envs,
                    .platform_requirements = if (task.platform_requirements) |surface| surface.checkerInput() else null,
                    .validation = task.validation,
                    .deferred_imports = .{ .explicit = task.deferred_imports },
                    .missing_public_types = task.missing_public_types,
                    .typing_context = task.typing_context,
                    // The storage key of an importer's cache entry covers its
                    // completely checked imports, so a build that has one
                    // starts each importer once they are.
                    .interface_ready = if (self.cacheEnabled()) null else .{ .context = &announcement, .notify = InterfaceAnnouncement.deliver },
                });
            },
        };
        if (task.part == .bodies) {
            module_check.elapsed_ns += readStageTimer(self.roc_ctx.std_io, &check_timer);
            keeps_imports = true;
            return .{ .bodies_checked = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .module_check = module_check,
            } };
        }
        const earlier_ns = module_check.elapsed_ns;
        // Import resolution runs inside the type-check task and records its
        // own diagnostics on the env, after the canonicalize task already
        // reported the ones canonicalization recorded.
        const canonicalize_diagnostics = module_check.reported_diagnostics;
        var typecheck_output = compile_package.finishModuleCheck(
            module_check,
            result_alloc,
            self.builtin_modules.checked_artifact.key.digest(),
            task.imported_artifacts,
            task.available_artifacts,
            if (task.platform_requirements) |surface| surface.context else null,
            task.explicit_roots,
            task.validation,
            self.roc_ctx.std_io,
            ctfe_options,
            task.typing_context,
            self.detailed_publication_timing,
        ) catch |err| {
            module_check.destroy();
            return err;
        };
        defer typecheck_output.deinit();
        // On error the coordinator still owns the input environment. Transfer
        // it only when the coordinator accepts the successful publication.
        errdefer {
            if (typecheck_output.publication_owned) {
                typecheck_output.publication.deinitRetainingModuleEnv(result_alloc);
                typecheck_output.publication_owned = false;
            }
        }

        const check_and_publish_ns = earlier_ns + readStageTimer(self.roc_ctx.std_io, &check_timer);
        const local_ctfe = local_ctfe_timing.snapshot();
        self.module_ctfe_timing.addSnapshot(local_ctfe);
        const type_check_ns = check_and_publish_ns -| local_ctfe.total_ns;
        var checking_work = typecheck_output.checking_work;
        checking_work.publication_ns -|= local_ctfe.total_ns;

        var diagnostics_timer = startStageTimer(self.roc_ctx.std_io);
        const worker_alloc = result_alloc;
        var reports = try std.ArrayList(Report).initCapacity(worker_alloc, 8);
        errdefer check.module_reports.deinit(worker_alloc, &reports);

        try check.module_reports.appendCanonicalize(worker_alloc, &reports, env, canonicalize_diagnostics, task.path);
        try check.module_reports.appendTypes(
            worker_alloc,
            &reports,
            env,
            &typecheck_output.checker,
            task.path,
            task.imported_envs,
            if (task.platform_requirements) |requirements| .{ .env = requirements.env, .filename = requirements.path } else null,
        );

        const diagnostics_ns = readStageTimer(self.roc_ctx.std_io, &diagnostics_timer);

        var publication = typecheck_output.takeCheckedArtifact();
        var publication_owned = true;
        errdefer if (publication_owned) publication.deinitRetainingModuleEnv(publication.canonical_names.allocator);

        var pending_evaluation: ?*messages.PendingEvaluationState = null;
        errdefer if (pending_evaluation) |state| state.deinit();
        {
            const retained_envs = try result_alloc.dupe(*ModuleEnv, task.imported_envs);
            errdefer result_alloc.free(retained_envs);
            // The module's checked entry renders checking's problems again
            // with the snapshots and regions the checker is about to release.
            var checking_arena: ?*base.SingleThreadArena = null;
            errdefer if (checking_arena) |arena| {
                arena.deinit();
                result_alloc.destroy(arena);
            };
            var checking_outcome: check.CheckedReports.Outcome = .{};
            if (self.cacheEnabled() and typecheck_output.checker.problems.problems.items.len != 0) {
                const arena = try result_alloc.create(base.SingleThreadArena);
                arena.* = base.SingleThreadArena.init(result_alloc);
                checking_arena = arena;
                checking_outcome = try check.CheckedReports.captureChecking(arena.allocator(), &typecheck_output.checker);
            }
            try typecheck_output.checker.problems.releaseUnusedCapacity();
            const state = try result_alloc.create(messages.PendingEvaluationState);
            state.* = .{
                .allocator = result_alloc,
                .problems = typecheck_output.checker.problems,
                .import_mapping = typecheck_output.checker.import_mapping,
                .imported_envs = retained_envs,
                .reported_problem_count = typecheck_output.checker.problems.problems.items.len,
                .checking = .{
                    .checking_problem_count = typecheck_output.checker.problems.problems.items.len,
                    .outcome = checking_outcome,
                },
                .checking_arena = checking_arena,
            };
            checking_arena = null;
            typecheck_output.checker.problems = check.problem.Store.initEmpty(result_alloc);
            typecheck_output.checker.import_mapping = @import("types").import_mapping.ImportMapping.init(result_alloc);
            pending_evaluation = state;
        }
        const semantic = try createOwnedSemanticResult(result_alloc, env, publication);
        semantic.typing_metadata = typecheck_output.typing_metadata;
        typecheck_output.typing_metadata = null;
        semantic.typing_reused = typecheck_output.typing_reused;
        semantic.pending_evaluation = pending_evaluation;
        pending_evaluation = null;
        publication_owned = false;

        return .{
            .type_checked = .{
                .package_name = task.package_name,
                .module_id = task.module_id,
                .module_name = task.module_name,
                .path = task.path,
                .semantic = semantic,
                .reports = reports,
                .type_check_ns = type_check_ns,
                .checking_work = checking_work,
                .check_diagnostics_ns = diagnostics_ns,
            },
        };
    }

    /// One module's source as read for its parse task.
    const SourceRead = struct {
        /// The file's bytes with line endings normalized.
        source: []u8,
        /// The digest of `source`, taken by whoever read the bytes.
        digest: base.SourceDigest,
        file_state: ?watch_inputs.State,
    };

    /// Read a module's source using the Io abstraction, normalize its line
    /// endings, and digest it. This is where a module the coordinator reads
    /// has its source hashed; watch mode's file state is the digest of the
    /// bytes as read, which is the same hash unless normalization rewrote
    /// them.
    fn readModuleSourceForParse(self: *Coordinator, path: []const u8, module_alloc: Allocator) (Allocator.Error || error{ AccessDenied, FileNotFound, IoError, StreamTooLong })!SourceRead {
        const data = try self.roc_ctx.readFile(path, module_alloc);
        const digested = base.source_utils.normalizeAndDigest(module_alloc, data, self.track_watch_inputs) catch |err| {
            module_alloc.free(data);
            return err;
        };

        return .{
            .source = digested.source,
            .digest = digested.digest,
            .file_state = if (digested.file_digest) |file_digest| watch_inputs.fileState(file_digest) else null,
        };
    }

    /// Worker thread main function
    fn workerThread(self: *Coordinator, worker_id: usize) void {
        _ = base.stack_overflow.installForCurrentThread();
        base.ice_context.setThreadRole(.{ .name = "compile worker", .index = worker_id });

        // Each worker has its own allocators for thread safety.
        // - gpa: smp_allocator for long-lived data (ModuleEnv, source)
        // - arena: for temporary allocations, reset between tasks
        const backing = if (threads_available) thread_safe_allocator else self.gpa;
        var lanes = ThreadLanes.init(backing, worker_id, true);
        defer lanes.deinit();
        thread_lanes = &lanes;
        defer thread_lanes = null;
        delivers_through_result_channel = true;
        defer delivers_through_result_channel = false;
        const worker_allocs = lanes.at(0);

        while (true) {
            // Check shutdown flag before blocking on the next task.
            // This ensures workers exit promptly instead of draining
            // remaining buffered tasks after shutdown() is called.
            if (self.shutting_down.load(.acquire)) break;

            // Block until a task is available. Returns null when the channel
            // is closed and drained.
            const t = self.task_channel.recv() orelse break;

            if (t == .post_check) {
                // A token of a session: run a task of it if one is still
                // queued.
                const box: *SessionBox = @ptrCast(@alignCast(t.post_check));
                if (box.tasks.tryRecv()) |task| runSessionTask(box, task);
                continue;
            }

            // Execute task. On OOM we cannot return an error from this `void`
            // thread entry point, so record it for the coordinator to observe
            // and stop pulling work—the coordinator aborts the build.
            const result = self.executeTaskInline(t, worker_allocs.taskAllocators()) catch |err| switch (err) {
                error.OutOfMemory => {
                    self.worker_oom.store(true, .release);
                    // The task's result never comes, so wake the
                    // coordinator to read the flag in its place.
                    self.result_channel.send(.wake) catch {};
                    break;
                },
            };

            // Reset arena between tasks to reclaim temporary allocations
            worker_allocs.resetArena();

            // Send result
            self.result_channel.send(result) catch {
                var discarded = result;
                discarded.discard(worker_allocs.taskAllocators().result);
                break;
            };
        }
    }
};

const CheckedModuleCacheRunStats = struct {
    build: compile_build.BuildEnv.BuildStats,
    cache: CacheStats,
    hoisted_constants: usize,
    hoisted_validations: usize,
    pattern_extraction_regions: PatternExtractionRegionStats,
    exhaustiveness_sites: ExhaustivenessSiteStats,
};

const PatternExtractionRegionStats = struct {
    count: usize,
    digest: [32]u8,
};

const ExhaustivenessSiteStats = struct {
    count: usize,
    digest: [32]u8,
};

const PatternExtractionRegionStatsError = error{
    PatternExtractionMissingSourcePattern,
    PatternExtractionSourcePatternMismatch,
    PatternExtractionMissingCheckedPattern,
    PatternExtractionRootPatternMismatch,
    PatternExtractionRootExprWasNotBaseExpr,
    PatternExtractionRootEvaluatedItsExpr,
    PatternExtractionBodyExprMismatch,
    PatternExtractionBodyPatternMismatch,
    PatternExtractionCallableResultWasHoistedConst,
    PatternExtractionConstantResultWasNotHoisted,
    PatternExtractionConstantResultRootMismatch,
    PatternExtractionValidationRootHadExtraction,
};

var shared_test_builtins: ?eval.BuiltinModules = null;
var shared_test_builtins_mutex: std.Io.Mutex = .init;

fn sharedBuiltinModules() eval.BuiltinModules.InitError!*eval.BuiltinModules {
    shared_test_builtins_mutex.lockUncancelable(std.testing.io);
    defer shared_test_builtins_mutex.unlock(std.testing.io);

    if (shared_test_builtins == null) {
        shared_test_builtins = try eval.BuiltinModules.init(std.heap.page_allocator, std.testing.io);
    }

    return &shared_test_builtins.?;
}

fn compileAppWithCheckedModuleCache(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
) CheckedModuleCacheRunError!CheckedModuleCacheRunStats {
    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var cache_manager = CacheManager.init(allocator, .{
        .enabled = true,
        .cache_dir = cache_dir,
    }, roc_ctx);
    defer cache_manager.deinit();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const hoisted_constants = countHoistedConstants(root, imports, relations);
    const hoisted_validations = countHoistedValidations(root, imports, relations);
    const pattern_extraction_regions = try collectPatternExtractionRegionStats(root, imports, relations);
    const exhaustiveness_sites = collectExhaustivenessSiteStats(root, imports, relations);

    return .{
        .build = coord.getBuildStats(),
        .cache = cache_manager.stats,
        .hoisted_constants = hoisted_constants,
        .hoisted_validations = hoisted_validations,
        .pattern_extraction_regions = pattern_extraction_regions,
        .exhaustiveness_sites = exhaustiveness_sites,
    };
}

/// Everything a build produced that must not depend on cache state: its
/// reports, rendered in a deterministic order, and every checked artifact key
/// it published.
const CompiledBuildFacts = struct {
    checking_work: compile_package.CheckingWork,
    build: compile_build.BuildEnv.BuildStats,
    cache: CacheStats,
    /// Every report the build produced, each prefixed with the package and
    /// module that owns it, sorted so hash-map iteration order cannot leak in.
    reports: []u8,
    /// Every published checked-artifact key, sorted.
    artifact_keys: [][32]u8,
    artifact_digests: [][32]u8,
    checking: []ModuleCheckingFacts,
    rejected_modules: usize,
    failed_modules: usize,
    has_errors: bool,

    fn deinit(self: *CompiledBuildFacts, allocator: Allocator) void {
        allocator.free(self.reports);
        allocator.free(self.artifact_keys);
        allocator.free(self.artifact_digests);
        for (self.checking) |facts| allocator.free(facts.name);
        allocator.free(self.checking);
        self.* = undefined;
    }
};

const ModuleCheckingFacts = struct {
    name: []const u8,
    artifact_key: ?[32]u8,
    storage_key: ?[32]u8,
    inference_runs: u32,
    interfaces_built: u32,
    work: compile_package.CheckingWork,
    checking_digest: ?[32]u8,
};

fn lessThanBytes(_: void, a: [32]u8, b: [32]u8) bool {
    return std.mem.order(u8, &a, &b) == .lt;
}

fn lessThanReportLines(_: void, a: []const u8, b: []const u8) bool {
    return std.mem.order(u8, a, b) == .lt;
}

/// Compile an app and collect the build output that a warm cache, a cold
/// cache, and a disabled cache must all agree on. Passing a null `cache_dir`
/// compiles with no cache manager at all, which is what `--no-cache` does.
fn compileAppFacts(
    allocator: Allocator,
    cache_dir: ?[]const u8,
    app_path: []const u8,
) CheckedModuleCacheRunError!CompiledBuildFacts {
    return compileAppFactsWithPinVersion(allocator, cache_dir, app_path, null);
}

fn compileAppFactsWithPinVersion(
    allocator: Allocator,
    cache_dir: ?[]const u8,
    app_path: []const u8,
    source_pin_version: ?[]const u8,
) CheckedModuleCacheRunError!CompiledBuildFacts {
    return compileAppFactsWithWorkers(allocator, cache_dir, app_path, source_pin_version, 1, .error_free);
}

/// Which builds finish their checked program. A build with user errors
/// publishes no executable artifacts, but `BuildEnv` still finalizes every
/// checked module's compile-time work, which is what writes checked entries.
const FinishCheckedProgram = enum { error_free, always };

/// `compileAppFacts` for a build that finishes its checked program even when
/// it has user errors, as `BuildEnv` does.
fn compileAppFactsFinishingWithErrors(
    allocator: Allocator,
    cache_dir: ?[]const u8,
    app_path: []const u8,
) CheckedModuleCacheRunError!CompiledBuildFacts {
    return compileAppFactsWithWorkers(allocator, cache_dir, app_path, null, 1, .always);
}

fn compileAppFactsWithWorkers(
    allocator: Allocator,
    cache_dir: ?[]const u8,
    app_path: []const u8,
    source_pin_version: ?[]const u8,
    workers: u32,
    finish: FinishCheckedProgram,
) CheckedModuleCacheRunError!CompiledBuildFacts {
    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var cache_manager = CacheManager.init(allocator, .{
        .enabled = cache_dir != null,
        .cache_dir = cache_dir orelse "",
    }, roc_ctx);
    defer cache_manager.deinit();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        if (workers > 1) .multi_threaded else .single_threaded,
        workers,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        if (cache_dir == null) null else &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.source_pin_version = source_pin_version;
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    // A build with user errors publishes no executable artifacts; its reports
    // and whatever it did check are still exactly what must not depend on the
    // cache.
    switch (finish) {
        .error_free => if (!coord.hasUserErrors()) try coord.finishCheckedProgram(.executable_artifacts),
        .always => try coord.finishCheckedProgram(.executable_artifacts),
    }

    var report_lines = std.ArrayList([]const u8).empty;
    defer report_lines.deinit(arena);
    var report_positions = std.StringHashMap(u32).init(arena);
    defer report_positions.deinit();
    var report_it = coord.iterReports();
    while (report_it.next()) |entry| {
        const owner = try std.fmt.allocPrint(arena, "{s}|{s}", .{ entry.package_name, entry.module_name });
        const position = try report_positions.getOrPut(owner);
        if (!position.found_existing) position.value_ptr.* = 0;
        var rendered = std.Io.Writer.Allocating.init(arena);
        rendered.writer.print("{s}|{d}|", .{ owner, position.value_ptr.* }) catch return error.OutOfMemory;
        position.value_ptr.* += 1;
        reporting.renderReport(entry.report, &rendered.writer, .markdown) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            error.WriteFailed => return error.OutOfMemory,
        };
        try report_lines.append(arena, rendered.written());
    }
    std.mem.sort([]const u8, report_lines.items, {}, lessThanReportLines);

    var reports = std.Io.Writer.Allocating.init(arena);
    for (report_lines.items) |line| {
        reports.writer.writeAll(line) catch return error.OutOfMemory;
        reports.writer.writeByte('\n') catch return error.OutOfMemory;
    }
    const owned_reports = try allocator.dupe(u8, reports.written());
    errdefer allocator.free(owned_reports);

    var rejected_modules: usize = 0;
    var failed_modules: usize = 0;
    var keys = std.ArrayList([32]u8).empty;
    errdefer keys.deinit(allocator);
    var digests = std.ArrayList([32]u8).empty;
    errdefer digests.deinit(allocator);
    var checking = std.ArrayList(ModuleCheckingFacts).empty;
    errdefer {
        for (checking.items) |facts| allocator.free(facts.name);
        checking.deinit(allocator);
    }
    var pkg_it = coord.packages.iterator();
    while (pkg_it.next()) |pkg_entry| {
        for (pkg_entry.value_ptr.*.modules.items) |*mod| {
            if (mod.completedWithFailure()) failed_modules += 1;
            if (mod.cached_ast) |ast| {
                if (ast.source_rejected) {
                    rejected_modules += 1;
                    try std.testing.expect(mod.completedWithFailure());
                    try std.testing.expect(mod.checkedArtifact() == null);
                }
            }
            if (mod.checkedArtifact()) |artifact| {
                try keys.append(allocator, artifact.key.bytes);
                if (!coord.hasUserErrors()) {
                    // Compare all semantic columns, including evaluated values
                    // and their references.
                    const bytes = try serializedCheckedArtifactBytes(arena, artifact);
                    var hash = base.Sha256.init(.{});
                    hash.update(bytes);
                    try digests.append(allocator, hash.finalResult());
                }
            }
            const name = try allocator.dupe(u8, mod.name);
            errdefer allocator.free(name);
            try checking.append(allocator, .{
                .name = name,
                .artifact_key = if (mod.checkedArtifact()) |artifact| artifact.key.bytes else null,
                .storage_key = if (mod.typing_storage_key) |key| key.bytes else null,
                .inference_runs = mod.inference_runs,
                .interfaces_built = mod.checking_interfaces_built,
                .work = mod.checking_work,
                .checking_digest = if (mod.moduleEnv()) |env| if (env.checking_dependency.published) env.checking_dependency.digest else null else null,
            });
        }
    }
    std.mem.sort([32]u8, keys.items, {}, lessThanBytes);
    std.mem.sort([32]u8, digests.items, {}, lessThanBytes);

    return .{
        .build = coord.getBuildStats(),
        .cache = cache_manager.stats,
        .reports = owned_reports,
        .checking_work = coord.getTimingInfo().checking_work,
        .artifact_keys = try keys.toOwnedSlice(allocator),
        .artifact_digests = try digests.toOwnedSlice(allocator),
        .checking = try checking.toOwnedSlice(allocator),
        .has_errors = coord.hasUserErrors(),
        .rejected_modules = rejected_modules,
        .failed_modules = failed_modules,
    };
}

const AppRootIdentity = struct {
    compile_time_request_count: usize,
    compile_time_debug_count: usize,
    artifact_key: [32]u8,
    module_identity_hash: [32]u8,
    cache_hits: u32,
    canonicalized_cache_hits: u32,
    platform_root_publish_count: u32,
    platform_pairing_count: u32,
    where_method_scheme_use_count: usize,
    direct_required_call_count: usize,
    forwarded_callable_count: usize,
    /// The executable root artifact serialized exactly as the checked-module
    /// cache stores it, so tests assert byte identity between fresh and
    /// cache-relocated publications rather than key identity alone.
    executable_root_bytes: []u8,
    /// The app root artifact serialized the same way: the recorded platform/app
    /// requirement solutions it carries must be a pure function of the artifacts
    /// they relate.
    app_root_bytes: []u8,
    /// Everything the compile wrote to stderr, such as compile-time `dbg`
    /// output, captured rather than written to the test process's stderr.
    stderr_bytes: []u8,

    fn deinit(self: *AppRootIdentity, allocator: Allocator) void {
        allocator.free(self.stderr_bytes);
        allocator.free(self.app_root_bytes);
        allocator.free(self.executable_root_bytes);
        self.* = undefined;
    }
};

/// Serialize a checked artifact into caller-owned bytes, exactly as the
/// checked-module cache stores it.
fn serializedCheckedArtifactBytes(
    allocator: Allocator,
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
) Allocator.Error![]u8 {
    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    var writer = CompactWriter.init();
    // Compare the full deterministic view in tests, without making a pairing
    // eligible for the production module cache.
    var inspection = artifact.*;
    inspection.pairing_arena = null;
    try Coordinator.serializeForCache(check.CheckedArtifact.CheckedModuleArtifact, &inspection, &writer, arena_impl.allocator());
    const bytes = try allocator.alloc(u8, writer.total_bytes);
    errdefer allocator.free(bytes);
    _ = writer.writeToBuffer(bytes) catch unreachable; // bytes was allocated with exactly writer.total_bytes
    return bytes;
}

/// Compile an app workspace and return the executable root artifact's
/// content-addressed key and module identity hash, plus checked-cache hits.
fn compileAppRootIdentity(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
) CheckedModuleCacheRunError!AppRootIdentity {
    return compileAppRootIdentityForMode(allocator, cache_dir, app_path, .executable_artifacts);
}

fn compileAppRootIdentityForMode(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
    mode: compile_build.PostCheckPublicationMode,
) CheckedModuleCacheRunError!AppRootIdentity {
    return compileAppRootIdentityWithConstants(allocator, cache_dir, app_path, mode, &.{});
}

const ExpectedPairingConstant = struct { name: []const u8, value: i64 };

fn compileAppRootIdentityWithConstants(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
    mode: compile_build.PostCheckPublicationMode,
    expected_constants: []const ExpectedPairingConstant,
) CheckedModuleCacheRunError!AppRootIdentity {
    return compileAppRootIdentityExpecting(allocator, cache_dir, app_path, mode, expected_constants, &.{});
}

/// Collects a compile's stderr writes in memory.
const StderrCapture = struct {
    allocator: Allocator,
    bytes: std.ArrayList(u8) = .empty,

    fn write(raw: ?*anyopaque, _: std.Io, bytes: []const u8) CoreCtx.StdioError!void {
        const self: *StderrCapture = @ptrCast(@alignCast(raw.?));
        self.bytes.appendSlice(self.allocator, bytes) catch return error.IoError;
    }
};

fn compileAppRootIdentityExpecting(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
    mode: compile_build.PostCheckPublicationMode,
    expected_constants: []const ExpectedPairingConstant,
    expected_errors: []const []const u8,
) CheckedModuleCacheRunError!AppRootIdentity {
    var stderr_capture: StderrCapture = .{ .allocator = allocator };
    defer stderr_capture.bytes.deinit(allocator);
    var roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    roc_ctx.ctx = &stderr_capture;
    roc_ctx.vtable.writeStderr = StderrCapture.write;
    var cache_manager = CacheManager.init(allocator, .{
        .enabled = true,
        .cache_dir = cache_dir,
    }, roc_ctx);
    defer cache_manager.deinit();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(mode);
    var reports = coord.iterReports();
    var error_count: usize = 0;
    while (reports.next()) |entry| {
        if (!entry.report.severity.isError()) continue;
        try std.testing.expect(error_count < expected_errors.len);
        try std.testing.expect(std.mem.eql(u8, expected_errors[error_count], entry.report.title));
        error_count += 1;
    }
    try std.testing.expect(error_count == expected_errors.len);

    const root = coord.executableRootCheckedArtifact();
    for (expected_constants) |expected| {
        var found = false;
        for (root.top_level_values.entries.items()) |entry| {
            if (!std.mem.eql(u8, root.canonical_names.exportNameText(entry.source_name), expected.name)) continue;
            const state = root.const_templates.get(entry.value.const_ref).state;
            try std.testing.expect(state == .stored_const);
            std.testing.expectEqual(expected.value, testStoredI64(root, state.stored_const.node)) catch return error.TestUnexpectedResult;
            found = true;
        }
        try std.testing.expect(found);
    }
    const executable_root_bytes = try serializedCheckedArtifactBytes(allocator, root);
    errdefer allocator.free(executable_root_bytes);
    const app_root_bytes = try serializedCheckedArtifactBytes(allocator, coord.appRootCheckedArtifact());
    errdefer allocator.free(app_root_bytes);
    const stderr_bytes = try stderr_capture.bytes.toOwnedSlice(allocator);
    errdefer allocator.free(stderr_bytes);
    var where_method_scheme_use_count: usize = 0;
    for (root.moduleEnvConst().scheme_uses.items()) |record| {
        if (record.slot_kind == @backingInt(can.ModuleEnv.SchemeUseRecord.Slot.where_method_use)) {
            where_method_scheme_use_count += 1;
        }
    }
    var direct_required_call_count: usize = 0;
    for (root.resolved_value_refs.call_direct_targets.items()) |call| {
        if (root.resolved_value_refs.ref(call.target) == .platform_required_proc) {
            direct_required_call_count += 1;
        }
    }
    var forwarded_callable_count: usize = 0;
    for (root.callable_eval_templates.templates.items()) |template| {
        if (template.forwarded_lookup != .none) forwarded_callable_count += 1;
    }
    return .{
        .compile_time_request_count = root.root_requests.compile_time_schedule.items().len,
        .compile_time_debug_count = root.compile_time_debug.entries.items().len,
        .artifact_key = root.codeGenerationKey().bytes,
        .module_identity_hash = root.module_identity.stable_hash,
        .cache_hits = coord.getBuildStats().cache_hits,
        .canonicalized_cache_hits = coord.getBuildStats().canonicalized_cache_hits,
        .platform_root_publish_count = coord.platform_root_publish_count,
        .platform_pairing_count = coord.platform_pairing_count,
        .where_method_scheme_use_count = where_method_scheme_use_count,
        .direct_required_call_count = direct_required_call_count,
        .forwarded_callable_count = forwarded_callable_count,
        .executable_root_bytes = executable_root_bytes,
        .app_root_bytes = app_root_bytes,
        .stderr_bytes = stderr_bytes,
    };
}

fn writeCacheKeyPurityFixture(tmp_dir: *std.testing.TmpDir, sub_dir: []const u8) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Writer.Error)!void {
    var path_buf: [256]u8 = undefined;
    var writer = std.Io.Writer.fixed(&path_buf);
    try writer.print("{s}/app/.roc_echo_platform", .{sub_dir});
    try tmp_dir.dir.createDirPath(std.testing.io, writer.buffered());

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "app/main.roc", .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |_args| {
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        },
        .{ .rel = "app/.roc_echo_platform/main.roc", .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\render_twice = |x| Str.concat(x.render(), x.render())
        \\
        \\min_copy : Iter(item) -> Try(item, [IterWasEmpty])
        \\    where [item.min : item, item -> item]
        \\min_copy = |iterator|
        \\    match Iter.next(iterator) {
        \\        Done => Err(IterWasEmpty)
        \\        Skip({ rest }) => min_copy(rest)
        \\        One({ item: first, rest }) => Ok(Iter.fold(rest, first, |best, item| best.min(item)))
        \\    }
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
        },
        .{ .rel = "app/.roc_echo_platform/Echo.roc", .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        },
    };
    for (files) |file| {
        var rel_buf: [256]u8 = undefined;
        var rel_writer = std.Io.Writer.fixed(&rel_buf);
        try rel_writer.print("{s}/{s}", .{ sub_dir, file.rel });
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = rel_writer.buffered(), .data = file.data });
    }
}

/// The echo platform the fixtures below build their apps on.
const echo_platform_root_source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_echo_line": Echo.line! }
    \\
    \\import Echo
    \\
    \\main_for_host! : List(Str) => I8
    \\main_for_host! = |args|
    \\    match main!(args) {
    \\        Ok({}) => 0
    \\        Err(Exit(code)) => code
    \\        Err(other) => {
    \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
    \\            1
    \\        }
    \\    }
;

const echo_platform_echo_source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
;

/// An app on the echo platform whose root module obtains one string either
/// from an `import "path" as name` file import or from an ordinary literal.
/// The two spellings compile the same modules, so a build of one is the
/// control for a build of the other.
fn writeFileImportFixture(
    tmp_dir: *std.testing.TmpDir,
    sub_dir: []const u8,
    root_source: []const u8,
) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Writer.Error)!void {
    var path_buf: [256]u8 = undefined;
    var writer = std.Io.Writer.fixed(&path_buf);
    try writer.print("{s}/app/.roc_echo_platform", .{sub_dir});
    try tmp_dir.dir.createDirPath(std.testing.io, writer.buffered());

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "app/message.txt", .data = "hello from an imported file" },
        .{ .rel = "app/main.roc", .data = root_source },
        .{ .rel = "app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        var rel_buf: [256]u8 = undefined;
        var rel_writer = std.Io.Writer.fixed(&rel_buf);
        try rel_writer.print("{s}/{s}", .{ sub_dir, file.rel });
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = rel_writer.buffered(), .data = file.data });
    }
}

fn writeIssue9883Fixture(tmp_dir: *std.testing.TmpDir, sub_dir: []const u8) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Writer.Error)!void {
    var path_buf: [256]u8 = undefined;
    var writer = std.Io.Writer.fixed(&path_buf);
    try writer.print("{s}/app/.roc_echo_platform", .{sub_dir});
    try tmp_dir.dir.createDirPath(std.testing.io, writer.buffered());

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "app/main.roc", .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import Bar
        \\
        \\foo : Str -> Try(U64, Bar.SomeErrors)
        \\foo = |_| {
        \\    Ok(0)
        \\}
        \\
        \\main! = |_args| {
        \\    _ = foo("hello")
        \\    Ok({})
        \\}
        },
        .{ .rel = "app/Bar.roc", .data =
        \\Bar :: {}.{
        \\    SomeErrors : [ErrorA, ErrorB, ErrorC, ErrorD, ErrorE, ErrorF]
        \\}
        },
        .{ .rel = "app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        var rel_buf: [256]u8 = undefined;
        var rel_writer = std.Io.Writer.fixed(&rel_buf);
        try rel_writer.print("{s}/{s}", .{ sub_dir, file.rel });
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = rel_writer.buffered(), .data = file.data });
    }
}

test "cache-key purity: identical workspaces in different directories produce bit-identical identities, keys, and cache hits" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    // The same workspace content in two different temp directories.
    try writeCacheKeyPurityFixture(&tmp_dir, "first");
    try writeCacheKeyPurityFixture(&tmp_dir, "second");

    const first_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "first/app/main.roc", allocator);
    defer allocator.free(first_app);
    const second_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "second/app/main.roc", allocator);
    defer allocator.free(second_app);

    var first = try compileAppRootIdentity(allocator, cache_dir, first_app);
    defer first.deinit(allocator);
    var second = try compileAppRootIdentity(allocator, cache_dir, second_app);
    defer second.deinit(allocator);

    // Identity bytes and content-addressed cache keys are pure functions of
    // module content: no coordinator-assigned display strings and no paths
    // participate, so both builds agree bit-for-bit.
    try std.testing.expectEqualSlices(u8, &first.module_identity_hash, &second.module_identity_hash);
    try std.testing.expectEqualSlices(u8, &first.artifact_key, &second.artifact_key);
    // ...and the second build gets checked-cache hits from the first build's
    // entries even though it ran in a different directory.
    try std.testing.expect(second.cache_hits > 0);
    // The canonicalized cache is pure in the same way: every module of the
    // second workspace loads the entry the first workspace's identical module
    // stored, from a different directory.
    try std.testing.expect(second.canonicalized_cache_hits > 0);
    // A key match implies byte-identical relocatable artifacts.
    try std.testing.expectEqualSlices(u8, first.executable_root_bytes, second.executable_root_bytes);
    try std.testing.expectEqualSlices(u8, first.app_root_bytes, second.app_root_bytes);
}

test "prepared checked imports finalize after frontend and release abandoned diagnostics" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeCacheKeyPurityFixture(&tmp_dir, "prepared");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "prepared/app/Helper.roc",
        .data =
        \\module [value]
        \\value : I64
        \\value = 41 + 1
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "prepared/app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\import Helper
        \\main! = |_args| {
        \\    Echo.line!(Str.inspect(Helper.value))
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "prepared/app/main.roc", allocator);
    defer allocator.free(app_path);
    const builtin_modules = try sharedBuiltinModules();

    // Both exits use the testing allocator: the interrupted frontend must
    // release the retained diagnostic data just as the finalized path does.
    for ([_]bool{ false, true }) |finish| {
        var coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            builtin_modules,
            compiler_identity.compiler_compatibility_id,
            null,
            CoreCtx.os(allocator, allocator, std.testing.io),
            .lss,
        );
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var arena_impl = base.SingleThreadArena.init(allocator);
        defer arena_impl.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
        var worker_allocs = WorkerAllocators.init(allocator);
        defer worker_allocs.deinit();
        // Drive actual queued frontend tasks individually to inspect the
        // publication boundary before coordinatorLoop releases the workers.
        while (!coord.isComplete()) {
            const task = coord.task_channel.tryRecv() orelse {
                try std.testing.expect(try coord.tryUnblockAllWaiting());
                continue;
            };
            const result = try coord.executeTaskInline(task, worker_allocs.taskAllocators());
            worker_allocs.resetArena();
            try coord.handleResult(result);
        }
        try std.testing.expect(!coord.frontend_complete);
        try std.testing.expect(!coord.hasUserErrors());
        var helper: ?*ModuleState = null;
        var packages = coord.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.name, "Helper")) helper = mod;
            }
        }
        const helper_mod = helper orelse return error.TestUnexpectedResult;
        const artifact = helper_mod.checkedArtifact().?;
        try std.testing.expectEqual(.prepared, artifact.evaluation_state);
        try std.testing.expect(helper_mod.pending_evaluation != null);
        try std.testing.expect(artifact.root_requests.compile_time_schedule.items().len > 0);
        try std.testing.expectEqual(@as(usize, 0), artifact.const_store.values.items().len);
        const imported = CheckedArtifact.importedView(artifact);
        try std.testing.expect(imported.exported_const_templates.templates.len > 0);
        try std.testing.expect(imported.exported_const_templates.templates[0].template.state == .eval_template);
        const key = artifact.key;

        if (finish) {
            try coord.coordinatorLoop();
            try coord.finishCheckedProgram(.none);
            try std.testing.expect(coord.frontend_complete);
            try std.testing.expect(!coord.hasUserErrors());
            try std.testing.expectEqual(.finalized, artifact.evaluation_state);
            try std.testing.expect(helper_mod.pending_evaluation == null);
            try std.testing.expectEqualSlices(u8, &key.bytes, &artifact.key.bytes);
            try std.testing.expect(artifact.const_store.values.items().len > 0);
            try artifact.verifyComplete();
            const bytes = try serializedCheckedArtifactBytes(allocator, artifact);
            defer allocator.free(bytes);
            try std.testing.expect(bytes.len > 0);
        }
    }
}

test "warm build reloads the immutable platform without checking or republishing" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeCacheKeyPurityFixture(&tmp_dir, "warm");
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "warm/app/main.roc", allocator);
    defer allocator.free(app_path);

    // A cold build publishes and caches the platform once.
    var cold = try compileAppRootIdentity(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), cold.platform_root_publish_count);
    try std.testing.expect(cold.where_method_scheme_use_count > 0);
    try std.testing.expectEqual(@as(usize, 1), cold.direct_required_call_count);

    // A warm build installs the completed composition without pairing again.
    var warm = try compileAppRootIdentity(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_root_publish_count);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_pairing_count);
    try std.testing.expect(warm.cache_hits > 0);
    try std.testing.expectEqual(cold.where_method_scheme_use_count, warm.where_method_scheme_use_count);
    try std.testing.expectEqual(@as(usize, 1), warm.direct_required_call_count);

    // Composition is deterministic across fresh and cached source artifacts,
    // including the app's recorded requirement solutions.
    try std.testing.expectEqualSlices(u8, &cold.artifact_key, &warm.artifact_key);
    try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, warm.executable_root_bytes);
    try std.testing.expectEqualSlices(u8, cold.app_root_bytes, warm.app_root_bytes);
}

test "a dependency diagrams the same expects whatever the build demands" {
    const user = ModuleState.init("Main", "app.Main", "/app/Main.roc", .user);
    const dependency = ModuleState.init("Counter", "counter.Counter", "/packages/Counter.roc", .dependency);
    try std.testing.expectEqual(ModuleEnv.ExpectDiagrams.every, (ExpectDiagramDemand{ .every = {} }).ofModule(&user));
    try std.testing.expectEqual(ModuleEnv.ExpectDiagrams.effectful, (ExpectDiagramDemand{ .every = {} }).ofModule(&dependency));
    try std.testing.expectEqual(ModuleEnv.ExpectDiagrams.effectful, (ExpectDiagramDemand{ .effectful = {} }).ofModule(&dependency));
}

test "the platform is observed once, before the app is checked, whether checked or cached" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeCacheKeyPurityFixture(&tmp, "observed");
    const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "observed/app/main.roc", allocator);
    defer allocator.free(app_path);

    const Observed = struct {
        coord: *Coordinator,
        count: u32 = 0,
        app_pending: bool = false,
        procedures: usize = 0,

        fn observe(context: *anyopaque, platform: *const CheckedArtifact.CheckedModuleArtifact) void {
            const self: *@This() = @ptrCast(@alignCast(context));
            self.count += 1;
            const app = self.coord.packages.get(self.coord.app_package_name.?).?;
            self.app_pending = app.getModule(app.root_module_id.?).?.completion == .pending;
            for (platform.provided_exports.exports.items()) |provided| {
                if (provided == .procedure) self.procedures += 1;
            }
        }
    };
    for ([_]u32{ 1, 0 }) |published| {
        var cache_manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache_dir }, CoreCtx.os(allocator, allocator, std.testing.io));
        defer cache_manager.deinit();
        var coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            try sharedBuiltinModules(),
            compiler_identity.compiler_compatibility_id,
            &cache_manager,
            CoreCtx.os(allocator, allocator, std.testing.io),
            .lss,
        );
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var observed: Observed = .{ .coord = &coord };
        coord.platform_checked_observer = .{ .context = &observed, .observe = Observed.observe };
        var arena_impl = base.SingleThreadArena.init(allocator);
        defer arena_impl.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
        try coord.coordinatorLoop();
        try coord.finishCheckedProgram(.none);
        try std.testing.expectEqual(published, coord.platform_root_publish_count);
        try std.testing.expectEqual(@as(u32, 1), observed.count);
        try std.testing.expect(observed.app_pending);
        try std.testing.expectEqual(@as(usize, 1), observed.procedures);
    }
}

test "issue 11389 invalid pairing cache recomposes from immutable modules" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    try writeCacheKeyPurityFixture(&tmp, "corrupt");
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "corrupt/app/main.roc", allocator);
    defer allocator.free(app);
    var cold = try compileAppRootIdentity(allocator, cache, app);
    defer cold.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), cold.platform_pairing_count);
    const config = CacheConfig{ .enabled = true, .cache_dir = cache };
    const pair_directory = try config.getPlatformPairingCacheDir(allocator);
    defer allocator.free(pair_directory);
    const corrupted = try overwriteFilesUnderDir(allocator, cache, pair_directory, .pairing, "invalid pairing");
    try std.testing.expectEqual(@as(usize, 1), corrupted);
    var repaired = try compileAppRootIdentity(allocator, cache, app);
    defer repaired.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), repaired.platform_pairing_count);
    try std.testing.expectEqual(@as(u32, 0), repaired.platform_root_publish_count);
    try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, repaired.executable_root_bytes);
    var warm = try compileAppRootIdentity(allocator, cache, app);
    defer warm.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_pairing_count);
    try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, warm.executable_root_bytes);
}

test "issue 11389 partial platform cache pairs without checking or republication" {
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cold-cache");
    try tmp_dir.dir.createDirPath(std.testing.io, "shared-cache");
    const cold_cache = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cold-cache", allocator);
    defer allocator.free(cold_cache);
    const shared_cache = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "shared-cache", allocator);
    defer allocator.free(shared_cache);
    try writeCacheKeyPurityFixture(&tmp_dir, "partial");
    const app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "partial/app/main.roc", allocator);
    defer allocator.free(app);

    var cold = try compileAppRootIdentity(allocator, cold_cache, app);
    defer cold.deinit(allocator);

    // This is the publication mode used by `roc test`: the platform is
    // completed and cached without an app relation or retained checker.
    var unpaired = try compileAppRootIdentityForMode(allocator, shared_cache, app, .none);
    defer unpaired.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), unpaired.platform_root_publish_count);

    var paired = try compileAppRootIdentity(allocator, shared_cache, app);
    defer paired.deinit(allocator);
    try std.testing.expect(paired.cache_hits > 0);
    try std.testing.expectEqual(@as(u32, 0), paired.platform_root_publish_count);
    try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, paired.executable_root_bytes);
    try std.testing.expectEqualSlices(u8, cold.app_root_bytes, paired.app_root_bytes);

    var warm = try compileAppRootIdentity(allocator, shared_cache, app);
    defer warm.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_root_publish_count);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_pairing_count);
    try std.testing.expectEqualSlices(u8, paired.executable_root_bytes, warm.executable_root_bytes);
    try std.testing.expectEqualSlices(u8, paired.app_root_bytes, warm.app_root_bytes);
}

test "issue 11389 cached platform evaluates app-dependent constants for each binding environment" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { answer : I64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\independent = 40.I64 + 2.I64
        \\increment = |x| x + answer
        \\once = increment(0.I64)
        \\twice : I64
        \\twice = once * 2 + independent - 42
        \\
        \\entry : {} -> I64
        \\entry = |_| twice
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const apps = [_][]const u8{
        "app [answer] { pf: platform \"./platform.roc\" }\nanswer = 21.I64\n",
        "app [answer] { pf: platform \"./platform.roc\" }\nanswer = 22.I64\n",
    };
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = apps[0] });
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var unpaired = try compileAppRootIdentityForMode(allocator, cache, app, .none);
    defer unpaired.deinit(allocator);
    var first = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "twice", .value = 42 }});
    defer first.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), first.platform_root_publish_count);
    try std.testing.expectEqual(@as(u32, 1), first.platform_pairing_count);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = apps[1] });
    var second = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "twice", .value = 44 }});
    defer second.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), second.platform_root_publish_count);
    try std.testing.expectEqual(@as(u32, 1), second.platform_pairing_count);
    try std.testing.expect(!std.mem.eql(u8, &first.artifact_key, &second.artifact_key));
    try std.testing.expectEqualSlices(u8, &first.module_identity_hash, &second.module_identity_hash);
    var still_unpaired = try compileAppRootIdentityForMode(allocator, cache, app, .none);
    defer still_unpaired.deinit(allocator);
    try std.testing.expectEqualSlices(u8, unpaired.executable_root_bytes, still_unpaired.executable_root_bytes);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = apps[0] });
    var again = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "twice", .value = 42 }});
    defer again.deinit(allocator);
    try std.testing.expectEqualSlices(u8, first.executable_root_bytes, again.executable_root_bytes);
    try std.testing.expectEqual(@as(u32, 0), again.platform_pairing_count);
}

/// What one compilation of an app reports about its compile-time roots.
const ReuseRun = struct {
    stderr: []u8,
    /// The app module's top-level root names.
    names: [][]u8,
    /// The app module's stored `I64` constants, by name.
    values: []?i64,
    /// The app module's checked key.
    module_key: [32]u8,
    /// Whether this compilation reopened the app's loaded artifact.
    app_reopened: bool,
    /// Whether the app artifact's compile-time root column still borrows the
    /// cache entry it was loaded from (written in place, never grown).
    app_roots_borrowed: bool,

    fn deinit(self: *ReuseRun, allocator: Allocator) void {
        for (self.names) |name| allocator.free(name);
        allocator.free(self.names);
        allocator.free(self.values);
        allocator.free(self.stderr);
        self.* = undefined;
    }

    fn index(self: *const ReuseRun, name: []const u8) usize {
        for (self.names, 0..) |candidate, i| {
            if (std.mem.eql(u8, candidate, name)) return i;
        }
        std.debug.panic("no compile-time root named {s}", .{name});
    }

    fn value(self: *const ReuseRun, name: []const u8) ?i64 {
        return self.values[self.index(name)];
    }
};

fn compileForReuse(allocator: Allocator, cache_dir: []const u8, app_path: []const u8) CheckedModuleCacheRunError!ReuseRun {
    return compileForReuseWithStrategy(allocator, cache_dir, app_path, null, .lss);
}

/// The key a checked module's cache entry is filed under: its typing
/// inputs and the strategy whose compile-time evaluators stored its values.
/// A stored image is at the layouts of the strategy that wrote it, so each
/// strategy files its own entry (design.md "Stored Images").
fn checkedEntryKey(typing_key: [32]u8, strategy: base.SpecializationStrategy) [32]u8 {
    var hasher = base.Sha256.init(.{});
    hasher.update("roc.checked-entry.v1");
    hasher.update(&typing_key);
    hasher.update(@tagName(strategy));
    return hasher.finalResult();
}

fn compileForReuseWithStrategy(allocator: Allocator, cache_dir: []const u8, app_path: []const u8, runtime: ?lir.CheckedPipeline.TargetConfig, strategy: base.SpecializationStrategy) CheckedModuleCacheRunError!ReuseRun {
    var stderr_capture: StderrCapture = .{ .allocator = allocator };
    defer stderr_capture.bytes.deinit(allocator);
    var roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    roc_ctx.ctx = &stderr_capture;
    roc_ctx.vtable.writeStderr = StderrCapture.write;
    var cache_manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache_dir }, roc_ctx);
    defer cache_manager.deinit();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        try sharedBuiltinModules(),
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        strategy,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    if (runtime) |target| coord.runtime_lowering = .{ .target = target };
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    if (runtime) |target| {
        const session = &coord.program_session.?;
        var lowered = session.takeRuntime(allocator, session.runtime_roots, target) catch |err| switch (err) {
            error.HostedFunctionNotBound => return error.TestUnexpectedResult,
            else => |other| return other,
        };
        defer lowered.deinit();
        if (session.runtime_roots.requests.len != lowered.lir_result.root_procs.items.len) return error.TestUnexpectedResult;
    }

    const app = coord.appRootCheckedArtifact();
    const env = app.moduleEnvConst();
    var names = std.ArrayList([]u8).empty;
    errdefer {
        for (names.items) |name| allocator.free(name);
        names.deinit(allocator);
    }
    var values = std.ArrayList(?i64).empty;
    errdefer values.deinit(allocator);
    for (app.compile_time_roots.roots.items()) |root| {
        const def = switch (root.source) {
            .def => |def| def,
            .hoisted, .expr, .statement, .required_binding, .literal, .literal_argument => continue,
        };
        const pattern = env.store.patternAs(env.store.getDef(def).pattern, .assign) orelse continue;
        try names.append(allocator, try allocator.dupe(u8, env.getIdent(pattern.ident)));
        var stored: ?i64 = null;
        if (root.payload == .const_node) stored = testStoredI64(app, root.payload.const_node);
        try values.append(allocator, stored);
    }
    const stderr = try stderr_capture.bytes.toOwnedSlice(allocator);
    errdefer allocator.free(stderr);
    return .{
        .stderr = stderr,
        .names = try names.toOwnedSlice(allocator),
        .values = try values.toOwnedSlice(allocator),
        .module_key = app.key.bytes,
        .app_reopened = app.reopened,
        .app_roots_borrowed = app.compile_time_roots.roots.capacity == 0 and app.compile_time_roots.roots.length != 0,
    };
}

test "each strategy files its own checked entry, so a build under the other strategy checks cold" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeReuseFixture(&tmp,
        \\app [answer] { pf: platform "./platform.roc" }
        \\adder = |n| |x| x + n
        \\add_one = adder(1.I64)
        \\answer = add_one(41.I64)
    );
    try tmp.dir.createDirPath(std.testing.io, "cold");
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const cold_cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cold", allocator);
    defer allocator.free(cold_cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);

    var lss = try compileForReuseWithStrategy(allocator, cache, app, null, .lss);
    defer lss.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 42), lss.value("answer"));
    try std.testing.expect(!lss.app_reopened);

    // A stored image is at the layouts of the strategy that wrote it, so
    // the Boxy build finds no entry of its own in the cache the LSS build
    // filled: it checks the module cold, reopening nothing, and matches a
    // build with an empty cache.
    var boxy = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer boxy.deinit(allocator);
    try std.testing.expect(!boxy.app_reopened);
    var cold = try compileForReuseWithStrategy(allocator, cold_cache, app, null, .boxy);
    defer cold.deinit(allocator);
    try std.testing.expectEqual(cold.value("answer"), boxy.value("answer"));
    try std.testing.expectEqualStrings(cold.stderr, boxy.stderr);

    // Each strategy's warm build reads its own entry.
    var warm_boxy = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer warm_boxy.deinit(allocator);
    try std.testing.expect(!warm_boxy.app_reopened);
    try std.testing.expectEqual(cold.value("answer"), warm_boxy.value("answer"));
    var warm_lss = try compileForReuseWithStrategy(allocator, cache, app, null, .lss);
    defer warm_lss.deinit(allocator);
    try std.testing.expect(!warm_lss.app_reopened);
    try std.testing.expectEqual(lss.value("answer"), warm_lss.value("answer"));
}

const reuse_platform =
    \\platform ""
    \\    requires {} { answer : I64 }
    \\    exposes []
    \\    packages {}
    \\    provides { "roc_entry": entry }
    \\entry : {} -> I64
    \\entry = |_| answer
;

fn writeReuseFixture(tmp: *std.testing.TmpDir, app: []const u8) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data = reuse_platform });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = app });
}

/// Lower the echo app at `app_path` for runtime, as the staged entry
/// `staged` when given, and return the lines its statements name in the
/// app's own file.
fn stagedEntryRuntimeLines(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
    staged: ?Coordinator.StagedEntry,
    strategy: base.SpecializationStrategy,
) CheckedModuleCacheRunError![]u32 {
    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var cache_manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache_dir }, roc_ctx);
    defer cache_manager.deinit();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        try sharedBuiltinModules(),
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        strategy,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    coord.staged_entry = staged;
    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    const target: lir.CheckedPipeline.TargetConfig = .{ .target_usize = .native };
    coord.runtime_lowering = .{ .target = target };
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const app_env = coord.appRootCheckedArtifact().moduleEnvConst();
    const expected_map: ?base.StagedSourceMap = if (staged) |entry| entry.source_map else null;
    try std.testing.expect(std.meta.eql(expected_map, app_env.staged_source_map));

    const session = &coord.program_session.?;
    var lowered = session.takeRuntime(allocator, session.runtime_roots, target) catch |err| switch (err) {
        error.HostedFunctionNotBound => return error.TestUnexpectedResult,
        else => |other| return other,
    };
    defer lowered.deinit();
    const store = &lowered.lir_result.store;
    var lines = std.ArrayList(u32).empty;
    errdefer lines.deinit(allocator);
    for (0..store.cfStmtCount()) |index| {
        const loc = store.stmtLoc(@fromBackingInt(@as(u32, @intCast(index))));
        if (!loc.hasLocation()) continue;
        if (!std.mem.eql(u8, store.sourceFileName(loc.fileIndex()), app_env.module_name)) continue;
        try lines.append(allocator, loc.line);
    }
    return try lines.toOwnedSlice(allocator);
}

test "issue 13124: a staged entry's lowered code names the user's lines" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    // Staged like the playground's echo runner: a header before the user's
    // file and the `echo!` wiring after it.
    const header =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\
    ;
    const user =
        \\shout = |s| Str.concat(s, "!")
        \\
        \\main! = |args| {
        \\    echo!(shout(args.len().to_str()))
        \\    Ok({})
        \\}
        \\
    ;
    const footer =
        \\
        \\echo! = |msg| Echo.line!(msg)
        \\
    ;
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = ".roc_echo_platform/main.roc", .data = echo_platform_root_source });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = ".roc_echo_platform/Echo.roc", .data = echo_platform_echo_source });
    // Not `main.roc`: the platform's root is a `main` module too, and the
    // lines are told apart by module name.
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = header ++ user ++ footer });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);

    const staged: Coordinator.StagedEntry = .{
        .staged_path = app,
        .user_path = "app.roc",
        .source_map = .{ .header_lines = 4, .footer_start = header.len + user.len },
    };
    const user_lines = std.mem.count(u8, user, "\n");
    const echo_call_line = 4;

    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        // Cold, then warm from the checked-module cache the cold build stored.
        for (0..2) |_| {
            const lines = try stagedEntryRuntimeLines(allocator, cache, app, staged, strategy);
            defer allocator.free(lines);
            // Every line is one of the user's, the header's lines are not
            // counted, and the wiring after the user's file has no location.
            for (lines) |line| try std.testing.expect(line >= 1 and line <= user_lines);
            try std.testing.expect(std.mem.findScalar(u32, lines, echo_call_line) != null);
        }

        // The same text compiled as itself names its own lines, so it shares
        // no cached code with the staged entry.
        const own_lines = try stagedEntryRuntimeLines(allocator, cache, app, null, strategy);
        defer allocator.free(own_lines);
        try std.testing.expect(std.mem.findScalar(u32, own_lines, echo_call_line + 4) != null);
    }
}

test "imported edits recompute nominal literal results and changed conversions" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const app_source =
        \\app [answer] { pf: platform "./platform.roc" }
        \\import Word
        \\import Query
        \\answer = Word.get(check)
        \\check : Word
        \\check = Query.quoted({})
        \\
    ;
    const word_source =
        \\Word := { n : I64 }.{
        \\    from_quote : Str -> Try(Word, [BadQuotedBytes(Str)])
        \\    from_quote = |text| Ok({ n: if text == "one" 1.I64 else 2.I64 })
        \\    get : Word -> I64
        \\    get = |word| word.n
        \\}
        \\
    ;
    const query_source =
        \\module [quoted]
        \\quoted : {} -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\quoted = |{}| "one"
        \\
    ;
    try writeReuseFixture(&tmp, app_source);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Word.roc", .data = word_source });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Query.roc", .data = query_source });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var first = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer first.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 1), first.value("answer"));
    // Both the nominal declaration's artifact and the literal's artifact
    // change. Their producer-authored meaning and conversion remain identical.
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Word.roc", .data = word_source ++ "# edit\n" });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Query.roc", .data = query_source ++ "# edit\n" });
    var warm = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer warm.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 1), warm.value("answer"));
    const edited = try std.mem.replaceOwned(u8, allocator, word_source, "1.I64", "3.I64");
    defer allocator.free(edited);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Word.roc", .data = edited });
    var changed = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer changed.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 3), changed.value("answer"));
    const literal_edit = try std.mem.replaceOwned(u8, allocator, query_source, "\"one\"", "\"two\"");
    defer allocator.free(literal_edit);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Query.roc", .data = literal_edit });
    var literal_changed = try compileForReuseWithStrategy(allocator, cache, app, null, .boxy);
    defer literal_changed.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 2), literal_changed.value("answer"));
}

test "issue 11389 pairing cache retains exported constants and debug observations" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { answer : I64 }
        \\    exposes [value]
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\value = {
        \\    dbg answer
        \\    answer + 1
        \\}
        \\entry : {} -> I64
        \\entry = |_| value
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data =
        \\app [answer] { pf: platform "./platform.roc" }
        \\answer = 41.I64
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var cold = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "value", .value = 42 }});
    defer cold.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 1), cold.compile_time_debug_count);
    try std.testing.expectEqualStrings("[dbg] 41\n", cold.stderr_bytes);
    var warm = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "value", .value = 42 }});
    defer warm.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), warm.platform_pairing_count);
    try std.testing.expectEqualStrings("[dbg] 41\n", warm.stderr_bytes);
    try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, warm.executable_root_bytes);
}

test "issue 11389 required procedure aliases forward without compile-time evaluation" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { main : {} -> I64 }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\entry = main
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data =
        \\app [main] { pf: platform "./platform.roc" }
        \\main = |_| 42.I64
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var unpaired = try compileAppRootIdentityForMode(allocator, cache, app, .none);
    defer unpaired.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), unpaired.forwarded_callable_count);
    for (0..2) |_| {
        var paired = try compileAppRootIdentityForMode(allocator, cache, app, .executable_artifacts);
        defer paired.deinit(allocator);
        try std.testing.expect(paired.platform_root_publish_count == 0);
        try std.testing.expect(paired.compile_time_request_count == 0);
        try std.testing.expectEqual(@as(usize, 1), paired.forwarded_callable_count);
    }
}

test "issue 11389 pairing specializes wrapper types for required identity values" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires { [Model : model] for prog : { value : model } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\value : Model
        \\value = prog.value
        \\entry : {} -> Model
        \\entry = |_| value
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data =
        \\app [Model, prog] { pf: platform "./platform.roc" }
        \\Model : I64
        \\prog : { value : Model }
        \\prog = { value: 42 }
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var unpaired = try compileAppRootIdentityForMode(allocator, cache, app, .none);
    defer unpaired.deinit(allocator);
    var paired = try compileAppRootIdentityForMode(allocator, cache, app, .executable_artifacts);
    defer paired.deinit(allocator);
    try std.testing.expect(paired.platform_root_publish_count == 0);
}

test "issue 11389 cached platform retains app-dependent exhaustiveness diagnostics" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {} { answer : [Left(I64), Right] }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\select : [Left(I64), Right] -> I64
        \\select = |value| match value {
        \\    Left(n) => n
        \\}
        \\value = select(answer)
        \\entry : {} -> I64
        \\entry = |_| value
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data =
        \\app [answer] { pf: platform "./platform.roc" }
        \\answer : [Left(I64), Right]
        \\answer = Left(42.I64)
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var unpaired = try compileAppRootIdentityForMode(allocator, cache, app, .none);
    defer unpaired.deinit(allocator);
    for (0..2) |_| {
        var paired = try compileAppRootIdentityExpecting(allocator, cache, app, .executable_artifacts, &.{}, &.{"Non Exhaustive Match"});
        defer paired.deinit(allocator);
        try std.testing.expect(paired.platform_root_publish_count == 0);
    }
}

fn writeRequirementSolutionFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_state_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [prog] { pf: platform "./.roc_state_platform/main.roc" }
        \\
        \\Model : { count : U64 }
        \\
        \\prog : { init : {} -> Model, tick : Model -> Model }
        \\prog = { init: |_| { count: 0 }, tick: |m| m }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_state_platform/main.roc",
        .data =
        \\platform ""
        \\    requires { [Model : model] for prog : { init : {} -> model, tick : model -> model } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\top = 41.I64
        \\
        \\entry : {} -> Model
        \\entry = |_| {
        \\    x = top + 1.I64
        \\    if x == 42.I64 {
        \\        (prog.init)({})
        \\    } else {
        \\        (prog.init)({})
        \\    }
        \\}
        ,
    });
}

test "app artifact records platform requirement solutions from checking" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeRequirementSolutionFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(!coord.hasUserErrors());

    const app_artifact = coord.appRootCheckedArtifact();
    const table = &app_artifact.platform_requirement_solutions;

    // One requirement (`prog`), a record of functions, so a const value.
    try std.testing.expectEqual(@as(usize, 1), table.solutions.items().len);
    const solution = table.solutions.items()[0];
    try std.testing.expectEqual(@as(u32, 0), solution.requires_idx);
    try std.testing.expectEqual(check.CheckedArtifact.PlatformRequiredValueKind.const_value, solution.value_kind);

    // The recorded export id resolves to the app's exported `prog` value—
    // the correspondence is id-keyed, and the ids must agree with the app's
    // own published top-level value table.
    const top_level = app_artifact.top_level_values.lookupByDef(solution.def) orelse return error.TestUnexpectedResult;
    try std.testing.expectEqual(solution.pattern, top_level.pattern);
    try std.testing.expectEqualStrings("prog", app_artifact.canonical_names.exportNameText(top_level.source_name));

    // The solved requirement type is the record the app provided.
    const solved_payload_kind = app_artifact.checked_types.payloadTag(solution.solved_root);
    try std.testing.expect(solved_payload_kind == .record);

    // Exactly one identity variable (the for-clause `model`), solved to the
    // app's `Model` alias.
    try std.testing.expectEqual(@as(u32, 1), solution.identity_len);
    const identity_root = table.identitySlice(solution)[0];
    const identity_payload = app_artifact.checked_types.payload(identity_root);
    try std.testing.expect(identity_payload == .alias);
    try std.testing.expectEqualStrings(
        "Model",
        app_artifact.canonical_names.typeNameText(identity_payload.alias.name),
    );
}

/// The checked nominal declarations one app declares for `type_name`: each
/// one's identity key, with the module component as content-identity bytes so
/// keys from different compilations compare.
const NominalDeclarationIdentity = struct {
    module_identity: [32]u8,
    source_decl: u32,
};

fn checkNominalIdentityFixture(
    allocator: Allocator,
    app_source: []const u8,
    type_name: []const u8,
    out: []NominalDeclarationIdentity,
) (CheckedModuleCacheRunError || std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError)!usize {
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_nominal_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "app/main.roc", .data = app_source });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_nominal_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : {} -> Try({}, {}) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\entry : {} -> Try({}, {})
        \\entry = |_| main!({})
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        try sharedBuiltinModules(),
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();

    try coord.start();
    try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(!coord.hasUserErrors());

    const app = coord.appRootCheckedArtifact();
    var count: usize = 0;
    for (app.checked_types.nominal_declarations.items()) |declaration| {
        const name = app.canonical_names.typeNameText(app.checked_types.nominalDeclarationName(declaration));
        if (!std.mem.eql(u8, name, type_name)) continue;
        out[count] = .{
            .module_identity = app.canonical_names.moduleIdentityBytes(declaration.nominal.module).*,
            .source_decl = declaration.nominal.source_decl,
        };
        count += 1;
    }
    return count;
}

test "nominal identity is the declaring module's content identity and statement, never the type name" {
    const allocator = std.testing.allocator;
    var color: [1]NominalDeclarationIdentity = undefined;
    var shade: [1]NominalDeclarationIdentity = undefined;

    // The same declaration, at the same position, under two names.
    try std.testing.expectEqual(@as(usize, 1), try checkNominalIdentityFixture(allocator,
        \\app [main!] { pf: platform "./.roc_nominal_platform/main.roc" }
        \\
        \\Color := [Red, Green]
        \\
        \\main! : {} -> Try({}, {})
        \\main! = |_| {
        \\    _color : Color
        \\    _color = Red
        \\    Ok({})
        \\}
    , "Color", &color));
    try std.testing.expectEqual(@as(usize, 1), try checkNominalIdentityFixture(allocator,
        \\app [main!] { pf: platform "./.roc_nominal_platform/main.roc" }
        \\
        \\Shade := [Red, Green]
        \\
        \\main! : {} -> Try({}, {})
        \\main! = |_| {
        \\    _color : Shade
        \\    _color = Red
        \\    Ok({})
        \\}
    , "Shade", &shade));

    // The rename changes identity only through the module's content identity;
    // the declaring statement is unchanged.
    try std.testing.expectEqual(color[0].source_decl, shade[0].source_decl);
    try std.testing.expect(!std.mem.eql(u8, &color[0].module_identity, &shade[0].module_identity));

    // Two block-local declarations sharing one name are distinct by statement.
    var locals: [2]NominalDeclarationIdentity = undefined;
    try std.testing.expectEqual(@as(usize, 2), try checkNominalIdentityFixture(allocator,
        \\app [main!] { pf: platform "./.roc_nominal_platform/main.roc" }
        \\
        \\main! : {} -> Try({}, {})
        \\main! = |_| {
        \\    _first = {
        \\        Local := [A]
        \\        _value : Local
        \\        _value = A
        \\        1
        \\    }
        \\    _second = {
        \\        Local := [B]
        \\        _value : Local
        \\        _value = B
        \\        2
        \\    }
        \\    Ok({})
        \\}
    , "Local", &locals));
    try std.testing.expect(std.mem.eql(u8, &locals[0].module_identity, &locals[1].module_identity));
    try std.testing.expect(locals[0].source_decl != locals[1].source_decl);
}

fn writeErroneousFunctionRequirementFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_error_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_error_platform/main.roc" }
        \\
        \\User := { id : U32, contact : [Email(Str)] }
        \\
        \\main! : {} -> Try({}, {})
        \\main! = {
        \\    user : User
        \\    user = { id: 10, contain: Email("user@example.com") }
        \\
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_error_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : {} -> Try({}, {}) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\entry : {} -> Try({}, {})
        \\entry = |_| main!({})
        ,
    });
}

test "erroneous function requirement publishes an explicit checked-error outcome" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeErroneousFunctionRequirementFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    const app_artifact = coord.appRootCheckedArtifact();
    try std.testing.expectEqual(@as(usize, 0), app_artifact.platform_requirement_solutions.solutions.items().len);
}

fn writeAliasBackingRequirementFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_state_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [prog] { pf: platform "./.roc_state_platform/main.roc" }
        \\
        \\Model : { pins : {} }
        \\
        \\prog : { init : {} -> Model, tick : Model -> Model }
        \\prog = { init: |_| { pins: {} }, tick: |m| m }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_state_platform/main.roc",
        .data =
        \\platform ""
        \\    requires { [Model : model] for prog : { init : {} -> model, tick : model -> model } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\top = 41.I64
        \\
        \\entry : {} -> Model
        \\entry = |_| {
        \\    x = top + 1.I64
        \\    if x == 42.I64 {
        \\        (prog.init)({})
        \\    } else {
        \\        (prog.init)({})
        \\    }
        \\}
        ,
    });
}

test "platform requirement relation specializes identity reached through app alias and backing" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeAliasBackingRequirementFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    // Finalization builds the platform/app relation from the app's recorded
    // requirement solutions and republishes the platform root; the requirement
    // identity is reached through the app-side `Model` alias and its backing
    // record, so this exercises the recorded-fact path end to end.
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    // On this cold build the platform root's check-time publication is deferred, so
    // finalization is the platform root's single publication.
    try std.testing.expectEqual(@as(u32, 1), coord.platform_root_publish_count);

    const platform_artifact = coord.executableRootCheckedArtifact();
    var platform_hoisted_constants: usize = 0;
    for (platform_artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind == .hoisted_constant) platform_hoisted_constants += 1;
    }
    try std.testing.expect(platform_hoisted_constants > 0);
    const relations = platform_artifact.platform_requirement_relations.relations.items();
    try std.testing.expectEqual(@as(usize, 1), relations.len);

    const relation = relations[0];
    const payload_kind = platform_artifact.checked_types.payloadTag(relation.requested_source_ty_payload);
    try std.testing.expect(payload_kind != .pending);
}

test "diagnostic-only mode publishes the platform root during checking" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeCacheKeyPurityFixture(&tmp_dir, "none_mode");
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "none_mode/app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(!coord.hasUserErrors());
    try std.testing.expectEqual(@as(u32, 1), coord.platform_root_publish_count);
    _ = coord.executableRootCheckedArtifact();
}

fn writeDeferredPlatformComptimeErrorFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_error_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_error_platform/main.roc" }
        \\
        \\main! = |_| Ok({})
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_error_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\answer = 1.I64 // 0.I64
        \\
        \\entry : List(Str) -> I64
        \\entry = |_| answer
        ,
    });
}

test "deferred platform publication retains compile-time diagnostics" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeDeferredPlatformComptimeErrorFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(coord.hasUserErrors());
    const platform_root = coord.findRootModule(.platform).?;
    try std.testing.expect(platform_root.mod.checkedArtifact() != null);
}

fn writeAliasByNameRequirementFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_state_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [prog] { pf: platform "./.roc_state_platform/main.roc" }
        \\
        \\Model : { count : U64 }
        \\
        \\prog : { init : {} -> Model, tick : Model -> Model }
        \\prog = { init: |_| { count: 0 }, tick: |m| m }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_state_platform/main.roc",
        .data =
        \\platform ""
        \\    requires { [Model : model] for prog : { init : {} -> Model, tick : Model -> Model } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\entry : {} -> Model
        \\entry = |_| (prog.init)({})
        ,
    });
}

test "issue 13113 requires signature rejects its own for-clause alias when checking an app" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeAliasByNameRequirementFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    var result = try compileAppFacts(allocator, null, app_path);
    defer result.deinit(allocator);
    try std.testing.expect(result.has_errors);
    try std.testing.expect(std.mem.find(u8, result.reports, "Undeclared Type") != null);
    try std.testing.expect(std.mem.find(u8, result.reports, "in the requirement that introduces it") != null);
}

test "issue 13138 platform aliases infer nested stores and ignore app type names across cached pairings" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Engine.roc", .data =
        \\Engine := {}.{
        \\    Program(st) : { initial : st, read : st -> I64 }
        \\}
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {
        \\        [Store : st] for main : Engine.Program(st),
        \\        update : Store -> Store,
        \\    }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\
        \\import Engine
        \\
        \\Handle : Box(Store)
        \\hold : Store -> Handle
        \\hold = |store| Box.box(store)
        \\release : Handle -> Store
        \\release = |handle| Box.unbox(handle)
        \\answer = (main.read)(release(hold(update(main.initial))))
        \\entry : {} -> I64
        \\entry = |_| answer
    });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);

    // No alias, an unrelated same-named alias, and an independently named
    // nominal type must all solve the same platform-local binder from values.
    const apps = [_][]const u8{
        \\app [main, update] { pf: platform "./platform.roc" }
        \\main = { initial: ({ count: 42.I64 }, ("nested", {})), read: |store| store.0.count }
        \\update = |store| store
        ,
        \\app [main, update, Store] { pf: platform "./platform.roc" }
        \\Store : Str
        \\main = { initial: ({ count: 42.I64 }, ("nested", {})), read: |store| store.0.count }
        \\update = |store| store
        ,
        \\app [main, update] { pf: platform "./platform.roc" }
        \\AppState := { count : I64 }
        \\make : {} -> AppState
        \\make = |_| { count: 42 }
        \\read : AppState -> I64
        \\read = |state| state.count
        \\main = { initial: make({}), read }
        \\update : AppState -> AppState
        \\update = |state| state
        ,
    };
    for (apps) |source| {
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = source });
        const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
        defer allocator.free(app);
        var uncached = try compileAppFacts(allocator, null, app);
        defer uncached.deinit(allocator);
        if (uncached.has_errors) std.debug.print("{s}\n", .{uncached.reports});
        try std.testing.expect(!uncached.has_errors);
        var cold = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "answer", .value = 42 }});
        defer cold.deinit(allocator);
        var warm = try compileAppRootIdentityWithConstants(allocator, cache, app, .executable_artifacts, &.{.{ .name = "answer", .value = 42 }});
        defer warm.deinit(allocator);
        try std.testing.expectEqualSlices(u8, cold.app_root_bytes, warm.app_root_bytes);
        try std.testing.expectEqualSlices(u8, cold.executable_root_bytes, warm.executable_root_bytes);
        try std.testing.expect(warm.platform_root_publish_count == 0);
    }
}

test "issue 13138 inferred platform alias rejects inconsistent sibling requirements" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data =
        \\platform ""
        \\    requires {
        \\        [Store : st] for initial : st,
        \\        update : Store -> Store,
        \\    }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_entry": entry }
        \\entry : {} -> Box(Store)
        \\entry = |_| Box.box(update(initial))
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data =
        \\app [initial, update] { pf: platform "./platform.roc" }
        \\initial = 42.I64
        \\update : Str -> Str
        \\update = |value| value
    });
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var result = try compileAppFacts(allocator, null, app);
    defer result.deinit(allocator);
    try std.testing.expect(result.has_errors);
    if (std.mem.find(u8, result.reports, "Type Mismatch") == null) std.debug.print("{s}\n", .{result.reports});
    try std.testing.expect(std.mem.find(u8, result.reports, "Type Mismatch") != null);
}

fn writeHostedDistinctnessFixture(tmp_dir: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_hosted_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_hosted_platform/main.roc" }
        \\
        \\import pf.EchoA
        \\import pf.EchoB
        \\
        \\main! = |_args| {
        \\    EchoA.line!("a")
        \\    EchoB.line!("b")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_hosted_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [EchoA, EchoB]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_a_line": EchoA.line!, "roc_echo_b_line": EchoB.line! }
        \\
        \\import EchoA
        \\import EchoB
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(_) => 1
        \\    }
        ,
    });
    // Two hosted modules whose declarations are identical up to the mandated
    // module/type name, bound to different platform-header symbols.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_hosted_platform/EchoA.roc",
        .data =
        \\EchoA := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_hosted_platform/EchoB.roc",
        .data =
        \\EchoB := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
}

test "hosted distinctness: identical hosted declarations bound to different platform symbols stay distinct" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeHostedDistinctnessFixture(&tmp_dir);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var cache_manager = CacheManager.init(allocator, .{
        .enabled = true,
        .cache_dir = cache_dir,
    }, roc_ctx);
    defer cache_manager.deinit();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    // Per design.md, hosted identities are the platform-header symbol strings
    // and declaration slots—never content hashes—so no deduplication or
    // merging step may collapse the two entries even though their declaring
    // modules are as content-identical as the language allows.
    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);

    var symbols = std.ArrayList([]const u8).empty;
    defer symbols.deinit(allocator);
    var proc_refs = std.ArrayList(canonical.ProcedureValueRef).empty;
    defer proc_refs.deinit(allocator);

    var seen_keys = std.ArrayList([32]u8).empty;
    defer seen_keys.deinit(allocator);

    const root_view = check.CheckedArtifact.importedView(root);
    const view_groups = [_][]const check.CheckedArtifact.ImportedModuleView{ &.{root_view}, imports, relations };
    for (view_groups) |views| {
        views: for (views) |view| {
            for (seen_keys.items) |seen| {
                if (std.mem.eql(u8, &seen, &view.key.bytes)) continue :views;
            }
            try seen_keys.append(allocator, view.key.bytes);
            for (view.hosted_procs.procs.items()) |proc| {
                try symbols.append(allocator, view.canonical_names.externalSymbolNameText(proc.external_symbol_name));
                try proc_refs.append(allocator, proc.proc);
            }
        }
    }

    // Both hosted procedures survive every merging pass as distinct
    // identities even though their declaring modules' member declarations
    // are identical.
    try std.testing.expectEqual(@as(usize, 2), symbols.items.len);
    try std.testing.expect(!canonical.procedureValueRefEql(proc_refs.items[0], proc_refs.items[1]));

    // And the checked platform table binds two distinct target artifacts to
    // two distinct linker symbols in header order.
    var binding_count: usize = 0;
    var first_target: ?check.CheckedArtifact.ModuleId = null;
    var first_symbol: ?[]const u8 = null;
    for (view_groups) |views| {
        for (views) |view| {
            if (view.module_identity.kind != .platform) continue;
            for (view.hosted_bindings.bindings.items()) |binding| {
                const symbol = view.canonical_names.externalSymbolNameText(binding.external_symbol_name);
                if (first_target) |target| {
                    try std.testing.expect(!std.mem.eql(u8, &target.bytes, &binding.target_checked_module.bytes));
                    try std.testing.expect(!std.mem.eql(u8, first_symbol.?, symbol));
                } else {
                    first_target = binding.target_checked_module;
                    first_symbol = symbol;
                }
                binding_count += 1;
            }
        }
    }
    try std.testing.expectEqual(@as(usize, 2), binding_count);
}

fn collectPatternExtractionRegionStats(
    root: *const check.CheckedArtifact.CheckedModuleArtifact,
    imports: []const check.CheckedArtifact.ImportedModuleView,
    relations: []const check.CheckedArtifact.ImportedModuleView,
) PatternExtractionRegionStatsError!PatternExtractionRegionStats {
    var hasher = base.Sha256.init(.{});
    var count: usize = 0;

    try hashPatternExtractionRegionsForView(&hasher, &count, check.CheckedArtifact.importedView(root));
    for (imports) |view| {
        try hashPatternExtractionRegionsForView(&hasher, &count, view);
    }
    for (relations) |view| {
        try hashPatternExtractionRegionsForView(&hasher, &count, view);
    }

    var digest: [32]u8 = undefined;
    hasher.final(&digest);
    return .{
        .count = count,
        .digest = digest,
    };
}

fn hashPatternExtractionRegionsForView(
    hasher: *base.Sha256,
    count: *usize,
    view: check.CheckedArtifact.ImportedModuleView,
) PatternExtractionRegionStatsError!void {
    for (view.compile_time_roots.roots.items()) |root| {
        const is_selected_root = switch (root.kind) {
            .hoisted_constant,
            .hoisted_validation,
            => true,
            .callable_binding => switch (root.source) {
                .hoisted => true,
                .def, .expr, .statement, .required_binding, .literal, .literal_argument => false,
            },
            .constant,
            .expect,
            .numeral_conversion,
            .quote_conversion,
            .interpolation_conversion,
            .literal_argument,
            .repl_expr,
            => false,
        };
        if (!is_selected_root) continue;
        const body = root.hoisted_body orelse continue;
        const extraction = switch (body) {
            .expr => continue,
            .pattern_extraction => |payload| payload,
            .pattern_validation, .pattern_error, .valueless_binding => continue,
        };
        count.* += 1;

        if (root.source_pattern == .none) return error.PatternExtractionMissingSourcePattern;
        if (root.source_pattern.get().? != extraction.result_pattern) return error.PatternExtractionSourcePatternMismatch;
        const root_pattern = root.pattern.get() orelse return error.PatternExtractionMissingCheckedPattern;
        if (root_pattern != extraction.result_pattern) return error.PatternExtractionRootPatternMismatch;
        if (root.rootExpr() != extraction.base_expr) return error.PatternExtractionRootExprWasNotBaseExpr;
        if (root.evaluatedExpr() != null) return error.PatternExtractionRootEvaluatedItsExpr;
        const parts = root.bodyParts();
        if (parts.expr != extraction.base_expr) return error.PatternExtractionBodyExprMismatch;
        if (parts.pattern != extraction.scrutinee_pattern) return error.PatternExtractionBodyPatternMismatch;

        const result_const = view.hoisted_constants.lookupByPattern(extraction.result_pattern);
        switch (root.kind) {
            .callable_binding => if (result_const != null) return error.PatternExtractionCallableResultWasHoistedConst,
            .hoisted_constant => {
                const entry = result_const orelse return error.PatternExtractionConstantResultWasNotHoisted;
                if (entry.root != root.id) return error.PatternExtractionConstantResultRootMismatch;
            },
            .hoisted_validation => return error.PatternExtractionValidationRootHadExtraction,
            .constant,
            .expect,
            .numeral_conversion,
            .quote_conversion,
            .interpolation_conversion,
            .literal_argument,
            .repl_expr,
            => unreachable, // is_selected_root skipped every root of these kinds
        }

        const store = &view.module_env.store;
        hasher.update(&view.key.bytes);
        hashU32IntoSha256(hasher, @backingInt(root.id));
        hashU32IntoSha256(hasher, @backingInt(root.rootExpr()));
        hashU32IntoSha256(hasher, @backingInt(extraction.base_expr));
        hashU32IntoSha256(hasher, @backingInt(extraction.scrutinee_pattern));
        hashU32IntoSha256(hasher, @backingInt(extraction.result_pattern));
        hashRegionIntoSha256(hasher, store.getExprRegion(extraction.base_expr));
        hashRegionIntoSha256(hasher, store.getPatternRegion(extraction.scrutinee_pattern));
        hashRegionIntoSha256(hasher, store.getPatternRegion(extraction.result_pattern));
    }
}

fn hashRegionIntoSha256(hasher: *base.Sha256, region: base.Region) void {
    hashU32IntoSha256(hasher, region.start.offset);
    hashU32IntoSha256(hasher, region.end.offset);
}

fn hashU32IntoSha256(hasher: *base.Sha256, value: u32) void {
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, value, .little);
    hasher.update(&bytes);
}

fn collectExhaustivenessSiteStats(
    root: *const check.CheckedArtifact.CheckedModuleArtifact,
    imports: []const check.CheckedArtifact.ImportedModuleView,
    relations: []const check.CheckedArtifact.ImportedModuleView,
) ExhaustivenessSiteStats {
    var hasher = base.Sha256.init(.{});
    var count: usize = 0;

    hashExhaustivenessSitesForView(&hasher, &count, check.CheckedArtifact.importedView(root));
    for (imports) |view| hashExhaustivenessSitesForView(&hasher, &count, view);
    for (relations) |view| hashExhaustivenessSitesForView(&hasher, &count, view);

    var digest: [32]u8 = undefined;
    hasher.final(&digest);
    return .{ .count = count, .digest = digest };
}

fn hashExhaustivenessSitesForView(
    hasher: *base.Sha256,
    count: *usize,
    view: check.CheckedArtifact.ImportedModuleView,
) void {
    for (view.exhaustiveness_sites.sites.items()) |site| {
        count.* += 1;
        hasher.update(&view.key.bytes);
        hashU32IntoSha256(hasher, @backingInt(site.id));
        hashU32IntoSha256(hasher, switch (site.kind) {
            .match => 0,
            .destructure => 1,
        });
        hashRegionIntoSha256(hasher, site.region);
        hashOptionalU32IntoSha256(hasher, if (site.checked_expr.get()) |expr| @backingInt(expr) else null);
        hashOptionalU32IntoSha256(hasher, if (site.checked_pattern.get()) |pattern| @backingInt(pattern) else null);
        hashExhaustivenessOwnerIntoSha256(hasher, site.owner);
        hashExhaustivenessPolicyIntoSha256(hasher, view.exhaustiveness_sites, site.policy);
    }
}

fn hashOptionalU32IntoSha256(hasher: *base.Sha256, value: ?u32) void {
    if (value) |payload| {
        hashU32IntoSha256(hasher, 1);
        hashU32IntoSha256(hasher, payload);
    } else {
        hashU32IntoSha256(hasher, 0);
    }
}

fn hashExhaustivenessOwnerIntoSha256(
    hasher: *base.Sha256,
    owner: ?check.CheckedArtifact.CheckedExhaustivenessSiteOwner,
) void {
    if (owner) |payload| switch (payload) {
        .procedure_template => |template| {
            hashU32IntoSha256(hasher, 1);
            hasher.update(&template.artifact.bytes);
            hashU32IntoSha256(hasher, @backingInt(template.proc_base));
            hashU32IntoSha256(hasher, @backingInt(template.template));
        },
        .root => |root| {
            hashU32IntoSha256(hasher, 2);
            hashU32IntoSha256(hasher, @backingInt(root));
        },
    } else {
        hashU32IntoSha256(hasher, 0);
    }
}

fn hashExhaustivenessPolicyIntoSha256(
    hasher: *base.Sha256,
    sites: *const check.CheckedArtifact.CheckedExhaustivenessSiteTable,
    policy: check.CheckedArtifact.ExhaustivenessResolutionPolicy,
) void {
    switch (policy) {
        .compile_time_replaced_by_roots => |span| {
            const roots = sites.replacingRoots(span);
            hashU32IntoSha256(hasher, 0);
            hashU32IntoSha256(hasher, @intCast(roots.len));
            for (roots) |root| hashU32IntoSha256(hasher, @backingInt(root));
        },
        .compile_time_only => hashU32IntoSha256(hasher, 1),
        .runtime_reachable => hashU32IntoSha256(hasher, 2),
        .not_pending => hashU32IntoSha256(hasher, 3),
    }
}

fn countHoistedConstants(
    root: *const check.CheckedArtifact.CheckedModuleArtifact,
    imports: []const check.CheckedArtifact.ImportedModuleView,
    relations: []const check.CheckedArtifact.ImportedModuleView,
) usize {
    var count = root.hoisted_constants.entries.items().len;
    for (imports) |view| count += view.hoisted_constants.entries.items().len;
    for (relations) |view| count += view.hoisted_constants.entries.items().len;
    return count;
}

fn countHoistedValidations(
    root: *const check.CheckedArtifact.CheckedModuleArtifact,
    imports: []const check.CheckedArtifact.ImportedModuleView,
    relations: []const check.CheckedArtifact.ImportedModuleView,
) usize {
    var count: usize = 0;
    const root_view = check.CheckedArtifact.importedView(root);
    for (root_view.compile_time_roots.roots.items()) |entry| {
        if (entry.kind == .hoisted_validation) count += 1;
    }
    for (imports) |view| {
        for (view.compile_time_roots.roots.items()) |entry| {
            if (entry.kind == .hoisted_validation) count += 1;
        }
    }
    for (relations) |view| {
        for (view.compile_time_roots.roots.items()) |entry| {
            if (entry.kind == .hoisted_validation) count += 1;
        }
    }
    return count;
}

/// Test-only access to published cache payloads.
fn testCachePaths(allocator: Allocator, root: []const u8, scope: []const u8, family: @import("artifact_store.zig").Family) @import("artifact_store.zig").Error![][]u8 {
    var store = try @import("artifact_store.zig").Store.init(allocator, std.testing.io, root);
    defer store.deinit();
    const directory = try store.groupPath(allocator, CacheManager.identity(family, @splat(0), scope));
    defer allocator.free(directory);
    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    const entries = filesystem.listDirTop(directory, allocator) catch |err| switch (err) {
        error.FileNotFound => return allocator.alloc([]u8, 0),
        error.OutOfMemory => return error.OutOfMemory,
        else => return error.IoFailure,
    };
    defer {
        for (entries) |entry| allocator.free(entry.path);
        allocator.free(entries);
    }
    var paths: std.ArrayList([]u8) = .empty;
    errdefer {
        for (paths.items) |path| allocator.free(path);
        paths.deinit(allocator);
    }
    for (entries) |entry| {
        if (entry.kind != .file or !std.mem.endsWith(u8, entry.path, ".data")) continue;
        try paths.ensureUnusedCapacity(allocator, 1);
        paths.appendAssumeCapacity(try allocator.dupe(u8, entry.path));
    }
    return paths.toOwnedSlice(allocator);
}

fn overwriteFilesUnderDir(allocator: Allocator, root: []const u8, scope: []const u8, family: @import("artifact_store.zig").Family, contents: []const u8) OverwriteFilesUnderDirError!usize {
    const paths = try testCachePaths(allocator, root, scope, family);
    defer {
        for (paths) |path| allocator.free(path);
        allocator.free(paths);
    }
    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    for (paths) |path| try filesystem.writeFile(path, contents);
    return paths.len;
}

/// Drop the last byte, leaving header lengths that no longer describe the body.
fn truncateFilesUnderDir(allocator: Allocator, root: []const u8, scope: []const u8, family: @import("artifact_store.zig").Family) CorruptCheckedModuleCacheError!usize {
    const paths = try testCachePaths(allocator, root, scope, family);
    defer {
        for (paths) |path| allocator.free(path);
        allocator.free(paths);
    }
    var truncated: usize = 0;
    const filesystem = CoreCtx.os(allocator, allocator, std.testing.io);
    for (paths) |path| {
        const contents = try filesystem.readFile(path, allocator);
        defer allocator.free(contents);
        if (contents.len == 0) continue;
        try filesystem.writeFile(path, contents[0 .. contents.len - 1]);
        truncated += 1;
    }
    return truncated;
}

test "Coordinator checked cache key requires checked direct imports" {
    const allocator = std.testing.allocator;

    var env = try ModuleEnv.init(allocator, "import Host\n");
    defer env.deinit();
    try env.initCIRFields("W4");

    const import_idx = try env.imports.getOrPut(allocator, &env.common, "Host");
    env.imports.setResolvedModule(import_idx, 1);

    try std.testing.expect(!Coordinator.resolvedDirectImportsHaveCheckedOutput(&env, &.{}));

    const checked_imports = [_]check.CheckedArtifact.PublishImportArtifact{.{
        .module_idx = 1,
        .key = .{},
        .view = undefined,
    }};
    try std.testing.expect(Coordinator.resolvedDirectImportsHaveCheckedOutput(&env, &checked_imports));

    env.imports.clearResolvedModules();
    try std.testing.expect(Coordinator.resolvedDirectImportsHaveCheckedOutput(&env, &.{}));
}

test "Coordinator checked module cache hits on second compile" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_dir);

    const first = try compileAppWithCheckedModuleCache(allocator, cache_dir, "test/str/app_message.roc");
    try std.testing.expectEqual(@as(u32, 0), first.build.cache_hits);
    try std.testing.expect(first.build.modules_compiled > 0);
    try std.testing.expect(first.cache.stores > 0);
    try std.testing.expectEqual(@as(u64, 0), first.cache.store_failures);

    const second = try compileAppWithCheckedModuleCache(allocator, cache_dir, "test/str/app_message.roc");
    try std.testing.expect(second.build.cache_hits > 0);
    try std.testing.expect(second.build.modules_compiled < first.build.modules_compiled);
    try std.testing.expect(second.cache.hits > 0);
}

const file_import_app_root_source =
    \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
    \\
    \\import "message.txt" as message : Str
    \\
    \\main! = |_args| {
    \\    _ = message
    \\    Ok({})
    \\}
;

const string_literal_app_root_source =
    \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
    \\
    \\message : Str
    \\message = "hello from an imported file"
    \\
    \\main! = |_args| {
    \\    _ = message
    \\    Ok({})
    \\}
;

test "Coordinator checked module cache hits a module that imports a file" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "file_import_cache");
    const file_import_cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "file_import_cache", allocator);
    defer allocator.free(file_import_cache_dir);
    try tmp_dir.dir.createDirPath(std.testing.io, "literal_cache");
    const literal_cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "literal_cache", allocator);
    defer allocator.free(literal_cache_dir);

    try writeFileImportFixture(&tmp_dir, "file_import", file_import_app_root_source);
    const file_import_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "file_import/app/main.roc", allocator);
    defer allocator.free(file_import_app);

    try writeFileImportFixture(&tmp_dir, "literal", string_literal_app_root_source);
    const literal_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "literal/app/main.roc", allocator);
    defer allocator.free(literal_app);

    const file_import_first = try compileAppWithCheckedModuleCache(allocator, file_import_cache_dir, file_import_app);
    try std.testing.expectEqual(@as(u32, 0), file_import_first.build.cache_hits);
    try std.testing.expect(file_import_first.build.modules_compiled > 0);
    try std.testing.expect(file_import_first.cache.stores > 0);
    try std.testing.expectEqual(@as(u64, 0), file_import_first.cache.store_failures);

    const literal_first = try compileAppWithCheckedModuleCache(allocator, literal_cache_dir, literal_app);
    try std.testing.expectEqual(file_import_first.build.modules_compiled, literal_first.build.modules_compiled);

    // The canonicalize task reads a module's file imports, so its
    // source-input identity is complete when the checked cache is probed. A
    // file import therefore costs exactly the cache hits an ordinary string
    // literal in the same position does.
    const file_import_second = try compileAppWithCheckedModuleCache(allocator, file_import_cache_dir, file_import_app);
    const literal_second = try compileAppWithCheckedModuleCache(allocator, literal_cache_dir, literal_app);
    try std.testing.expect(file_import_second.build.cache_hits > 0);
    // The file import is read on a canonicalized-cache hit too, so the module's
    // source-input identity is complete before the checked cache is probed.
    try std.testing.expect(file_import_second.build.canonicalized_cache_hits > 0);
    try std.testing.expectEqual(literal_second.build.cache_hits, file_import_second.build.cache_hits);
    try std.testing.expectEqual(literal_second.build.modules_compiled, file_import_second.build.modules_compiled);
    try std.testing.expect(file_import_second.build.modules_compiled < file_import_first.build.modules_compiled);
}

test "Coordinator checked module cache restores imported alias Try error on hit" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeIssue9883Fixture(&tmp_dir, "issue_9883");
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "issue_9883/app/main.roc", allocator);
    defer allocator.free(app_path);

    const first = try compileAppWithCheckedModuleCache(allocator, cache_dir, app_path);
    try std.testing.expectEqual(@as(u32, 0), first.build.cache_hits);
    try std.testing.expect(first.cache.stores > 0);

    const second = try compileAppWithCheckedModuleCache(allocator, cache_dir, app_path);
    try std.testing.expect(second.build.cache_hits > 0);
    try std.testing.expect(second.build.modules_compiled < first.build.modules_compiled);
    try std.testing.expect(second.cache.hits > 0);
}

test "Coordinator checked module cache preserves hoisted roots on hit" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try tmp_dir.dir.createDirPath(std.testing.io, "app/.roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\top = 40.I64
        \\
        \\message_result : Try(Str, Str)
        \\message_result = Ok("done")
        \\
        \\message = match message_result {
        \\    Ok(value) => value
        \\}
        \\
        \\ops : { scale : I64 -> I64, other : I64 }
        \\ops = { scale: |x| x + 2.I64, other: 0 }
        \\{ scale, .. } = ops
        \\
        \\main! = |args| {
        \\    pair = (top, 2.I64)
        \\    (left, right) = pair
        \\    Ok(tag_value) = Ok(45.I64)
        \\    _ = scale(left + right) + tag_value + List.len(args).to_i64_wrap()
        \\    Ok(_) = (0xFF.U32).to_u8_try()
        \\    Echo.line!(message)
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "app/.roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "app/main.roc", allocator);
    defer allocator.free(app_path);

    const first = try compileAppWithCheckedModuleCache(allocator, cache_dir, app_path);
    try std.testing.expect(first.hoisted_constants >= 2);
    try std.testing.expect(first.hoisted_validations > 0);
    try std.testing.expect(first.pattern_extraction_regions.count >= 4);
    try std.testing.expect(first.exhaustiveness_sites.count > 0);

    const second = try compileAppWithCheckedModuleCache(allocator, cache_dir, app_path);
    try std.testing.expect(second.cache.hits > 0);
    try std.testing.expectEqual(first.hoisted_constants, second.hoisted_constants);
    try std.testing.expectEqual(first.hoisted_validations, second.hoisted_validations);
    try std.testing.expectEqual(first.pattern_extraction_regions.count, second.pattern_extraction_regions.count);
    try std.testing.expectEqualSlices(
        u8,
        &first.pattern_extraction_regions.digest,
        &second.pattern_extraction_regions.digest,
    );
    try std.testing.expectEqual(first.exhaustiveness_sites.count, second.exhaustiveness_sites.count);
    try std.testing.expectEqualSlices(
        u8,
        &first.exhaustiveness_sites.digest,
        &second.exhaustiveness_sites.digest,
    );
}

test "Coordinator corrupt checked module cache entries compile from source" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(cache_dir);

    const first = try compileAppWithCheckedModuleCache(allocator, cache_dir, "test/str/app_message.roc");
    try std.testing.expect(first.cache.stores > 0);

    const config = CacheConfig{ .cache_dir = cache_dir };
    const checked_module_cache_dir = try config.getCheckedArtifactCacheDir(allocator);
    defer allocator.free(checked_module_cache_dir);
    const overwritten = try overwriteFilesUnderDir(allocator, cache_dir, checked_module_cache_dir, .checked, "not a checked module cache entry");
    try std.testing.expect(overwritten > 0);

    const second = try compileAppWithCheckedModuleCache(allocator, cache_dir, "test/str/app_message.roc");
    try std.testing.expectEqual(@as(u32, 0), second.build.cache_hits);
    try std.testing.expect(second.build.modules_compiled > 0);
    try std.testing.expect(second.cache.invalidations > 0);
}

/// Write a two-module app whose root imports `Helper`, so a test can change one
/// module's source and watch the other module's canonicalized entry survive.
fn writeImporterFixture(
    tmp_dir: *std.testing.TmpDir,
    sub_dir: []const u8,
    helper_source: []const u8,
) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Writer.Error)!void {
    var path_buf: [256]u8 = undefined;
    var writer = std.Io.Writer.fixed(&path_buf);
    try writer.print("{s}/app/.roc_echo_platform", .{sub_dir});
    try tmp_dir.dir.createDirPath(std.testing.io, writer.buffered());

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "app/main.roc", .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\import Helper
        \\
        \\main! = |args| {
        \\    Echo.line!(Helper.message)
        \\    Ok({})
        \\}
        },
        .{ .rel = "app/Helper.roc", .data = helper_source },
        .{ .rel = "app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        var rel_buf: [256]u8 = undefined;
        var rel_writer = std.Io.Writer.fixed(&rel_buf);
        try rel_writer.print("{s}/{s}", .{ sub_dir, file.rel });
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = rel_writer.buffered(), .data = file.data });
    }
}

const helper_module_source =
    \\Helper := {}.{
    \\    message : Str
    \\    message = "from helper"
    \\}
;

/// Write an app that calls `Hooks.hooks`, a function `Hooks` declares without
/// importing `Lib` and whose result is a record literal, either at
/// `Lib.Options` (a nominal whose backing the record matches, so the call's
/// copy of the result lifts) or at the record's own type.
fn writeLiftedConstFixture(
    tmp_dir: *std.testing.TmpDir,
    sub_dir: []const u8,
    read: enum { lifted, unlifted },
    lib_source: []const u8,
) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Writer.Error)!void {
    var path_buf: [256]u8 = undefined;
    var writer = std.Io.Writer.fixed(&path_buf);
    try writer.print("{s}/app/.roc_echo_platform", .{sub_dir});
    try tmp_dir.dir.createDirPath(std.testing.io, writer.buffered());

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "app/main.roc", .data = switch (read) {
            .lifted =>
            \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
            \\
            \\import pf.Echo
            \\import Lib
            \\import Hooks
            \\
            \\main! = |_args| {
            \\    Echo.line!(Lib.buffer(Hooks.hooks({})).to_str())
            \\    Ok({})
            \\}
            ,
            .unlifted =>
            \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
            \\
            \\import pf.Echo
            \\import Lib
            \\import Hooks
            \\
            \\main! = |_args| {
            \\    Echo.line!(Lib.buffer({ size: Hooks.hooks({}).size }).to_str())
            \\    Ok({})
            \\}
            ,
        } },
        .{ .rel = "app/Hooks.roc", .data =
        \\Hooks := [].{
        \\    hooks = |_| { size: 1.U64 }
        \\}
        },
        .{ .rel = "app/Lib.roc", .data = lib_source },
        .{ .rel = "app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        var rel_buf: [256]u8 = undefined;
        var rel_writer = std.Io.Writer.fixed(&rel_buf);
        try rel_writer.print("{s}/{s}", .{ sub_dir, file.rel });
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = rel_writer.buffered(), .data = file.data });
    }
}

const lifted_const_lib_source =
    \\Lib := [].{
    \\    Options := { size : U64 ?? 1 }
    \\
    \\    buffer : Options -> U64
    \\    buffer = |options| options.size
    \\}
;

/// Read bytes using the checked-entry storage key recorded by the producer,
/// not the artifact's semantic identity.
fn readCheckedModuleCacheEntry(allocator: Allocator, cache_dir: []const u8, key: [32]u8) (CorruptCheckedModuleCacheError || CacheDirError)!?[]u8 {
    const io = std.testing.io;
    const config = CacheConfig{ .cache_dir = cache_dir };
    const entries_dir = try config.getCheckedArtifactCacheDir(allocator);
    defer allocator.free(entries_dir);
    var store = try @import("artifact_store.zig").Store.init(allocator, io, cache_dir);
    defer store.deinit();
    return store.read(allocator, CacheManager.identity(.checked, key, entries_dir));
}

test "issue 12059: a checked module's cache entry does not depend on how an importer reads its constants" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "lifted_cache");
    try tmp_dir.dir.createDirPath(std.testing.io, "unlifted_cache");
    const lifted_cache = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "lifted_cache", allocator);
    defer allocator.free(lifted_cache);
    const unlifted_cache = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "unlifted_cache", allocator);
    defer allocator.free(unlifted_cache);

    try writeLiftedConstFixture(&tmp_dir, "lifted", .lifted, lifted_const_lib_source);
    try writeLiftedConstFixture(&tmp_dir, "unlifted", .unlifted, lifted_const_lib_source);
    const lifted_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "lifted/app/main.roc", allocator);
    defer allocator.free(lifted_app);
    const unlifted_app = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "unlifted/app/main.roc", allocator);
    defer allocator.free(unlifted_app);

    var lifted = try compileAppFacts(allocator, lifted_cache, lifted_app);
    defer lifted.deinit(allocator);
    try std.testing.expectEqualStrings("", lifted.reports);
    var unlifted = try compileAppFacts(allocator, unlifted_cache, unlifted_app);
    defer unlifted.deinit(allocator);
    try std.testing.expectEqualStrings("", unlifted.reports);

    // Every module the two apps share, `Hooks` and `Lib` among them, has one
    // key in both builds, and its entry holds the same bytes whichever app
    // was compiled: only the app module itself differs.
    var shared_entries: usize = 0;
    for (lifted.checking) |facts| {
        const artifact_key = facts.artifact_key orelse continue;
        const peer = for (unlifted.checking) |other| {
            if (other.artifact_key) |other_key| {
                if (std.mem.eql(u8, &artifact_key, &other_key)) break other;
            }
        } else continue;
        // Storage is indexed by the typing input, not the published artifact's
        // identity. Shared artifacts must still have identical input keys and
        // bytes regardless of the importing app.
        try std.testing.expectEqual(facts.storage_key, peer.storage_key);
        const key = facts.storage_key orelse continue;
        const from_lifted = (try readCheckedModuleCacheEntry(allocator, lifted_cache, key)) orelse continue;
        defer allocator.free(from_lifted);
        const from_unlifted = (try readCheckedModuleCacheEntry(allocator, unlifted_cache, peer.storage_key orelse return error.TestUnexpectedResult)) orelse return error.TestUnexpectedResult;
        defer allocator.free(from_unlifted);
        try std.testing.expectEqualSlices(u8, from_unlifted, from_lifted);
        shared_entries += 1;
    }
    try std.testing.expect(shared_entries >= 2);
}

test "issue 12059: an app reading an imported constant at a defaulted nominal type recompiles after that nominal's module changes" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeLiftedConstFixture(&tmp_dir, "edit", .lifted, lifted_const_lib_source);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "edit/app/main.roc", allocator);
    defer allocator.free(app_path);

    var first = try compileAppFacts(allocator, cache_dir, app_path);
    defer first.deinit(allocator);
    try std.testing.expectEqualStrings("", first.reports);

    // Only `Lib` changes, which gives its defaulted field a new default
    // identity. `Hooks` does not import `Lib`, so its entry is reused.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "edit/app/Lib.roc",
        .data = lifted_const_lib_source ++ "\n# an edit\n",
    });

    var second = try compileAppFacts(allocator, cache_dir, app_path);
    defer second.deinit(allocator);
    try std.testing.expectEqualStrings("", second.reports);
    try std.testing.expect(second.build.cache_hits > 0);
    try std.testing.expect(second.build.cache_misses > 0);
}

/// Count the entry files one cache directory holds.
fn countCacheEntries(allocator: Allocator, root: []const u8, scope: []const u8, family: @import("artifact_store.zig").Family) @import("artifact_store.zig").Error!usize {
    const paths = try testCachePaths(allocator, root, scope, family);
    defer {
        for (paths) |path| allocator.free(path);
        allocator.free(paths);
    }
    return paths.len;
}

test "canonicalized module cache hits every module on a second compile and produces identical output" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeImporterFixture(&tmp_dir, "warm", helper_module_source);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "warm/app/main.roc", allocator);
    defer allocator.free(app_path);

    var first = try compileAppFacts(allocator, cache_dir, app_path);
    defer first.deinit(allocator);
    try std.testing.expect(first.reports.len > 0);
    try std.testing.expectEqual(@as(u32, 0), first.build.canonicalized_cache_hits);
    try std.testing.expect(first.build.canonicalized_cache_misses > 0);
    try std.testing.expect(first.cache.canonicalized_stores > 0);
    try std.testing.expectEqual(@as(u64, 0), first.cache.canonicalized_store_failures);
    try std.testing.expectEqual(first.cache.canonicalized_stores, first.build.canonicalized_cache_stores);

    var second = try compileAppFacts(allocator, cache_dir, app_path);
    defer second.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), second.build.canonicalized_cache_stores);

    // Every module the first build canonicalized is loaded from the cache the
    // second time, and nothing is canonicalized again.
    try std.testing.expectEqual(first.build.canonicalized_cache_misses, second.build.canonicalized_cache_hits);
    try std.testing.expectEqual(@as(u32, 0), second.build.canonicalized_cache_misses);
    try std.testing.expectEqual(@as(u64, 0), second.cache.canonicalized_misses);

    // The build's checked output is what a canonicalized hit must not change.
    try std.testing.expectEqualStrings(first.reports, second.reports);
    try std.testing.expectEqual(first.artifact_keys.len, second.artifact_keys.len);
    for (first.artifact_keys, second.artifact_keys) |a, b| {
        try std.testing.expectEqualSlices(u8, &a, &b);
    }
}

test "canonicalized module cache entry survives a change to an imported module" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeImporterFixture(&tmp_dir, "imports", helper_module_source);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "imports/app/main.roc", allocator);
    defer allocator.free(app_path);

    var first = try compileAppFacts(allocator, cache_dir, app_path);
    defer first.deinit(allocator);
    try std.testing.expect(first.build.canonicalized_cache_misses > 1);

    // Only the imported module's source changes.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "imports/app/Helper.roc",
        .data =
        \\Helper := {}.{
        \\    message : Str
        \\    message = "from a changed helper"
        \\}
        ,
    });

    var second = try compileAppFacts(allocator, cache_dir, app_path);
    defer second.deinit(allocator);

    // Exactly one module is canonicalized again: the one whose source changed.
    // Canonicalization reads no import, so every other module still hits its
    // entry, the importer included.
    try std.testing.expectEqual(@as(u32, 1), second.build.canonicalized_cache_misses);
    try std.testing.expectEqual(first.build.canonicalized_cache_misses - 1, second.build.canonicalized_cache_hits);

    // The changed module's checked entry misses, and so does its importer's,
    // because a checked key folds in its imports' checked keys.
    try std.testing.expect(second.build.cache_misses > 0);
}

test "typing reuse work counters distinguish checking from republication" {
    if (comptime is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeFileImportFixture(&tmp_dir, "typing_work",
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import Middle
        \\main! = |_args| { _ = Middle.read({})
        \\    Ok({}) }
    );
    const history =
        \\Trail(place) : { back : List(place), forward : List(place) }
        \\History := [].{
        \\    Trail(place) : Trail(place)
        \\    empty : () -> Trail(place)
        \\    empty = || { back: [], forward: [] }
        \\    back : Trail(place), place -> [None, Some({ history : Trail(place), place : place })]
        \\    back = |history, current| match history.back.last() {
        \\        Ok(place) => Some({ history: { back: history.back.drop_last(1), forward: history.forward.append(current) }, place })
        \\        Err(_) => None
        \\    }
        \\}
        \\
    ;
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "typing_work/app/History.roc",
        .data = history ++ "expect History.back(History.empty(), 1.I64) == None\n",
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "typing_work/app/Caller.roc",
        .data =
        \\import History
        \\Caller := [].{ read : {} -> Bool
        \\    read = |_| saved }
        \\saved = History.back(History.empty(), 1.I64) == None
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "typing_work/app/Middle.roc",
        .data =
        \\import Caller
        \\Middle := [].{ read : {} -> Bool
        \\    read = |arg| Caller.read(arg) }
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "typing_work/app/main.roc", allocator);
    defer allocator.free(app_path);
    var cold = try compileAppFacts(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expectEqualStrings("", cold.reports);
    try std.testing.expectEqual(cold.build.modules_compiled, cold.checking_work.fresh_checks);
    try std.testing.expectEqual(cold.checking_work.fresh_checks, cold.checking_work.publications);
    try std.testing.expectEqual(@as(u64, 0), cold.checking_work.typing_hits);

    var warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    try expectFullCheckedWorkHits(&warm);

    // Only a test literal changes; the import-facing polymorphic types do not.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "typing_work/app/History.roc",
        .data = history ++ "expect History.back(History.empty(), 2.I64) == None\n",
    });
    var edited = try compileAppFacts(allocator, cache_dir, app_path);
    defer edited.deinit(allocator);
    try std.testing.expectEqualStrings("", edited.reports);
    const work = edited.checking_work;
    try std.testing.expectEqual(@as(u64, 1), work.fresh_checks);
    try std.testing.expect(work.typing_hits >= 2);
    try std.testing.expectEqual(work.fresh_checks + work.typing_hits, work.publications);
    for ([_][]const u8{ "History", "Caller", "Middle" }) |name| {
        const before = for (cold.checking) |facts| {
            if (std.mem.eql(u8, facts.name, name)) break facts;
        } else return error.TestUnexpectedResult;
        const after = for (edited.checking) |facts| {
            if (std.mem.eql(u8, facts.name, name)) break facts;
        } else return error.TestUnexpectedResult;
        try std.testing.expectEqualSlices(u8, &before.checking_digest.?, &after.checking_digest.?);
        try std.testing.expectEqual(@as(u64, 1), after.work.publications);
        if (std.mem.eql(u8, name, "History")) {
            try std.testing.expectEqual(@as(u32, 1), after.inference_runs);
            try std.testing.expectEqual(@as(u64, 1), after.work.fresh_checks);
        } else {
            try std.testing.expectEqual(@as(u32, 0), after.inference_runs);
            try std.testing.expectEqual(@as(u32, 0), after.interfaces_built);
            try std.testing.expectEqual(@as(u64, 0), after.work.fresh_checks);
            try std.testing.expectEqual(@as(u64, 0), after.work.fresh_check_ns);
            try std.testing.expectEqual(@as(u64, 1), after.work.typing_hits);
        }
    }
    try std.testing.expectEqual(cold.artifact_keys.len, edited.artifact_keys.len);
    var keys_changed = false;
    for (cold.artifact_keys, edited.artifact_keys) |before, after| {
        if (!std.mem.eql(u8, &before, &after)) keys_changed = true;
    }
    try std.testing.expect(keys_changed);
    var fresh = try compileAppFacts(allocator, null, app_path);
    defer fresh.deinit(allocator);
    try std.testing.expectEqualStrings(fresh.reports, edited.reports);
    try std.testing.expectEqualSlices([32]u8, fresh.artifact_keys, edited.artifact_keys);
    try std.testing.expectEqualSlices([32]u8, fresh.artifact_digests, edited.artifact_digests);

    var edited_warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer edited_warm.deinit(allocator);
    try expectFullCheckedWorkHits(&edited_warm);
    try std.testing.expectEqualSlices([32]u8, edited.artifact_keys, edited_warm.artifact_keys);
}

fn expectFullCheckedWorkHits(facts: *const CompiledBuildFacts) error{TestExpectedEqual}!void {
    try std.testing.expectEqualStrings("", facts.reports);
    const work = facts.checking_work;
    try std.testing.expectEqual(@as(u64, 0), work.fresh_checks);
    try std.testing.expectEqual(@as(u64, 0), work.typing_hits);
    try std.testing.expectEqual(@as(u64, 0), work.publications);
    try std.testing.expectEqual(@as(u64, 0), work.fresh_check_ns);
    try std.testing.expectEqual(@as(u64, 0), work.publication_ns);
    try std.testing.expectEqual(facts.build.modules_total, work.artifact_hits);
}

test "checked cache dependency edits preserve fresh-build results" {
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    const a_source =
        \\A := {}.{
        \\    value : {} -> I64
        \\    value = |_| 7
        \\}
        \\
    ;
    try writeFileImportFixture(&tmp_dir, "checking_dependency",
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import C
        \\
        \\main! = |_args| {
        \\    _ = C.value({})
        \\    Ok({})
        \\}
    );
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "checking_dependency/app/A.roc",
        .data = a_source ++ "\nexpect A.value({}) == 7\n",
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "checking_dependency/app/B.roc",
        .data =
        \\import A
        \\
        \\B := {}.{
        \\    value : {} -> I64
        \\    value = |arg| A.value(arg)
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "checking_dependency/app/C.roc",
        .data =
        \\import B
        \\
        \\C := {}.{
        \\    value : {} -> I64
        \\    value = |arg| B.value(arg)
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "checking_dependency/app/main.roc", allocator);
    defer allocator.free(app_path);

    var cold = try compileAppFacts(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expectEqualStrings("", cold.reports);
    try std.testing.expectEqual(@as(u32, 0), cold.build.cache_hits);

    var concurrent = try compileAppFactsWithWorkers(allocator, null, app_path, null, 4, .error_free);
    defer concurrent.deinit(allocator);
    try std.testing.expectEqualStrings(cold.reports, concurrent.reports);
    try std.testing.expectEqualSlices([32]u8, cold.artifact_digests, concurrent.artifact_digests);

    var warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    try std.testing.expectEqualStrings("", warm.reports);
    try std.testing.expectEqual(@as(u32, 0), warm.build.modules_compiled);
    try std.testing.expectEqual(cold.build.modules_compiled, warm.build.cache_hits);

    const config = CacheConfig{ .cache_dir = cache_dir };
    const checked_dir = try config.getCheckedArtifactCacheDir(allocator);
    defer allocator.free(checked_dir);
    const before_paths = try testCachePaths(allocator, cache_dir, checked_dir, .checked);
    defer {
        for (before_paths) |path| allocator.free(path);
        allocator.free(before_paths);
    }

    // Only A's test changes. All source-level callable signatures and the
    // code B and C call are identical. The full implementation keys must
    // nevertheless change throughout this chain.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "checking_dependency/app/A.roc",
        .data = a_source ++ "\nexpect A.value({}) != 8\n",
    });
    var edited = try compileAppFacts(allocator, cache_dir, app_path);
    defer edited.deinit(allocator);
    try std.testing.expectEqualStrings("", edited.reports);
    try std.testing.expectEqual(@as(u32, 1), edited.build.canonicalized_cache_misses);

    // A cache hit must still publish current implementation identities.
    // Compare with an independent uncached build before checking work counts.
    var uncached = try compileAppFacts(allocator, null, app_path);
    defer uncached.deinit(allocator);
    try std.testing.expectEqualStrings(uncached.reports, edited.reports);
    try std.testing.expectEqualSlices([32]u8, uncached.artifact_keys, edited.artifact_keys);
    var changed_keys: usize = 0;
    for (edited.artifact_keys) |key| {
        const unchanged = for (cold.artifact_keys) |previous| {
            if (std.mem.eql(u8, &key, &previous)) break true;
        } else false;
        if (!unchanged) changed_keys += 1;
    }
    try std.testing.expect(changed_keys >= 4); // A, B, C, and the app.

    // Full identities change throughout the chain, but unchanged checking
    // interfaces let B, C and the app reuse their solved source from the same
    // combined files. Only A runs inference again.
    try std.testing.expectEqual(@as(u32, 1), edited.build.modules_compiled);
    try std.testing.expectEqual(warm.build.cache_hits - 1, edited.build.cache_hits);
    try std.testing.expectEqualSlices([32]u8, uncached.artifact_digests, edited.artifact_digests);
    const after_paths = try testCachePaths(allocator, cache_dir, checked_dir, .checked);
    defer {
        for (after_paths) |path| allocator.free(path);
        allocator.free(after_paths);
    }
    // A gets its new source-keyed entry. B/C/app replace their existing
    // combined entry instead of adding a second environment or a side file.
    try std.testing.expectEqual(before_paths.len + 1, after_paths.len);

    // Same-signature implementations, a revert, an unused-argument warning,
    // and moved source locations must all agree with an independent build.
    // Byte equality covers current checked bodies, evaluated constants,
    // relations, and source/debug origins, not just the module keys.
    const implementations = [_]struct { source: []const u8 }{
        .{ .source = "A := {}.{ value : {} -> I64\n value = |_| 8\n}\nexpect A.value({}) == 8\n" },
        .{ .source = "A := {}.{ value : {} -> I64\n value = |_| 9\n}\nexpect A.value({}) == 9\n" },
        .{ .source = a_source ++ "\nexpect A.value({}) == 7\n" },
        .{ .source = "A := {}.{ value : {} -> I64\n value = |unused| 8\n}\nexpect A.value({}) == 8\n" },
        .{ .source = "\n\nA := {}.{ value : {} -> I64\n value = |_| 8\n}\nexpect A.value({}) == 8\n" },
    };
    for (implementations) |edit| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "checking_dependency/app/A.roc", .data = edit.source });
        var cached = try compileAppFacts(allocator, cache_dir, app_path);
        defer cached.deinit(allocator);
        var fresh = try compileAppFacts(allocator, null, app_path);
        defer fresh.deinit(allocator);
        try std.testing.expectEqualStrings(fresh.reports, cached.reports);
        try std.testing.expectEqualSlices([32]u8, fresh.artifact_keys, cached.artifact_keys);
        try std.testing.expectEqualSlices([32]u8, fresh.artifact_digests, cached.artifact_digests);
    }
    // A platform source edit also invalidates its importing app.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "checking_dependency/app/.roc_echo_platform/main.roc",
        .data = echo_platform_root_source ++ "\nexpect True\n",
    });
    var platform_edit = try compileAppFacts(allocator, cache_dir, app_path);
    defer platform_edit.deinit(allocator);
    var platform_fresh = try compileAppFacts(allocator, null, app_path);
    defer platform_fresh.deinit(allocator);
    try std.testing.expectEqualStrings(platform_fresh.reports, platform_edit.reports);
    try std.testing.expectEqualSlices([32]u8, platform_fresh.artifact_digests, platform_edit.artifact_digests);
    try std.testing.expectEqual(@as(u32, 1), platform_edit.build.modules_compiled);

    // A changed result type, changed nominal representation, and a dependency
    // error change checking inputs. Inference must run in affected importers.
    const interfaces = [_][]const u8{
        "A := {}.{ value : {} -> Str\n value = |_| \"changed\"\n}\n",
        "A := { hidden : U64 }.{ value : {} -> I64\n value = |_| 7\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| 7\n extra = |arg| arg\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| 7\n encoder_for : _\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| 7\n step : a -> a where [a.bump : a -> a]\n step = |arg| arg.bump()\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| 7\n step : a -> a where [a.next : a -> a]\n step = |arg| arg.next()\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| \"wrong\"\n}\n",
    };
    for (interfaces) |source| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "checking_dependency/app/A.roc", .data = source });
        var cached = try compileAppFacts(allocator, cache_dir, app_path);
        defer cached.deinit(allocator);
        var fresh = try compileAppFacts(allocator, null, app_path);
        defer fresh.deinit(allocator);
        try std.testing.expectEqualStrings(fresh.reports, cached.reports);
        try std.testing.expectEqualSlices([32]u8, fresh.artifact_keys, cached.artifact_keys);
        try std.testing.expectEqualSlices([32]u8, fresh.artifact_digests, cached.artifact_digests);
        try std.testing.expect(cached.build.modules_compiled > 1);
    }
}

test "checked cache dependency edits preserve diagnostics and computed values" {
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeFileImportFixture(&tmp_dir, "inference_outcomes",
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import C
        \\main! = |_args| { _ = C.value({})
        \\    Ok({}) }
    );
    const a_sources = [_][]const u8{
        "A := {}.{ value : {} -> I64\n value = |_| 7\n}\n",
        "expect True\nA := {}.{ value : {} -> I64\n value = |_| { local = 8\n local }\n}\n",
        "\n\nexpect 1 == 1\nA := {}.{ value : {} -> I64\n value = |_| 9\n}\n",
        "A := {}.{ value : {} -> I64\n value = |_| 7\n}\n",
    };
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "inference_outcomes/app/C.roc",
        .data = "import B\nC := {}.{ value : {} -> I64\n value = |arg| B.value(arg)\n carry = |item| B.id(item)\n}\n",
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "inference_outcomes/app/main.roc", allocator);
    defer allocator.free(app_path);
    const outcomes = [_]struct { source: []const u8, reports: bool }{
        .{ .source = "import A\nB := {}.{ value : {} -> I64\n value = |arg| A.value(arg)\n id : A -> A\n id = |item| item\n}\n", .reports = false },
        .{ .source = "import A\nB := {}.{ value : {} -> I64\n value = |unused| A.value({})\n tag : {} -> [Ok, ..]\n tag = |_| Ok\n id : A -> A\n id = |item| item\n}\n", .reports = true },
        .{ .source = "import A\nB := {}.{ value : {} -> I64\n value = |arg| A.value(arg)\n bad : I64\n bad = \"wrong\"\n id : A -> A\n id = |item| item\n}\n", .reports = true },
        .{ .source = "import A\nB := {}.{ value : {} -> I64\n value = |arg| A.value(arg)\n bad : A\n bad = \"changed error\"\n id : A -> A\n id = |item| item\n}\n", .reports = true },
        .{ .source = "import A\nB := {}.{ value : {} -> I64\n value = |arg| A.value(arg)\n id : A -> A\n id = |item| item\n}\n", .reports = false },
    };
    for (outcomes) |outcome| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "inference_outcomes/app/B.roc", .data = outcome.source });
        for (a_sources) |a_source| {
            try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "inference_outcomes/app/A.roc", .data = a_source });
            var cached = try compileAppFacts(allocator, cache_dir, app_path);
            defer cached.deinit(allocator);
            var fresh = try compileAppFacts(allocator, null, app_path);
            defer fresh.deinit(allocator);
            try std.testing.expectEqual(outcome.reports, cached.reports.len != 0);
            try std.testing.expectEqualStrings(fresh.reports, cached.reports);
            try std.testing.expectEqual(fresh.failed_modules, cached.failed_modules);
            try std.testing.expectEqual(fresh.has_errors, cached.has_errors);
            try std.testing.expectEqualSlices([32]u8, fresh.artifact_keys, cached.artifact_keys);
            try std.testing.expectEqualSlices([32]u8, fresh.artifact_digests, cached.artifact_digests);
        }
    }

    // Dependency reports come from current source. Shift a warning's
    // snippet and then remove it.
    const dependency_reports = [_][]const u8{
        "A := {}.{ value : {} -> I64\n value = |unused| 7\n}\n",
        "\n\nexpect True\nA := {}.{ value : {} -> I64\n value = |unused| 7\n}\n",
        a_sources[0],
    };
    for (dependency_reports, 0..) |source, index| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "inference_outcomes/app/A.roc", .data = source });
        var cached = try compileAppFacts(allocator, cache_dir, app_path);
        defer cached.deinit(allocator);
        var fresh = try compileAppFacts(allocator, null, app_path);
        defer fresh.deinit(allocator);
        try std.testing.expectEqual(index < 2, cached.reports.len != 0);
        try std.testing.expectEqualStrings(fresh.reports, cached.reports);
        try std.testing.expectEqual(fresh.has_errors, cached.has_errors);
    }

    // Cached compilation must observe current dependency bodies when
    // evaluating a demanded compile-time constant.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "inference_outcomes/app/main.roc",
        .data = "app [main!] { pf: platform \"./.roc_echo_platform/main.roc\" }\nimport C\nimport pf.Echo\nmessage = if C.value({}) == 7 \"ok\" else crash \"current implementation\"\nmain! = |_args| { Echo.line!(message)\n Ok({}) }\n",
    });
    for (a_sources, 0..) |a_source, edit| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "inference_outcomes/app/A.roc", .data = a_source });
        var cached = try compileAppFacts(allocator, cache_dir, app_path);
        defer cached.deinit(allocator);
        var fresh = try compileAppFacts(allocator, null, app_path);
        defer fresh.deinit(allocator);
        try std.testing.expectEqualStrings(fresh.reports, cached.reports);
        try std.testing.expectEqual(edit == 1 or edit == 2, cached.has_errors);
        try std.testing.expectEqual(fresh.has_errors, cached.has_errors);
    }
}

test "canonicalized module cache shares one entry between identical modules in different packages" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    // Two packages in one workspace, each holding a byte-identical `Shared.roc`.
    try tmp_dir.dir.createDirPath(std.testing.io, "shared/app/.roc_echo_platform");
    try tmp_dir.dir.createDirPath(std.testing.io, "shared/pkg_a");
    try tmp_dir.dir.createDirPath(std.testing.io, "shared/pkg_b");

    const shared_module =
        \\Shared := [].{
        \\    result : Try(I64, Str)
        \\    result = Ok(7)
        \\    value : I64
        \\    value = match result {
        \\        Ok(n) => n
        \\    }
        \\    numbers : List(I64)
        \\    numbers = [value, value + 1]
        \\    expect numbers == [7, 8]
        \\}
    ;

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "shared/app/main.roc", .data =
        \\app [main!] {
        \\    pf: platform "./.roc_echo_platform/main.roc",
        \\    a: "../pkg_a/main.roc",
        \\    b: "../pkg_b/main.roc",
        \\}
        \\
        \\import pf.Echo
        \\import a.Shared
        \\import b.Shared as BShared
        \\
        \\main! = |_args| {
        \\    _ = Shared.value + BShared.value
        \\    Echo.line!("ok")
        \\    Ok({})
        \\}
        },
        .{ .rel = "shared/pkg_a/main.roc", .data = "package [Shared] {}\n" },
        .{ .rel = "shared/pkg_a/Shared.roc", .data = shared_module },
        // Distinct bytes so the two packages are distinct packages; their
        // `Shared.roc` modules stay byte-identical, which is what this pins.
        .{ .rel = "shared/pkg_b/main.roc", .data = "package [Shared] {} # second package\n" },
        .{ .rel = "shared/pkg_b/Shared.roc", .data = shared_module },
        .{ .rel = "shared/app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "shared/app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = file.rel, .data = file.data });
    }

    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "shared/app/main.roc", allocator);
    defer allocator.free(app_path);

    var first = try compileAppFacts(allocator, cache_dir, app_path);
    defer first.deinit(allocator);
    try std.testing.expectEqualStrings("", first.reports);
    try std.testing.expect(first.build.canonicalized_cache_misses > 1);

    const config = CacheConfig{ .cache_dir = cache_dir };
    const canonicalized_dir = try config.getCanonicalizedModuleCacheDir(allocator);
    defer allocator.free(canonicalized_dir);

    // The two byte-identical `Shared.roc` modules canonicalize to one entry:
    // the cache holds exactly one fewer entry than the build canonicalized
    // modules, because nothing about a module's package, path, or importers
    // reaches its key.
    const entry_count = try countCacheEntries(allocator, cache_dir, canonicalized_dir, .canonicalized);
    try std.testing.expectEqual(first.build.canonicalized_cache_misses - 1, @as(u32, @intCast(entry_count)));

    // Both of them load that one entry on the next build.
    var second = try compileAppFacts(allocator, cache_dir, app_path);
    defer second.deinit(allocator);
    try std.testing.expectEqual(first.build.canonicalized_cache_misses, second.build.canonicalized_cache_hits);
    try std.testing.expectEqual(@as(u32, 0), second.build.canonicalized_cache_misses);
    try std.testing.expectEqual(entry_count, try countCacheEntries(allocator, cache_dir, canonicalized_dir, .canonicalized));
    try std.testing.expectEqualStrings(first.reports, second.reports);
}

/// Compile an app and require every module to carry the package-qualified
/// name of the package it was discovered in.
fn expectModulesQualifiedByOwningPackage(
    allocator: Allocator,
    cache_dir: []const u8,
    app_path: []const u8,
) CheckedModuleCacheRunError!void {
    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    var cache_manager = CacheManager.init(allocator, .{
        .enabled = true,
        .cache_dir = cache_dir,
    }, roc_ctx);
    defer cache_manager.deinit();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        try sharedBuiltinModules(),
        compiler_identity.compiler_compatibility_id,
        &cache_manager,
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);

    var pkg_it = coord.packages.iterator();
    while (pkg_it.next()) |pkg_entry| {
        const pkg = pkg_entry.value_ptr.*;
        for (pkg.modules.items) |*mod| {
            const env = mod.moduleEnv() orelse continue;
            const expected = try std.fmt.allocPrint(arena, "{s}.{s}", .{ pkg.name, mod.name });
            const actual = env.qualifiedModuleName();
            if (!std.mem.eql(u8, expected, actual)) {
                std.debug.print("module qualified as '{s}', expected '{s}'\n", .{ actual, expected });
                return error.TestUnexpectedResult;
            }
        }
    }
}

// repro for https://github.com/roc-lang/roc/issues/12032
test "checked module cache hit keeps each package's qualified name for identical modules in different packages" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    // Two packages in one workspace, each holding a byte-identical `Util.roc`,
    // so both modules share one checked-module cache key.
    try tmp_dir.dir.createDirPath(std.testing.io, "ws/app/.roc_echo_platform");
    try tmp_dir.dir.createDirPath(std.testing.io, "ws/pkg_a");
    try tmp_dir.dir.createDirPath(std.testing.io, "ws/pkg_b");

    const util_module =
        \\Util := [].{
        \\    greet : Str -> Str
        \\    greet = |s| "hi ${s}"
        \\}
    ;

    const files = [_]struct { rel: []const u8, data: []const u8 }{
        .{ .rel = "ws/app/main.roc", .data =
        \\app [main!] {
        \\    pf: platform "./.roc_echo_platform/main.roc",
        \\    a: "../pkg_a/main.roc",
        \\    b: "../pkg_b/main.roc",
        \\}
        \\
        \\import pf.Echo
        \\import a.Util
        \\import b.Util as BUtil
        \\
        \\main! = |_args| {
        \\    Echo.line!(Util.greet(BUtil.greet("x")))
        \\    Ok({})
        \\}
        },
        .{ .rel = "ws/pkg_a/main.roc", .data = "package [Util] {}\n" },
        .{ .rel = "ws/pkg_a/Util.roc", .data = util_module },
        .{ .rel = "ws/pkg_b/main.roc", .data = "package [Util] {}\n" },
        .{ .rel = "ws/pkg_b/Util.roc", .data = util_module },
        .{ .rel = "ws/app/.roc_echo_platform/main.roc", .data = echo_platform_root_source },
        .{ .rel = "ws/app/.roc_echo_platform/Echo.roc", .data = echo_platform_echo_source },
    };
    for (files) |file| {
        try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = file.rel, .data = file.data });
    }

    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "ws/app/main.roc", allocator);
    defer allocator.free(app_path);

    // Cold: both `Util` modules are checked from source.
    try expectModulesQualifiedByOwningPackage(allocator, cache_dir, app_path);
    // Warm: both `Util` modules load the same checked entry, and each must
    // still be named by the package it belongs to.
    try expectModulesQualifiedByOwningPackage(allocator, cache_dir, app_path);
}

test "source version pins use current human version with canonicalized and checked cache hits" {
    const allocator = std.testing.allocator;
    const pinned = "nightly-2026-10-05-abcdef0";
    const changed = "nightly-2026-10-06-fedcba0";
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeImporterFixture(&tmp_dir, "pins",
        \\Helper := [].{
        \\    message : Str
        \\    message = "from helper"
        \\}
    );
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "pins/app/main.roc",
        .data =
        \\app [main!] {
        \\    pf: platform "./.roc_echo_platform/main.roc",
        \\    roc: "nightly-2026-10-05-abcdef0",
        \\}
        \\import pf.Echo
        \\import Helper
        \\main! = |_args| {
        \\    Echo.line!(Helper.message)
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "pins/app/main.roc", allocator);
    defer allocator.free(app_path);

    var cold = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, pinned);
    defer cold.deinit(allocator);
    try std.testing.expect(std.mem.find(u8, cold.reports, "Roc Version Mismatch") == null);
    try std.testing.expect(cold.cache.stores > 0);
    var warm = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, pinned);
    defer warm.deinit(allocator);
    try std.testing.expectEqual(cold.build.canonicalized_cache_misses, warm.build.canonicalized_cache_hits);
    try std.testing.expect(warm.build.cache_hits > 0);
    try std.testing.expectEqualStrings(cold.reports, warm.reports);

    // Only the pinned root acquires a different validation input. Its old
    // canonicalized and checked entries must not hide the current warning.
    var changed_cold = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, changed);
    defer changed_cold.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), changed_cold.build.canonicalized_cache_misses);
    try std.testing.expectEqual(cold.build.canonicalized_cache_misses - 1, changed_cold.build.canonicalized_cache_hits);
    try std.testing.expect(std.mem.find(u8, changed_cold.reports, "Roc Version Mismatch") != null);
    try std.testing.expect(std.mem.find(u8, changed_cold.reports, changed) != null);
    try std.testing.expect(changed_cold.build.modules_compiled > 0);
    try std.testing.expectEqual(cold.artifact_keys.len, changed_cold.artifact_keys.len);
    for (cold.artifact_keys, changed_cold.artifact_keys) |a, b| {
        try std.testing.expectEqualSlices(u8, &a, &b);
    }
    var changed_warm = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, changed);
    defer changed_warm.deinit(allocator);
    try std.testing.expectEqual(cold.build.canonicalized_cache_misses, changed_warm.build.canonicalized_cache_hits);
    try std.testing.expectEqualStrings(changed_cold.reports, changed_warm.reports);
    var changed_uncached = try compileAppFactsWithPinVersion(allocator, null, app_path, changed);
    defer changed_uncached.deinit(allocator);
    try std.testing.expectEqualStrings(changed_uncached.reports, changed_warm.reports);

    // Local development versions deliberately skip pin warnings. A HEAD-only
    // display change remains the same declared validation input.
    var local = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, "debug-abcdef0");
    defer local.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 1), local.build.canonicalized_cache_misses);
    try std.testing.expect(std.mem.find(u8, local.reports, "Roc Version Mismatch") == null);
    var local_head_change = try compileAppFactsWithPinVersion(allocator, cache_dir, app_path, "debug-fedcba0");
    defer local_head_change.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), local_head_change.build.canonicalized_cache_misses);
    try std.testing.expectEqual(cold.build.canonicalized_cache_misses, local_head_change.build.canonicalized_cache_hits);
    try std.testing.expectEqualStrings(local.reports, local_head_change.reports);
}

test "canonicalized module cache produces the same build as a disabled cache" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeImporterFixture(&tmp_dir, "nocache", helper_module_source);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "nocache/app/main.roc", allocator);
    defer allocator.free(app_path);

    var cold = try compileAppFacts(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expect(cold.reports.len > 0);
    var warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    try std.testing.expect(warm.build.canonicalized_cache_hits > 0);

    var uncached = try compileAppFacts(allocator, null, app_path);
    defer uncached.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), uncached.build.canonicalized_cache_hits);
    try std.testing.expectEqual(@as(u32, 0), uncached.build.cache_hits);

    // Byte-identical reports and byte-identical checked artifact keys: cache
    // state is not a semantic switch.
    try std.testing.expectEqualStrings(uncached.reports, cold.reports);
    try std.testing.expectEqualStrings(uncached.reports, warm.reports);
    try std.testing.expectEqual(uncached.artifact_keys.len, warm.artifact_keys.len);
    for (uncached.artifact_keys, warm.artifact_keys) |a, b| {
        try std.testing.expectEqualSlices(u8, &a, &b);
    }
}

test "Coordinator corrupt canonicalized module cache entries compile from source" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    try writeImporterFixture(&tmp_dir, "corrupt", helper_module_source);
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "corrupt/app/main.roc", allocator);
    defer allocator.free(app_path);

    var first = try compileAppFacts(allocator, cache_dir, app_path);
    defer first.deinit(allocator);
    try std.testing.expect(first.cache.canonicalized_stores > 0);

    const config = CacheConfig{ .cache_dir = cache_dir };
    const canonicalized_dir = try config.getCanonicalizedModuleCacheDir(allocator);
    defer allocator.free(canonicalized_dir);

    // A body that is not a canonicalized entry at all.
    const overwritten = try overwriteFilesUnderDir(allocator, cache_dir, canonicalized_dir, .canonicalized, "not a canonicalized module cache entry");
    try std.testing.expect(overwritten > 0);

    var second = try compileAppFacts(allocator, cache_dir, app_path);
    defer second.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), second.build.canonicalized_cache_hits);
    try std.testing.expect(second.build.canonicalized_cache_misses > 0);
    try std.testing.expectEqualStrings(first.reports, second.reports);

    // The store overwrote the corrupt entries, so the next build hits again.
    var third = try compileAppFacts(allocator, cache_dir, app_path);
    defer third.deinit(allocator);
    try std.testing.expectEqual(second.build.canonicalized_cache_misses, third.build.canonicalized_cache_hits);
    try std.testing.expectEqualStrings(first.reports, third.reports);

    // A truncated body is rejected the same way.
    const truncated = try truncateFilesUnderDir(allocator, cache_dir, canonicalized_dir, .canonicalized);
    try std.testing.expect(truncated > 0);

    var fourth = try compileAppFacts(allocator, cache_dir, app_path);
    defer fourth.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), fourth.build.canonicalized_cache_hits);
    try std.testing.expectEqualStrings(first.reports, fourth.reports);
}

test "canonicalized module cache reproduces parse-error reports on a hit" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);

    // `Helper.roc` holds a construct the parser reports on.
    try writeImporterFixture(&tmp_dir, "parse_error",
        \\Helper := {}.{
        \\    message : Str ->
        \\    message = "from helper"
        \\}
    );
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "parse_error/app/main.roc", allocator);
    defer allocator.free(app_path);

    var cold = try compileAppFacts(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expect(cold.reports.len > 0);

    var warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    try std.testing.expect(warm.build.canonicalized_cache_hits > 0);

    var uncached = try compileAppFacts(allocator, null, app_path);
    defer uncached.deinit(allocator);

    // A hit reproduces the tokenizer and parser reports byte for byte, source
    // snippets and all, from the entry's recorded diagnostics.
    try std.testing.expectEqualStrings(cold.reports, warm.reports);
    try std.testing.expectEqualStrings(cold.reports, uncached.reports);
}

/// Compile `helper_source` as the `Helper` module an app imports, cold, warm
/// and with no cache, and require the warm build to hit the checked cache for
/// every module and to report exactly what the cold and uncached builds do.
fn expectWarmCheckedHitReproducesReports(
    sub_dir: []const u8,
    helper_source: []const u8,
    expected_title: []const u8,
    has_errors: bool,
) (CheckedModuleCacheRunError || std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || std.Io.Writer.Error || error{TestExpectedEqual})!void {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeImporterFixture(&tmp_dir, sub_dir, helper_source);
    var path_buf: [256]u8 = undefined;
    var path_writer = std.Io.Writer.fixed(&path_buf);
    try path_writer.print("{s}/app/main.roc", .{sub_dir});
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, path_writer.buffered(), allocator);
    defer allocator.free(app_path);

    var cold = try compileAppFactsFinishingWithErrors(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    try std.testing.expect(std.mem.find(u8, cold.reports, expected_title) != null);
    try std.testing.expectEqual(has_errors, cold.has_errors);

    var warm = try compileAppFactsFinishingWithErrors(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    // Every module, the one that reported and the app that imports it, is
    // loaded from its checked entry rather than checked again.
    try std.testing.expectEqual(@as(u32, 0), warm.build.modules_compiled);
    try std.testing.expectEqual(@as(u64, 0), warm.cache.misses);
    try std.testing.expectEqual(@as(u64, 0), warm.checking_work.typing_hits);
    for (warm.checking) |facts| {
        try std.testing.expectEqual(@as(u32, 0), facts.inference_runs);
        try std.testing.expectEqual(@as(u64, 0), facts.work.typing_hits);
    }

    var uncached = try compileAppFactsFinishingWithErrors(allocator, null, app_path);
    defer uncached.deinit(allocator);

    // Each module's reports, in order, byte for byte.
    try std.testing.expectEqualStrings(cold.reports, warm.reports);
    try std.testing.expectEqualStrings(cold.reports, uncached.reports);
    try std.testing.expectEqual(cold.has_errors, warm.has_errors);
    try std.testing.expectEqualSlices([32]u8, cold.artifact_keys, warm.artifact_keys);

    // Cache identity excludes source placement, but report filenames must
    // come from the current workspace rather than the cached producer.
    try writeImporterFixture(&tmp_dir, "relocated", helper_source);
    const relocated_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "relocated/app/main.roc", allocator);
    defer allocator.free(relocated_path);
    var relocated = try compileAppFactsFinishingWithErrors(allocator, cache_dir, relocated_path);
    defer relocated.deinit(allocator);
    var relocated_uncached = try compileAppFactsFinishingWithErrors(allocator, null, relocated_path);
    defer relocated_uncached.deinit(allocator);
    try std.testing.expectEqual(@as(u32, 0), relocated.build.modules_compiled);
    try std.testing.expectEqual(@as(u64, 0), relocated.cache.misses);
    try std.testing.expectEqualStrings(relocated_uncached.reports, relocated.reports);
    try std.testing.expectEqual(has_errors, relocated.has_errors);
    try std.testing.expectEqualSlices([32]u8, cold.artifact_keys, relocated.artifact_keys);
}

test "checked module cache hit reproduces a checking warning" {
    try expectWarmCheckedHitReproducesReports("checking_warning",
        \\Helper := {}.{
        \\    func = |x, y| {
        \\        add_x = |a| a.plus(x)
        \\        add_y = |b| b.plus(y)
        \\        add_x(5).plus(add_y(5))
        \\    }
        \\
        \\    message : Str
        \\    message = "from helper"
        \\}
    , "Literal Defaulted", false);
}

test "checked module cache hit reproduces a type error and its importer's reports" {
    // The app prints `Helper.message`, the value checking rejected, so the
    // importer's own checking and evaluation read code with a type error.
    try expectWarmCheckedHitReproducesReports("type_error",
        \\Helper := {}.{
        \\    message : Str
        \\    message = Str.concat("from ", 42)
        \\}
    , "Type Mismatch", true);
}

test "checked module cache hit reproduces a compile-time evaluation failure" {
    try expectWarmCheckedHitReproducesReports("evaluation_crash",
        \\Helper := {}.{
        \\    message : Str
        \\    message = {
        \\        crash "the helper message is unavailable"
        \\    }
        \\}
    , "the helper message is unavailable", true);
}

test "checked module cache hit preserves checking and evaluation report order" {
    try expectWarmCheckedHitReproducesReports("ordered_reports",
        \\Helper := {}.{
        \\    bad : Str
        \\    bad = Str.concat("bad ", 42)
        \\    message : Str
        \\    message = {
        \\        crash "failure after checking"
        \\    }
        \\}
    , "failure after checking", true);
}

test "Coordinator basic initialization" {
    const allocator = std.testing.allocator;

    // Create minimal builtin modules mock
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined, // builtin_modules - not used in this test
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    try std.testing.expect(coord.total_remaining == 0);
    try std.testing.expect(coord.task_channel.isEmpty());
    try std.testing.expect(coord.isComplete());
}

test "Coordinator package creation" {
    const allocator = std.testing.allocator;
    const app_identity = package_identity.synthetic_app_identity;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Create a package
    const pkg = try coord.ensurePackage(app_identity, "/test/app");
    try std.testing.expectEqualStrings(app_identity, pkg.name);
    try std.testing.expectEqualStrings("/test/app", pkg.root_dir);

    // Verify package is stored
    const retrieved = coord.packages.get(app_identity);
    try std.testing.expect(retrieved != null);
    try std.testing.expectEqualStrings(app_identity, retrieved.?.name);
}

test "Coordinator source read digests the normalized source and, for watch mode, the raw file bytes" {
    const testing = std.testing;
    const allocator = testing.allocator;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const tmp_root = try tmp.dir.realPathFileAlloc(testing.io, ".", allocator);
    defer allocator.free(tmp_root);

    const source = "main = 1\r\n";
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "main.roc", .data = source });

    const main_path = try std.fs.path.join(allocator, &.{ tmp_root, "main.roc" });
    defer allocator.free(main_path);

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.setWatchInputTracking(true);

    const read = try coord.readModuleSourceForParse(main_path, allocator);
    defer allocator.free(read.source);

    try testing.expectEqualStrings("main = 1\n", read.source);
    var expected_source_digest: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash("main = 1\n", &expected_source_digest, .{});
    try testing.expectEqualSlices(u8, &expected_source_digest, &read.digest.bytes);

    var expected_file_digest: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash(source, &expected_file_digest, .{});
    switch (read.file_state orelse return error.ExpectedWatchInputState) {
        .hash => |hash| try testing.expectEqualSlices(u8, &expected_file_digest, &hash),
        .missing, .unreadable => try testing.expect(false),
    }

    // Outside watch mode only the normalized source is digested.
    coord.setWatchInputTracking(false);
    const untracked = try coord.readModuleSourceForParse(main_path, allocator);
    defer allocator.free(untracked.source);
    try testing.expectEqualSlices(u8, &expected_source_digest, &untracked.digest.bytes);
    try testing.expect(untracked.file_state == null);
}

test "Coordinator module creation" {
    const allocator = std.testing.allocator;
    const app_identity = package_identity.synthetic_app_identity;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Create package and module
    const pkg = try coord.ensurePackage(app_identity, "/test/app");
    const module_id = try pkg.ensureModule(allocator, "Main", "/test/app/Main.roc");

    try std.testing.expectEqual(@as(ModuleId, 0), module_id);

    const mod = pkg.getModule(module_id);
    try std.testing.expect(mod != null);
    try std.testing.expectEqualStrings("Main", mod.?.name);
    try std.testing.expectEqualStrings("/test/app/Main.roc", mod.?.path);
    try std.testing.expect(mod.?.phase == .Parse);
}

test "Coordinator task queue" {
    const allocator = std.testing.allocator;
    const app_identity = package_identity.synthetic_app_identity;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Create package and module
    const pkg = try coord.ensurePackage(app_identity, "/test/app");
    _ = try pkg.ensureModule(allocator, "Main", "/test/app/Main.roc");

    // Enqueue a task directly
    try coord.enqueueTask(.{
        .parse = .{
            .package_name = app_identity,
            .module_id = 0,
            .module_name = "Main",
            .path = "/test/app/Main.roc",
            .source_dir = "/test/app",
            .package_root = "/test/app",
            .depth = 0,
            .module_role = .user,
            .validation = .checking,
            .expect_diagrams = .effectful,
            .derived_needs_recording = .unrecorded,
            .is_entry_module = false,
        },
    });

    try std.testing.expectEqual(@as(usize, 1), coord.task_channel.len());

    // Receive the task
    const task = coord.task_channel.tryRecv();
    try std.testing.expect(task != null);
    try std.testing.expect(task.? == .parse);
    try std.testing.expectEqualStrings(app_identity, task.?.parse.package_name);
}

test "Coordinator isComplete logic" {
    const allocator = std.testing.allocator;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Initially complete (nothing to do)
    try std.testing.expect(coord.isComplete());

    // Add a remaining module
    coord.total_remaining = 1;
    try std.testing.expect(!coord.isComplete());

    // Clear remaining but add task
    coord.total_remaining = 0;
    try coord.enqueueTask(.{
        .parse = .{
            .package_name = "test",
            .module_id = 0,
            .module_name = "Test",
            .path = "/test.roc",
            .source_dir = "/",
            .package_root = "/",
            .depth = 0,
            .module_role = .user,
            .validation = .checking,
            .expect_diagrams = .effectful,
            .derived_needs_recording = .unrecorded,
            .is_entry_module = false,
        },
    });
    try std.testing.expect(!coord.isComplete());

    // Clear task but add inflight
    if (coord.task_channel.tryRecv()) |_| {} else {}
    coord.inflight.store(1, .release);
    try std.testing.expect(!coord.isComplete());

    // All clear - should be complete
    coord.inflight.store(0, .release);
    try std.testing.expect(coord.isComplete());
}

test "Coordinator isComplete with multi_threaded max_threads=0 (inline execution)" {
    // max_threads == 0 with multi_threaded mode should fall back to inline
    // execution (no workers). Inflight must NOT be incremented by enqueueTask
    // in this configuration, otherwise isComplete() would never return true.
    const allocator = std.testing.allocator;

    var coord = try Coordinator.init(
        allocator,
        .multi_threaded,
        0, // auto—but <= 1, so no workers spawned
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    try std.testing.expect(coord.isComplete());

    // Enqueue a task—inflight must stay 0 since there are no workers
    try coord.enqueueTask(.{
        .parse = .{
            .package_name = "test",
            .module_id = 0,
            .module_name = "Test",
            .path = "/test.roc",
            .source_dir = "/",
            .package_root = "/",
            .depth = 0,
            .module_role = .user,
            .validation = .checking,
            .expect_diagrams = .effectful,
            .derived_needs_recording = .unrecorded,
            .is_entry_module = false,
        },
    });
    try std.testing.expectEqual(@as(usize, 0), coord.inflight.load(.monotonic));

    // Drain the task—should be complete again
    if (coord.task_channel.tryRecv()) |_| {} else {}
    try std.testing.expect(coord.isComplete());
}

test "Coordinator shutdown does not drain buffered tasks" {
    // When shutdown() is called with tasks still in the channel, workers
    // must exit promptly instead of processing the remaining work.
    if (is_freestanding) return error.SkipZigTest;

    const allocator = std.testing.allocator;

    var coord = try Coordinator.init(
        allocator,
        .multi_threaded,
        2,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Buffer several tasks BEFORE starting workers, so they are sitting
    // in the channel when shutdown fires.
    for (0..4) |i| {
        try coord.enqueueTask(.{
            .parse = .{
                .package_name = "test",
                .module_id = @intCast(i),
                .module_name = "Mod",
                .path = "/mod.roc",
                .source_dir = "/",
                .package_root = "/",
                .depth = 0,
                .module_role = .user,
                .validation = .checking,
                .expect_diagrams = .effectful,
                .derived_needs_recording = .unrecorded,
                .is_entry_module = false,
            },
        });
    }

    // Verify tasks are buffered
    try std.testing.expectEqual(@as(usize, 4), coord.task_channel.len());

    // Shut down immediately—no workers were started, but exercise the
    // flag + close path so we can verify the channel is NOT drained.
    coord.shutdown();

    // The shutting_down flag must be set
    try std.testing.expect(coord.shutting_down.load(.acquire));

    // Tasks should still be in the channel (not consumed by workers)
    // because shutdown was called before any worker could run.
    // Some may have been popped by close() waking a blocked recv,
    // but with no workers started, all 4 must remain.
    try std.testing.expectEqual(@as(usize, 4), coord.task_channel.len());
}

test "Coordinator shutdown stops spawned workers promptly" {
    // With real workers running, shutdown must return cleanly and join all
    // spawned workers even when work is still buffered.
    if (is_freestanding) return error.SkipZigTest;

    const allocator = std.testing.allocator;

    var coord = try Coordinator.init(
        allocator,
        .multi_threaded,
        2,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Buffer tasks before starting workers
    for (0..8) |i| {
        try coord.enqueueTask(.{
            .parse = .{
                .package_name = "test",
                .module_id = @intCast(i),
                .module_name = "Mod",
                .path = "/mod.roc",
                .source_dir = "/",
                .package_root = "/",
                .depth = 0,
                .module_role = .user,
                .validation = .checking,
                .expect_diagrams = .effectful,
                .derived_needs_recording = .unrecorded,
                .is_entry_module = false,
            },
        });
    }

    const buffered_before = coord.task_channel.len();
    try std.testing.expectEqual(@as(usize, 8), buffered_before);

    // Start workers then immediately shut down
    try coord.start();
    coord.shutdown(); // sets flag, closes channels, joins threads

    // The important property is that shutdown() returns promptly
    // (workers join instead of hanging). Workers may consume an
    // unpredictable number of tasks between start() and shutdown()
    // depending on scheduling, so we don't assert a specific count.
    // The deterministic drain test above covers the flag+close path.
    try std.testing.expect(coord.shutting_down.load(.acquire));
    try std.testing.expectEqual(@as(usize, 0), coord.workers.items.len);
}

test "Coordinator post-check executor supports incremental sessions and repeated batches" {
    if (is_freestanding) return error.SkipZigTest;

    var coord = try Coordinator.init(
        std.testing.allocator,
        .multi_threaded,
        2,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    try coord.start();
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    const LaneData = struct {
        allocator: Allocator,
        destroyed: *std.atomic.Value(usize),
        runs: usize = 0,

        fn destroy(opaque_value: *anyopaque) void {
            const value: *@This() = @ptrCast(@alignCast(opaque_value));
            const allocator = value.allocator;
            _ = value.destroyed.fetchAdd(1, .monotonic);
            allocator.destroy(value);
        }
    };
    const LaneKey = struct {
        var value: u8 = undefined;
    };
    const TaskContext = struct {
        hits: *std.atomic.Value(usize),
        active_by_worker: []std.atomic.Value(bool),
        lane_data_by_worker: []?*LaneData,
        destroyed_lane_data: *std.atomic.Value(usize),

        fn run(opaque_context: *anyopaque, worker: post_check_executor.Worker) ?*anyopaque {
            const context: *@This() = @ptrCast(@alignCast(opaque_context));
            if (worker.id >= context.active_by_worker.len) {
                base.invariant("{s}", .{"post-check executor supplied an unknown worker id"});
            }
            if (context.active_by_worker[worker.id].swap(true, .acq_rel)) {
                base.invariant("{s}", .{"post-check executor overlapped callbacks on one worker id"});
            }
            defer context.active_by_worker[worker.id].store(false, .release);

            const key: *const anyopaque = @ptrCast(&LaneKey.value);
            const lane_data: *LaneData = if (worker.lane_state.get(key)) |opaque_value|
                @ptrCast(@alignCast(opaque_value))
            else blk: {
                const value = worker.allocator.create(LaneData) catch
                    @panic("post-check test could not allocate lane data");
                value.* = .{
                    .allocator = worker.allocator,
                    .destroyed = context.destroyed_lane_data,
                };
                worker.lane_state.put(key, value, LaneData.destroy) catch {
                    worker.allocator.destroy(value);
                    @panic("post-check test could not retain lane data");
                };
                break :blk value;
            };
            if (context.lane_data_by_worker[worker.id]) |existing| {
                if (existing != lane_data) {
                    base.invariant("{s}", .{"post-check executor replaced persistent lane data"});
                }
            } else {
                context.lane_data_by_worker[worker.id] = lane_data;
            }
            lane_data.runs += 1;
            _ = context.hits.fetchAdd(1, .monotonic);
            return context;
        }
    };

    // One slot per lane: two workers and the coordinating thread, each with
    // a lane per nesting depth.
    var active_by_worker: [3 * max_lane_depth]std.atomic.Value(bool) = @splat(std.atomic.Value(bool).init(false));
    var hits = std.atomic.Value(usize).init(0);
    var destroyed_lane_data = std.atomic.Value(usize).init(0);
    var lane_data_by_worker: [3 * max_lane_depth]?*LaneData = @splat(null);
    var contexts: [7]TaskContext = undefined;
    var tasks: [7]post_check_executor.Task = undefined;
    var completions: [7]post_check_executor.Completion = undefined;
    for (&contexts, &tasks, 0..) |*context, *task, index| {
        context.* = .{
            .hits = &hits,
            .active_by_worker = &active_by_worker,
            .lane_data_by_worker = &lane_data_by_worker,
            .destroyed_lane_data = &destroyed_lane_data,
        };
        task.* = .{
            .id = index,
            .context = context,
            .run = TaskContext.run,
        };
    }

    const executor = coord.postCheckExecutor();
    var session = try executor.begin();
    try session.submit(tasks[0]);
    try session.submit(tasks[1]);
    try std.testing.expect(!session.canSubmit());
    completions[0] = session.receive();
    try std.testing.expect(session.canSubmit());

    var submitted: usize = 2;
    var received: usize = 1;
    while (received < tasks.len) {
        while (submitted < tasks.len and session.canSubmit()) : (submitted += 1) {
            try session.submit(tasks[submitted]);
        }
        completions[received] = session.receive();
        received += 1;
    }
    session.end();
    var observed = @as([tasks.len]bool, @splat(false));
    for (completions) |completion| {
        try std.testing.expect(completion.id < tasks.len);
        try std.testing.expect(!observed[completion.id]);
        observed[completion.id] = true;
        try std.testing.expectEqual(
            @as(?*anyopaque, @ptrCast(&contexts[completion.id])),
            completion.value,
        );
    }
    try std.testing.expectEqual(tasks.len, hits.load(.monotonic));

    try executor.run(tasks[0..3], completions[0..3]);
    try std.testing.expectEqual(tasks.len + 3, hits.load(.monotonic));
    var initialized_lanes: usize = 0;
    var retained_runs: usize = 0;
    for (lane_data_by_worker) |maybe_lane_data| {
        const lane_data = maybe_lane_data orelse continue;
        initialized_lanes += 1;
        retained_runs += lane_data.runs;
    }
    try std.testing.expectEqual(tasks.len + 3, retained_runs);
    coord.shutdown();
    try std.testing.expectEqual(initialized_lanes, destroyed_lane_data.load(.monotonic));
}

test "a task still running when the coordinator shuts down can run a session of its own" {
    if (is_freestanding or !threads_available) return error.SkipZigTest;

    var coord = try Coordinator.init(
        std.testing.allocator,
        .multi_threaded,
        2,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    try coord.start();
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    const Inner = struct {
        fn run(context: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
            const runs: *std.atomic.Value(usize) = @ptrCast(@alignCast(context));
            _ = runs.fetchAdd(1, .monotonic);
            return context;
        }
    };
    const Outer = struct {
        coord: *Coordinator,
        executor: post_check_executor.Executor,
        started: std.atomic.Value(bool) = .init(false),
        inner_runs: std.atomic.Value(usize) = .init(0),

        fn run(context: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
            const self: *@This() = @ptrCast(@alignCast(context));
            self.started.store(true, .release);
            // Wait until shutdown has closed the workers' queue.
            while (self.coord.task_channel.reserveSendGrowable()) |reservation| {
                var wake = reservation;
                wake.deinit();
                std.atomic.spinLoopHint();
            } else |err| switch (err) {
                error.Closed => {},
                else => @panic("post-check test could not poll the worker queue"),
            }
            const task: post_check_executor.Task = .{ .id = 0, .context = &self.inner_runs, .run = Inner.run };
            var completions: [3]post_check_executor.Completion = undefined;
            self.executor.run(&.{ task, task, task }, &completions) catch
                @panic("post-check test could not run a nested session");
            return self;
        }
    };

    const executor = coord.postCheckExecutor();
    var outer: Outer = .{ .coord = &coord, .executor = executor };
    var session = try executor.begin();
    try session.submit(.{ .id = 1, .context = &outer, .run = Outer.run });
    while (!outer.started.load(.acquire)) std.atomic.spinLoopHint();
    coord.shutdown();
    try std.testing.expectEqual(@as(usize, 1), session.receive().id);
    session.end();
    try std.testing.expectEqual(@as(usize, 3), outer.inner_runs.load(.monotonic));
}

test "Coordinator inline post-check executor supports repeated session tasks" {
    if (is_freestanding) return error.SkipZigTest;

    var coord = try Coordinator.init(
        std.testing.allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    try coord.start();
    try coord.coordinatorLoop();

    const TaskContext = struct {
        runs: usize = 0,
        lane: ?usize = null,
        lane_state: ?*post_check_executor.LaneState = null,

        fn run(opaque_context: *anyopaque, worker: post_check_executor.Worker) ?*anyopaque {
            const self: *@This() = @ptrCast(@alignCast(opaque_context));
            if (self.lane) |lane| {
                if (worker.id != lane) base.invariant("{s}", .{"inline post-check executor changed worker id"});
            } else self.lane = worker.id;
            if (self.lane_state) |existing| {
                if (existing != worker.lane_state) {
                    base.invariant("{s}", .{"inline post-check executor replaced its lane state"});
                }
            } else {
                self.lane_state = worker.lane_state;
            }
            const scratch = worker.scratch.alloc(u8, 1) catch
                @panic("inline post-check executor scratch allocation failed");
            scratch[0] = @intCast(self.runs);
            self.runs += 1;
            return self;
        }
    };

    var context = TaskContext{};
    const tasks = [_]post_check_executor.Task{
        .{ .id = 10, .context = &context, .run = TaskContext.run },
        .{ .id = 11, .context = &context, .run = TaskContext.run },
        .{ .id = 12, .context = &context, .run = TaskContext.run },
    };
    const executor = coord.postCheckExecutor();
    try std.testing.expectEqual(@as(usize, 1), executor.worker_count);

    var session = try executor.begin();
    try session.submit(tasks[0]);
    try std.testing.expect(!session.canSubmit());
    const first = session.receive();
    try session.submit(tasks[1]);
    const second = session.receive();
    session.end();
    try std.testing.expectEqual(@as(usize, 10), first.id);
    try std.testing.expectEqual(@as(usize, 11), second.id);

    var completion: [1]post_check_executor.Completion = undefined;
    try executor.run(tasks[2..], &completion);
    try std.testing.expectEqual(@as(usize, 12), completion[0].id);
    try std.testing.expectEqual(@as(usize, 3), context.runs);
    coord.shutdown();
}

test "Coordinator enqueueParseTask flow" {
    const allocator = std.testing.allocator;
    const app_identity = package_identity.synthetic_app_identity;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Create package
    const pkg = try coord.ensurePackage(app_identity, "/test/app");

    // Create module
    const module_id = try pkg.ensureModule(allocator, "Main", "/test/app/Main.roc");

    // Set up remaining count (simulating buildWithCoordinator)
    pkg.remaining_modules = 1;
    coord.total_remaining = 1;

    // Enqueue parse task
    try coord.enqueueParseTask(app_identity, module_id);

    // Verify task was queued
    try std.testing.expectEqual(@as(usize, 1), coord.task_channel.len());

    // Verify it's a parse task for the right module
    const task = coord.task_channel.tryRecv().?;
    try std.testing.expect(task == .parse);
    try std.testing.expectEqualStrings(app_identity, task.parse.package_name);
    try std.testing.expectEqual(@as(ModuleId, 0), task.parse.module_id);
    try std.testing.expectEqualStrings("Main", task.parse.module_name);
}

test "platform root candidate comes from registration, not name probing" {
    const allocator = std.testing.allocator;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // No platform registered: no candidate, so apps never wait.
    try std.testing.expect(coord.platformRootCandidate() == null);

    const pf_pkg = try coord.ensurePackage("/abs/path/to/platform/main.roc", "/abs/path/to/platform");
    const pf_root_id = try pf_pkg.ensureModule(allocator, "main", "/abs/path/to/platform/main.roc");
    pf_pkg.root_module_id = pf_root_id;

    // Registered but unmarked: still no candidate (registration is the authority).
    try std.testing.expect(coord.platformRootCandidate() == null);

    coord.markPlatformPackage(pf_pkg.name);
    const candidate = coord.platformRootCandidate() orelse return error.TestExpectedCandidate;
    try std.testing.expect(candidate.mod == pf_pkg.getModule(pf_root_id).?);
    try std.testing.expect(candidate.mod.phase != .Done);
}

/// What one module's phases were observed to be while the module it imports
/// was still incomplete.
const ImportPhaseObservations = struct {
    /// The importer was canonicalized -- it reached `.WaitingOnImports` with
    /// its canonicalized environment -- while the module it imports had not
    /// been canonicalized itself.
    canonicalized_before_import_canonicalized: bool,
    /// The importer left `.WaitingOnImports` for type checking while the
    /// module it imports had not completed.
    type_checked_while_import_incomplete: bool,
    /// The importer reached type checking at all.
    reached_type_check: bool,
    /// Every module of the build completed successfully.
    completed_without_errors: bool,
};

fn findModuleInPackage(pkg: *PackageState, module_name: []const u8) ?*ModuleState {
    for (pkg.modules.items) |*mod| {
        if (std.mem.eql(u8, mod.name, module_name)) return mod;
    }
    return null;
}

/// Run the whole frontend one task at a time, recording `importer_name`'s
/// phase after every step against whether `imported_name` has completed.
fn observeImportPhases(
    allocator: Allocator,
    app_path: []const u8,
    importer_name: []const u8,
    imported_name: []const u8,
) CheckedModuleCacheRunError!ImportPhaseObservations {
    const roc_ctx = CoreCtx.os(allocator, allocator, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null, // cache_manager
        roc_ctx,
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();

    try coord.start();
    try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });

    var observations = ImportPhaseObservations{
        .canonicalized_before_import_canonicalized = false,
        .type_checked_while_import_incomplete = false,
        .reached_type_check = false,
        .completed_without_errors = false,
    };

    while (!coord.isComplete()) {
        if (coord.task_channel.tryRecv()) |task| {
            const result = try coord.executeTaskInline(task, coord.inline_worker_allocs.taskAllocators());
            coord.inline_worker_allocs.resetArena();
            try coord.handleResult(result);
        } else if (!try coord.tryUnblockAllWaiting()) {
            return error.TestUnexpectedResult;
        }

        const app_package_name = coord.app_package_name orelse return error.TestUnexpectedResult;
        const app_pkg = coord.packages.get(app_package_name) orelse return error.TestUnexpectedResult;
        const importer = findModuleInPackage(app_pkg, importer_name) orelse continue;
        const imported = findModuleInPackage(app_pkg, imported_name) orelse continue;

        const import_incomplete = !imported.interfacePublished();
        const import_not_canonicalized = switch (imported.phase) {
            .Parse, .Parsing, .Canonicalize => true,
            .WaitingOnImports, .WaitingOnPlatformRequirements, .TypeCheck, .WaitingToFinish, .Done => false,
        };
        switch (importer.phase) {
            .WaitingOnImports => {
                const importer_canonicalized = importer.moduleEnv() != null;
                if (importer_canonicalized and import_not_canonicalized) {
                    observations.canonicalized_before_import_canonicalized = true;
                }
            },
            .WaitingOnPlatformRequirements, .TypeCheck, .WaitingToFinish => {
                observations.reached_type_check = true;
                if (import_incomplete) observations.type_checked_while_import_incomplete = true;
            },
            .Parse, .Parsing, .Canonicalize, .Done => {},
        }
    }
    coord.frontend_complete = true;
    try coord.finishCheckedProgram(.executable_artifacts);

    observations.completed_without_errors = !coord.hasUserErrors();
    return observations;
}

test "Coordinator canonicalizes a module before its import completes" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeIssue9883Fixture(&tmp_dir, "canonicalize_before_imports");
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "canonicalize_before_imports/app/main.roc", allocator);
    defer allocator.free(app_path);

    const observations = try observeImportPhases(allocator, app_path, "main", "Bar");

    // Canonicalization reads no other module, so the app root is canonicalized
    // -- reaching `.WaitingOnImports` -- while `Bar` has not been
    // canonicalized itself.
    try std.testing.expect(observations.canonicalized_before_import_canonicalized);
    try std.testing.expect(observations.completed_without_errors);
}

test "Coordinator type checks a module only after its imports publish their interfaces" {
    const allocator = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeIssue9883Fixture(&tmp_dir, "type_check_after_imports");
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "type_check_after_imports/app/main.roc", allocator);
    defer allocator.free(app_path);

    const observations = try observeImportPhases(allocator, app_path, "main", "Bar");

    // Type checking reads the imported module's interface, so it is what
    // waits: the app root leaves `.WaitingOnImports` only once `Bar` has
    // published it.
    try std.testing.expect(observations.reached_type_check);
    try std.testing.expect(!observations.type_checked_while_import_incomplete);
    try std.testing.expect(observations.completed_without_errors);
}

test "Coordinator CI failure scenario - app with platform cross-package imports" {
    // This test mirrors the exact module graph from the CI failure:
    //   Package app: 1 module (expect_with_main) with 2 external imports (pf.Stdout, pf.Stderr)
    //   Package pf: 6 modules (main, Stdout, Stderr, Stdin, Builder, Host)
    //     where main imports Stdout, Stderr, Stdin, Builder, Host locally
    //
    // The bug was that result handlers silently dropped results when package/module
    // lookups failed (orelse return), causing modules to get stuck forever.
    // This test verifies the module graph setup and completion logic works
    // for this exact structure.

    const allocator = std.testing.allocator;
    const app_identity = package_identity.synthetic_app_identity;
    const platform_identity = package_identity.synthetic_platform_identity;

    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null, // cache_manager
        CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    // Set up synthetic app package
    const app_pkg = try coord.ensurePackage(app_identity, "/test/app");

    // Set up shorthand: app's "pf" alias -> synthetic platform package
    const sh_key = try allocator.dupe(u8, "pf");
    const sh_val = try allocator.dupe(u8, platform_identity);
    try app_pkg.shorthands.put(sh_key, sh_val);

    const app_mod_id = try app_pkg.ensureModule(allocator, "expect_with_main", "/test/app/expect_with_main.roc");
    app_pkg.remaining_modules = 1;
    coord.total_remaining = 1;

    // Set up synthetic platform package
    const pf_pkg = try coord.ensurePackage(platform_identity, "/test/pf");
    const pf_main_id = try pf_pkg.ensureModule(allocator, "main", "/test/pf/main.roc");
    const pf_stdout_id = try pf_pkg.ensureModule(allocator, "Stdout", "/test/pf/Stdout.roc");
    const pf_stderr_id = try pf_pkg.ensureModule(allocator, "Stderr", "/test/pf/Stderr.roc");
    const pf_stdin_id = try pf_pkg.ensureModule(allocator, "Stdin", "/test/pf/Stdin.roc");
    const pf_builder_id = try pf_pkg.ensureModule(allocator, "Builder", "/test/pf/Builder.roc");
    const pf_host_id = try pf_pkg.ensureModule(allocator, "Host", "/test/pf/Host.roc");
    pf_pkg.remaining_modules = 6;
    coord.total_remaining += 6;

    // Set up local imports for pf.main -> Stdout, Stderr, Stdin, Builder, Host
    const pf_main = pf_pkg.getModule(pf_main_id).?;
    try pf_main.imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "Stdout"), .module_id = pf_stdout_id });
    try pf_main.imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "Stderr"), .module_id = pf_stderr_id });
    try pf_main.imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "Stdin"), .module_id = pf_stdin_id });
    try pf_main.imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "Builder"), .module_id = pf_builder_id });
    try pf_main.imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "Host"), .module_id = pf_host_id });
    pf_main.phase = .WaitingOnImports;

    // Set up external imports for app.expect_with_main -> pf.Stdout, pf.Stderr
    const app_mod = app_pkg.getModule(app_mod_id).?;
    try app_mod.external_imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "pf.Stdout"), .target = coord.resolveExternalImport(app_pkg, "pf.Stdout") });
    try app_mod.external_imports.append(allocator, .{ .import_name = try allocator.dupe(u8, "pf.Stderr"), .target = coord.resolveExternalImport(app_pkg, "pf.Stderr") });
    app_mod.phase = .WaitingOnImports;

    // Register pf.main as dependent of its local imports
    const pf_stdout = pf_pkg.getModule(pf_stdout_id).?;
    try pf_stdout.dependents.append(allocator, pf_main_id);
    const pf_stderr = pf_pkg.getModule(pf_stderr_id).?;
    try pf_stderr.dependents.append(allocator, pf_main_id);
    const pf_stdin = pf_pkg.getModule(pf_stdin_id).?;
    try pf_stdin.dependents.append(allocator, pf_main_id);
    const pf_builder = pf_pkg.getModule(pf_builder_id).?;
    try pf_builder.dependents.append(allocator, pf_main_id);
    const pf_host = pf_pkg.getModule(pf_host_id).?;
    try pf_host.dependents.append(allocator, pf_main_id);

    // Verify initial state matches the CI failure scenario
    try std.testing.expectEqual(@as(usize, 7), coord.total_remaining);
    try std.testing.expect(!coord.isComplete());

    // Simulate: complete all pf leaf modules (Stdout, Stderr, Stdin, Builder, Host)
    // Mark them Done and decrement counters (as handleTypeChecked would do)
    const pf_leaf_ids = [_]ModuleId{ pf_stdout_id, pf_stderr_id, pf_stdin_id, pf_builder_id, pf_host_id };
    for (pf_leaf_ids) |leaf_id| {
        const leaf = pf_pkg.getModule(leaf_id).?;
        leaf.phase = .Done;
        leaf.completion = .succeeded;
        pf_pkg.remaining_modules -= 1;
        coord.total_remaining -= 1;
    }

    // pf.main should still be WaitingOnImports (all imports succeeded but
    // nobody called tryUnblock yet - in real code handleTypeChecked wakes dependents)
    try std.testing.expect(pf_pkg.getModule(pf_main_id).?.phase == .WaitingOnImports);

    // Verify external import readiness via the public isExternalReady API
    // pf.Stdout and pf.Stderr should be ready (they succeeded)
    try std.testing.expect(coord.isExternalReady(app_identity, "pf.Stdout"));
    try std.testing.expect(coord.isExternalReady(app_identity, "pf.Stderr"));

    // Now simulate completing pf.main
    pf_pkg.getModule(pf_main_id).?.phase = .Done;
    pf_pkg.getModule(pf_main_id).?.completion = .succeeded;
    pf_pkg.remaining_modules -= 1;
    coord.total_remaining -= 1;

    // Verify pf is fully complete
    try std.testing.expectEqual(@as(usize, 0), pf_pkg.remaining_modules);

    // Now simulate completing app.expect_with_main
    app_pkg.getModule(app_mod_id).?.phase = .Done;
    app_pkg.getModule(app_mod_id).?.completion = .succeeded;
    app_pkg.remaining_modules -= 1;
    coord.total_remaining -= 1;

    // Verify everything is complete
    try std.testing.expectEqual(@as(usize, 0), coord.total_remaining);
    try std.testing.expectEqual(@as(usize, 0), app_pkg.remaining_modules);
    try std.testing.expectEqual(@as(usize, 0), pf_pkg.remaining_modules);

    // Verify all modules reached Done
    for (app_pkg.modules.items) |m| {
        try std.testing.expect(m.phase == .Done);
    }
    for (pf_pkg.modules.items) |m| {
        try std.testing.expect(m.phase == .Done);
    }

    try std.testing.expect(coord.isComplete());
}

test "Coordinator operational failure aborts without completing dependents" {
    const allocator = std.testing.allocator;
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(allocator, allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    const pkg = try coord.ensurePackage(package_identity.synthetic_app_identity, "/test/app");
    const missing_id = try pkg.ensureModule(allocator, "Missing", "/test/app/Missing.roc");
    const app_id = try pkg.ensureModule(allocator, "App", "/test/app/App.roc");
    const missing = pkg.getModule(missing_id).?;
    const app = pkg.getModule(app_id).?;
    missing.phase = .Parsing;
    app.phase = .WaitingOnImports;
    try missing.dependents.append(allocator, app_id);
    pkg.remaining_modules = 2;
    coord.total_remaining = 2;

    try std.testing.expectError(error.FileNotFound, coord.handleResult(.{ .operation_failed = .{
        .package_name = pkg.name,
        .module_id = missing_id,
        .module_name = missing.name,
        .cause = .{ .read_source = error.FileNotFound },
        .source_file_state = .missing,
    } }));
    try std.testing.expectEqual(.missing, missing.source_file_state.?);
    try std.testing.expectEqual(@as(usize, 1), missing.reports.items.len);
    try std.testing.expectEqualStrings("File Not Found", missing.reports.items[0].title);
    try std.testing.expectEqual(.pending, missing.completion);
    try std.testing.expectEqual(.pending, app.completion);
    try std.testing.expectEqual(@as(usize, 2), coord.total_remaining);
    try std.testing.expect(!coord.frontend_complete);
}

test "Coordinator read errors abort single and multi-worker loops" {
    const allocator = std.testing.allocator;
    const ReadFailure = struct {
        err: messages.SourceReadError,
        fn read(raw: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) CoreCtx.ReadError![]u8 {
            const self: *@This() = @ptrCast(@alignCast(raw.?));
            return self.err;
        }
    };
    for ([_]messages.SourceReadError{ error.FileNotFound, error.AccessDenied, error.IoError, error.StreamTooLong }) |read_error| {
        for ([_]Mode{ .single_threaded, .multi_threaded }) |mode| {
            if (is_freestanding and mode == .multi_threaded) continue;
            var failure = ReadFailure{ .err = read_error };
            var ctx = CoreCtx.os(allocator, allocator, std.testing.io);
            ctx.ctx = &failure;
            ctx.vtable.readFile = ReadFailure.read;
            var coord = try Coordinator.init(
                allocator,
                mode,
                2,
                roc_target.RocTarget.detectNative(),
                undefined,
                "test",
                null,
                ctx,
                .lss,
            );
            defer coord.deinit();
            coord.setWatchInputTracking(true);
            const pkg = try coord.ensurePackage(package_identity.synthetic_app_identity, "/test/app");
            const module_id = try pkg.ensureModule(allocator, "Missing", "/test/app/Missing.roc");
            pkg.remaining_modules = 1;
            coord.total_remaining = 1;
            try coord.enqueueParseTask(pkg.name, module_id);
            try coord.start();
            try std.testing.expectError(read_error, coord.coordinatorLoop());
            const mod = pkg.getModule(module_id).?;
            const expected_state: watch_inputs.State = switch (read_error) {
                error.FileNotFound => .missing,
                else => .unreadable,
            };
            try std.testing.expectEqual(expected_state, mod.source_file_state.?);
            try std.testing.expectEqual(@as(usize, 1), mod.reports.items.len);
            try std.testing.expect(!coord.frontend_complete);
            try std.testing.expectEqual(@as(usize, 0), coord.workers.items.len);
        }
    }
}

test "Coordinator shutdown releases unconsumed stage results and tasks" {
    const allocator = std.testing.allocator;
    const builtins = try sharedBuiltinModules();
    // Exercise each ownership boundary, both buffered results and results whose
    // delivery fails after shutdown, with the leak-checking allocator.
    for ([_]std.meta.Tag(WorkerResult){ .parsed, .canonicalized, .type_checked }) |stop_after| {
        for ([_]bool{ false, true }) |discard_delivery| {
            var source = CoreCtx.ReadFileOverride{
                .path = "/test/app/Main.roc",
                .content = "module [identity]\nidentity = |x| x\n",
                .base = CoreCtx.os(allocator, allocator, std.testing.io),
            };
            var coord = try Coordinator.init(
                allocator,
                .single_threaded,
                1,
                roc_target.RocTarget.detectNative(),
                builtins,
                "test",
                null,
                source.io(),
                .lss,
            );
            defer coord.deinit();
            coord.markNoAppPackage();
            const pkg = try coord.ensurePackage(package_identity.synthetic_app_identity, "/test/app");
            const module_id = try pkg.ensureModule(allocator, "Main", source.path);
            pkg.remaining_modules = 1;
            coord.total_remaining = 1;
            try coord.enqueueParseTask(pkg.name, module_id);
            var allocs = WorkerAllocators.init(allocator);
            defer allocs.deinit();
            while (coord.task_channel.tryRecv()) |task| {
                var result = try coord.executeTaskInline(task, allocs.taskAllocators());
                allocs.resetArena();
                if (std.meta.activeTag(result) == stop_after) {
                    if (discard_delivery) {
                        coord.shutdown();
                        try std.testing.expectError(error.Closed, coord.result_channel.send(result));
                        result.discard(allocator);
                    } else {
                        try coord.result_channel.send(result);
                    }
                    break;
                }
                try coord.handleResult(result);
            } else return error.TestUnexpectedResult;
            try std.testing.expect(!coord.frontend_complete);
        }
    }

    // Leave the actual canonicalize/type-check task queued at each boundary.
    for ([_]std.meta.Tag(WorkerResult){ .parsed, .canonicalized }) |stop_after| {
        var source = CoreCtx.ReadFileOverride{
            .path = "/test/app/Main.roc",
            .content = "module [identity]\nidentity = |x| x\n",
            .base = CoreCtx.os(allocator, allocator, std.testing.io),
        };
        var coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            builtins,
            "test",
            null,
            source.io(),
            .lss,
        );
        defer coord.deinit();
        coord.markNoAppPackage();
        const pkg = try coord.ensurePackage(package_identity.synthetic_app_identity, "/test/app");
        const module_id = try pkg.ensureModule(allocator, "Main", source.path);
        pkg.remaining_modules = 1;
        coord.total_remaining = 1;
        try coord.enqueueParseTask(pkg.name, module_id);
        var allocs = WorkerAllocators.init(allocator);
        defer allocs.deinit();
        while (coord.task_channel.tryRecv()) |task| {
            const result = try coord.executeTaskInline(task, allocs.taskAllocators());
            allocs.resetArena();
            const tag = std.meta.activeTag(result);
            try coord.handleResult(result);
            if (tag == stop_after) break;
        } else return error.TestUnexpectedResult;
        try std.testing.expectEqual(@as(usize, 1), coord.task_channel.len());
        try std.testing.expect(pkg.getModule(module_id).?.cached_ast == null);
    }
}

/// Builds `App.roc`, which imports `Missing` (no such file) and `Dep`, handing
/// the coordinator each task's result in an order the test picks.
const OrderedImporterBuild = struct {
    const Error = CheckedModuleCacheRunError || std.Io.Dir.WriteFileError || std.Io.Writer.Error || error{TestExpectedEqual};

    const DepRead = union(enum) { source: []const u8, fails: messages.SourceReadError };

    /// `Dep.roc` exists on disk; reading it gives `dep`.
    const Files = struct {
        dep: DepRead,

        fn ctx(self: *Files) CoreCtx {
            var roc_ctx = CoreCtx.os(std.testing.allocator, std.testing.allocator, std.testing.io);
            roc_ctx.ctx = self;
            roc_ctx.vtable.readFile = read;
            return roc_ctx;
        }

        fn read(raw: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) CoreCtx.ReadError![]u8 {
            const self: *Files = @ptrCast(@alignCast(raw.?));
            if (std.mem.eql(u8, std.fs.path.basename(path), "Dep.roc")) return switch (self.dep) {
                .source => |source| allocator.dupe(u8, source),
                .fails => |err| err,
            };
            const os = CoreCtx.os(std.testing.allocator, std.testing.allocator, std_io);
            return os.readFile(path, allocator);
        }
    };

    const app_source = "App := [].{\n    used = Missing.value\n    typo = undeclared_name\n}\nimport Missing\nimport Dep\n";

    files: Files,
    cache_manager: CacheManager,
    coord: Coordinator,

    fn init(self: *OrderedImporterBuild, tmp: *std.testing.TmpDir, root: []const u8, cache_dir: ?[]const u8, dep: DepRead) Error!void {
        const allocator = std.testing.allocator;
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "App.roc", .data = app_source });
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Dep.roc", .data = "Dep := [].{}\n" });
        self.files = .{ .dep = dep };
        self.cache_manager = CacheManager.init(allocator, .{ .enabled = cache_dir != null, .cache_dir = cache_dir orelse "" }, CoreCtx.os(allocator, allocator, std.testing.io));
        errdefer self.cache_manager.deinit();
        self.coord = try Coordinator.init(
            allocator,
            .single_threaded,
            1,
            roc_target.RocTarget.detectNative(),
            try sharedBuiltinModules(),
            compiler_identity.compiler_compatibility_id,
            &self.cache_manager,
            self.files.ctx(),
            .lss,
        );
        errdefer self.coord.deinit();
        self.coord.markNoAppPackage();
        const pkg = try self.coord.ensurePackage(package_identity.synthetic_app_identity, root);
        const app_path = try std.fs.path.join(allocator, &.{ root, "App.roc" });
        defer allocator.free(app_path);
        const app_id = try pkg.ensureModule(allocator, "App", app_path);
        pkg.remaining_modules = 1;
        self.coord.total_remaining = 1;
        try self.coord.enqueueParseTask(pkg.name, app_id);
    }

    fn deinit(self: *OrderedImporterBuild) void {
        self.coord.deinit();
        self.cache_manager.deinit();
    }

    /// Run the next queued task without handling its result.
    fn runNext(self: *OrderedImporterBuild) Error!WorkerResult {
        const task = self.coord.task_channel.tryRecv() orelse return error.TestUnexpectedResult;
        defer self.coord.inline_worker_allocs.resetArena();
        return self.coord.executeTaskInline(task, self.coord.inline_worker_allocs.taskAllocators());
    }

    /// Handle the parse stage `App`'s cached load delivered while it ran.
    fn handleCachedParseStage(self: *OrderedImporterBuild) Error!void {
        try std.testing.expectEqual(@as(usize, 1), self.coord.inline_early_results.items.len);
        try self.coord.handleOneResult(self.coord.inline_early_results.orderedRemove(0));
    }

    /// Store `App`'s canonicalized entry in `cache_dir`.
    fn prime(tmp: *std.testing.TmpDir, root: []const u8, cache_dir: []const u8) Error!void {
        var build: OrderedImporterBuild = undefined;
        try build.init(tmp, root, cache_dir, .{ .source = "Dep := [].{}\n" });
        defer build.deinit();
        while (build.coord.task_channel.len() != 0) try build.coord.handleResult(try build.runNext());
    }

    /// Everything `App` has reported so far. The caller frees it.
    fn appReports(self: *OrderedImporterBuild) Error![]u8 {
        const allocator = std.testing.allocator;
        const pkg = self.coord.packages.get(package_identity.synthetic_app_identity) orelse return error.TestUnexpectedResult;
        const app = findModuleInPackage(pkg, "App") orelse return error.TestUnexpectedResult;
        var text: std.Io.Writer.Allocating = .init(allocator);
        defer text.deinit();
        for (app.reports.items) |*report| try reporting.renderReportToPlain(report, &text.writer, reporting.ReportingConfig.initForTesting());
        return text.toOwnedSlice();
    }
};

fn expectMissingImportReportedOnce(reports: []const u8) error{TestUnexpectedResult}!void {
    for ([_][]const u8{ "module not found", "App.roc:5:1", "import Missing\n^^^^^^^^^^^^^^" }) |needle| {
        if (std.mem.count(u8, reports, needle) == 1) continue;
        std.debug.print("expected one \"{s}\" in:\n{s}\n", .{ needle, reports });
        return error.TestUnexpectedResult;
    }
}

test "a missing import is reported when a rejected dependency fails its importer before the importer's own result" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(root);
    const cache_dir = try std.fs.path.join(allocator, &.{ root, "cache" });
    defer allocator.free(cache_dir);
    const rejected: OrderedImporterBuild.DepRead = .{ .source = "Dep := [].{}\n# \u{202e}\n" };

    var uncached: OrderedImporterBuild = undefined;
    try uncached.init(&tmp, root, null, rejected);
    defer uncached.deinit();
    try uncached.coord.handleResult(try uncached.runNext());
    try uncached.coord.handleResult(try uncached.runNext());
    try uncached.coord.handleResult(try uncached.runNext());
    const expected = try uncached.appReports();
    defer allocator.free(expected);
    try expectMissingImportReportedOnce(expected);
    try std.testing.expect(std.mem.find(u8, expected, "undeclared_name") != null);

    try OrderedImporterBuild.prime(&tmp, root, cache_dir);
    var cached: OrderedImporterBuild = undefined;
    try cached.init(&tmp, root, cache_dir, rejected);
    defer cached.deinit();
    var app_result = try cached.runNext();
    var handled = false;
    errdefer if (!handled) app_result.discard(allocator);
    try std.testing.expect(app_result == .canonicalized_cached);
    try cached.handleCachedParseStage();
    try cached.coord.handleResult(try cached.runNext());
    const pkg = cached.coord.packages.get(package_identity.synthetic_app_identity).?;
    try std.testing.expect(findModuleInPackage(pkg, "App").?.completedWithFailure());
    handled = true;
    try cached.coord.handleResult(app_result);

    const actual = try cached.appReports();
    defer allocator.free(actual);
    try std.testing.expectEqualStrings(expected, actual);
}

test "a missing import is reported when an unreadable sibling aborts the build before the importer is canonicalized" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(root);
    const cache_dir = try std.fs.path.join(allocator, &.{ root, "cache" });
    defer allocator.free(cache_dir);
    try OrderedImporterBuild.prime(&tmp, root, cache_dir);

    for ([_]?[]const u8{ null, cache_dir }) |cache| {
        var build: OrderedImporterBuild = undefined;
        try build.init(&tmp, root, cache, .{ .fails = error.AccessDenied });
        defer build.deinit();
        var app_result = try build.runNext();
        if (cache == null) {
            try build.coord.handleResult(app_result);
        } else {
            defer app_result.discard(allocator);
            try std.testing.expect(app_result == .canonicalized_cached);
            try build.handleCachedParseStage();
        }
        try std.testing.expectError(error.AccessDenied, build.coord.handleResult(try build.runNext()));

        const reports = try build.appReports();
        defer allocator.free(reports);
        try expectMissingImportReportedOnce(reports);
    }
}

test "a cached load that runs out of memory keeps the source its delivered parse stage borrows" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const root = try tmp.dir.realPathFileAlloc(std.testing.io, ".", allocator);
    defer allocator.free(root);
    const cache_dir = try std.fs.path.join(allocator, &.{ root, "cache" });
    defer allocator.free(cache_dir);
    try OrderedImporterBuild.prime(&tmp, root, cache_dir);

    var kept: usize = 0;
    var fail_index: usize = 0;
    while (true) : (fail_index += 1) {
        var failing = std.testing.FailingAllocator.init(allocator, .{ .fail_index = fail_index });
        var build: OrderedImporterBuild = undefined;
        try build.init(&tmp, root, cache_dir, .{ .source = "Dep := [].{}\n" });
        defer build.deinit();
        const task = build.coord.task_channel.tryRecv() orelse return error.TestUnexpectedResult;
        var allocators = build.coord.inline_worker_allocs.taskAllocators();
        allocators.module = failing.allocator();
        const result = try build.coord.executeTaskInline(task, allocators);
        build.coord.inline_worker_allocs.resetArena();
        const delivered = build.coord.inline_early_results.items.len != 0;
        if (result == .worker_oom) {
            try std.testing.expectEqual(delivered, result.worker_oom.unfinished_load != null);
            try std.testing.expectError(error.OutOfMemory, build.coord.handleResult(result));
        } else try build.coord.handleResult(result);
        if (delivered) {
            const reports = try build.appReports();
            defer allocator.free(reports);
            try expectMissingImportReportedOnce(reports);
            if (result == .worker_oom) kept += 1;
        }
        if (!failing.has_induced_failure) break;
    }
    try std.testing.expect(kept != 0);
}

test "Coordinator type-check operational errors remain operation errors" {
    const allocator = std.testing.allocator;
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(allocator, allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    const pkg = try coord.ensurePackage(package_identity.synthetic_app_identity, "/test/app");
    const module_id = try pkg.ensureModule(allocator, "App", "/test/app/App.roc");
    try std.testing.expectError(error.UnsupportedPlatform, coord.handleResult(.{ .operation_failed = .{
        .package_name = pkg.name,
        .module_id = module_id,
        .module_name = "App",
        .cause = .{ .type_check = error.UnsupportedPlatform },
    } }));
    try std.testing.expectEqual(@as(usize, 1), pkg.getModule(module_id).?.reports.items.len);
    try std.testing.expect(!coord.frontend_complete);
}

test "PackageState keeps public names separate from logical module identity" {
    const allocator = std.testing.allocator;
    const owned_name = try allocator.dupe(u8, "pkg");
    const owned_root = try allocator.dupe(u8, "/pkg");
    var pkg = PackageState.init(allocator, owned_name, owned_root, null);
    defer pkg.deinit(allocator);

    const private_id = try pkg.ensureModule(allocator, "Parser", "/pkg/Parser.roc");
    const public_target_id = try pkg.ensureModule(allocator, "Internal/Parser", "/pkg/Internal/Parser.roc");
    try pkg.addPublicModule(allocator, "Parser", "Internal/Parser", null);
    try pkg.addPublicModule(allocator, "Result", "Internal/Parser", "Result");
    try pkg.finishPublicModules(allocator);

    try std.testing.expectEqual(private_id, pkg.getModuleId("Parser").?);
    try std.testing.expectEqual(public_target_id, pkg.getPublicModuleId("Parser").?);
    try std.testing.expectEqual(public_target_id, pkg.getPublicModuleId("Result").?);
    try std.testing.expect(pkg.getPublicModuleId("Internal/Parser") == null);

    const nested_target = pkg.getPublicModuleTarget("Result").?;
    try std.testing.expectEqualStrings("Internal/Parser", nested_target.logicalModule());
    try std.testing.expectEqualStrings("Result", nested_target.unresolvedNestedType().?);
}

test "exact path spelling preserves case and honors platform separators" {
    try std.testing.expect(pathsHaveExactSpelling("Dir/Module.roc", "Dir/Module.roc"));
    try std.testing.expect(!pathsHaveExactSpelling("Dir/Module.roc", "dir/Module.roc"));

    if (builtin.os.tag == .windows) {
        try std.testing.expect(pathsHaveExactSpelling("Dir/Module.roc", "Dir\\Module.roc"));
    } else {
        try std.testing.expect(!pathsHaveExactSpelling("Dir/Module.roc", "Dir\\Module.roc"));
    }
}

test "shared CTFE and runtime requests specialize once per evaluation across workers and target widths" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try writeCacheKeyPurityFixture(&tmp_dir, "shared_work");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "shared_work/app/Helper.roc",
        .data =
        \\Helper := [].{
        \\    twice : I64 -> I64
        \\    twice = |n| n + n
        \\    answer : I64
        \\    answer = twice(21)
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "shared_work/app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import Helper
        \\main! = |_args| Ok({})
        \\expect Helper.twice(21) == Helper.answer
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "shared_work/app/main.roc", allocator);
    defer allocator.free(app_path);
    const builtin_modules = try sharedBuiltinModules();
    const other_width: base.target.TargetUsize = if (base.target.TargetUsize.native == .u64) .u32 else .u64;
    for ([_]usize{ 1, 4 }) |jobs| {
        for ([_]lir.CheckedPipeline.TargetConfig{
            .{ .target_usize = .native, .inline_expects = .run },
            .{ .target_usize = .native, .inline_expects = .run },
            .{ .target_usize = other_width, .inline_expects = .run },
            .{ .target_usize = other_width, .inline_expects = .run },
            .{ .target_usize = .native, .inline_expects = .omit },
        }) |consumer| {
            const width = consumer.target_usize;
            var coord = try Coordinator.init(
                allocator,
                .multi_threaded,
                jobs,
                roc_target.RocTarget.detectNative(),
                builtin_modules,
                compiler_identity.compiler_compatibility_id,
                null,
                CoreCtx.os(allocator, allocator, std.testing.io),
                .lss,
            );
            defer coord.deinit();
            coord.enable_hosted_transform = true;
            var arena_impl = base.SingleThreadArena.init(allocator);
            defer arena_impl.deinit();
            try coord.start();
            try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
            try coord.coordinatorLoop();
            try std.testing.expect(!coord.hasUserErrors());
            const app = coord.appRootCheckedArtifact();
            var roots = std.ArrayList(CheckedArtifact.RootRequest).empty;
            defer roots.deinit(allocator);
            for (app.root_requests.requests.items()) |request| {
                if (request.kind == .test_expect) try roots.append(allocator, request);
            }
            try std.testing.expectEqual(@as(usize, 1), roots.items.len);
            var metrics = lir.CheckedPipeline.WorkMetrics{};
            const target: lir.CheckedPipeline.TargetConfig = .{
                .target_usize = width,
                .inline_expects = consumer.inline_expects,
                .work_metrics = &metrics,
                .post_check_executor = coord.postCheckExecutor(),
            };
            const requests: lir.CheckedPipeline.RootRequestSet = .{ .requests = roots.items };
            coord.runtime_lowering = .{ .target = target, .explicit_roots = requests, .root_module = app };
            try coord.finishCheckedProgram(.none);
            try std.testing.expect(!coord.hasUserErrors());
            const session = &coord.program_session.?;
            // The Solved program evaluates the pending `answer`, so the
            // runtime consumer continues a program specialized once more from
            // the stored value, which registers no literal root: one
            // specialization for the evaluation and one for the runtime
            // program, whatever the workers and target width.
            try std.testing.expect(session.runtime_stages == .respecialized);
            try std.testing.expect(session.runtime_stages.respecialized == null);
            const stage_count: u32 = if (session.completed) |*completed| @intCast(completed.programs().len) else 0;
            try std.testing.expect(stage_count != 0);
            try std.testing.expect(session.runtime_prepared != null);
            try std.testing.expectEqual(@as(u32, 2), metrics.monotype_runs);
            try std.testing.expectEqual(@as(u32, 2), metrics.solved_runs);
            try std.testing.expectEqual(stage_count, metrics.lir_continuations);
            var runtime = try session.takeRuntime(allocator, requests, target);
            defer runtime.deinit();
            try std.testing.expectEqual(@as(u32, 2), metrics.monotype_runs);
            try std.testing.expectEqual(@as(u32, 2), metrics.solved_runs);
            try std.testing.expectEqual(stage_count + 1, metrics.lir_continuations);
            try std.testing.expectEqual(@as(usize, 1), runtime.lir_result.root_procs.items.len);
            // The runtime consumer lowers its own continuation, where the
            // completed scalar is a literal, so no value slot survives.
            var value_exports: usize = 0;
            if (runtime.frozen_static_data) |frozen| {
                for (frozen.exports) |item| {
                    if (item.value_id != null) value_exports += 1;
                }
            }
            var slot_reads: usize = 0;
            var literal_answers: usize = 0;
            // Separate consumers compact before ARC, which can leave replaced
            // statements in the store. Count only the emitted procedure bodies.
            const store = &runtime.lir_result.store;
            var work: std.ArrayList(lir.LIR.CFStmtId) = .empty;
            defer work.deinit(allocator);
            var visited = collections.DenseMap(lir.LIR.CFStmtId, void).init(allocator);
            defer visited.deinit();
            for (0..store.procSpecCount()) |proc_index| {
                const proc = store.getProcSpec(@fromBackingInt(@intCast(proc_index)));
                if (proc.body.get()) |body| try work.append(allocator, body);
            }
            while (work.pop()) |stmt_id| {
                if ((try visited.getOrPut(stmt_id)).found_existing) continue;
                try lir.BodyClone.appendSuccessors(store, &work, stmt_id, allocator);
                const stmt = store.getCFStmt(stmt_id);
                if (stmt != .assign_literal) continue;
                switch (stmt.assign_literal.value) {
                    .static_data => slot_reads += 1,
                    .i128_literal => |literal_id| blk_literal: {
                        const literal = store.stmtRow(literal_id);
                        break :blk_literal if (literal.value == 42) {
                            literal_answers += 1;
                        };
                    },
                    .i64_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref => {},
                }
            }
            try std.testing.expectEqual(@as(usize, 0), value_exports);
            try std.testing.expectEqual(@as(usize, 0), slot_reads);
            try std.testing.expectEqual(@as(usize, 1), literal_answers);
        }
    }
}

test "successful compile-time dbg replays from warm checked cache without evaluation" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    try writeCacheKeyPurityFixture(&tmp_dir, "debug_cache");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "debug_cache/app/Helper.roc",
        .data =
        \\Helper := [].{
        \\    value : I64
        \\    value = {
        \\        dbg "successful cached dbg"
        \\        42
        \\    }
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "debug_cache/app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\import Helper
        \\main! = |_args| {
        \\    Echo.line!(Str.inspect(Helper.value))
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "debug_cache/app/main.roc", allocator);
    defer allocator.free(app_path);
    const Capture = struct {
        bytes: [4096]u8 = undefined,
        len: usize = 0,
        fn write(raw: ?*anyopaque, _: std.Io, bytes: []const u8) CoreCtx.StdioError!void {
            const self: *@This() = @ptrCast(@alignCast(raw.?));
            if (self.len + bytes.len > self.bytes.len) return error.IoError;
            @memcpy(self.bytes[self.len..][0..bytes.len], bytes);
            self.len += bytes.len;
        }
    };
    var captures: [2]Capture = .{ .{}, .{} };
    const builtin_modules = try sharedBuiltinModules();
    var helper_key: ?CheckedArtifact.CheckedModuleArtifactKey = null;
    for (&captures, 0..) |*capture, run_index| {
        var ctx = CoreCtx.os(allocator, allocator, std.testing.io);
        ctx.ctx = capture;
        ctx.vtable.writeStderr = Capture.write;
        var cache_manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache_dir }, ctx);
        defer cache_manager.deinit();
        var coord = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), builtin_modules, compiler_identity.compiler_compatibility_id, &cache_manager, ctx, .lss);
        defer coord.deinit();
        coord.enable_hosted_transform = true;
        var arena_impl = base.SingleThreadArena.init(allocator);
        defer arena_impl.deinit();
        try coord.start();
        try coord.discoverAppFromPath(arena_impl.allocator(), .{ .entry_path = app_path });
        try coord.coordinatorLoop();
        try coord.finishCheckedProgram(.none);
        try std.testing.expect(!coord.hasUserErrors());
        var debug_packages = coord.packages.iterator();
        while (debug_packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*mod| {
                if (std.mem.eql(u8, mod.name, "Helper")) {
                    try std.testing.expectEqual(@as(usize, 0), mod.reports.items.len);
                }
            }
        }
        if (helper_key == null) {
            var packages = coord.packages.iterator();
            while (packages.next()) |package| {
                for (package.value_ptr.*.modules.items) |*mod| {
                    if (std.mem.eql(u8, mod.name, "Helper")) helper_key = mod.checkedArtifact().?.key;
                }
            }
        }
        try std.testing.expect(helper_key != null);
        const maybe_artifact = coord.checkedArtifactByKey(helper_key.?.digest());
        try std.testing.expect(maybe_artifact != null);
        const artifact = maybe_artifact.?;
        try std.testing.expectEqual(@as(usize, 1), artifact.compile_time_debug.entries.items().len);
        try std.testing.expect(std.mem.find(u8, capture.bytes[0..capture.len], "successful cached dbg") != null);
        if (run_index == 1) {
            try std.testing.expect(coord.cache_hits > 0);
            try std.testing.expect(artifact.serialized_backing != null);
            try std.testing.expectEqualStrings(captures[0].bytes[0..captures[0].len], capture.bytes[0..capture.len]);
            // The helper remains backed by its serialized cache artifact:
            // its observed root was replayed, never prepared for evaluation.
            // Other modules may still need platform-related finalization.
            try std.testing.expectEqual(.finalized, artifact.evaluation_state);
        }
    }
}

test "bidi rejected dependencies fail identically with cold warm and disabled caches" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache_dir = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache_dir);
    const unsafe_helper = helper_module_source ++ "\n# \u{202e}\u{2066}\u{2069}\u{202c}\n";
    try writeImporterFixture(&tmp, "bidi", helper_module_source);
    const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "bidi/app/main.roc", allocator);
    defer allocator.free(app_path);
    // Prime successful entries, then change a dependency to forbidden source.
    // A previously checked importer must not hide the new rejection.
    var clean = try compileAppFacts(allocator, cache_dir, app_path);
    defer clean.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), clean.failed_modules);
    try writeImporterFixture(&tmp, "bidi", unsafe_helper);
    var cold = try compileAppFacts(allocator, cache_dir, app_path);
    defer cold.deinit(allocator);
    var warm = try compileAppFacts(allocator, cache_dir, app_path);
    defer warm.deinit(allocator);
    var uncached = try compileAppFacts(allocator, null, app_path);
    defer uncached.deinit(allocator);
    try std.testing.expect(std.mem.find(u8, cold.reports, "Bidirectional") != null or std.mem.find(u8, cold.reports, "bidirectional") != null);
    try std.testing.expectEqualStrings(cold.reports, warm.reports);
    try std.testing.expectEqualStrings(cold.reports, uncached.reports);
    var controls = base.bidi.Iterator{ .bytes = cold.reports };
    try std.testing.expect(controls.next() == null);
    // Rejected source must not acquire a successful checked identity.
    for ([_]*const CompiledBuildFacts{ &cold, &warm, &uncached }) |facts| {
        try std.testing.expectEqual(@as(usize, 1), facts.rejected_modules);
        try std.testing.expect(facts.failed_modules >= 2);
    }
    try std.testing.expectEqualSlices([32]u8, cold.artifact_keys, warm.artifact_keys);
    try std.testing.expectEqualSlices([32]u8, cold.artifact_keys, uncached.artifact_keys);
}

test "app discovery rejects a repeated package shorthand before registering packages" {
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const ctx = CoreCtx.os(gpa, gpa, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();
    try tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data = "app [main!] { dep: \"./a/main.roc\", dep: \"./b/main.roc\" }\nmain! = |_args| Ok({})\n",
    });
    const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);
    var cache_manager = CacheManager.init(gpa, .{ .enabled = false }, ctx);
    defer cache_manager.deinit();
    var coord = try Coordinator.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), builtin_modules, compiler_identity.compiler_compatibility_id, &cache_manager, ctx, .lss);
    defer coord.deinit();
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    try std.testing.expectError(error.HeaderParseFailed, coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path }));
    try std.testing.expect(coord.hasUserErrors());
    try std.testing.expectEqual(@as(usize, 0), coord.total_remaining);
    try std.testing.expectEqual(@as(u32, 1), coord.packages.count());
    var reports = coord.iterReports();
    const entry = reports.next().?;
    try std.testing.expectEqualStrings("main", entry.module_name);
    try std.testing.expectEqualStrings("Duplicate Package Shorthand", entry.report.title);
    try std.testing.expect(reports.next() == null);
}

test "app discovery retains tokenizer rejection reports before platform resolution" {
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const ctx = CoreCtx.os(gpa, gpa, std.testing.io);
    const builtin_modules = try sharedBuiltinModules();
    for ([_][]const u8{ "42 # \u{202e}", "0X42" }, 0..) |expression, i| {
        const source = try std.fmt.allocPrint(gpa, "app [main!] {{ pf: platform \"./missing/main.roc\" }}\nmain! = {s}\n", .{expression});
        defer gpa.free(source);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "main.roc", .data = source });
        const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
        defer gpa.free(app_path);
        var cache_manager = CacheManager.init(gpa, .{ .enabled = false }, ctx);
        defer cache_manager.deinit();
        var coord = try Coordinator.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), builtin_modules, compiler_identity.compiler_compatibility_id, &cache_manager, ctx, .lss);
        defer coord.deinit();
        var arena = base.SingleThreadArena.init(gpa);
        defer arena.deinit();
        try std.testing.expectError(error.SourceTokenizationFailed, coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path }));
        try std.testing.expect(coord.hasUserErrors());
        try std.testing.expectEqual(@as(usize, 0), coord.total_remaining);
        try std.testing.expectEqual(@as(u32, 1), coord.packages.count());
        var reports = coord.iterReports();
        const entry = reports.next().?;
        try std.testing.expectEqualStrings("main", entry.module_name);
        try std.testing.expectEqualStrings(if (i == 0) "Bidirectional Control in Source" else "Uppercase Base", entry.report.title);
        var rendered = std.Io.Writer.Allocating.init(gpa);
        defer rendered.deinit();
        try reporting.renderReportToPlain(entry.report, &rendered.writer, reporting.ReportingConfig.initForTesting());
        if (i == 0) {
            try std.testing.expect(std.mem.find(u8, rendered.written(), "U+202E") != null);
            try std.testing.expect(std.mem.find(u8, rendered.written(), "main.roc:2:") != null);
        }
        try std.testing.expect(reports.next() == null);
    }
}

test "compile-time values remain correct after an imported test edit" {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const source =
        \\app [answer] { pf: platform "./platform.roc" }
        \\import Value
        \\answer = Value.get({})
        \\fixed = 17.I64
        \\wrapped = Value.Token.Token(3.I64)
    ;
    const dependency =
        \\Value := {}.{
        \\    Token := [Token(I64)]
        \\    get : {} -> I64
        \\    get = |_| 41.I64
        \\}
    ;
    try writeReuseFixture(&tmp, source);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Value.roc", .data = dependency });
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(app);
    var first = try compileForReuse(allocator, cache, app);
    defer first.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 41), first.value("answer"));

    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Value.roc", .data = dependency ++ "\nexpect True\n" });
    var edited = try compileForReuse(allocator, cache, app);
    defer edited.deinit(allocator);
    try std.testing.expectEqual(@as(?i64, 41), edited.value("answer"));
    try std.testing.expectEqual(@as(?i64, 17), edited.value("fixed"));

    const changed = try std.mem.replaceOwned(u8, allocator, dependency, "41.I64", "42.I64");
    defer allocator.free(changed);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Value.roc", .data = changed });
    var implementation = try compileForReuse(allocator, cache, app);
    defer implementation.deinit(allocator);
    // Changing a method also changes the imported semantic type context,
    // so this case requires invalidation rather than a particular reuse count.
    try std.testing.expectEqual(@as(?i64, 42), implementation.value("answer"));
    try std.testing.expectEqual(@as(?i64, 17), implementation.value("fixed"));
}

test "application builds keep test bodies in discovery rather than runtime demand" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeCacheKeyPurityFixture(&tmp, "build_discovery");
    try tmp.dir.writeFile(std.testing.io, .{
        .sub_path = "build_discovery/app/main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\main! = |_args| Ok({})
        \\expect List.len([1.I64, 2, 3]) == 3
        \\expect List.len([4.I64, 5]) == 2
        ,
    });
    const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "build_discovery/app/main.roc", allocator);
    defer allocator.free(app_path);
    var coord = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, null, CoreCtx.os(allocator, allocator, std.testing.io), .lss);
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    const app = coord.appRootCheckedArtifact();
    const test_modules = [_]CheckedArtifact.CheckedModuleArtifactKey{app.key};
    coord.program_test_modules = &test_modules;
    coord.runtime_lowering = .{ .target = .{ .inline_expects = .run } };
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    const prepared = &coord.program_session.?.runtime_prepared.?;
    var runtime_count: usize = 0;
    for (prepared.program.lifted.rootsView()) |root| {
        try std.testing.expect(root.request.kind != .test_expect);
        if (root.request.abi != .compile_time) runtime_count += 1;
    }
    try std.testing.expect(runtime_count > 0);
}

test "test discovery after edits never hides invalid literals or observations" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeCacheKeyPurityFixture(&tmp, "discovery_cache");
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const app_path = try tmp.dir.realPathFileAlloc(std.testing.io, "discovery_cache/app/main.roc", allocator);
    defer allocator.free(app_path);
    const source =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\Word := { text : Str }.{
        \\    from_quote : Str -> Try(Word, [BadQuotedBytes(Str)])
        \\    from_quote = |text| if text == "bad" Err(BadQuotedBytes("rejected")) else Ok(Word.{ text })
        \\    show : Word -> Str
        \\    show = |word| word.text
        \\}
        \\label : a -> a where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\label = |_| "good"
        \\base = List.len([1.I64, 2, 3])
        \\add_base = |value| base + value
        \\total = add_base(3)
        \\main! = |_args| if total == 6 Ok({}) else crash "wrong total"
        \\expect {
        \\    word : Word
        \\    word = label(Word.{ text: "good" })
        \\    List.contains(List.map([1.U64, 2, 3], add_base), 6) and word.show() == "good"
        \\}
    ;
    const Run = struct {
        const Result = struct { errors: bool, observed: bool };
        fn run(gpa: Allocator, directory: []const u8, path: []const u8) error{ AbsolutePlatformPath, AccessDenied, BuiltinLowLevelAnnotationMustBeFunction, Canceled, CorruptArtifact, EmptyCode, FileNotFound, FlushInstructionCacheFailed, HeaderParseFailed, Internal, InvalidPackageHeader, InvalidPlatformPath, IoError, LockedMemoryLimitExceeded, LowLevelOperationsNotFound, MmapFailed, MprotectFailed, NotAnAppHeader, OutOfMemory, RuntimeError, SourceTokenizationFailed, StreamTooLong, SystemResources, ThreadQuotaExceeded, Unexpected, UnsupportedBuiltinAnnotationOnly, UnsupportedPackageSpec, UnsupportedPlatform, UnsupportedPlatformSpec, UnwindRegistrationFailed, VirtualAllocFailed, VirtualProtectFailed }!Result {
            var capture = StderrCapture{ .allocator = gpa };
            defer capture.bytes.deinit(gpa);
            var context = CoreCtx.os(gpa, gpa, std.testing.io);
            context.ctx = &capture;
            context.vtable.writeStderr = StderrCapture.write;
            var manager = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = directory }, context);
            defer manager.deinit();
            var coord = try Coordinator.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, context, .lss);
            defer coord.deinit();
            coord.enable_hosted_transform = true;
            var arena = base.SingleThreadArena.init(gpa);
            defer arena.deinit();
            try coord.start();
            try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = path });
            try coord.coordinatorLoop();
            const app = coord.appRootCheckedArtifact();
            const test_modules = [_]CheckedArtifact.CheckedModuleArtifactKey{app.key};
            coord.program_test_modules = &test_modules;
            coord.runtime_lowering = .{ .target = .{ .inline_expects = .run } };
            try coord.finishCheckedProgram(.executable_artifacts);
            return .{ .errors = coord.hasUserErrors(), .observed = std.mem.find(u8, capture.bytes.items, "discovery observation") != null };
        }
    };
    const relative = "discovery_cache/app/main.roc";
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = source });
    const cold = try Run.run(allocator, cache, app_path);
    try std.testing.expect(!cold.errors);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = source ++ "\n# unrelated edit\n" });
    const edited = try Run.run(allocator, cache, app_path);
    try std.testing.expect(!edited.errors);

    // Changing the conversion is visible even when the expect is unchanged.
    const invalid = try std.mem.replaceOwned(u8, allocator, source, "text == \"bad\"", "text == \"good\"");
    defer allocator.free(invalid);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = invalid });
    for (0..2) |_| {
        const result = try Run.run(allocator, cache, app_path);
        try std.testing.expect(result.errors);
    }
    const observing = try std.mem.replaceOwned(u8, allocator, source, "from_quote = |text| if text == \"bad\" Err(BadQuotedBytes(\"rejected\")) else Ok(Word.{ text })", "from_quote = |text| {\n        dbg \"discovery observation\"\n        Ok(Word.{ text })\n    }");
    defer allocator.free(observing);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = observing });
    for (0..2) |_| {
        const result = try Run.run(allocator, cache, app_path);
        try std.testing.expect(!result.errors);
        try std.testing.expect(result.observed);
    }
}

test "initializer evaluation after edits preserves errors observations and test positions" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeCacheKeyPurityFixture(&tmp, "validation_cache");
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "validation_cache/app/main.roc", allocator);
    defer allocator.free(path);
    const relative = "validation_cache/app/main.roc";
    const source =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\Foo := { value : I64 }.{
        \\    get = |foo| foo.value
        \\}
        \\make = |n| if n == 0 crash "initializer validation failed" else Foo.{ value: n + 1 }
        \\unused = make(41)
        \\main! = |_args| Ok({})
        \\expect 1.I64 + 1 == 2
        \\expect 3.I64 + 1 == 4
    ;
    const Run = struct {
        const Result = struct { evaluated: u64, errors: bool, observed: bool };
        fn run(gpa: Allocator, directory: []const u8, app_path: []const u8) error{ AbsolutePlatformPath, AccessDenied, BuiltinLowLevelAnnotationMustBeFunction, Canceled, CorruptArtifact, EmptyCode, FileNotFound, FlushInstructionCacheFailed, HeaderParseFailed, Internal, InvalidPackageHeader, InvalidPlatformPath, IoError, LockedMemoryLimitExceeded, LowLevelOperationsNotFound, MmapFailed, MprotectFailed, NotAnAppHeader, OutOfMemory, RuntimeError, SourceTokenizationFailed, StreamTooLong, SystemResources, TestExpectedEqual, TestUnexpectedResult, ThreadQuotaExceeded, Unexpected, UnsupportedBuiltinAnnotationOnly, UnsupportedPackageSpec, UnsupportedPlatform, UnsupportedPlatformSpec, UnwindRegistrationFailed, VirtualAllocFailed, VirtualProtectFailed }!Result {
            var capture = StderrCapture{ .allocator = gpa };
            defer capture.bytes.deinit(gpa);
            var context = CoreCtx.os(gpa, gpa, std.testing.io);
            context.ctx = &capture;
            context.vtable.writeStderr = StderrCapture.write;
            var manager = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = directory }, context);
            defer manager.deinit();
            var coord = try Coordinator.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, context, .lss);
            defer coord.deinit();
            coord.enable_hosted_transform = true;
            var arena = base.SingleThreadArena.init(gpa);
            defer arena.deinit();
            try coord.start();
            try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
            try coord.coordinatorLoop();
            // A checked-cache hit already replays evaluation failures here;
            // a miss reports them when finalization evaluates the roots.
            // The result below checks the completed build in either case.
            const app = coord.appRootCheckedArtifact();
            var roots = std.ArrayList(CheckedArtifact.RootRequest).empty;
            defer roots.deinit(gpa);
            var metadata = std.ArrayList(lir.CheckedPipeline.RootTestPlanMetadata).empty;
            defer metadata.deinit(gpa);
            for (app.root_requests.requests.items()) |request| {
                if (request.kind != .test_expect) continue;
                const index: u32 = @intCast(roots.items.len);
                try roots.append(gpa, request);
                try metadata.append(gpa, .{ .request_index = index, .root_order = index + 7, .result_index = index + 11, .module_index = 0, .root_index = index });
            }
            coord.runtime_lowering = .{ .root_module = app, .target = .{ .inline_expects = .run }, .explicit_roots = .{ .requests = roots.items, .test_plan_metadata = metadata.items } };
            try coord.finishCheckedProgram(.executable_artifacts);
            if (!coord.hasUserErrors()) if (coord.program_session.?.runtime_prepared) |prepared| {
                for (prepared.test_plan_metadata, 0..) |item, index| {
                    try std.testing.expectEqual(@as(u32, @intCast(index)), item.request_index);
                    try std.testing.expectEqual(@as(u32, @intCast(index + 7)), item.root_order);
                    try std.testing.expectEqual(@as(u32, @intCast(index + 11)), item.result_index);
                }
            };
            return .{ .evaluated = coord.ctfe_timing.snapshot().roots_evaluated, .errors = coord.hasUserErrors(), .observed = std.mem.find(u8, capture.bytes.items, "initializer observation") != null };
        }
    };
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = source });
    const cold = try Run.run(allocator, cache, path);
    try std.testing.expect(!cold.errors);
    try std.testing.expect(cold.evaluated > 0);
    for ([_][]const u8{ "\n# first edit\n", "\n# second edit\n" }) |edit| {
        const edited = try std.mem.concat(allocator, u8, &.{ source, edit });
        defer allocator.free(edited);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = edited });
        const result = try Run.run(allocator, cache, path);
        try std.testing.expect(!result.errors);
        try std.testing.expect(result.evaluated > 0);
    }
    // A new reader must see the initialized nominal value.
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = source ++ "\nexpect unused.get() == 42\n" });
    const reader = try Run.run(allocator, cache, path);
    try std.testing.expect(!reader.errors);
    try std.testing.expect(reader.evaluated > 0);
    const invalid = try std.mem.replaceOwned(u8, allocator, source, "make(41)", "make(0)");
    defer allocator.free(invalid);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = invalid });
    for (0..2) |_| try std.testing.expect((try Run.run(allocator, cache, path)).errors);
    const observing = try std.mem.replaceOwned(u8, allocator, source, "unused = make(41)", "unused = { dbg \"initializer observation\"\n make(41) }");
    defer allocator.free(observing);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = relative, .data = observing });
    for (0..2) |_| {
        const result = try Run.run(allocator, cache, path);
        try std.testing.expect(!result.errors);
        try std.testing.expect(result.observed);
    }
}

test "issue 12733: compile-time reads survive an import cascade" {
    const allocator = std.testing.allocator;
    // Both strategies must preserve values and replay after invalidation.
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var tmp = std.testing.tmpDir(.{});
        defer tmp.cleanup();
        const source =
            \\app [answer] { pf: platform "./platform.roc" }
            \\import Middle
            \\local = Middle.value
            \\answer = {
            \\    dbg local
            \\    local + 2.I64
            \\}
        ;
        const dependency =
            \\module [value, unrelated]
            \\value = 40.I64
            \\unrelated = |n| n + 1.I64
        ;
        try writeReuseFixture(&tmp, source);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = dependency });
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Middle.roc", .data =
            \\module [value]
            \\import Leaf
            \\value = Leaf.value
        });
        const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
        defer allocator.free(cache);
        const app = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
        defer allocator.free(app);
        var first = try compileForReuseWithStrategy(allocator, cache, app, null, strategy);
        defer first.deinit(allocator);
        try std.testing.expectEqual(@as(?i64, 42), first.value("answer"));
        try std.testing.expectEqualStrings("[dbg] 40\n", first.stderr);

        const edited = try std.mem.replaceOwned(u8, allocator, dependency, "n + 1.I64", "n + 2.I64");
        defer allocator.free(edited);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = edited });
        var warm = try compileForReuseWithStrategy(allocator, cache, app, null, strategy);
        defer warm.deinit(allocator);
        try std.testing.expect(!std.meta.eql(first.module_key, warm.module_key));
        try std.testing.expectEqual(@as(?i64, 42), warm.value("answer"));
        try std.testing.expectEqualStrings(first.stderr, warm.stderr);

        // Adding an earlier root changes dense root ids; the new checked
        // entry must record and replay the current reads.
        const renumbered = try std.mem.replaceOwned(u8, allocator, edited, "value = 40.I64", "extra = 9.I64\nvalue = 40.I64");
        defer allocator.free(renumbered);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = renumbered });
        var again = try compileForReuseWithStrategy(allocator, cache, app, null, strategy);
        defer again.deinit(allocator);
        try std.testing.expectEqualStrings(first.stderr, again.stderr);

        // Changing an actual input must recompute every reader in the chain.
        const changed = try std.mem.replaceOwned(u8, allocator, edited, "40.I64", "50.I64");
        defer allocator.free(changed);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = changed });
        var invalidated = try compileForReuseWithStrategy(allocator, cache, app, null, strategy);
        defer invalidated.deinit(allocator);
        try std.testing.expectEqual(@as(?i64, 52), invalidated.value("answer"));
        try std.testing.expectEqualStrings("[dbg] 50\n", invalidated.stderr);
    }
}

test "Boxy checked constants share across checkouts and survive unrelated application edits" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", gpa);
    defer gpa.free(cache);
    const source =
        \\app [answer] { pf: platform "./platform.roc" }
        \\import Schema
        \\answer = Schema.count + 1.I64
    ;
    const schema =
        \\module [count]
        \\import Parser
        \\import "schema.sql" as sql : Str
        \\count = Parser.parse(sql)
    ;
    const parser =
        \\module [parse]
        \\parse = |text| Str.count_utf8_bytes(text).to_i64_wrap()
    ;
    for ([_][]const u8{ "checkout-a", "different/checkout-b" }) |directory| {
        try tmp.dir.createDirPath(std.testing.io, directory);
        var dir = try tmp.dir.openDir(std.testing.io, directory, .{});
        defer dir.close(std.testing.io);
        try dir.writeFile(std.testing.io, .{ .sub_path = "app.roc", .data = source });
        try dir.writeFile(std.testing.io, .{ .sub_path = "platform.roc", .data = reuse_platform });
        try dir.writeFile(std.testing.io, .{ .sub_path = "Schema.roc", .data = schema });
        try dir.writeFile(std.testing.io, .{ .sub_path = "Parser.roc", .data = parser });
        try dir.writeFile(std.testing.io, .{ .sub_path = "schema.sql", .data = "abc" });
    }
    const Run = struct {
        const Result = struct { key: [32]u8, cached: bool, stored_before_evaluation: bool, value: i64 };
        fn run(allocator: Allocator, directory: []const u8, path: []const u8) (CoordinatorError || eval.BuiltinModules.InitError || Allocator.Error || std.Thread.SpawnError || Coordinator.AppDiscoveryError || error{TestUnexpectedResult})!Result {
            const core = CoreCtx.os(allocator, allocator, std.testing.io);
            var manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = directory }, core);
            defer manager.deinit();
            var coord = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, core, .boxy);
            defer coord.deinit();
            coord.enable_hosted_transform = true;
            var arena = base.SingleThreadArena.init(allocator);
            defer arena.deinit();
            try coord.start();
            try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = path });
            try coord.coordinatorLoop();
            try std.testing.expect(!coord.hasUserErrors());
            var found: ?*CheckedArtifact.CheckedModuleArtifact = null;
            var modules = coord.checked_artifact_index.valueIterator();
            while (modules.next()) |location| {
                const artifact = location.module().checkedArtifact().?;
                if (std.mem.eql(u8, artifact.moduleEnvConst().module_name, "Schema")) found = artifact;
            }
            const artifact = found orelse return error.TestUnexpectedResult;
            const root_id = root: for (artifact.compile_time_roots.roots.items()) |root| {
                if (root.source != .def) continue;
                const env = artifact.moduleEnvConst();
                const pattern = env.store.patternAs(env.store.getDef(root.source.def).pattern, .assign);
                if (pattern != null and std.mem.eql(u8, env.getIdent(pattern.?.ident), "count")) break :root root.id;
            } else return error.TestUnexpectedResult;
            const cached = artifact.module_env == .cached_entry;
            const stored = artifact.compile_time_roots.root(root_id).payload == .const_node;
            try coord.finishCheckedProgram(.executable_artifacts);
            try std.testing.expect(!coord.hasUserErrors());
            const root = artifact.compile_time_roots.root(root_id);
            try std.testing.expect(root.payload == .const_node);
            const value = testStoredI64(artifact, root.payload.const_node) orelse return error.TestUnexpectedResult;
            return .{ .key = artifact.key.bytes, .cached = cached, .stored_before_evaluation = stored, .value = value };
        }
    };
    const first_path = try tmp.dir.realPathFileAlloc(std.testing.io, "checkout-a/app.roc", gpa);
    defer gpa.free(first_path);
    const second_path = try tmp.dir.realPathFileAlloc(std.testing.io, "different/checkout-b/app.roc", gpa);
    defer gpa.free(second_path);
    const cold = try Run.run(gpa, cache, first_path);
    try std.testing.expect(!cold.cached and !cold.stored_before_evaluation);
    try std.testing.expectEqual(@as(i64, 3), cold.value);
    const moved = try Run.run(gpa, cache, second_path);
    try std.testing.expect(moved.cached and moved.stored_before_evaluation);
    try std.testing.expectEqualSlices(u8, &cold.key, &moved.key);
    try std.testing.expectEqual(cold.value, moved.value);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "different/checkout-b/app.roc", .data = source ++ "\nunrelated = 123.I64\n" });
    const edited = try Run.run(gpa, cache, second_path);
    try std.testing.expect(edited.cached and edited.stored_before_evaluation);
    try std.testing.expectEqualSlices(u8, &cold.key, &edited.key);
    try std.testing.expectEqual(cold.value, edited.value);
    // Replacing an imported file at the same path changes the checked identity.
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "different/checkout-b/schema.sql", .data = "abcde" });
    const input_changed = try Run.run(gpa, cache, second_path);
    try std.testing.expect(!input_changed.cached and !input_changed.stored_before_evaluation);
    try std.testing.expect(!std.mem.eql(u8, &cold.key, &input_changed.key));
    try std.testing.expectEqual(@as(i64, 5), input_changed.value);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "different/checkout-b/Parser.roc", .data = parser ++ " + 10.I64\n" });
    const parser_changed = try Run.run(gpa, cache, second_path);
    try std.testing.expect(!parser_changed.cached and !parser_changed.stored_before_evaluation);
    try std.testing.expect(!std.mem.eql(u8, &input_changed.key, &parser_changed.key));
    try std.testing.expectEqual(@as(i64, 15), parser_changed.value);
}

const CheckOnlyError = CoordinatorError || eval.BuiltinModules.InitError || std.Thread.SpawnError || Coordinator.AppDiscoveryError ||
    std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError || error{ TestUnexpectedResult, TestExpectedEqual };

/// What a check of the `writeCheckOnlyFixture` app showed.
const CheckOnlyRun = struct {
    /// Whether the unit scheduler was asked for each module's object by the
    /// time checking completed.
    helper: bool,
    unused: bool,
    plain: bool,
    scaled: bool,
    /// Whether `Plain`'s value-form root, and `Chain`'s root, were complete
    /// when checking completed.
    plain_complete_after_checking: bool,
    chain_complete_after_checking: bool,
    /// The app's value after evaluation, when evaluated.
    answer: ?i64,
};

/// An app whose `Scaled` module has a root the `.boxy` evaluator runs,
/// reading `Helper`, whose `Chain` module has one reading `Scaled`'s value,
/// and whose `Plain` module has only a value-form root and imports `Unused`.
fn writeCheckOnlyFixture(tmp: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try writeReuseFixture(tmp,
        \\app [answer] { pf: platform "./platform.roc" }
        \\import Scaled
        \\import Plain
        \\import Chain
        \\answer = Scaled.value + Plain.count + Chain.doubled
    );
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Chain.roc", .data =
        \\module [doubled]
        \\import Scaled
        \\doubled = Scaled.value * 2.I64
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Scaled.roc", .data =
        \\module [value, table]
        \\import Helper
        \\value = Helper.double(21.I64)
        \\table = [Helper.double(1.I64), Helper.double(2.I64)]
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Helper.roc", .data =
        \\module [double]
        \\double = |n| n * 2
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Plain.roc", .data =
        \\module [count, wrap]
        \\import Unused
        \\count = 3.I64
        \\wrap = |x| Unused.same(x)
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Unused.roc", .data =
        \\module [same]
        \\same = |x| x
    });
}

/// Check the app at `path` under the cache at `cache`, with evaluation
/// during checking when `during_checking`, and evaluate it when `evaluate`.
fn runCheckOnly(
    allocator: Allocator,
    mode: Mode,
    max_threads: usize,
    path: []const u8,
    cache: []const u8,
    during_checking: bool,
    evaluate: bool,
) CheckOnlyError!CheckOnlyRun {
    const core = CoreCtx.os(allocator, allocator, std.testing.io);
    var manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache }, core);
    defer manager.deinit();
    var coord = try Coordinator.init(allocator, mode, max_threads, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, core, .boxy);
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    coord.evaluate_during_checking = during_checking;
    coord.boxy_object_lowering = .{
        .target = roc_target.RocTarget.detectNative(),
        .config = .{
            .specialization_strategy = .boxy,
            .erased_capture_prefix = @import("builtins").erased_callable.hot_reload_capture_prefix_size,
            .owned_proc_signatures = true,
        },
        .opt = "dev",
        .inline_expects = false,
    };
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try std.testing.expectEqual(during_checking, coord.early_evaluation != null);
    const objects = &(coord.boxy_objects orelse return error.TestUnexpectedResult);
    const Named = struct {
        fn artifact(c: *Coordinator, name: []const u8) error{TestUnexpectedResult}!*CheckedArtifact.CheckedModuleArtifact {
            var modules = c.checked_artifact_index.valueIterator();
            while (modules.next()) |location| {
                const candidate = location.module().checkedArtifact().?;
                if (std.mem.eql(u8, candidate.moduleEnvConst().module_name, name)) return candidate;
            }
            return error.TestUnexpectedResult;
        }
        fn offered(o: *const BoxyObjects, a: *const CheckedArtifact.CheckedModuleArtifact) bool {
            return o.units.contains(a.key.bytes) or o.records.contains(a.key.bytes);
        }
    };
    const scaled = try Named.artifact(&coord, "Scaled");
    const plain = try Named.artifact(&coord, "Plain");
    var result: CheckOnlyRun = .{
        .helper = Named.offered(objects, try Named.artifact(&coord, "Helper")),
        .unused = Named.offered(objects, try Named.artifact(&coord, "Unused")),
        .plain = Named.offered(objects, plain),
        .scaled = Named.offered(objects, scaled),
        .plain_complete_after_checking = !plain.hasUnevaluatedRequests(.boxy),
        .chain_complete_after_checking = !(try Named.artifact(&coord, "Chain")).hasUnevaluatedRequests(.boxy),
        .answer = null,
    };
    if (!evaluate) return result;
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    try std.testing.expect(!scaled.hasUnevaluatedRequests(.boxy));
    try std.testing.expect(!plain.hasUnevaluatedRequests(.boxy));
    const app = try Named.artifact(&coord, "app");
    for (app.compile_time_roots.roots.items()) |root| {
        if (root.payload != .const_node) continue;
        if (testStoredI64(app, root.payload.const_node)) |answer| result.answer = answer;
    }
    return result;
}

/// Compile the `writeCheckOnlyFixture` app at `path` without a cache, for a
/// link that reads the compilation's units when `links`, and return the
/// app's value and whether `Helper`'s object was kept for the link.
fn runWithoutCache(allocator: Allocator, mode: Mode, max_threads: usize, path: []const u8, links: bool) CheckOnlyError!struct { answer: ?i64, scheduled: bool, helper_kept: bool } {
    const core = CoreCtx.os(allocator, allocator, std.testing.io);
    var coord = try Coordinator.init(allocator, mode, max_threads, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, null, core, .boxy);
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    coord.boxy_object_lowering = .{
        .target = roc_target.RocTarget.detectNative(),
        .config = .{
            .specialization_strategy = .boxy,
            .erased_capture_prefix = @import("builtins").erased_callable.hot_reload_capture_prefix_size,
            .owned_proc_signatures = true,
        },
        .opt = "dev",
        .inline_expects = false,
        .links = links,
    };
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    var answer: ?i64 = null;
    var helper_kept = false;
    var modules = coord.checked_artifact_index.valueIterator();
    while (modules.next()) |location| {
        const artifact = location.module().checkedArtifact().?;
        try std.testing.expect(!artifact.hasUnevaluatedRequests(.boxy));
        const name = artifact.moduleEnvConst().module_name;
        if (std.mem.eql(u8, name, "Helper")) if (coord.boxy_objects) |*objects| if (objects.records.get(artifact.key.bytes)) |known| {
            helper_kept = known.object != null and !known.restored;
        };
        if (!std.mem.eql(u8, name, "app")) continue;
        for (artifact.compile_time_roots.roots.items()) |root| {
            if (root.payload != .const_node) continue;
            if (testStoredI64(artifact, root.payload.const_node)) |value| answer = value;
        }
    }
    return .{ .answer = answer, .scheduled = coord.boxy_objects != null, .helper_kept = helper_kept };
}

test "without a cache, a compilation builds module objects exactly when its link reads them" {
    if (comptime eval.CompileTimeFinalization.compilerHostMustUseInterpreterForCtfe()) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeCheckOnlyFixture(&tmp);
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    for ([_]struct { Mode, usize }{ .{ .single_threaded, 1 }, .{ .multi_threaded, 4 } }) |threads| {
        const mode, const max_threads = threads;
        const linking = try runWithoutCache(allocator, mode, max_threads, path, true);
        try std.testing.expectEqual(@as(?i64, 129), linking.answer);
        try std.testing.expect(linking.scheduled);
        try std.testing.expect(linking.helper_kept);
        // Nothing but the evaluation would read the objects, so it runs as
        // the whole program.
        const checking = try runWithoutCache(allocator, mode, max_threads, path, false);
        try std.testing.expectEqual(@as(?i64, 129), checking.answer);
        try std.testing.expect(!checking.scheduled);
    }
}

/// The `I64` a test's stored constant `node` of `artifact` holds, or null
/// when it holds another value.
fn testStoredI64(artifact: *const CheckedModuleArtifact, node: CheckedArtifact.ConstNodeId) ?i64 {
    const image = artifact.const_store.imageOf(node) orelse return null;
    const literal = artifact.const_store.imageLiteral(image) orelse return null;
    return switch (literal) {
        .scalar => |scalar| if (scalar == .i64) scalar.i64 else null,
        .tag, .str => null,
    };
}

/// The cache files under `parent`'s `cache`, by file name, with their bytes.
fn cacheFiles(allocator: Allocator, parent: std.Io.Dir, cache: []const u8) (std.Io.Dir.OpenError || std.Io.Dir.SelectiveWalker.Error || std.Io.Dir.ReadFileAllocError)!std.StringArrayHashMapUnmanaged([]const u8) {
    var files = std.StringArrayHashMapUnmanaged([]const u8).empty;
    var dir = try parent.openDir(std.testing.io, cache, .{ .iterate = true });
    defer dir.close(std.testing.io);
    var walker = try dir.walk(allocator);
    defer walker.deinit();
    while (try walker.next(std.testing.io)) |entry| {
        if (entry.kind != .file) continue;
        const bytes = try entry.dir.readFileAlloc(std.testing.io, entry.basename, allocator, .unlimited);
        try files.put(allocator, try allocator.dupe(u8, entry.basename), bytes);
    }
    return files;
}

fn freeCacheFiles(allocator: Allocator, files: *std.StringArrayHashMapUnmanaged([]const u8)) void {
    var it = files.iterator();
    while (it.next()) |entry| {
        allocator.free(entry.key_ptr.*);
        allocator.free(entry.value_ptr.*);
    }
    files.deinit(allocator);
}

fn expectCheckOnlyRun(mode: Mode, max_threads: usize) (CheckOnlyError || std.Io.Dir.OpenError || std.Io.Dir.SelectiveWalker.Error || std.Io.Dir.ReadFileAllocError)!void {
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeCheckOnlyFixture(&tmp);
    try tmp.dir.createDirPath(std.testing.io, "serial");
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    const overlapped_cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(overlapped_cache);
    const serial_cache = try tmp.dir.realPathFileAlloc(std.testing.io, "serial", allocator);
    defer allocator.free(serial_cache);
    // `Scaled`'s program runs against `Helper`'s object, which is asked for
    // as soon as `Scaled` is checked. `Plain`'s only root is value-form, so
    // the evaluation during checking completes it.
    const overlapped = try runCheckOnly(allocator, mode, max_threads, path, overlapped_cache, true, true);
    try std.testing.expect(overlapped.helper);
    try std.testing.expect(overlapped.plain_complete_after_checking);
    // A coordinator without workers runs no program while checking
    // continues, so `Scaled` stays pending there, and `Chain`, which sees
    // it, is not taken until it completes.
    if (mode == .single_threaded) try std.testing.expect(!overlapped.chain_complete_after_checking);
    try std.testing.expectEqual(@as(?i64, 129), overlapped.answer);
    // Without evaluation during checking, no root completes before
    // checking does, and no module with a root still to evaluate is
    // offered.
    const serial = try runCheckOnly(allocator, mode, max_threads, path, serial_cache, false, true);
    try std.testing.expect(serial.helper);
    try std.testing.expect(!serial.unused);
    try std.testing.expect(!serial.plain);
    try std.testing.expect(!serial.scaled);
    try std.testing.expect(!serial.plain_complete_after_checking);
    try std.testing.expect(!serial.chain_complete_after_checking);
    try std.testing.expectEqual(@as(?i64, 129), serial.answer);
    // Both write the same cache entries, byte for byte.
    var overlapped_files = try cacheFiles(allocator, tmp.dir, "cache");
    defer freeCacheFiles(allocator, &overlapped_files);
    var serial_files = try cacheFiles(allocator, tmp.dir, "serial");
    defer freeCacheFiles(allocator, &serial_files);
    try std.testing.expectEqual(serial_files.count(), overlapped_files.count());
    var serial_it = serial_files.iterator();
    while (serial_it.next()) |entry| {
        const other = overlapped_files.get(entry.key_ptr.*) orelse return error.TestUnexpectedResult;
        try std.testing.expectEqualSlices(u8, entry.value_ptr.*, other);
    }
}

test "a check-only compilation evaluates during checking and writes the cache entries a serial evaluation writes" {
    if (is_freestanding) return error.SkipZigTest;
    try expectCheckOnlyRun(.single_threaded, 1);
}

test "a multi-threaded check-only compilation evaluates during checking and writes the cache entries a serial evaluation writes" {
    if (is_freestanding or !threads_available) return error.SkipZigTest;
    try expectCheckOnlyRun(.multi_threaded, 4);
}

/// What one compilation of the `writeEditLoopFixture` app showed: the app's
/// value, and for `Leaf` and `Mid` whether their objects were restored from
/// the cache rather than built.
const EditLoopRun = struct {
    answer: ?i64,
    /// Null when the compilation needed no object of the module: nothing
    /// left to evaluate ran against it.
    leaf_restored: ?bool,
    mid_restored: ?bool,
};

/// An app whose value `Mid` computes by calling `Leaf`: an exposed function
/// with a private helper, a generic exposed function, an exposed function
/// whose parameter's ownership an edit can change, a method `Mid`
/// dispatches to, an exposed constant, and an exposed constant holding a
/// function value.
const edit_loop_leaf =
    \\module [bump, twice, label, limit, handlers, spare, Counter]
    \\
    \\helper : I64 -> I64
    \\helper = |n| n + 1
    \\
    \\bump : I64 -> I64
    \\bump = |n| helper(n) * 10
    \\
    \\twice = |f, x| f(f(x))
    \\
    \\label : Str -> Str
    \\label = |s| s
    \\
    \\limit : I64
    \\limit = 5
    \\
    \\spare : I64 -> I64
    \\spare = |n| n - 1
    \\
    \\adder : I64 -> (I64 -> I64)
    \\adder = |n| |x| x + n
    \\
    \\handlers : List(I64 -> I64)
    \\handlers = [adder(100)]
    \\
    \\Counter := { n : I64 }.{
    \\    get : Counter -> I64
    \\    get = |c| c.n
    \\
    \\    tagged : Counter, Str -> I64
    \\    tagged = |c, s| Str.count_utf8_bytes(s).to_i64_wrap() + c.n
    \\}
    \\
;

fn writeEditLoopFixture(tmp: *std.testing.TmpDir) (std.Io.Dir.CreateDirPathError || std.Io.Dir.WriteFileError)!void {
    try writeReuseFixture(tmp,
        \\app [answer] { pf: platform "./platform.roc" }
        \\import Mid
        \\answer = Mid.run(1)
    );
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Mid.roc", .data =
        \\module [run]
        \\import Leaf
        \\
        \\run : I64 -> I64
        \\run = |n| {
        \\    c : Leaf.Counter
        \\    c = { n: n }
        \\    from_handler = match Leaf.handlers {
        \\        [f] => f(n)
        \\        _ => 0
        \\    }
        \\    Leaf.bump(n) + Leaf.twice(|x| x * 2, n) + c.get() + c.tagged("ab") + Leaf.limit + from_handler + Str.count_utf8_bytes(Leaf.label("abc")).to_i64_wrap()
        \\}
    });
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = edit_loop_leaf });
}

/// Compile the `writeEditLoopFixture` app at `path` under the cache at
/// `cache` with `.boxy` objects, evaluating its value from them.
fn runEditLoop(allocator: Allocator, path: []const u8, cache: []const u8) CheckOnlyError!EditLoopRun {
    const core = CoreCtx.os(allocator, allocator, std.testing.io);
    var manager = CacheManager.init(allocator, .{ .enabled = true, .cache_dir = cache }, core);
    defer manager.deinit();
    var coord = try Coordinator.init(allocator, .single_threaded, 1, roc_target.RocTarget.detectNative(), try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, core, .boxy);
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    coord.boxy_object_lowering = .{
        .target = roc_target.RocTarget.detectNative(),
        .config = .{
            .specialization_strategy = .boxy,
            .erased_capture_prefix = @import("builtins").erased_callable.hot_reload_capture_prefix_size,
            .owned_proc_signatures = true,
        },
        .opt = "dev",
        .inline_expects = false,
    };
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    const objects = &(coord.boxy_objects orelse return error.TestUnexpectedResult);
    const Named = struct {
        fn artifact(c: *Coordinator, name: []const u8) error{TestUnexpectedResult}!*CheckedArtifact.CheckedModuleArtifact {
            var modules = c.checked_artifact_index.valueIterator();
            while (modules.next()) |location| {
                const candidate = location.module().checkedArtifact().?;
                if (std.mem.eql(u8, candidate.moduleEnvConst().module_name, name)) return candidate;
            }
            return error.TestUnexpectedResult;
        }
        fn restored(o: *const BoxyObjects, a: *const CheckedArtifact.CheckedModuleArtifact) ?bool {
            const record = o.records.get(a.key.bytes) orelse return null;
            return record.restored;
        }
    };
    var result: EditLoopRun = .{
        .answer = null,
        .leaf_restored = Named.restored(objects, try Named.artifact(&coord, "Leaf")),
        .mid_restored = Named.restored(objects, try Named.artifact(&coord, "Mid")),
    };
    const app = try Named.artifact(&coord, "app");
    for (app.compile_time_roots.roots.items()) |root| {
        if (root.payload != .const_node) continue;
        if (testStoredI64(app, root.payload.const_node)) |answer| result.answer = answer;
    }
    return result;
}

/// Replace the only occurrence of `from` in the edit-loop fixture's
/// `Leaf.roc` with `to`.
fn editLeaf(allocator: Allocator, tmp: *std.testing.TmpDir, from: []const u8, to: []const u8) (Allocator.Error || std.Io.Dir.ReadFileAllocError || std.Io.Dir.WriteFileError || error{TestUnexpectedResult})!void {
    const source = try tmp.dir.readFileAlloc(std.testing.io, "Leaf.roc", allocator, .unlimited);
    defer allocator.free(source);
    if (std.mem.count(u8, source, from) != 1) return error.TestUnexpectedResult;
    const edited = try std.mem.replaceOwned(u8, allocator, source, from, to);
    defer allocator.free(edited);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Leaf.roc", .data = edited });
}

const EditLoopError = CheckOnlyError || std.Io.Dir.ReadFileAllocError;

/// Apply `from` -> `to` to `Leaf.roc`, compile, and require `Leaf` rebuilt,
/// `Mid` restored or rebuilt as `mid_restored` says, and the app's value
/// `answer`.
fn expectLeafEdit(allocator: Allocator, tmp: *std.testing.TmpDir, path: []const u8, cache: []const u8, from: []const u8, to: []const u8, mid_restored: bool, answer: i64) EditLoopError!void {
    try editLeaf(allocator, tmp, from, to);
    const run = try runEditLoop(allocator, path, cache);
    try std.testing.expectEqual(@as(?bool, false), run.leaf_restored);
    try std.testing.expectEqual(@as(?bool, mid_restored), run.mid_restored);
    try std.testing.expectEqual(@as(?i64, answer), run.answer);
}

test "Boxy edits that leave a module's importer-visible interface alone rebuild only that module" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeEditLoopFixture(&tmp);
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    // 20 + 4 + 1 + 3 + 5 + 101 + 3
    const cold = try runEditLoop(allocator, path, cache);
    try std.testing.expectEqual(@as(?bool, false), cold.leaf_restored);
    try std.testing.expectEqual(@as(?bool, false), cold.mid_restored);
    try std.testing.expectEqual(@as(?i64, 137), cold.answer);

    // A statement added inside a private helper's body.
    try expectLeafEdit(allocator, &tmp, path, cache, "helper = |n| n + 1", "helper = |n| {\n    m = n + 2\n    m\n}", true, 147);
    // A new private function above the exposed ones, which moves every
    // later definition, expression and constant of the module.
    try expectLeafEdit(allocator, &tmp, path, cache, "helper : I64 -> I64\n", "extra : I64 -> I64\nextra = |s| s * 3\n\nhelper : I64 -> I64\n", true, 147);
    // An expression added inside an exposed function's body, its type
    // unchanged.
    try expectLeafEdit(allocator, &tmp, path, cache, "bump = |n| helper(n) * 10", "bump = |n| {\n    k = helper(n)\n    k * 10 + 1\n}", true, 148);
    // A lambda added inside a private helper.
    try expectLeafEdit(allocator, &tmp, path, cache, "extra = |s| s * 3", "extra = |s| List.map([s], |t| t * 3).len().to_i64_wrap()", true, 148);
    // A body change of the method `Mid` dispatches to.
    try expectLeafEdit(allocator, &tmp, path, cache, "get = |c| c.n", "get = |c| c.n + 1", true, 149);
    // The code of a function value an exposed constant holds, which lives
    // in `Leaf`'s object, not in the value `Mid` restores.
    try expectLeafEdit(allocator, &tmp, path, cache, "adder = |n| |x| x + n", "adder = |n| |x| x + n + 1", true, 150);
}

test "Boxy edits to what an importer reads rebuild the importer" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeEditLoopFixture(&tmp);
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const cold = try runEditLoop(allocator, path, cache);
    try std.testing.expectEqual(@as(?i64, 137), cold.answer);

    // An exposed function's parameter's ownership.
    try expectLeafEdit(allocator, &tmp, path, cache, "label = |s| s", "label = |s| Str.concat(s, \"!\")", false, 138);
    // An exposed constant's value.
    try expectLeafEdit(allocator, &tmp, path, cache, "limit = 5", "limit = 6", false, 139);
    // The ownership of a method `Mid` dispatches to.
    try expectLeafEdit(allocator, &tmp, path, cache, "Str.count_utf8_bytes(s).to_i64_wrap() + c.n", "Str.count_utf8_bytes(Str.concat(s, \"!\")).to_i64_wrap() + c.n", false, 140);
    // What a function value an exposed constant holds captures.
    try expectLeafEdit(allocator, &tmp, path, cache, "handlers = [adder(100)]", "handlers = [adder(200)]", false, 240);
    // A new private function above the exposed constant holding a function
    // value leaves the value, and so `Mid`, alone.
    try expectLeafEdit(allocator, &tmp, path, cache, "helper : I64 -> I64\n", "early : I64 -> I64\nearly = |s| s - 3\n\nhelper : I64 -> I64\n", true, 240);
    // Renaming an exposed function renames its worker, which every
    // importer's key covers, whether or not the importer calls it.
    try editLeaf(allocator, &tmp, "handlers, spare,", "handlers, spared,");
    try expectLeafEdit(allocator, &tmp, path, cache, "spare : I64 -> I64\nspare = |n|", "spared : I64 -> I64\nspared = |n|", false, 240);
}

test "Boxy private constants are no part of what importers are keyed on" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeEditLoopFixture(&tmp);
    // `bump` reads a private constant, whose value `Leaf`'s object holds.
    try editLeaf(allocator, &tmp, "bump = |n| helper(n) * 10", "bump = |n| helper(n) * scale\n\nscale : I64\nscale = 10");
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const cold = try runEditLoop(allocator, path, cache);
    try std.testing.expectEqual(@as(?i64, 137), cold.answer);
    // The private constant's value changes: `bump` returns 22.
    try expectLeafEdit(allocator, &tmp, path, cache, "scale = 10", "scale = 11", true, 139);
    // A new private constant.
    try expectLeafEdit(allocator, &tmp, path, cache, "scale : I64\n", "unused_constant : I64\nunused_constant = 3\n\nscale : I64\n", true, 139);
}

test "Boxy definitions sharing a name are distinct workers" {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try writeEditLoopFixture(&tmp);
    // A second `helper`, which canonicalization reports: `bump` calls the
    // first and `bump2` the second, and both are emitted, so each needs a
    // worker of its own.
    try editLeaf(allocator, &tmp, "twice = |f, x|", "helper = |n| n + 1000\n\nbump2 : I64 -> I64\nbump2 = |n| helper(n)\n\ntwice = |f, x|");
    try editLeaf(allocator, &tmp, "module [bump,", "module [bump, bump2,");
    const mid = try tmp.dir.readFileAlloc(std.testing.io, "Mid.roc", allocator, .unlimited);
    defer allocator.free(mid);
    const both = try std.mem.replaceOwned(u8, allocator, mid, "Leaf.bump(n) +", "Leaf.bump(n) + Leaf.bump2(n) +");
    defer allocator.free(both);
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "Mid.roc", .data = both });
    const path = try tmp.dir.realPathFileAlloc(std.testing.io, "app.roc", allocator);
    defer allocator.free(path);
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", allocator);
    defer allocator.free(cache);
    const cold = try runEditLoop(allocator, path, cache);
    try std.testing.expectEqual(@as(?i64, 1138), cold.answer);
    try expectLeafEdit(allocator, &tmp, path, cache, "helper : I64 -> I64\n", "extra : I64 -> I64\nextra = |s| s * 3\n\nhelper : I64 -> I64\n", true, 1138);
}

test "Boxy no-object notifications settle both sides of a pending diamond" {
    if (is_freestanding or eval.CompileTimeFinalization.compilerHostMustUseInterpreterForCtfe()) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.createDirPath(std.testing.io, "cache");
    for ([_][2][]const u8{
        .{ "Child", "module [same]\nsame = |s| s" },
        .{ "Host", "import Child\nHost := [].{ line! : Str => {} }" },
        .{ "Left", "module [left!]\nimport Host\nleft! = |s| Host.line!(s)" },
        .{ "Right", "module [right!]\nimport Host\nright! = |s| Host.line!(s)" },
        .{ "Both", "module [both!]\nimport Left\nimport Right\nboth! = |s| { Left.left!(s)\nRight.right!(s) }" },
        .{ "Root", "module [run!]\nimport Both\nrun! = |s| Both.both!(s)" },
    }) |file| {
        const name = try std.fmt.allocPrint(gpa, "{s}.roc", .{file[0]});
        defer gpa.free(name);
        try tmp.dir.writeFile(std.testing.io, .{ .sub_path = name, .data = file[1] });
    }
    const root = try tmp.dir.realPathFileAlloc(std.testing.io, "Root.roc", gpa);
    defer gpa.free(root);
    const cache = try tmp.dir.realPathFileAlloc(std.testing.io, "cache", gpa);
    defer gpa.free(cache);
    const core = CoreCtx.os(gpa, gpa, std.testing.io);
    var manager = CacheManager.init(gpa, .{ .enabled = true, .cache_dir = cache }, core);
    defer manager.deinit();
    const target = roc_target.RocTarget.detectNative();
    var coord = try Coordinator.init(gpa, .single_threaded, 1, target, try sharedBuiltinModules(), compiler_identity.compiler_compatibility_id, &manager, core, .boxy);
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    const pkg = try coord.ensurePackage("pf", std.fs.path.dirname(root).?);
    coord.markPlatformPackage(pkg.name);
    const root_id = try pkg.ensureModule(gpa, "Root", root);
    pkg.remaining_modules = 1;
    coord.total_remaining = 1;
    try coord.start();
    try coord.enqueueParseTask(pkg.name, root_id);
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    // Exercise both sides of the frontend-complete boundary without relying
    // on the order in which workers check the modules.
    coord.boxy_object_lowering = .{
        .target = target,
        .config = .{ .specialization_strategy = .boxy, .owned_proc_signatures = true },
        .opt = "dev",
        .inline_expects = false,
    };
    const objects = (try coord.boxyObjects()).?;
    const module = struct {
        fn get(p: *PackageState, name: []const u8) *const BoxyObjects.Artifact {
            return p.getModule(p.getModuleId(name).?).?.checkedArtifact().?;
        }
    }.get;
    coord.frontend_complete = false;
    try objects.offer(module(pkg, "Both"));
    try std.testing.expect(objects.waiting.get(module(pkg, "Host").key.bytes).?.items.len == 2);
    try std.testing.expect(objects.units.contains(module(pkg, "Both").key.bytes));

    coord.frontend_complete = true;
    try objects.offerUnboundHosted();
    // Root is offered only after Both was ruled out. No offer descended
    // through Host; the evaluator must not ask for Child's record.
    try objects.offer(module(pkg, "Root"));
    for ([_][]const u8{ "Host", "Left", "Right", "Both", "Root" }) |name| {
        try std.testing.expect(objects.records.get(module(pkg, name).key.bytes).?.object == null);
    }
    try std.testing.expect(!objects.records.contains(module(pkg, "Child").key.bytes));
    try std.testing.expect(try objects.closureKnown(module(pkg, "Root")));
    try std.testing.expect((try BoxyObjects.objectSet(objects, module(pkg, "Root"))) == null);
    try objects.waitAll();
    try std.testing.expectEqual(0, objects.waiting.count());
}

test "Boxy object record reservation OOM releases the transferred unit" {
    const allocator = std.testing.allocator;
    var input_entry: boxy_object_cache.Entry = .{
        .exports_digest = undefined,
        .exports = &.{.{
            .identity = @splat(1),
            .rc_borrowed_params = 0,
            .rc_ret_lenders = 0,
            .rc_read_only_params = 0,
            .rc_checked_params = 0,
            .rc_ret_unique_fields = 0,
            .rc_ret_borrowed = false,
            .rc_ret_unique = false,
            .may_leave_pending = false,
            .tail_carry = false,
            .rc_ret_conditions = &.{ 3, 9 },
            .table_needs = "needs",
        }},
        .hosted_symbols = &.{"roc_fx_test"},
        .expect_sites = &.{.{ .module = @splat(1), .region_start = 0, .region_end = 1 }},
        .test_roots = &.{.{ .module = @splat(1), .root_index = 0, .symbol = 0 }},
        .pieces = "",
        .image = "image bytes",
        .code_locations = "locations",
        .function_metadata = "metadata",
    };
    input_entry.exports_digest = try boxy_object_cache.exportRecordsDigest(allocator, input_entry.exports);
    const encoded = try boxy_object_cache.encode(allocator, input_entry);
    defer allocator.free(encoded);

    // Reserve the preceding containers before arming failure, so each of
    // record's four reservations fails in turn without lowering any code.
    for (0..4) |reservation| {
        var failing = std.testing.FailingAllocator.init(allocator, .{});
        const gpa = failing.allocator();
        var coordinator: Coordinator = undefined;
        coordinator.gpa = gpa;
        // Only fields reached before reservation failure are initialized.
        // Neither the artifact nor any compiler service is consulted.
        var objects: BoxyObjects = undefined;
        objects.coordinator = &coordinator;
        objects.lowering.target = roc_target.RocTarget.detectNative();
        objects.arena = .init(gpa);
        defer objects.arena.deinit();
        objects.owned_pieces = .empty;
        defer objects.owned_pieces.deinit(gpa);
        objects.replaced_images = .empty;
        defer objects.replaced_images.deinit(gpa);
        objects.pieces = .empty;
        defer objects.pieces.deinit(gpa);
        objects.images = .empty;
        defer objects.images.deinit(gpa);
        if (reservation > 0) try objects.owned_pieces.ensureUnusedCapacity(gpa, 1);
        if (reservation > 1) try objects.replaced_images.ensureUnusedCapacity(gpa, 1);
        if (reservation > 2) try objects.pieces.ensureUnusedCapacity(gpa, 1);
        const reserved_bytes = failing.allocated_bytes - failing.freed_bytes;

        const built: boxy_unit.Built = unit: {
            const pieces = try gpa.create(backend.dev.UnitPieces.Pieces);
            errdefer gpa.destroy(pieces);
            const entry = try boxy_object_cache.decode(gpa, encoded);
            pieces.* = .{
                .arena = .init(gpa),
                .set = .{ .arena = .init(gpa), .excerpts = &.{} },
                .erased_capture_prefix = 0,
                .source_files = &.{},
                .exported_data = &.{},
                .helper_aliases = &.{},
            };
            break :unit .{
                .restored = true,
                .pieces = pieces,
                .image = .{ .bytes = @alignCast(entry.image), .code_locations = entry.code_locations, .function_metadata = entry.function_metadata, .owner = .owned },
                .exports = entry.exports,
                .exports_digest = entry.exports_digest,
                .hosted_symbols = entry.hosted_symbols,
                .expect_sites = entry.expect_sites,
                .test_roots = entry.test_roots,
            };
        };
        failing.fail_index = failing.alloc_index;
        var artifact: CheckedArtifact.CheckedModuleArtifact = undefined;
        try std.testing.expectError(error.OutOfMemory, objects.record(&artifact, built));
        try std.testing.expect(failing.has_induced_failure);
        try std.testing.expectEqual(reserved_bytes, failing.allocated_bytes - failing.freed_bytes);
        try std.testing.expectEqual(@as(usize, 0), objects.owned_pieces.items.len);
        try std.testing.expectEqual(@as(usize, 0), objects.replaced_images.items.len);
        try std.testing.expectEqual(@as(u32, 0), objects.pieces.count());
        try std.testing.expectEqual(@as(u32, 0), objects.images.count());
    }
}

test "post-check publication submit OOM accepts no first task" {
    try testPostCheckPublicationOOM(false, true);
}

test "post-check publication submit OOM preserves accepted tasks and session reuse" {
    try testPostCheckPublicationOOM(false, false);
}

test "post-check publication store OOM before acceptance ends an empty session" {
    try testPostCheckPublicationOOM(true, true);
}

test "post-check publication store OOM drains accepted writers before returning" {
    try testPostCheckPublicationOOM(true, false);
}

/// Exercise the real coordinator queues with both workers occupied. Only the
/// wake queue uses the failing allocator, armed after all fixture setup, so
/// failure deterministically occurs at notification growth, without sleeps.
fn testPostCheckPublicationOOM(comptime stores: bool, before_first: bool) (CoordinatorError || std.Thread.SpawnError || channel.ChannelError || error{ SkipZigTest, TestUnexpectedResult, TestExpectedEqual, TestExpectedError, TestUnexpectedError })!void {
    if (comptime !threads_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const previous_lanes = thread_lanes;
    defer thread_lanes = previous_lanes;
    var failing = std.testing.FailingAllocator.init(allocator, .{});
    var coord = try Coordinator.init(
        allocator,
        .multi_threaded,
        2,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(allocator, allocator, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    const wake_queue = try Channel(WorkerTask).init(failing.allocator(), 1, std.testing.io);
    coord.task_channel.deinit();
    coord.task_channel = wake_queue;
    try coord.start();

    const Gate = struct {
        mutex: threading.Mutex = .init,
        changed: threading.Condition = .init,
        entered: usize = 0,
        released: bool = false,

        fn run(raw: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
            const self: *@This() = @ptrCast(@alignCast(raw));
            self.mutex.lockUncancelable(std.testing.io);
            defer self.mutex.unlock(std.testing.io);
            self.entered += 1;
            self.changed.broadcast(std.testing.io);
            while (!self.released) self.changed.waitUncancelable(std.testing.io, &self.mutex);
            return null;
        }

        fn waitFor(self: *@This(), count: usize) void {
            self.mutex.lockUncancelable(std.testing.io);
            defer self.mutex.unlock(std.testing.io);
            while (self.entered < count) self.changed.waitUncancelable(std.testing.io, &self.mutex);
        }

        fn release(self: *@This()) void {
            self.mutex.lockUncancelable(std.testing.io);
            defer self.mutex.unlock(std.testing.io);
            self.released = true;
            self.changed.broadcast(std.testing.io);
        }
    };
    var gate = Gate{};
    const executor = coord.postCheckExecutor();
    var held = try executor.begin();
    defer {
        gate.release();
        while (held.outstanding != 0) _ = held.receive();
        held.end();
    }
    for (0..2) |i| {
        try held.submit(.{ .id = i, .context = &gate, .run = Gate.run });
        gate.waitFor(i + 1);
    }
    try std.testing.expect(coord.task_channel.isEmpty());
    // An older wake token is legitimate even when its tasks are already
    // running. It fills the queue for the before-first-acceptance case.
    if (before_first) try coord.task_channel.send(.{ .post_check = held.handle });
    failing.fail_index = failing.alloc_index;
    const accepted: usize = if (before_first) 0 else 1;

    if (stores) {
        var manager = CacheManager.init(allocator, .{ .enabled = true }, coord.roc_ctx);
        defer manager.deinit();
        manager.store_failure_warning_emitted = true;
        coord.cache_manager = &manager;
        defer coord.cache_manager = null;
        // A missing cache directory records one store failure per callback
        // before reading artifact data. No source, serialization or disk I/O
        // is needed to observe actual PendingStore.run executions.
        var mod: ModuleState = undefined;
        mod.typing_storage_key = checkedModuleCacheTestKey(1);
        mod.typing_metadata = .{ .bytes = &.{}, .owned = false };
        const artifact: CheckedModuleArtifact = undefined;
        var pending = [_]Coordinator.PendingStore{
            .{ .coordinator = &coord, .mod = &mod, .artifact = &artifact, .reports = .{} },
            .{ .coordinator = &coord, .mod = &mod, .artifact = &artifact, .reports = .{} },
        };
        try std.testing.expectError(error.OutOfMemory, coord.writePendingStores(&pending));
        try std.testing.expectEqual(@as(u64, accepted), manager.stats.store_failures);
        // The returned box must already be safe to reuse, before pending's
        // stack storage goes away.
        const returned = coord.free_session_boxes.tryRecv() orelse return error.TestUnexpectedResult;
        try std.testing.expect(returned.tasks.isEmpty());
        try std.testing.expect(returned.completions.isEmpty());
        try coord.free_session_boxes.send(returned);
        while (coord.task_channel.tryRecv()) |token| try std.testing.expect(token == .post_check);
        failing.fail_index = std.math.maxInt(usize);
        try coord.writePendingStores(&pending);
        try std.testing.expectEqual(@as(u64, accepted + pending.len), manager.stats.store_failures);
    } else {
        const Counter = struct {
            fn run(raw: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
                const count: *usize = @ptrCast(@alignCast(raw));
                count.* += 1;
                return null;
            }
        };
        var runs = [_]usize{ 0, 0 };
        var session = try executor.begin();
        var ended = false;
        defer if (!ended) {
            while (session.outstanding != 0) _ = session.receive();
            session.end();
        };
        const box: *SessionBox = @ptrCast(@alignCast(session.handle));
        if (!before_first) try session.submit(.{ .id = 0, .context = &runs[0], .run = Counter.run });
        const rejected: post_check_executor.Task = .{ .id = 1, .context = &runs[1], .run = Counter.run };
        try std.testing.expectError(error.OutOfMemory, session.submit(rejected));
        try std.testing.expectEqual(accepted, session.outstanding);
        try std.testing.expectEqual(accepted, box.tasks.len());
        try std.testing.expectEqual(@as(usize, 1), coord.task_channel.len());
        try std.testing.expect(box.completions.isEmpty());
        if (accepted != 0) try std.testing.expectEqual(@as(usize, 0), session.receive().id);
        try std.testing.expectEqual(accepted, runs[0]);
        try std.testing.expectEqual(@as(usize, 0), runs[1]);

        while (coord.task_channel.tryRecv()) |token| try std.testing.expect(token == .post_check);
        failing.fail_index = std.math.maxInt(usize);
        try session.submit(rejected);
        try std.testing.expectEqual(@as(usize, 1), session.receive().id);
        try std.testing.expectEqual(@as(usize, 1), runs[1]);
        session.end();
        ended = true;

        var reused = try executor.begin();
        defer {
            while (reused.outstanding != 0) _ = reused.receive();
            reused.end();
        }
        try std.testing.expectEqual(session.handle, reused.handle);
        try std.testing.expect(box.tasks.isEmpty() and box.completions.isEmpty());
        try reused.submit(rejected);
        try std.testing.expectEqual(@as(usize, 1), reused.receive().id);
        try std.testing.expectEqual(@as(usize, 2), runs[1]);
        try std.testing.expect(box.tasks.isEmpty() and box.completions.isEmpty());
    }
}

test "aborting compile-time preparation joins submitted tasks and drops queued programs" {
    const Harness = struct {
        tasks: [2]post_check_executor.Task = undefined,
        accepted: usize = 0,
        received: usize = 0,
        lane: post_check_executor.LaneState,
        const Job = struct {
            ran: bool = false,
            fn run(raw: *anyopaque, _: post_check_executor.Worker) ?*anyopaque {
                const self: *@This() = @ptrCast(@alignCast(raw));
                self.ran = true;
                return null;
            }
        };
        fn begin(raw: *anyopaque) Allocator.Error!*anyopaque {
            return raw;
        }
        fn submit(raw: *anyopaque, _: *anyopaque, task: post_check_executor.Task) Allocator.Error!void {
            const self: *@This() = @ptrCast(@alignCast(raw));
            self.tasks[self.accepted] = task;
            self.accepted += 1;
        }
        fn receive(raw: *anyopaque, _: *anyopaque) post_check_executor.Completion {
            const self: *@This() = @ptrCast(@alignCast(raw));
            const task = self.tasks[self.received];
            self.received += 1;
            return .{ .id = task.id, .worker_id = 0, .value = task.run(task.context, .{
                .id = 0,
                .allocator = std.testing.allocator,
                .scratch = std.testing.allocator,
                .lane_state = &self.lane,
            }) };
        }
        fn tryReceive(_: *anyopaque, _: *anyopaque) ?post_check_executor.Completion {
            return null;
        }
        fn end(_: *anyopaque, _: *anyopaque) void {}
    };
    const allocator = std.testing.allocator;
    var harness = Harness{ .lane = .init(allocator) };
    defer harness.lane.deinit();
    const executor: post_check_executor.Executor = .{
        .context = &harness,
        .worker_count = 2,
        .lane_count = 1,
        .beginFn = Harness.begin,
        .submitFn = Harness.submit,
        .receiveFn = Harness.receive,
        .tryReceiveFn = Harness.tryReceive,
        .endFn = Harness.end,
    };
    // Only the abort-owned fields exist in this harness. In particular it has
    // no coordinator or cache through which abort could publish a result.
    var objects: BoxyObjects = undefined;
    objects.first_error = null;
    objects.session = try executor.begin();
    defer objects.session.end();
    objects.programs = .empty;
    defer objects.programs.deinit(allocator);
    objects.program_ids = .empty;
    defer objects.program_ids.deinit(allocator);
    objects.program_completions = .empty;
    defer objects.program_completions.deinit(allocator);
    var program = Harness.Job{};
    var unit = Harness.Job{};
    var queued = Harness.Job{};
    try objects.session.submit(.{ .id = 1, .context = &program, .run = Harness.Job.run });
    try objects.session.submit(.{ .id = 2, .context = &unit, .run = Harness.Job.run });
    try objects.program_ids.put(allocator, 1, {});
    try objects.program_ids.put(allocator, 3, {});
    try objects.programs.append(allocator, .{ .id = 3, .context = &queued, .run = Harness.Job.run });
    try objects.program_completions.append(allocator, .{ .id = 4, .worker_id = 0, .value = null });

    BoxyObjects.abortPrograms(&objects, error.OutOfMemory);
    try std.testing.expectEqual(error.OutOfMemory, objects.first_error.?);
    try std.testing.expect(program.ran and unit.ran and !queued.ran);
    try std.testing.expectEqual(@as(usize, 0), objects.session.outstanding);
    try std.testing.expectEqual(@as(usize, 0), objects.programs.items.len);
    try std.testing.expectEqual(@as(usize, 0), objects.program_ids.count());
    try std.testing.expectEqual(@as(usize, 0), objects.program_completions.items.len);
}

test "issue 13662: checked artifact registration and replacement preserve the lowest live owner" {
    const gpa = std.testing.allocator;
    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(gpa, gpa, std.testing.io),
        .lss,
    );
    defer coord.deinit();

    const one = try coord.ensurePackage("one", "/test/one");
    const two = try coord.ensurePackage("two", "/test/two");
    const first = one.getModule(try one.ensureModule(gpa, "Tables", "/test/one/Tables.roc")).?;
    const second = two.getModule(try two.ensureModule(gpa, "Tables", "/test/two/Tables.roc")).?;
    const key: [32]u8 = @splat(0xab);
    var a: CheckedModuleArtifact = undefined;
    var b: CheckedModuleArtifact = undefined;
    a.key = .{ .bytes = key };
    b.key = a.key;
    first.semantic = .{ .module_env = undefined, .checked_artifact = &a };
    defer first.semantic = null;
    second.semantic = .{ .module_env = undefined, .checked_artifact = &b };
    defer second.semantic = null;

    try coord.registerCheckedArtifact(two, second);
    try coord.registerCheckedArtifact(one, first);
    try std.testing.expectEqual(first, coord.checked_artifact_index.get(key).?.module());
    coord.unregisterCheckedArtifact(second);
    try std.testing.expectEqual(first, coord.checked_artifact_index.get(key).?.module());
    try coord.checked_artifact_index.ensureUnusedCapacity(1);
    coord.registerReservedCheckedArtifact(two, second);
    try std.testing.expectEqual(first, coord.checked_artifact_index.get(key).?.module());
    try coord.registerCheckedArtifact(two, second);
    try std.testing.expectEqual(first, coord.checked_artifact_index.get(key).?.module());

    coord.unregisterCheckedArtifact(first);
    first.semantic = null;
    try std.testing.expectEqual(second, coord.checked_artifact_index.get(key).?.module());
    coord.unregisterCheckedArtifact(second);
    try std.testing.expect(!coord.checked_artifact_index.contains(key));
}

// repro for https://github.com/roc-lang/roc/issues/13519
// The coordinator thread's checked-cache lookup records its miss in the
// manager's stats, which worker threads update concurrently. The miss must be
// recorded under `stats_mutex`, so while another thread holds that mutex the
// lookup's miss cannot land.
test "a checked cache miss records its stats under the manager's stats mutex" {
    if (comptime !threads_available) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        undefined,
        "test",
        null,
        CoreCtx.os(allocator, allocator, io),
        .lss,
    );
    defer coord.deinit();
    var manager = CacheManager.init(allocator, .{ .enabled = true }, coord.roc_ctx);
    defer manager.deinit();
    coord.cache_manager = &manager;
    defer coord.cache_manager = null;
    // No checked entries directory: the lookup is a miss before it reads any
    // module state.
    try std.testing.expect(coord.cache_entry_dirs.checked == null);

    const Lookup = struct {
        coord: *Coordinator,
        installed: bool = true,
        done: std.atomic.Value(bool) = .init(false),

        fn run(self: *@This()) void {
            var pkg: PackageState = undefined;
            var mod: ModuleState = undefined;
            var env: ModuleEnv = undefined;
            var context: checked_cache_entry.Context = undefined;
            self.installed = self.coord.installCachedCheckedArtifact(&pkg, &mod, checkedModuleCacheTestKey(1), &env, &context);
            self.done.store(true, .release);
        }
    };

    manager.stats_mutex.lockUncancelable(io);
    var locked = true;
    defer if (locked) manager.stats_mutex.unlock(io);
    var lookup = Lookup{ .coord = &coord };
    const thread = try std.Thread.spawn(.{}, Lookup.run, .{&lookup});
    // A lookup that records without the mutex finishes while it is held.
    var waited_ms: usize = 0;
    while (!lookup.done.load(.acquire) and waited_ms < 250) : (waited_ms += 1) {
        std.Io.sleep(io, .fromMilliseconds(1), .awake) catch {};
    }
    const misses_while_locked = @atomicLoad(u64, &manager.stats.misses, .acquire);
    manager.stats_mutex.unlock(io);
    locked = false;
    thread.join();

    try std.testing.expectEqual(@as(u64, 0), misses_while_locked);
    try std.testing.expect(!lookup.installed);
    try std.testing.expectEqual(@as(u64, 1), manager.stats.misses);
}

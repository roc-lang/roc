//! Fuzzing for Roc binary and text persistence decoders.
//!
//! Corrupt cache entries, sidecars, manifests, bundles, and persisted images
//! are user-facing failures, never compiler invariants: every decoder must
//! return an error or null cleanly on arbitrary bytes without crashing,
//! asserting, panicking, or leaking memory.
//!
//! Input format:
//! - Byte 0 selects which decoder to invoke (`byte % @typeInfo(Decoder).@"enum".fields.len`).
//! - Remaining bytes are passed directly to the selected decoder.
//!
//! To build just the repro executable:
//!   zig build build-repro-cache-decode
//!
//! To run one input:
//!   ./zig-out/bin/repro-cache-decode --verbose <seed_file>

const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const base = @import("base");
const base58 = @import("base58");
const backend = @import("backend");
const can = @import("can");
const check = @import("check");
const cli_install = @import("cli_install");
const collections = @import("collections");
const compile = @import("compile");
const lir = @import("lir");
const test_outcome_file = @import("test_outcome_file");
const unbundle = @import("unbundle");
const FuzzHarness = @import("FuzzHarness.zig");

const checked_cache_entry = compile.checked_cache_entry;
const canonicalized_cache_entry = compile.canonicalized_cache_entry;
const boxy_object_cache = compile.boxy_object_cache;
const source_inventory = compile.source_inventory;
const package_resolution = compile.package_resolution;
const cache_module = compile.cache_module;

/// Every persistence decoder covered by this target.
pub const Decoder = enum(u8) {
    checked_module_envelope = 0,
    platform_pairing_envelope = 1,
    canonicalized_parse_stage = 2,
    cache_module = 3,
    boxy_object_decode = 4,
    boxy_object_view = 5,
    source_inventory = 6,
    package_sidecar = 7,
    install_manifest = 8,
    test_outcomes = 9,
    base58_and_bundle_path = 10,
    unbundle_stream = 11,
    lir_image = 12,
    unit_image = 13,
    unit_pieces = 14,
    dev_run_image = 15,
    artifact_framing = 16,

    pub fn fromByte(byte: u8) Decoder {
        const count = @typeInfo(Decoder).@"enum".field_names.len;
        return @fromBackingInt(@intCast(byte % count));
    }
};

pub export fn zig_fuzz_init() void {
    FuzzHarness.installCrashHandling();
}

pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// Print the selected decoder and payload byte length (read by `repro-cache-decode`).
pub fn describeInput(input: []const u8) void {
    if (input.len == 0) {
        std.debug.print("Cache decoder: <empty input>\n", .{});
        return;
    }
    const decoder = Decoder.fromByte(input[0]);
    std.debug.print("Cache decoder: {s} (payload={d} bytes)\n", .{ @tagName(decoder), input.len - 1 });
}

pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    const input = buf[0..@intCast(len)];
    if (input.len == 0) return;

    const decoder = Decoder.fromByte(input[0]);
    const payload = input[1..];

    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        if (!builtin.fuzz or debug) {
            if (!build_options.debugGpaOk(gpa_impl.deinit())) {
                std.debug.panic("memory leak while fuzzing decoder {s}", .{@tagName(decoder)});
            }
        }
    }
    const gpa = if (builtin.fuzz and !debug) base.defaultGpa() else gpa_impl.allocator();

    if (debug) {
        std.debug.print("Running decoder {s} on {d} payload bytes\n", .{ @tagName(decoder), payload.len });
    }

    switch (decoder) {
        .checked_module_envelope => fuzzCheckedModuleEnvelope(gpa, payload),
        .platform_pairing_envelope => fuzzPlatformPairingEnvelope(gpa, payload),
        .canonicalized_parse_stage => fuzzCanonicalizedParseStage(gpa, payload),
        .cache_module => fuzzCacheModule(gpa, payload),
        .boxy_object_decode => fuzzBoxyObjectDecode(gpa, payload),
        .boxy_object_view => fuzzBoxyObjectView(gpa, payload),
        .source_inventory => fuzzSourceInventory(gpa, payload),
        .package_sidecar => fuzzPackageSidecar(gpa, payload),
        .install_manifest => fuzzInstallManifest(payload),
        .test_outcomes => fuzzTestOutcomes(gpa, payload),
        .base58_and_bundle_path => fuzzBase58AndBundlePath(payload),
        .unbundle_stream => fuzzUnbundleStream(gpa, payload),
        .lir_image => fuzzLirImage(gpa, payload),
        .unit_image => fuzzUnitImage(gpa, payload),
        .unit_pieces => fuzzUnitPieces(gpa, payload),
        .dev_run_image => fuzzDevRunImage(gpa, payload),
        .artifact_framing => fuzzArtifactFraming(payload),
    }
}

fn copyAligned16(gpa: std.mem.Allocator, payload: []const u8) std.mem.Allocator.Error![]align(16) u8 {
    const aligned = try gpa.alignedAlloc(u8, .@"16", payload.len);
    @memcpy(aligned, payload);
    return aligned;
}

const storage_key_offset = checked_cache_entry.checked_module_cache_magic.len + 32;

fn fuzzCheckedModuleEnvelope(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    const zero_key: check.CheckedArtifact.CheckedModuleArtifactKey = .{ .bytes = @splat(0) };
    _ = checked_cache_entry.decodeCheckedCacheEnvelope(.checked_module, zero_key, aligned);

    if (aligned.len >= storage_key_offset + 32) {
        const embedded_key: check.CheckedArtifact.CheckedModuleArtifactKey = .{
            .bytes = aligned[storage_key_offset..][0..32].*,
        };
        if (checked_cache_entry.decodeCheckedModuleCacheEntry(embedded_key, aligned)) |bodies| {
            const env_serialized: *const can.ModuleEnv.Serialized = @ptrCast(@alignCast(bodies.env_body.ptr));
            env_serialized.validate(bodies.env_body.len) catch {};
            const artifact_serialized: *const check.CheckedArtifact.CheckedModuleArtifact.Serialized = @ptrCast(@alignCast(bodies.artifact_body.ptr));
            artifact_serialized.validate(bodies.artifact_body.len) catch {};
        }
    }
}

fn fuzzPlatformPairingEnvelope(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    const zero_key: check.CheckedArtifact.CheckedModuleArtifactKey = .{ .bytes = @splat(0) };
    _ = checked_cache_entry.decodeCheckedCacheEnvelope(.platform_pairing, zero_key, aligned);

    if (aligned.len >= storage_key_offset + 32) {
        const embedded_key: check.CheckedArtifact.CheckedModuleArtifactKey = .{
            .bytes = aligned[storage_key_offset..][0..32].*,
        };
        if (checked_cache_entry.decodeCheckedCacheEnvelope(.platform_pairing, embedded_key, aligned)) |bodies| {
            if (bodies.artifact_body.len >= @sizeOf(check.CheckedArtifact.PlatformPairing.Serialized)) {
                const pairing_serialized: *const check.CheckedArtifact.PlatformPairing.Serialized = @ptrCast(@alignCast(bodies.artifact_body.ptr));
                pairing_serialized.validate(bodies.artifact_body.len) catch {};
            }
        }
    }
}

fn fuzzCanonicalizedParseStage(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    const view = canonicalized_cache_entry.View.init(aligned) catch return;
    for (0..view.diagnostics.len) |i| {
        _ = view.diagnostic(i) catch break;
    }
    for (0..view.local_imports.len) |i| {
        _ = view.localImport(i) catch break;
    }
    for (0..view.external_imports.len) |i| {
        _ = view.externalImport(i) catch break;
    }
}

fn fuzzCacheModule(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    const cached = cache_module.CacheModule.fromMappedMemory(aligned) catch return;
    const env = cached.restore(gpa, "fuzz", "") catch return;
    defer {
        env.deinit();
        gpa.destroy(env);
    }
}

fn fuzzBoxyObjectDecode(gpa: std.mem.Allocator, payload: []const u8) void {
    const entry = boxy_object_cache.decode(gpa, payload) catch return;
    defer boxy_object_cache.deinitEntry(gpa, entry);
}

fn fuzzBoxyObjectView(gpa: std.mem.Allocator, payload: []const u8) void {
    const entry = boxy_object_cache.decodeView(gpa, payload) catch return;
    defer boxy_object_cache.deinitEntryView(gpa, entry);
}

fn fuzzSourceInventory(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    _ = source_inventory.decode(arena.allocator(), aligned) catch return;
}

fn fuzzPackageSidecar(gpa: std.mem.Allocator, payload: []const u8) void {
    const sidecar = (package_resolution.Sidecar.decode(gpa, payload) catch return) orelse return;
    defer gpa.free(sidecar.deps);
}

fn fuzzInstallManifest(payload: []const u8) void {
    _ = cli_install.parseManifest(payload);
    _ = cli_install.classifySourceRef(payload);
    _ = cli_install.isValidShorthand(payload);
}

fn fuzzTestOutcomes(gpa: std.mem.Allocator, payload: []const u8) void {
    const outcomes = test_outcome_file.parse(gpa, payload) catch return;
    defer test_outcome_file.free(gpa, outcomes);
}

fn fuzzBase58AndBundlePath(payload: []const u8) void {
    _ = base58.decode(payload) catch {};
    _ = unbundle.validateBase58Hash(payload) catch {};
    _ = unbundle.pathHasUnbundleErr(payload);
}

fn fuzzUnbundleStream(gpa: std.mem.Allocator, payload: []const u8) void {
    // Cap decompressed output so adversarial zstd streams cannot OOM or hang.
    const max_expanded_bytes: u64 = 256 * 1024;
    var expected_hash: [32]u8 = undefined;
    std.crypto.hash.Blake3.hash(payload, &expected_hash, .{});

    var reader = std.Io.Reader.fixed(payload);
    var buf_writer = unbundle.BufferExtractWriter.init(gpa);
    defer buf_writer.deinit();
    var err_ctx: unbundle.ErrorContext = undefined;
    _ = unbundle.unbundleStream(
        gpa,
        &reader,
        buf_writer.extractWriter(),
        &expected_hash,
        &err_ctx,
        .{ .max_expanded_bytes = max_expanded_bytes },
    ) catch return;
}

fn fuzzLirImage(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    if (aligned.len < @sizeOf(lir.LirImage.Header)) return;
    const header: *const lir.LirImage.Header = @ptrCast(aligned.ptr);
    const target_usize: base.target.TargetUsize = if (header.static_data_pointer_bytes == 4) .u32 else .u64;
    var view = lir.LirImage.viewMappedImageWithAllocator(header, aligned.ptr, aligned.len, target_usize, gpa) catch return;
    defer view.deinit();
}

fn fuzzUnitImage(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = gpa.alignedAlloc(u8, backend.dev.UnitImage.alignment, payload.len) catch return;
    defer gpa.free(aligned);
    @memcpy(aligned, payload);

    const view = backend.dev.UnitImage.View.init(aligned) catch return;
    _ = view.block();
    _ = view.symbols();
    _ = view.exports();
}

fn fuzzUnitPieces(gpa: std.mem.Allocator, payload: []const u8) void {
    var pieces = backend.dev.UnitPieces.decode(gpa, payload) catch return;
    defer pieces.deinit();
}

fn fuzzDevRunImage(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    if (aligned.len < @sizeOf(backend.RunImage.Header)) return;
    const header: *const backend.RunImage.Header = @ptrCast(aligned.ptr);
    _ = backend.RunImage.viewMappedImage(header, aligned.ptr, aligned.len, aligned.len) catch return;
}

fn fuzzArtifactFraming(payload: []const u8) void {
    if (compile.artifacts.fileLengthsMatch(payload)) {
        const body = compile.artifacts.payload(payload);
        std.mem.doNotOptimizeAway(body.len);
    }
}

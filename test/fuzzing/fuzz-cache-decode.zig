//! Fuzzing for Roc binary and text persistence decoders that must reject
//! arbitrary bytes.
//!
//! Corrupt sidecars, manifests, bundles, persisted images and cache files of
//! the wrong length are user-facing failures, never compiler invariants:
//! every decoder here must return an error or null cleanly on arbitrary bytes
//! without crashing, asserting, panicking, or leaking memory. The decoders of
//! cache entries past their length framing are not here: release builds read
//! those as written and Debug builds treat what they reject as a compiler
//! invariant (design.md "Cache storage").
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
const cli_install = @import("cli_install");
const compile = @import("compile");
const lir = @import("lir");
const unbundle = @import("unbundle");
const FuzzHarness = @import("FuzzHarness.zig");

const package_resolution = compile.package_resolution;
const cache_module = compile.cache_module;

/// Every persistence decoder covered by this target.
pub const Decoder = enum(u8) {
    cache_module = 0,
    package_sidecar = 1,
    install_manifest = 2,
    base58_and_bundle_path = 3,
    unbundle_stream = 4,
    lir_image = 5,
    dev_run_image = 6,
    artifact_framing = 7,
    tar_stream = 8,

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
        .cache_module => fuzzCacheModule(gpa, payload),
        .package_sidecar => fuzzPackageSidecar(gpa, payload),
        .install_manifest => fuzzInstallManifest(payload),
        .base58_and_bundle_path => fuzzBase58AndBundlePath(payload),
        .unbundle_stream => fuzzUnbundleStream(gpa, payload),
        .lir_image => fuzzLirImage(gpa, payload),
        .dev_run_image => fuzzDevRunImage(gpa, payload),
        .artifact_framing => fuzzArtifactFraming(payload),
        .tar_stream => fuzzTarStream(gpa, payload),
    }
}

fn copyAligned16(gpa: std.mem.Allocator, payload: []const u8) std.mem.Allocator.Error![]align(16) u8 {
    const aligned = try gpa.alignedAlloc(u8, .@"16", payload.len);
    @memcpy(aligned, payload);
    return aligned;
}

fn fuzzCacheModule(gpa: std.mem.Allocator, payload: []const u8) void {
    const aligned = copyAligned16(gpa, payload) catch return;
    defer gpa.free(aligned);

    // Only the module cache header is decoded: the module environment past
    // it is a cache entry's contents, which `restore` reads as written.
    _ = cache_module.CacheModule.fromMappedMemory(aligned) catch return;
}

fn fuzzPackageSidecar(gpa: std.mem.Allocator, payload: []const u8) void {
    const sidecar = (package_resolution.Sidecar.decode(gpa, payload) catch return) orelse return;
    defer sidecar.freeArrays(gpa);
}

fn fuzzInstallManifest(payload: []const u8) void {
    _ = cli_install.parseManifest(payload);
    _ = cli_install.classifySourceRef(payload);
    _ = cli_install.isValidShorthand(payload);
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

fn fuzzTarStream(gpa: std.mem.Allocator, payload: []const u8) void {
    const max_expanded_bytes: u64 = 256 * 1024;
    var reader = std.Io.Reader.fixed(payload);
    var file_name_buffer: [4096]u8 = undefined;
    var link_name_buffer: [4096]u8 = undefined;
    var tar_reader = unbundle.tar.Reader.init(&reader, &file_name_buffer, &link_name_buffer);

    var buf_writer = unbundle.BufferExtractWriter.init(gpa);
    defer buf_writer.deinit();
    const extract_writer = buf_writer.extractWriter();

    var total_bytes: u64 = 0;
    while (true) {
        const maybe_entry = tar_reader.next() catch return;
        const entry = maybe_entry orelse break;
        if (unbundle.pathHasUnbundleErr(entry.name) != null) return;
        switch (entry.kind) {
            .directory => extract_writer.makeDir(entry.name) catch return,
            .file => {
                if (entry.size > max_expanded_bytes or total_bytes > max_expanded_bytes - entry.size) return;
                total_bytes += entry.size;
                const file_writer = extract_writer.createFile(entry.name) catch return;
                tar_reader.streamContent(entry, file_writer) catch {
                    extract_writer.finishFile() catch {};
                    return;
                };
                file_writer.flush() catch {
                    extract_writer.finishFile() catch {};
                    return;
                };
                extract_writer.finishFile() catch return;
            },
            .sym_link => {
                _ = unbundle.linkTargetUnbundleErr(entry.link_name);
            },
        }
    }
}

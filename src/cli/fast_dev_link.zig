//! A fast dev link: `roc build --opt=dev --specialize=no` of an executable
//! for any 64-bit x86 or ARM target but OpenBSD (ELF for Linux, FreeBSD
//! and NetBSD, Mach-O, COFF), linked by copying the
//! pre-linked host (`host_prelink.zig`, `macho/HostPrelink.zig`,
//! `coff/HostPrelink.zig`) and patching the program's unit images in after
//! it (`patch_link.zig`, `macho/PatchLink.zig`, `coff/PatchLink.zig`)
//! instead of composing a program object and running LLD. The link is a
//! function of the target's format alone; the compiler host only supplies
//! the system calls the output file is written with (`link_output.zig`).
//!
//! The output file is created when the build starts, and a background job
//! hashes the platform's host inputs. For a fixed ELF executable it computes the
//! host's key and on a cache hit copies the host into the output while the
//! program compiles. An ELF PIE/shared, Mach-O or COFF host's key also covers the kinds and
//! sizes of the `provides` symbols, which the program's images tell, so its
//! lookup waits for them; on macOS the copy is a clone where the filesystem
//! has them. On a miss the link step prelinks the host with LLD, files it,
//! and writes it into the output.
const std = @import("std");
const base = @import("base");
const compile = @import("compile");
const linker = @import("linker.zig");
const host_prelink = @import("host_prelink.zig");
const HostPrelink = @import("macho/HostPrelink.zig");
const CoffHostPrelink = @import("coff/HostPrelink.zig");
const link_output = @import("link_output.zig");
const CliCtx = @import("CliCtx.zig").CliCtx;
const RocTarget = @import("target.zig").RocTarget;

const Allocator = std.mem.Allocator;
const CacheManager = compile.CacheManager;

pub const OutputFile = link_output.OutputFile;

/// The cache scope host records are filed under.
const host_scope = "prelinked-host";

/// The executable format of a fast dev link's host.
pub const Format = enum { elf, macho, coff };

/// What a platform's host is linked from and must keep.
pub const HostSpec = struct {
    format: Format,
    target: RocTarget,
    link_abi: linker.TargetAbi,
    platform_files_pre: []const []const u8,
    platform_files_post: []const []const u8,
    platform_files_dir: []const u8,
    /// The platform's link items as its header names them, with the app's
    /// position marked.
    link_items: []const []const u8,
    /// The platform's verified bundle hash, for a downloaded platform.
    bundle_hash: ?[]const u8,
    /// The `provides` symbols, sorted and distinct.
    provides: []const []const u8,
    /// The symbols the app region may import from the host, sorted and
    /// distinct: the hosted symbols, the runtime set, the support imports.
    keep: []const []const u8,
    /// The symbols a missing host definition of is the user's error, rather
    /// than a compiler invariant: every symbol in `keep`. Sorted and
    /// distinct.
    host_required: []const []const u8,
    /// Whether the output is a shared library rather than an executable.
    shared: bool,
    /// ELF executable relocation mode, selected by the command's target.
    /// Static Linux platforms supply compatible startup (rcrt1.o or equivalent).
    /// This does not change shared-library exports.
    pie: bool = false,
    /// For a shared library, the symbols it exports: the provides and the
    /// host inputs' own exports. Sorted and distinct; empty for an
    /// executable.
    exports: []const []const u8,
};

/// The background job that hashes the host inputs and, for an ELF host,
/// finds the host and copies it into the output.
pub const HostJob = struct {
    gpa: Allocator,
    std_io: std.Io,
    /// Null for a build without a cache, whose lookup misses and whose
    /// prelink files nothing.
    manager: ?*CacheManager,
    spec: *const HostSpec,
    output: *OutputFile,
    thread: ?std.Thread = null,
    key: [32]u8 = undefined,
    /// The content digests of the host inputs, for a key computed after
    /// the job ran.
    digests: std.ArrayList([32]u8) = .empty,
    outcome: Outcome = .pending,
    /// What a Mach-O host's unwind room must hold of the program's tables
    /// beside the host's own (`PatchLink.unwindNeed`); 0 for any other
    /// host.
    unwind_need: u64 = 0,
    hash_ns: u64 = 0,
    lookup_ns: u64 = 0,
    copy_ns: u64 = 0,

    pub const Outcome = union(enum) {
        pending,
        /// The inputs are hashed; the lookup waits for the provides'
        /// layouts (`lookupWithLayouts`).
        hashed,
        /// The cached record, mapped, with the host already in the output.
        hit: Hit,
        miss,
        /// A Mach-O host was cached under the key, but its own unwind
        /// tables, which take this much of its room, leave too little for
        /// the program's (`unwind_need`).
        outgrown: u64,
        /// A host input could not be read; the link reports it.
        unreadable_input: []const u8,
        failed: OutputFile.Error,
    };

    pub const Hit = struct {
        artifact: compile.manager.AcquiredArtifact,
        mapping: []align(std.heap.page_size_min) const u8,
    };

    /// Start the job on its own thread.
    pub fn start(self: *HostJob) std.Thread.SpawnError!void {
        self.thread = try std.Thread.spawn(.{}, run, .{self});
    }

    /// Wait for the job to finish.
    pub fn wait(self: *HostJob) void {
        if (self.thread) |thread| thread.join();
        self.thread = null;
    }

    pub fn deinit(self: *HostJob) void {
        self.wait();
        switch (self.outcome) {
            .hit => |*hit| {
                link_output.unmapReadOnly(hit.mapping);
                hit.artifact.deinit();
            },
            .pending, .hashed, .miss, .outgrown, .unreadable_input, .failed => {},
        }
        self.digests.deinit(self.gpa);
    }

    fn fail(self: *HostJob, err: OutputFile.Error) void {
        self.outcome = .{ .failed = err };
    }

    fn run(self: *HostJob) void {
        const hash_started = now(self.std_io);
        if (self.spec.bundle_hash == null) {
            var paths: std.ArrayList([]const u8) = .empty;
            defer paths.deinit(self.gpa);
            paths.appendSlice(self.gpa, self.spec.platform_files_pre) catch return self.fail(error.OutOfMemory);
            paths.appendSlice(self.gpa, self.spec.platform_files_post) catch return self.fail(error.OutOfMemory);
            self.digests.resize(self.gpa, paths.items.len) catch return self.fail(error.OutOfMemory);
            const hashed = contentDigests(self.gpa, self.std_io, paths.items, self.digests.items) catch return self.fail(error.OutOfMemory);
            if (hashed) |unreadable| {
                self.outcome = .{ .unreadable_input = paths.items[unreadable] };
                return;
            }
        }
        self.hash_ns = elapsed(self.std_io, hash_started);
        // An ELF executable's windows are fixed; every other host's are
        // sized by the provides' layouts, which its key waits for.
        if (self.spec.format == .elf and !self.spec.shared and !self.spec.pie) {
            self.key = self.keyFor(&.{}, 0);
            self.lookup();
        } else {
            self.outcome = .hashed;
        }
    }

    /// The host's key, from the hashed inputs, the provides' layouts and a
    /// Mach-O host's unwind room class.
    pub fn keyFor(self: *HostJob, provides: []const host_prelink.Provide, unwind_class: HostPrelink.UnwindClass) [32]u8 {
        return host_prelink.key(.{
            .record_version = switch (self.spec.format) {
                .elf => host_prelink.format_version,
                .macho => HostPrelink.format_version,
                .coff => CoffHostPrelink.format_version,
            },
            .target = @tagName(self.spec.target),
            .link_abi = @tagName(self.spec.link_abi),
            .provides = self.spec.provides,
            .provide_layouts = provides,
            .keep = self.spec.keep,
            .shared = self.spec.shared,
            .pie = self.spec.pie,
            .exports = self.spec.exports,
            .unwind_class = unwind_class,
            .link_items = self.spec.link_items,
            .bundle_hash = self.spec.bundle_hash,
            .input_digests = self.digests.items,
        });
    }

    /// Look a host whose windows are sized by layouts up once the provides'
    /// layouts are known, after the job ran, with a Mach-O host's unwind
    /// room class and what its room must hold of the program's tables (0
    /// for any other host). The host goes into the output on a hit.
    pub fn lookupWithLayouts(self: *HostJob, provides: []const host_prelink.Provide, unwind_class: HostPrelink.UnwindClass, unwind_need: u64) void {
        std.debug.assert(self.thread == null and (self.outcome == .hashed or self.outcome == .outgrown));
        std.debug.assert(self.spec.format == .macho or (unwind_class == 0 and unwind_need == 0));
        self.unwind_need = unwind_need;
        self.key = self.keyFor(provides, unwind_class);
        self.lookup();
    }

    /// Find the host under `key` and put it into the output.
    fn lookup(self: *HostJob) void {
        const lookup_started = now(self.std_io);
        const manager = self.manager orelse {
            self.outcome = .miss;
            return;
        };
        var artifact = manager.acquireFamily(.prelinked_host, self.key, host_scope) orelse {
            self.outcome = .miss;
            return;
        };
        const size = std.math.cast(usize, artifact.size) orelse {
            artifact.deinit();
            self.outcome = .miss;
            return;
        };
        const mapping = mapReadOnly(artifact.file.handle, size) catch {
            artifact.deinit();
            self.outcome = .miss;
            return;
        };
        // A record that is not the length it records is a miss. The key
        // names the target and the record format, so the entry is a record
        // of this format; only Debug builds check that (design.md "Cache
        // storage"). The host's bytes the output begins with: an ELF
        // record holds the host after its header page, a Mach-O record's
        // host leads up to its signature, a COFF record's up to its symbol
        // table.
        const length_matches = switch (self.spec.format) {
            .elf => host_prelink.View.lengthMatches(mapping),
            .macho => HostPrelink.View.lengthMatches(mapping),
            .coff => CoffHostPrelink.View.lengthMatches(mapping),
        };
        if (!length_matches) {
            link_output.unmapReadOnly(mapping);
            manager.rejectEntry(.checked, .prelinked_host, self.key, host_scope, artifact.stamp(), "the length it records is not its length of {d} bytes", .{mapping.len});
            artifact.deinit();
            self.outcome = .miss;
            return;
        }
        const host_bytes: HostStart = switch (self.spec.format) {
            .elf => .{ .offset = host_prelink.host_offset, .bytes = (host_prelink.View.init(mapping) catch notRecord()).host() },
            .macho => macho: {
                const view = HostPrelink.View.init(mapping) catch notRecord();
                if (view.unwindCapacity() < self.unwind_need) {
                    const host_need = view.hostUnwindNeed();
                    link_output.unmapReadOnly(mapping);
                    artifact.deinit();
                    self.outcome = .{ .outgrown = host_need };
                    return;
                }
                break :macho .{ .offset = 0, .bytes = view.segments() };
            },
            .coff => .{ .offset = 0, .bytes = (CoffHostPrelink.View.init(mapping) catch notRecord()).sections() },
        };
        self.lookup_ns = elapsed(self.std_io, lookup_started);
        const copy_started = now(self.std_io);
        self.output.copyHost(self.gpa, .{ .handle = artifact.file.handle, .path = artifact.path, .offset = host_bytes.offset }, host_bytes.bytes) catch |err| {
            link_output.unmapReadOnly(mapping);
            artifact.deinit();
            self.outcome = .{ .failed = err };
            return;
        };
        self.copy_ns = elapsed(self.std_io, copy_started);
        self.outcome = .{ .hit = .{ .artifact = artifact, .mapping = mapping } };
    }
};

fn notRecord() noreturn {
    base.invariant("a prelinked host cache entry is not a record this compiler wrote", .{});
}

/// The host's bytes a record holds, where the output begins.
const HostStart = struct { offset: u64, bytes: []const u8 };

/// Map `size` bytes of a file read-only.
pub fn mapReadOnly(handle: std.Io.File.Handle, size: usize) error{MapFailed}![]align(std.heap.page_size_min) u8 {
    return link_output.mapReadOnly(handle, size);
}

/// The bytes hashed as one piece of a host input; the pieces of all inputs
/// are hashed in parallel.
const hash_chunk: usize = 4 * 1024 * 1024;

/// Fill `digests` with the content digest of each file in `paths`: the
/// BLAKE3 hash of its length and of the BLAKE3 hashes of its
/// `hash_chunk`-sized pieces, in order. Returns the index of a file that
/// cannot be read, if any.
pub fn contentDigests(gpa: Allocator, std_io: std.Io, paths: []const []const u8, digests: [][32]u8) Allocator.Error!?usize {
    const Input = struct { file: ?std.Io.File = null, bytes: []align(std.heap.page_size_min) const u8 = &.{}, first_chunk: usize = 0 };
    const inputs = try gpa.alloc(Input, paths.len);
    defer gpa.free(inputs);
    @memset(inputs, .{});
    defer for (inputs) |input| {
        if (input.bytes.len != 0) link_output.unmapReadOnly(input.bytes);
        if (input.file) |file| file.close(std_io);
    };
    var chunk_count: usize = 0;
    for (paths, inputs, 0..) |path, *input, index| {
        const file = std.Io.Dir.cwd().openFile(std_io, path, .{}) catch return index;
        input.file = file;
        const stat = file.stat(std_io) catch return index;
        const size = std.math.cast(usize, stat.size) orelse return index;
        if (size != 0) input.bytes = mapReadOnly(file.handle, size) catch return index;
        input.first_chunk = chunk_count;
        chunk_count += std.math.divCeil(usize, size, hash_chunk) catch unreachable; // hash_chunk is nonzero
    }
    const Chunk = struct { bytes: []const u8 };
    const chunks = try gpa.alloc(Chunk, chunk_count);
    defer gpa.free(chunks);
    for (inputs) |input| {
        var at: usize = 0;
        var slot = input.first_chunk;
        while (at < input.bytes.len) : ({
            at += hash_chunk;
            slot += 1;
        }) chunks[slot] = .{ .bytes = input.bytes[at..@min(input.bytes.len, at + hash_chunk)] };
    }
    const chunk_digests = try gpa.alloc([32]u8, chunk_count);
    defer gpa.free(chunk_digests);
    const Hasher = struct {
        fn run(all: []const Chunk, out: [][32]u8, next: *std.atomic.Value(usize)) void {
            while (true) {
                const index = next.fetchAdd(1, .monotonic);
                if (index >= all.len) return;
                std.crypto.hash.Blake3.hash(all[index].bytes, &out[index], .{});
            }
        }
    };
    var next = std.atomic.Value(usize).init(0);
    var threads: [8]std.Thread = undefined;
    const wanted = @min(threads.len, chunk_count, std.Thread.getCpuCount() catch 1);
    var started: usize = 0;
    // A thread that cannot start leaves its share to the others and to
    // this one; the digests do not depend on how many threads ran.
    while (started < wanted) : (started += 1) {
        threads[started] = std.Thread.spawn(.{}, Hasher.run, .{ chunks, chunk_digests, &next }) catch break;
    }
    Hasher.run(chunks, chunk_digests, &next);
    for (threads[0..started]) |thread| thread.join();
    for (inputs, digests, 0..) |input, *digest, index| {
        const end = if (index + 1 < inputs.len) inputs[index + 1].first_chunk else chunk_count;
        var hasher = std.crypto.hash.Blake3.init(.{});
        var size_bytes: [8]u8 = undefined;
        std.mem.writeInt(u64, &size_bytes, input.bytes.len, .little);
        hasher.update(&size_bytes);
        for (chunk_digests[input.first_chunk..end]) |chunk_digest| hasher.update(&chunk_digest);
        hasher.final(digest);
    }
    return null;
}

pub const PrelinkError = linker.LinkError || host_prelink.FinishError || HostPrelink.FinishError || CoffHostPrelink.FinishError || error{ReadFailed};

/// Link the platform's host with LLD into a host record (cold path) and
/// file it in the cache, when there is one. The caller owns the record.
/// `provides` carries the layouts for section-backed windows (ELF PIE/shared,
/// Mach-O and COFF); `unwind_class` is a Mach-O host's unwind room class,
/// and 0 for any other.
pub fn prelink(ctx: *CliCtx, spec: *const HostSpec, key: [32]u8, manager: ?*CacheManager, scratch_dir: []const u8, provides: []const host_prelink.Provide, unwind_class: HostPrelink.UnwindClass) PrelinkError![]align(16) u8 {
    std.debug.assert(!spec.pie or (spec.format == .elf and !spec.shared));
    std.debug.assert(spec.format == .macho or unwind_class == 0);
    const arm64 = spec.target.toCpuArch() == .aarch64;
    const elf_kind: host_prelink.Kind = if (spec.shared) .shared else if (spec.pie) .pie else .executable;
    const object_path = try std.fs.path.join(ctx.arena, &.{ scratch_dir, if (spec.format == .coff) "roc_fast_dev_host.obj" else "roc_fast_dev_host.o" });
    const exe_path = try std.fs.path.join(ctx.arena, &.{ scratch_dir, "roc_fast_dev_host" });
    const exe: []u8 = switch (spec.format) {
        .elf => elf: {
            const object = if (elf_kind.positionIndependent()) try host_prelink.linkPositionIndependentObject(ctx.gpa, arm64, provides) else try host_prelink.linkObject(ctx.gpa, arm64, spec.provides);
            defer ctx.gpa.free(object);
            std.Io.Dir.cwd().writeFile(ctx.io.std_io, .{ .sub_path = object_path, .data = object }) catch return error.LinkFailed;
            try linker.link(ctx, elfLinkConfig(spec, &.{object_path}, exe_path, scratch_dir));
            break :elf try readLinkedHost(ctx, exe_path);
        },
        .macho => try linkMachOHost(ctx, spec, provides, HostPrelink.unwindClassSize(unwind_class), object_path, exe_path, scratch_dir),
        .coff => coff: {
            const object = try CoffHostPrelink.linkObject(ctx.gpa, arm64, provides, spec.keep);
            defer ctx.gpa.free(object);
            std.Io.Dir.cwd().writeFile(ctx.io.std_io, .{ .sub_path = object_path, .data = object }) catch return error.LinkFailed;
            try linkCoffHost(ctx, spec, object_path, exe_path, scratch_dir);
            break :coff try readLinkedHost(ctx, exe_path);
        },
    };
    defer ctx.gpa.free(exe);
    const record = switch (spec.format) {
        .elf => try host_prelink.finish(ctx.gpa, exe, spec.provides, spec.keep, elf_kind, provides),
        .macho => try HostPrelink.finish(ctx.gpa, exe, provides, spec.keep, unwind_class),
        .coff => try CoffHostPrelink.finish(ctx.gpa, exe, provides, spec.keep),
    };
    if (manager) |cache| cache.storeFamilyBytes(.prelinked_host, key, record, host_scope, "prelinked host");
    return record;
}

fn readLinkedHost(ctx: *CliCtx, exe_path: []const u8) PrelinkError![]u8 {
    return std.Io.Dir.cwd().readFileAlloc(ctx.io.std_io, exe_path, ctx.gpa, .unlimited) catch return error.ReadFailed;
}

/// Link a Mach-O host whose unwind room is `room` bytes, and read it.
fn linkMachOHost(ctx: *CliCtx, spec: *const HostSpec, provides: []const host_prelink.Provide, room: u64, object_path: []const u8, exe_path: []const u8, scratch_dir: []const u8) PrelinkError![]u8 {
    const object = try HostPrelink.linkObject(ctx.gpa, spec.target.toCpuArch() == .aarch64, provides, spec.keep, room);
    defer ctx.gpa.free(object);
    std.Io.Dir.cwd().writeFile(ctx.io.std_io, .{ .sub_path = object_path, .data = object }) catch return error.LinkFailed;
    // Every kept symbol is left to dynamic lookup when nothing defines it,
    // so a host lacking one still links; the patch link reports it when
    // the app imports it.
    var extra_args: std.ArrayList([]const u8) = .empty;
    defer extra_args.deinit(ctx.gpa);
    try extra_args.appendSlice(ctx.gpa, &.{ "-headerpad", headerpad_arg, "-S", "-no_fixup_chains", "-adhoc_codesign" });
    for (spec.keep) |name| {
        try extra_args.append(ctx.gpa, "-U");
        try extra_args.append(ctx.gpa, try std.fmt.allocPrint(ctx.arena, "_{s}", .{name}));
    }
    try linker.link(ctx, .{
        .target_format = .macho,
        .target_abi = spec.link_abi,
        .target_os = .macos,
        .target_arch = spec.target.toCpuArch(),
        .output_path = exe_path,
        .output_kind = if (spec.shared) .shared_lib else .exe,
        .export_symbols = spec.exports,
        .lazy_platform_archives = true,
        .object_files = &.{object_path},
        .platform_files_pre = spec.platform_files_pre,
        .platform_files_post = spec.platform_files_post,
        .extra_args = extra_args.items,
        .platform_files_dir = spec.platform_files_dir,
        .scratch_dir = scratch_dir,
    });
    return readLinkedHost(ctx, exe_path);
}

/// Link a COFF host. Every kept symbol and every provide is named to the
/// link (`/include`), which keeps the provides' windows and gives a DLL's
/// symbol its import thunk; a kept symbol nothing defines is left
/// unresolved, so a host lacking one still links, and the patch link
/// reports it when the app imports it. The page file alignment leaves the
/// header page room for the section headers the patch link appends.
fn linkCoffHost(ctx: *CliCtx, spec: *const HostSpec, object_path: []const u8, exe_path: []const u8, scratch_dir: []const u8) PrelinkError!void {
    const included = try sortedUnion(ctx.arena, &.{ spec.keep, spec.provides });
    try linker.link(ctx, .{
        .target_format = .coff,
        .target_abi = spec.link_abi,
        .target_os = .windows,
        .target_arch = spec.target.toCpuArch(),
        .output_path = exe_path,
        .output_kind = if (spec.shared) .shared_lib else .exe,
        .export_symbols = spec.exports,
        .lazy_platform_archives = true,
        .object_files = &.{object_path},
        .platform_files_pre = spec.platform_files_pre,
        .platform_files_post = spec.platform_files_post,
        .force_undefined_symbols = included,
        .extra_args = &.{ "/filealign:4096", "/force:unresolved" },
        .platform_files_dir = spec.platform_files_dir,
        .scratch_dir = scratch_dir,
    });
}

/// The ELF host's link contract, shared by embedded-LLD linking and tests
/// that invoke LLD as a subprocess.
pub fn elfLinkConfig(spec: *const HostSpec, objects: []const []const u8, output_path: []const u8, scratch_dir: []const u8) linker.LinkConfig {
    return .{
        .target_format = .elf,
        .target_abi = spec.link_abi,
        .target_os = spec.target.toOsTag(),
        .target_arch = spec.target.toCpuArch(),
        .output_path = output_path,
        .output_kind = if (spec.shared) .shared_lib else .exe,
        .elf_pie = spec.pie,
        .export_symbols = spec.exports,
        .lazy_platform_archives = true,
        .object_files = objects,
        .platform_files_pre = spec.platform_files_pre,
        .platform_files_post = spec.platform_files_post,
        .force_undefined_symbols = spec.keep,
        .platform_files_dir = spec.platform_files_dir,
        .scratch_dir = scratch_dir,
    };
}

const headerpad_arg = std.fmt.comptimePrint("0x{x}", .{HostPrelink.headerpad});

fn now(std_io: std.Io) i96 {
    return std.Io.Timestamp.now(std_io, .awake).nanoseconds;
}

fn elapsed(std_io: std.Io, started: i96) u64 {
    return @intCast(@max(0, now(std_io) - started));
}

/// Sorted, distinct copies of the union of `lists`, allocated from `arena`.
pub fn sortedUnion(arena: Allocator, lists: []const []const []const u8) Allocator.Error![]const []const u8 {
    var seen: std.StringArrayHashMapUnmanaged(void) = .empty;
    for (lists) |list| for (list) |name| try seen.put(arena, name, {});
    const names = try arena.dupe([]const u8, seen.keys());
    std.mem.sort([]const u8, names, {}, struct {
        fn lessThan(_: void, a: []const u8, b: []const u8) bool {
            return std.mem.lessThan(u8, a, b);
        }
    }.lessThan);
    return names;
}

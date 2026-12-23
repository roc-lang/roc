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
//! (`HostJob`) hashes the platform's host inputs, finds the host in the cache
//! or links it with LLD and files it, and copies it into the output, all while
//! the program compiles; on macOS the copy is a clone where the filesystem has
//! them. An ELF PIE/shared, Mach-O or COFF host's key also covers the kinds and
//! sizes of the `provides` symbols, so the job waits for them: the checked
//! platform tells them when every one is a procedure, before the app is
//! checked, and the program's images tell the size of a data value.
const std = @import("std");
const base = @import("base");
const compile = @import("compile");
const embedded_lld = @import("embedded_lld");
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

    /// Whether the host's windows for the provides are sections sized by
    /// their layouts. A fixed ELF executable's are fixed addresses.
    pub fn windowsNeedLayouts(self: *const HostSpec) bool {
        return self.format != .elf or self.shared or self.pie;
    }
};

/// The background job that puts the host into the output: it hashes the host
/// inputs, waits for the provides' layouts, finds the host in the cache, links
/// it when it is not there, and copies it. It reports nothing; the link step
/// waits for it and reports what it found.
pub const HostJob = struct {
    gpa: Allocator,
    std_io: std.Io,
    /// The context the job links the host with, which nothing else uses
    /// while the job runs.
    ctx: CliCtx,
    /// Null for a build without a cache, whose lookup misses and whose
    /// prelink files nothing.
    manager: ?*CacheManager,
    spec: *const HostSpec,
    output: *OutputFile,
    /// Holds the files a link of the host makes.
    scratch_dir: []const u8,
    thread: ?std.Thread = null,
    /// The provides' layouts, sorted as `HostSpec.provides`, once
    /// `provides_known` is set.
    provides: []const host_prelink.Provide = &.{},
    provides_known: std.Io.Event = .unset,
    /// Set with `provides_known` when the build ends without a link.
    abandoned: bool = false,
    /// A Mach-O host's unwind room class, and 0 for any other host.
    unwind_class: HostPrelink.UnwindClass,
    key: [32]u8 = undefined,
    /// The content digests of the host inputs.
    digests: std.ArrayList([32]u8) = .empty,
    outcome: Outcome = .pending,
    /// What the linker said when the job linked the host, until the link
    /// step takes it to report (`takeLinkerOutcome`).
    linker_outcome: ?embedded_lld.Outcome = null,
    hash_ns: u64 = 0,
    lookup_ns: u64 = 0,
    link_ns: u64 = 0,
    copy_ns: u64 = 0,

    pub const Outcome = union(enum) {
        pending,
        /// The host's record, with the host already in the output.
        placed: Record,
        /// A host input could not be read.
        unreadable_input: []const u8,
        /// The host could not be linked.
        unlinked: PrelinkError,
        failed: OutputFile.Error,
    };

    /// A host record, mapped from the file that holds it.
    pub const Record = struct {
        mapping: []align(std.heap.page_size_min) const u8,
        source: union(enum) {
            cached: compile.manager.AcquiredArtifact,
            /// The scratch file a link of this build wrote.
            linked: std.Io.File,
        },

        fn deinit(self: *Record, std_io: std.Io) void {
            link_output.unmapReadOnly(self.mapping);
            switch (self.source) {
                .cached => |*artifact| artifact.deinit(),
                .linked => |file| file.close(std_io),
            }
        }
    };

    /// Start the job on its own thread.
    pub fn start(self: *HostJob) std.Thread.SpawnError!void {
        self.thread = try std.Thread.spawn(.{}, run, .{self});
    }

    /// Give the job the provides' layouts, sorted as `HostSpec.provides`.
    /// They outlive the job.
    pub fn giveProvides(self: *HostJob, provides: []const host_prelink.Provide) void {
        std.debug.assert(!self.provides_known.isSet());
        self.provides = provides;
        self.provides_known.set(self.std_io);
    }

    /// Wait for the job to finish. It has its provides.
    pub fn wait(self: *HostJob) void {
        std.debug.assert(self.provides_known.isSet());
        if (self.thread) |thread| thread.join();
        self.thread = null;
    }

    pub fn deinit(self: *HostJob) void {
        if (!self.provides_known.isSet()) {
            self.abandoned = true;
            self.provides_known.set(self.std_io);
        }
        self.wait();
        self.release();
        if (self.takeLinkerOutcome()) |said| self.gpa.free(said.diagnostics);
        self.digests.deinit(self.gpa);
    }

    fn release(self: *HostJob) void {
        switch (self.outcome) {
            .placed => |*record| record.deinit(self.std_io),
            .pending, .unreadable_input, .unlinked, .failed => {},
        }
        self.outcome = .pending;
    }

    /// What the linker said when the job last linked the host, if it did.
    /// The caller frees the diagnostics.
    pub fn takeLinkerOutcome(self: *HostJob) ?embedded_lld.Outcome {
        defer self.linker_outcome = null;
        return self.linker_outcome;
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
        self.provides_known.waitUncancelable(self.std_io);
        if (!self.abandoned) self.placeHost();
    }

    /// Replace the placed Mach-O host with the one whose unwind room is of
    /// `unwind_class`, on the calling thread, after the job finished.
    pub fn moveToUnwindClass(self: *HostJob, unwind_class: HostPrelink.UnwindClass) void {
        std.debug.assert(self.thread == null and self.outcome == .placed);
        std.debug.assert(self.spec.format == .macho and unwind_class > self.unwind_class);
        self.release();
        self.unwind_class = unwind_class;
        self.placeHost();
    }

    fn fail(self: *HostJob, err: OutputFile.Error) void {
        self.outcome = .{ .failed = err };
    }

    /// Find or link the host whose windows and unwind room are known, and
    /// put it into the output.
    fn placeHost(self: *HostJob) void {
        self.key = self.keyFor();
        const lookup_started = now(self.std_io);
        const cached = self.lookup();
        self.lookup_ns = elapsed(self.std_io, lookup_started);
        if (cached) |record| {
            const artifact = record.source.cached;
            return self.place(record, artifact.file.handle, artifact.path);
        }
        const link_started = now(self.std_io);
        const path = std.fs.path.join(self.ctx.arena, &.{ self.scratch_dir, "roc_fast_dev_host.record" }) catch return self.fail(error.OutOfMemory);
        const record = self.linkRecord(path) catch |err| {
            self.outcome = .{ .unlinked = err };
            return;
        };
        self.link_ns += elapsed(self.std_io, link_started);
        self.place(record, record.source.linked.handle, path);
    }

    /// Link the host and map its record from the file at `path`, so the
    /// build holds none of it in memory while the program compiles.
    fn linkRecord(self: *HostJob, path: []const u8) PrelinkError!Record {
        {
            // The program compiles on while and after the host is linked, so
            // the link's memory goes back to the system when it ends.
            defer if (comptime linker.llvm_available) embedded_lld.releaseFreedMemory();
            const bytes = try prelink(&self.ctx, self.spec, self.scratch_dir, self.provides, self.unwind_class, &self.linker_outcome);
            defer std.heap.page_allocator.free(bytes);
            if (self.manager) |manager| manager.storeFamilyBytes(.prelinked_host, self.key, bytes, host_scope, "prelinked host");
            std.Io.Dir.cwd().writeFile(self.std_io, .{ .sub_path = path, .data = bytes }) catch return error.LinkFailed;
        }
        const file = std.Io.Dir.cwd().openFile(self.std_io, path, .{}) catch return error.ReadFailed;
        errdefer file.close(self.std_io);
        const stat = file.stat(self.std_io) catch return error.ReadFailed;
        const mapping = mapReadOnly(file.handle, std.math.cast(usize, stat.size) orelse return error.HostTooLarge) catch return error.ReadFailed;
        return .{ .mapping = mapping, .source = .{ .linked = file } };
    }

    /// Begin the output as the host's bytes `record` holds: an ELF record
    /// holds the host after its header page, a Mach-O record's host leads, a
    /// COFF record's up to its symbol table.
    fn place(self: *HostJob, record: Record, handle: std.Io.File.Handle, path: []const u8) void {
        const host: HostStart = switch (self.spec.format) {
            .elf => .{ .offset = host_prelink.host_offset, .bytes = (host_prelink.View.init(record.mapping) catch notRecord()).host() },
            .macho => .{ .offset = 0, .bytes = (HostPrelink.View.init(record.mapping) catch notRecord()).segments() },
            .coff => .{ .offset = 0, .bytes = (CoffHostPrelink.View.init(record.mapping) catch notRecord()).sections() },
        };
        const copy_started = now(self.std_io);
        self.output.copyHost(self.gpa, .{ .handle = handle, .path = path, .offset = host.offset }, host.bytes) catch |err| {
            var unplaced = record;
            unplaced.deinit(self.std_io);
            return self.fail(err);
        };
        self.copy_ns += elapsed(self.std_io, copy_started);
        self.outcome = .{ .placed = record };
    }

    /// The host's key, from the hashed inputs, the provides' layouts and a
    /// Mach-O host's unwind room class.
    fn keyFor(self: *const HostJob) [32]u8 {
        return host_prelink.key(.{
            .record_version = switch (self.spec.format) {
                .elf => host_prelink.format_version,
                .macho => HostPrelink.format_version,
                .coff => CoffHostPrelink.format_version,
            },
            .target = @tagName(self.spec.target),
            .link_abi = @tagName(self.spec.link_abi),
            .provides = self.spec.provides,
            .provide_layouts = self.provides,
            .keep = self.spec.keep,
            .shared = self.spec.shared,
            .pie = self.spec.pie,
            .exports = self.spec.exports,
            .unwind_class = self.unwind_class,
            .link_items = self.spec.link_items,
            .bundle_hash = self.spec.bundle_hash,
            .input_digests = self.digests.items,
        });
    }

    /// The host's record in the cache under `key`, if it is there.
    fn lookup(self: *HostJob) ?Record {
        const manager = self.manager orelse return null;
        var artifact = manager.acquireFamily(.prelinked_host, self.key, host_scope) orelse return null;
        const size = std.math.cast(usize, artifact.size) orelse {
            artifact.deinit();
            return null;
        };
        const mapping = mapReadOnly(artifact.file.handle, size) catch {
            artifact.deinit();
            return null;
        };
        // A record that is not the length it records is a miss. The key
        // names the target and the record format, so the entry is a record
        // of this format; only Debug builds check that (design.md "Cache
        // storage").
        const length_matches = switch (self.spec.format) {
            .elf => host_prelink.View.lengthMatches(mapping),
            .macho => HostPrelink.View.lengthMatches(mapping),
            .coff => CoffHostPrelink.View.lengthMatches(mapping),
        };
        if (!length_matches) {
            link_output.unmapReadOnly(mapping);
            manager.rejectEntry(.checked, .prelinked_host, self.key, host_scope, artifact.stamp(), "the length it records is not its length of {d} bytes", .{mapping.len});
            artifact.deinit();
            return null;
        }
        return .{ .mapping = mapping, .source = .{ .cached = artifact } };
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

/// Link the platform's host with LLD into a host record, which the caller
/// owns. What the linker said goes to `said`, for the caller to report.
/// `provides` carries the layouts for section-backed windows (ELF PIE/shared,
/// Mach-O and COFF); `unwind_class` is a Mach-O host's unwind room class,
/// and 0 for any other.
fn prelink(ctx: *CliCtx, spec: *const HostSpec, scratch_dir: []const u8, provides: []const host_prelink.Provide, unwind_class: HostPrelink.UnwindClass, said: *?embedded_lld.Outcome) PrelinkError![]align(16) u8 {
    std.debug.assert(!spec.pie or (spec.format == .elf and !spec.shared));
    std.debug.assert(spec.format == .macho or unwind_class == 0);
    const arm64 = spec.target.toCpuArch() == .aarch64;
    const elf_kind: host_prelink.Kind = if (spec.shared) .shared else if (spec.pie) .pie else .executable;
    const object_path = try std.fs.path.join(ctx.arena, &.{ scratch_dir, if (spec.format == .coff) "roc_fast_dev_host.obj" else "roc_fast_dev_host.o" });
    const exe_path = try std.fs.path.join(ctx.arena, &.{ scratch_dir, "roc_fast_dev_host" });
    const object = switch (spec.format) {
        .elf => if (elf_kind.positionIndependent()) try host_prelink.linkPositionIndependentObject(ctx.gpa, arm64, provides) else try host_prelink.linkObject(ctx.gpa, arm64, spec.provides),
        .macho => try HostPrelink.linkObject(ctx.gpa, arm64, provides, spec.keep, HostPrelink.unwindClassSize(unwind_class)),
        .coff => try CoffHostPrelink.linkObject(ctx.gpa, arm64, provides, spec.keep),
    };
    {
        defer ctx.gpa.free(object);
        std.Io.Dir.cwd().writeFile(ctx.io.std_io, .{ .sub_path = object_path, .data = object }) catch return error.LinkFailed;
    }
    const outcome = try linker.run(ctx, switch (spec.format) {
        .elf => elfLinkConfig(spec, &.{object_path}, exe_path, scratch_dir),
        .macho => try machoLinkConfig(ctx.arena, spec, &.{object_path}, exe_path, scratch_dir),
        .coff => try coffLinkConfig(ctx.arena, spec, &.{object_path}, exe_path, scratch_dir),
    });
    std.debug.assert(said.* == null);
    said.* = outcome;
    if (!outcome.succeeded) return error.LinkFailed;
    if (spec.format == .elf) {
        // `finish` moves the program header table in these bytes.
        const exe = std.Io.Dir.cwd().readFileAlloc(ctx.io.std_io, exe_path, ctx.gpa, .unlimited) catch return error.ReadFailed;
        defer ctx.gpa.free(exe);
        return host_prelink.finish(std.heap.page_allocator, exe, spec.provides, spec.keep, elf_kind, provides);
    }
    const exe = try mapLinkedHost(ctx.io.std_io, exe_path);
    defer link_output.unmapReadOnly(exe);
    return switch (spec.format) {
        .elf => unreachable, // returned above
        .macho => try HostPrelink.finish(std.heap.page_allocator, exe, provides, spec.keep, unwind_class),
        .coff => try CoffHostPrelink.finish(std.heap.page_allocator, exe, provides, spec.keep),
    };
}

fn mapLinkedHost(std_io: std.Io, exe_path: []const u8) PrelinkError![]align(std.heap.page_size_min) const u8 {
    const file = std.Io.Dir.cwd().openFile(std_io, exe_path, .{}) catch return error.ReadFailed;
    defer file.close(std_io);
    const stat = file.stat(std_io) catch return error.ReadFailed;
    return mapReadOnly(file.handle, std.math.cast(usize, stat.size) orelse return error.HostTooLarge) catch return error.ReadFailed;
}

/// The Mach-O host's link contract.
fn machoLinkConfig(arena: Allocator, spec: *const HostSpec, objects: []const []const u8, output_path: []const u8, scratch_dir: []const u8) Allocator.Error!linker.LinkConfig {
    // Every kept symbol is left to dynamic lookup when nothing defines it,
    // so a host lacking one still links; the patch link reports it when
    // the app imports it.
    var extra_args: std.ArrayList([]const u8) = .empty;
    try extra_args.appendSlice(arena, &.{ "-headerpad", headerpad_arg, "-S", "-no_fixup_chains", "-no_adhoc_codesign" });
    for (spec.keep) |name| {
        try extra_args.append(arena, "-U");
        try extra_args.append(arena, try std.fmt.allocPrint(arena, "_{s}", .{name}));
    }
    return .{
        .target_format = .macho,
        .target_abi = spec.link_abi,
        .target_os = .macos,
        .target_arch = spec.target.toCpuArch(),
        .output_path = output_path,
        .output_kind = if (spec.shared) .shared_lib else .exe,
        .export_symbols = spec.exports,
        .lazy_platform_archives = true,
        .object_files = objects,
        .platform_files_pre = spec.platform_files_pre,
        .platform_files_post = spec.platform_files_post,
        .extra_args = extra_args.items,
        .platform_files_dir = spec.platform_files_dir,
        .scratch_dir = scratch_dir,
    };
}

/// The COFF host's link contract. Every kept symbol and every provide is named to the
/// link (`/include`), which keeps the provides' windows and gives a DLL's
/// symbol its import thunk; a kept symbol nothing defines is left
/// unresolved, so a host lacking one still links, and the patch link
/// reports it when the app imports it. The page file alignment leaves the
/// header page room for the section headers the patch link appends.
fn coffLinkConfig(arena: Allocator, spec: *const HostSpec, objects: []const []const u8, output_path: []const u8, scratch_dir: []const u8) Allocator.Error!linker.LinkConfig {
    const included = try sortedUnion(arena, &.{ spec.keep, spec.provides });
    return .{
        .target_format = .coff,
        .target_abi = spec.link_abi,
        .target_os = .windows,
        .target_arch = spec.target.toCpuArch(),
        .output_path = output_path,
        .output_kind = if (spec.shared) .shared_lib else .exe,
        .export_symbols = spec.exports,
        .lazy_platform_archives = true,
        .object_files = objects,
        .platform_files_pre = spec.platform_files_pre,
        .platform_files_post = spec.platform_files_post,
        .force_undefined_symbols = included,
        .extra_args = &.{ "/filealign:4096", "/force:unresolved" },
        .platform_files_dir = spec.platform_files_dir,
        .scratch_dir = scratch_dir,
    };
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

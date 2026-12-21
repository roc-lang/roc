//! Module cache for Roc files
//!
//! This module provides memory-mapped caching for compiled Roc modules,
//! allowing fast serialization and deserialization of ModuleEnv and CIR data.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const collections = @import("collections");
const ctx_mod = @import("ctx");

const cache_versioning = @import("cache_versioning.zig");
const artifacts = @import("artifact_store.zig");
const CoreCtx = ctx_mod.CoreCtx;

const ModuleEnv = can.ModuleEnv;
const Allocator = std.mem.Allocator;

/// Magic number for cache validation
const CACHE_MAGIC: u32 = 0x524F4343; // "ROCC" in ASCII

/// Cache header that gets written to disk before the cached data
pub const Header = struct {
    /// Magic number for validation
    magic: u32,

    /// Version hash of ModuleEnv.Serialized layout.
    /// Invalidates cache if ModuleEnv.Serialized layout changes.
    version_hash: [32]u8,

    /// Total size of the data section (excluding this header)
    data_size: u32,

    /// Diagnostic counts for accurate reporting when loading from cache
    error_count: u32,
    warning_count: u32,

    /// Padding to ensure alignment
    _padding: [4]u8 = @as([4]u8, @splat(0)),

    /// Error specific to initializing a Header from bytes
    pub const InitError = error{
        PartialRead,
        InvalidMagic,
        InvalidVersionHash,
    };

    /// Where the data section starts: the header, padded so the data keeps the
    /// serialization alignment. Writers and readers both use this, so a buffer
    /// is never checked against one size and sliced at another.
    pub const data_offset = std.mem.alignForward(usize, @sizeOf(Header), collections.SERIALIZATION_ALIGNMENT.toByteUnits());

    /// Verify that the given buffer begins with a valid Header and holds the
    /// whole data section it describes.
    pub fn initFromBytes(buf: []align(@alignOf(Header)) u8) InitError!*Header {
        if (buf.len < data_offset) {
            return InitError.PartialRead;
        }

        const header = @as(*Header, @ptrCast(buf.ptr));

        // The buffer might not contain complete data after the header
        if (buf.len - data_offset < header.data_size) {
            return InitError.PartialRead;
        }

        // Validate magic
        if (header.magic != CACHE_MAGIC) return InitError.InvalidMagic;

        // Validate version hash
        if (!std.mem.eql(u8, &header.version_hash, &cache_versioning.module_env_layout)) {
            return InitError.InvalidVersionHash;
        }

        return header;
    }
};

/// Memory-mapped cache that can be read directly from disk
pub const CacheModule = struct {
    header: *const Header,
    data: []align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8,

    /// The 16-byte alignment every serialized cache buffer requires.
    pub const SERIALIZATION_ALIGNMENT = collections.SERIALIZATION_ALIGNMENT;

    /// Create a cache by serializing ModuleEnv and CIR data.
    /// The provided allocator is used for the returned cache data, while
    /// the arena allocator is used for temporary serialization data.
    pub fn create(
        allocator: Allocator,
        arena_allocator: Allocator,
        module_env: *const ModuleEnv,
        _: *const ModuleEnv, // ModuleEnv contains the canonical IR
        error_count: u32,
        warning_count: u32,
    ) Allocator.Error![]align(SERIALIZATION_ALIGNMENT.toByteUnits()) u8 {
        const CompactWriter = collections.CompactWriter;

        // Create CompactWriter
        var writer = CompactWriter.init();

        // Allocate space for ModuleEnv.Serialized
        const serialized_ptr = try writer.appendAlloc(arena_allocator, ModuleEnv.Serialized);

        // Serialize the ModuleEnv
        try serialized_ptr.serialize(module_env, arena_allocator, &writer);

        // Get the total size
        const total_data_size = writer.total_bytes;

        // Allocate cache_data for header + data
        const total_size = Header.data_offset + total_data_size;
        const cache_data = try allocator.alignedAlloc(u8, SERIALIZATION_ALIGNMENT, total_size);
        errdefer allocator.free(cache_data);

        // Initialize header
        const header = @as(*Header, @ptrCast(cache_data.ptr));
        header.* = Header{
            .magic = CACHE_MAGIC,
            .version_hash = cache_versioning.module_env_layout,
            .data_size = @intCast(total_data_size),
            .error_count = error_count,
            .warning_count = warning_count,
            ._padding = @as([4]u8, @splat(0)),
        };

        // Consolidate the scattered iovecs into the cache data buffer
        const data_section = cache_data[Header.data_offset..];
        var offset: usize = 0;
        for (writer.iovecs.items) |iovec| {
            const end = offset + iovec.iov_len;
            @memcpy(data_section[offset..end], iovec.iov_base[0..iovec.iov_len]);
            offset = end;
        }

        return cache_data;
    }

    /// Load a cache from memory-mapped data
    pub fn fromMappedMemory(mapped_data: []align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8) (Allocator.Error || error{ BufferTooSmall, InvalidMagicNumber, CacheVersionHashMismatch })!CacheModule {
        // Validates the magic, the version hash, and that the buffer holds the
        // whole data section.
        const header = Header.initFromBytes(@constCast(mapped_data)) catch |err| {
            return switch (err) {
                error.PartialRead => error.BufferTooSmall,
                error.InvalidMagic => error.InvalidMagicNumber,
                error.InvalidVersionHash => error.CacheVersionHashMismatch,
            };
        };

        const data = mapped_data[Header.data_offset..][0..header.data_size];

        return CacheModule{
            .header = header,
            .data = @as([]align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8, @alignCast(data)),
        };
    }

    /// Restore ModuleEnv from the cached data
    /// `module_basename` is the source-visible final path segment, not the
    /// logical import path. Both it and `source` must remain valid for the
    /// lifetime of the restored ModuleEnv.
    pub fn restore(self: *const CacheModule, allocator: Allocator, module_basename: []const u8, source: []const u8) (Allocator.Error || error{BufferTooSmall})!*ModuleEnv {
        // The entire data section contains the serialized ModuleEnv
        const serialized_data = self.data;

        // The ModuleEnv.Serialized should be at the beginning of the data
        // Note: Check against Serialized size, not ModuleEnv size, since we're deserializing from Serialized format
        if (serialized_data.len < @sizeOf(ModuleEnv.Serialized)) {
            return error.BufferTooSmall;
        }

        // Get pointer to the serialized ModuleEnv
        const deserialized_ptr = @as(*ModuleEnv.Serialized, @ptrCast(@alignCast(@constCast(serialized_data.ptr))));
        // Only Debug builds check what the entry holds, and a failed check is
        // a compiler invariant (design.md "Cache storage").
        if (base.checks_cache_contents) deserialized_ptr.validate(serialized_data.len) catch base.invariant("a cached module environment fails validation", .{});

        // The env is relocated in place, so its lists borrow this module's data.
        const module_env_ptr = try allocator.create(ModuleEnv);
        errdefer allocator.destroy(module_env_ptr);
        module_env_ptr.* = try deserialized_ptr.deserializeInPlace(@intFromPtr(serialized_data.ptr), allocator, source, module_basename, .sealed);

        return module_env_ptr;
    }

    /// A loaded cache entry file, memory-mapped or read onto the heap, whose
    /// payload lies between the file's length prefix and length trailer.
    pub const CacheData = struct {
        storage: Storage,
        /// Which file was loaded, for discarding it when it proves corrupt.
        stamp: artifacts.Stamp,

        pub const Storage = union(enum) {
            mapped: CoreCtx.MappedFile,
            allocated: []align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8,
        };

        /// The whole file, its length prefix and trailer included.
        pub fn file(self: CacheData) []align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8 {
            return switch (self.storage) {
                .mapped => |m| blk: {
                    // Mappings are page-aligned, which satisfies the 16-byte
                    // serialization alignment.
                    comptime std.debug.assert(std.heap.page_size_min >= SERIALIZATION_ALIGNMENT.toByteUnits());
                    break :blk @alignCast(m.bytes());
                },
                .allocated => |a| a,
            };
        }

        /// The payload: the file between its length prefix and trailer,
        /// which keeps the file's 16-byte alignment. The file passed the
        /// length check when it was loaded.
        pub fn data(self: CacheData) []align(SERIALIZATION_ALIGNMENT.toByteUnits()) const u8 {
            comptime std.debug.assert(artifacts.length_prefix_len % SERIALIZATION_ALIGNMENT.toByteUnits() == 0);
            return @alignCast(artifacts.payload(self.file()));
        }

        pub fn deinit(self: CacheData, allocator: Allocator) void {
            switch (self.storage) {
                .mapped => |m| m.unmap(),
                .allocated => |a| allocator.free(a),
            }
        }

        /// Hand the data to an environment relocated in place inside it, whose
        /// `deinit` releases it with the allocator that allocated it (the
        /// environment's), so it must not be released here as well.
        pub fn intoLoadedEntry(self: CacheData) ModuleEnv.LoadedEntry {
            return switch (self.storage) {
                .mapped => |mapped| .{ .bytes = mapped.region, .release = &releaseMapped },
                .allocated => |allocated| .{ .bytes = @constCast(allocated), .release = &releaseAllocated },
            };
        }

        fn releaseMapped(bytes: []align(SERIALIZATION_ALIGNMENT.toByteUnits()) u8, _: Allocator) void {
            const mapped: CoreCtx.MappedFile = .{ .region = @alignCast(bytes), .file_len = bytes.len };
            mapped.unmap();
        }

        fn releaseAllocated(bytes: []align(SERIALIZATION_ALIGNMENT.toByteUnits()) u8, allocator: Allocator) void {
            allocator.free(bytes);
        }
    };
};

test "fromMappedMemory rejects a buffer that ends before the data section starts" {
    // A header that claims no data, in a buffer one byte short of the data offset.
    var buf: [Header.data_offset - 1]u8 align(CacheModule.SERIALIZATION_ALIGNMENT.toByteUnits()) = @splat(0);
    const header: *Header = @ptrCast(&buf);
    header.* = .{
        .magic = CACHE_MAGIC,
        .version_hash = cache_versioning.module_env_layout,
        .data_size = 0,
        .error_count = 0,
        .warning_count = 0,
    };
    try std.testing.expectError(error.BufferTooSmall, CacheModule.fromMappedMemory(&buf));
}

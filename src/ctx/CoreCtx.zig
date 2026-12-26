//! Unified context for the Roc compiler.
//!
//! Bundles allocators (gpa + arena) with a VTable-based I/O abstraction
//! so compiler-core code is decoupled from `std.fs`/`std.io`/`std.posix`.
//! Consumers (CLI, WASM playground, tests) inject a concrete implementation.
//!
//! Pre-built implementations:
//!   - `CoreCtx.default(...)`—delegates to the real OS (or stubs on wasm32)
//!   - `CoreCtx.testing(...)`—panics on every I/O call (override fields for mocks)

const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const private_dir_permissions: std.Io.Dir.Permissions = if (@hasDecl(std.Io.Dir.Permissions, "fromMode")) .fromMode(0o700) else .default_dir;
const private_file_permissions: std.Io.Dir.Permissions = if (@hasDecl(std.Io.Dir.Permissions, "fromMode")) .fromMode(0o600) else .default_file;

const Self = @This();

ctx: ?*anyopaque,
vtable: VTable,
std_io: std.Io,

/// General purpose allocator. Anything allocated with gpa must be freed.
/// Use for large allocations and things that might get reallocated.
gpa: Allocator,

/// Arena allocator that lives for the duration of a compilation phase.
/// Use for small and miscellaneous allocations that are never freed individually.
arena: Allocator,

/// A non-allocating question about one environment variable. Implementations
/// answer while the environment value is valid; no borrowed pointer escapes.
pub const EnvVarQuery = union(enum) {
    non_empty,
    equals: []const u8,
};

/// Function pointer table for I/O operations.
/// Implementations provide concrete functions; `ctx` is passed through as
/// the first argument, allowing implementations to carry state.
pub const VTable = struct {
    // --- Filesystem operations ---

    /// Read the entire contents of `path` into a newly-allocated slice.
    /// Caller owns the returned memory.
    readFile: *const fn (?*anyopaque, std.Io, []const u8, Allocator) ReadError![]u8,

    /// Read `path` into a caller-provided `buffer`. Returns the number of bytes read.
    readFileInto: *const fn (?*anyopaque, std.Io, []const u8, []u8) ReadError!usize,

    /// Write `data` to `path`, creating the file if it doesn't exist or
    /// truncating it if it does.
    writeFile: *const fn (?*anyopaque, std.Io, []const u8, []const u8) WriteError!void,

    /// Exclusively create a unique sibling of `path`, write and close it.
    /// Caller owns the returned path and file. Failure removes only this
    /// operation's file; collisions never truncate or delete another file.
    writeTempFile: *const fn (?*anyopaque, std.Io, Allocator, []const u8, []const u8) (Allocator.Error || WriteError)![]u8 = &testingWriteTempFile,
    /// Produce a file incrementally. Implementations must consume the stream
    /// before returning; no producer or buffer pointers escape this call.
    writeFileStream: *const fn (?*anyopaque, std.Io, []const u8, FileStream) WriteError!void = &missingWriteFileStream,

    /// Return `true` if a file or directory exists at `path`.
    fileExists: *const fn (?*anyopaque, std.Io, []const u8) bool,

    /// Query metadata (kind, size, mtime) for `path`.
    stat: *const fn (?*anyopaque, std.Io, []const u8) StatError!FileInfo,

    /// Recursively list all entries under `path`.
    /// Caller owns the returned slice and every `.path` string in it.
    listDir: *const fn (?*anyopaque, std.Io, []const u8, Allocator) ListError![]FileEntry,

    /// List only the immediate children of `path`, without descending into
    /// them. Caller owns the returned slice and every `.path` string in it.
    /// Defaults to an error so backends with no real directory to scan
    /// need not implement it.
    listDirTop: *const fn (?*anyopaque, std.Io, []const u8, Allocator) ListError![]FileEntry = &missingListDirTop,

    /// Return the directory portion of a path, or `null` if there is none.
    /// No allocation—returns a slice into the input.
    dirName: *const fn (?*anyopaque, std.Io, []const u8) ?[]const u8,

    /// Return the final component (filename) of a path.
    /// No allocation—returns a slice into the input.
    baseName: *const fn (?*anyopaque, std.Io, []const u8) []const u8,

    /// Join path segments with the platform separator. Caller owns the result.
    joinPath: *const fn (?*anyopaque, std.Io, []const []const u8, Allocator) Allocator.Error![]const u8,

    /// Resolve `path` to a canonical absolute path. Caller owns the result.
    canonicalize: *const fn (?*anyopaque, std.Io, []const u8, Allocator) CanonicalizeError![]const u8,

    /// Create all directories in `path` recursively (like `mkdir -p`).
    makePath: *const fn (?*anyopaque, std.Io, []const u8) MakePathError!void,

    /// Atomically rename `old_path` to `new_path`.
    rename: *const fn (?*anyopaque, std.Io, []const u8, []const u8) RenameError!void,

    /// Add `new_path` as another name for the file `old_path` names, without
    /// replacing an existing `new_path` or following a final symbolic link.
    /// Defaults to `error.OperationUnsupported` for backends without hard links.
    hardLink: *const fn (?*anyopaque, std.Io, []const u8, []const u8) HardLinkError!void = &missingHardLink,

    /// Look up environment variable `key`. Caller owns the returned slice.
    getEnvVar: *const fn (?*anyopaque, std.Io, []const u8, Allocator) GetEnvVarError![]u8,

    /// Evaluate a non-allocating query against a statically named environment
    /// variable without exposing the environment's borrowed storage.
    queryEnvVar: *const fn (?*anyopaque, std.Io, [:0]const u8, EnvVarQuery) bool = &missingEnvVarQuery,

    /// Download `url` and extract its contents into `dest_path`, enforcing an
    /// optional limit on the decompressed size in bytes. Returns the total
    /// decompressed size.
    fetchUrl: *const fn (?*anyopaque, std.Io, Allocator, []const u8, []const u8, ?u64) FetchUrlError!u64,

    // --- Directory operations ---

    /// Delete a single file at `path`.
    deleteFile: *const fn (?*anyopaque, std.Io, []const u8) DeleteError!void,

    /// Delete an empty directory at `path`.
    deleteDir: *const fn (?*anyopaque, std.Io, []const u8) DeleteError!void,

    /// Recursively delete a directory tree at `path`.
    deleteTree: *const fn (?*anyopaque, std.Io, []const u8) DeleteError!void,

    /// Create a single directory at `path` (parent must exist).
    createDir: *const fn (?*anyopaque, std.Io, []const u8) MakePathError!void,

    /// Copy a file from `src_path` to `dst_path`.
    copyFile: *const fn (?*anyopaque, std.Io, []const u8, []const u8) CopyError!void,

    // --- Timing operations ---

    /// Return the current wall-clock time in nanoseconds since the Unix epoch.
    timestampNow: *const fn (?*anyopaque, std.Io) i128,

    // --- Stdio operations ---

    /// Write `data` to stdout.
    writeStdout: *const fn (?*anyopaque, std.Io, []const u8) StdioError!void,

    /// Write `data` to stderr.
    writeStderr: *const fn (?*anyopaque, std.Io, []const u8) StdioError!void,

    /// Read from stdin into `buf`. Returns the number of bytes read.
    readStdin: *const fn (?*anyopaque, std.Io, []u8) StdioError!usize,

    /// Return `true` if stdout is connected to a TTY.
    isTty: *const fn (?*anyopaque, std.Io) bool,

    /// Return the width (in columns) of the stderr terminal, or `null` if it
    /// is not a terminal or the width cannot be determined.
    terminalWidth: *const fn (?*anyopaque, std.Io) ?u16,

    // --- File mapping ---

    /// Map the file at `path` into memory as a private, copy-on-write
    /// mapping: writes to the returned bytes stay process-private and never
    /// reach the file on disk. Returns `null` when this implementation cannot
    /// map files (virtual filesystems, targets without `mmap`) or when this
    /// particular file cannot be mapped; callers then read the file through
    /// `readFile` instead. Release a returned mapping with `MappedFile.unmap`.
    mapFilePrivate: *const fn (?*anyopaque, std.Io, []const u8) ?MappedFile = &defaultMapFilePrivate,
};

/// Whether this target can produce private file mappings.
pub const can_map_files = @hasDecl(std.posix, "mmap") and
    builtin.target.os.tag != .windows and
    builtin.target.os.tag != .freestanding;

/// A private, copy-on-write file mapping produced by `mapFilePrivate`.
pub const MappedFile = struct {
    /// The mapped region, page-aligned. The leading `file_len` bytes are the
    /// file's contents; any bytes beyond them are zero padding to page size.
    region: []align(std.heap.page_size_min) u8,
    /// The mapped file's size in bytes.
    file_len: usize,

    /// The file's bytes within the mapping.
    pub fn bytes(self: MappedFile) []u8 {
        return self.region[0..self.file_len];
    }

    pub fn unmap(self: MappedFile) void {
        if (comptime can_map_files) std.posix.munmap(self.region);
    }
};

fn defaultMapFilePrivate(_: ?*anyopaque, _: std.Io, _: []const u8) ?MappedFile {
    return null;
}

// --- Filesystem wrapper methods ---

/// Read the entire contents of `path`. Caller owns returned slice.
pub fn readFile(self: Self, path: []const u8, allocator: Allocator) ReadError![]u8 {
    return self.vtable.readFile(self.ctx, self.std_io, path, allocator);
}

/// Read `path` into `buffer`. Returns bytes read.
pub fn readFileInto(self: Self, path: []const u8, buffer: []u8) ReadError!usize {
    return self.vtable.readFileInto(self.ctx, self.std_io, path, buffer);
}

/// Write `data` to `path`, creating or truncating the file.
pub fn writeFile(self: Self, path: []const u8, data: []const u8) WriteError!void {
    return self.vtable.writeFile(self.ctx, self.std_io, path, data);
}

/// Write a closed, exclusively owned staging file beside `path`.
/// Matches writeFile's durability: no fsync guarantee. On success the caller
/// must rename or remove the file, then free the returned path with allocator.
pub fn writeTempFile(self: Self, allocator: Allocator, path: []const u8, data: []const u8) (Allocator.Error || WriteError)![]u8 {
    return self.vtable.writeTempFile(self.ctx, self.std_io, allocator, path, data);
}

/// A borrowed producer for a file's complete contents.
pub const FileStream = struct {
    context: *const anyopaque,
    write: *const fn (*const anyopaque, *std.Io.Writer) std.Io.Writer.Error!void,
};

/// Write a producer's bytes without allocating a complete file-sized buffer.
pub fn writeFileStream(self: Self, path: []const u8, stream: FileStream) WriteError!void {
    return self.vtable.writeFileStream(self.ctx, self.std_io, path, stream);
}

/// Return `true` if a file (or directory) exists at `path`.
pub fn fileExists(self: Self, path: []const u8) bool {
    return self.vtable.fileExists(self.ctx, self.std_io, path);
}

/// Get metadata for `path`.
pub fn stat(self: Self, path: []const u8) StatError!FileInfo {
    return self.vtable.stat(self.ctx, self.std_io, path);
}

/// Map the file at `path` as a private, copy-on-write mapping, or `null` when
/// this context or target cannot map it. Release with `MappedFile.unmap`.
pub fn mapFilePrivate(self: Self, path: []const u8) ?MappedFile {
    return self.vtable.mapFilePrivate(self.ctx, self.std_io, path);
}

/// List all entries under `path` recursively. Caller owns the returned slice
/// and every `.path` string in it (free with `allocator`).
pub fn listDir(self: Self, path: []const u8, allocator: Allocator) ListError![]FileEntry {
    return self.vtable.listDir(self.ctx, self.std_io, path, allocator);
}

/// List only the immediate children of `path`, without descending into them.
/// Caller owns the returned slice and every `.path` string in it (free with
/// `allocator`).
pub fn listDirTop(self: Self, path: []const u8, allocator: Allocator) ListError![]FileEntry {
    return self.vtable.listDirTop(self.ctx, self.std_io, path, allocator);
}

/// Return the directory portion of a path (no allocation).
pub fn dirName(self: Self, path: []const u8) ?[]const u8 {
    return self.vtable.dirName(self.ctx, self.std_io, path);
}

/// Return the filename portion of a path (no allocation).
pub fn baseName(self: Self, path: []const u8) []const u8 {
    return self.vtable.baseName(self.ctx, self.std_io, path);
}

/// Join path segments. Caller owns the result.
pub fn joinPath(self: Self, parts: []const []const u8, allocator: Allocator) Allocator.Error![]const u8 {
    return self.vtable.joinPath(self.ctx, self.std_io, parts, allocator);
}

/// Resolve `path` to a canonical absolute path. Caller owns the result.
pub fn canonicalize(self: Self, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    return self.vtable.canonicalize(self.ctx, self.std_io, path, allocator);
}

/// Create all directories in `path` recursively (like `mkdir -p`).
pub fn makePath(self: Self, path: []const u8) MakePathError!void {
    return self.vtable.makePath(self.ctx, self.std_io, path);
}

/// Atomically rename `old_path` to `new_path`.
pub fn rename(self: Self, old_path: []const u8, new_path: []const u8) RenameError!void {
    return self.vtable.rename(self.ctx, self.std_io, old_path, new_path);
}

/// Add `new_path` as another name for the file `old_path` names. An existing
/// `new_path` is never replaced: it fails with `error.PathAlreadyExists`.
pub fn hardLink(self: Self, old_path: []const u8, new_path: []const u8) HardLinkError!void {
    return self.vtable.hardLink(self.ctx, self.std_io, old_path, new_path);
}

/// Look up environment variable `key`. Caller owns the returned slice.
pub fn getEnvVar(self: Self, key: []const u8, allocator: Allocator) GetEnvVarError![]u8 {
    return self.vtable.getEnvVar(self.ctx, self.std_io, key, allocator);
}

/// Return whether a statically named environment variable has a non-empty
/// value, without allocating or exposing borrowed environment storage.
pub fn envVarIsNonEmpty(self: Self, key: [:0]const u8) bool {
    return self.vtable.queryEnvVar(self.ctx, self.std_io, key, .non_empty);
}

/// Compare a statically named environment variable with `expected`, without
/// allocating or exposing borrowed environment storage.
pub fn envVarEquals(self: Self, key: [:0]const u8, expected: []const u8) bool {
    return self.vtable.queryEnvVar(self.ctx, self.std_io, key, .{ .equals = expected });
}

/// Download `url` and extract into `dest_path` directory, enforcing an
/// optional decompressed-size limit in bytes. Returns the decompressed size.
pub fn fetchUrl(self: Self, allocator: Allocator, url: []const u8, dest_path: []const u8, max_expanded_bytes: ?u64) FetchUrlError!u64 {
    return self.vtable.fetchUrl(self.ctx, self.std_io, allocator, url, dest_path, max_expanded_bytes);
}

// --- Directory wrapper methods ---

/// Delete a single file at `path`.
pub fn deleteFile(self: Self, path: []const u8) DeleteError!void {
    return self.vtable.deleteFile(self.ctx, self.std_io, path);
}

/// Delete an empty directory at `path`.
pub fn deleteDir(self: Self, path: []const u8) DeleteError!void {
    return self.vtable.deleteDir(self.ctx, self.std_io, path);
}

/// Recursively delete a directory tree at `path`.
pub fn deleteTree(self: Self, path: []const u8) DeleteError!void {
    return self.vtable.deleteTree(self.ctx, self.std_io, path);
}

/// Create a single directory at `path` (parent must exist).
pub fn createDir(self: Self, path: []const u8) MakePathError!void {
    return self.vtable.createDir(self.ctx, self.std_io, path);
}

/// Copy a file from `src_path` to `dst_path`.
pub fn copyFile(self: Self, src_path: []const u8, dst_path: []const u8) CopyError!void {
    return self.vtable.copyFile(self.ctx, self.std_io, src_path, dst_path);
}

// --- Timing wrapper methods ---

/// Return the current wall-clock time in nanoseconds since the Unix epoch.
pub fn timestampNow(self: Self) i128 {
    return self.vtable.timestampNow(self.ctx, self.std_io);
}

// --- Stdio wrapper methods ---

/// Write `data` to stdout.
pub fn writeStdout(self: Self, data: []const u8) StdioError!void {
    return self.vtable.writeStdout(self.ctx, self.std_io, data);
}

/// Write `data` to stderr.
pub fn writeStderr(self: Self, data: []const u8) StdioError!void {
    return self.vtable.writeStderr(self.ctx, self.std_io, data);
}

/// Read from stdin into `buf`. Returns bytes read.
pub fn readStdin(self: Self, buf: []u8) StdioError!usize {
    return self.vtable.readStdin(self.ctx, self.std_io, buf);
}

/// Return true if stdout is connected to a TTY.
pub fn isTty(self: Self) bool {
    return self.vtable.isTty(self.ctx, self.std_io);
}

/// Return the stderr terminal width in columns, or null if unavailable.
pub fn terminalWidth(self: Self) ?u16 {
    return self.vtable.terminalWidth(self.ctx, self.std_io);
}

// --- Error types ---
// std.Io error sets are portable, including on wasm32-freestanding.
// Preserve native causes while retaining errors used by virtual backends.

/// Errors that can occur when reading a file.
pub const ReadError = error{
    FileNotFound,
    AccessDenied,
    OutOfMemory,
    StreamTooLong,
    IoError,
};

/// Errors that can occur when writing a file.
pub const WriteError = std.Io.Dir.WriteFileError || error{
    OutOfMemory,
    IoError,
};

/// Errors that can occur when querying file metadata.
pub const StatError = error{
    /// Nothing is at the path, including when a parent of it is a file.
    FileNotFound,
    AccessDenied,
    IoError,
};

/// Errors that can occur when listing directory contents.
pub const ListError = error{
    FileNotFound,
    AccessDenied,
    OutOfMemory,
    IoError,
};

/// Errors that can occur when creating directories.
pub const MakePathError = std.Io.Dir.CreateDirPathError || error{
    OutOfMemory,
    IoError,
};

/// Errors that can occur when renaming a file.
pub const RenameError = std.Io.Dir.RenameError || error{
    IoError,
};

/// Errors that can occur when adding a hard link to a file.
pub const HardLinkError = std.Io.Dir.HardLinkError;

/// Errors that can occur when deleting a file or directory.
pub const DeleteError = error{
    FileNotFound,
    AccessDenied,
    IoError,
};

/// Errors that can occur when copying a file.
pub const CopyError = error{
    FileNotFound,
    AccessDenied,
    IoError,
};

/// Errors that can occur when canonicalizing a path.
pub const CanonicalizeError = error{
    FileNotFound,
    AccessDenied,
    OutOfMemory,
    IoError,
};

/// Errors that can occur when looking up an owned environment variable.
pub const GetEnvVarError = error{
    EnvironmentVariableMissing,
    OutOfMemory,
};

/// Errors that can occur when fetching a URL.
pub const FetchUrlError = error{
    Unsupported,
    DownloadFailed,
    ExpandedSizeLimitExceeded,
    OutOfMemory,
};

/// Errors that can occur with stdio operations.
pub const StdioError = error{
    IoError,
    BrokenPipe,
};

/// Distinguishes files from directories and other entry types.
pub const FileKind = enum {
    file,
    directory,
    other,
};

/// Metadata about a file or directory.
pub const FileInfo = struct {
    kind: FileKind,
    size: u64,
    /// Modification time in nanoseconds since Unix epoch, or null if unavailable.
    mtime_ns: ?i128,
};

/// An entry returned by `listDir`. Paths are absolute.
pub const FileEntry = struct {
    path: []const u8,
    kind: FileKind,
};

/// Maximum valid file size for readToEndAlloc calls.
pub const max_file_size = std.math.maxInt(u32);

/// Wraps an `Io` and intercepts `readFile` for a single path,
/// returning `content` instead of reading from disk.
///
/// Canonicalization of the overridden path returns `path` directly, allowing
/// virtual files to participate in path-derived package identity. All other
/// vtable functions (writeFile, fileExists, stat, …) delegate to `base`.
/// This is safe when `base` is `Io.os()` or `Io.default()` because those vtable
/// functions ignore their `ctx` argument—so passing a `ReadFileOverride` pointer
/// as `ctx` causes no harm.
///
/// Usage:
/// ```zig
/// var override = Io.ReadFileOverride{ .path = path, .content = text };
/// const orig = env.filesystem;
/// env.filesystem = override.io();
/// env.build(path) catch {};
/// env.filesystem = orig;
/// ```
pub const ReadFileOverride = struct {
    path: []const u8,
    content: []const u8,
    /// Fallback I/O for paths other than `path`.
    /// Must be an implementation whose non-readFile vtable functions ignore `ctx`
    /// (e.g. Io.os() or Io.default()). This is true for all OS-backed instances.
    base: Self,

    pub fn io(self: *@This()) Self {
        var v = self.base.vtable;
        v.readFile = &readFileOverrideFn;
        v.canonicalize = &canonicalizeOverrideFn;
        return .{ .ctx = @ptrCast(self), .vtable = v, .std_io = self.base.std_io, .gpa = self.base.gpa, .arena = self.base.arena };
    }
};

fn readFileOverrideFn(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) ReadError![]u8 {
    const self: *ReadFileOverride = @ptrCast(@alignCast(ctx.?));
    if (std.mem.eql(u8, path, self.path))
        return allocator.dupe(u8, self.content) catch return error.OutOfMemory;
    return self.base.vtable.readFile(self.base.ctx, std_io, path, allocator);
}

fn canonicalizeOverrideFn(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    const self: *ReadFileOverride = @ptrCast(@alignCast(ctx.?));
    if (std.mem.eql(u8, path, self.path))
        return allocator.dupe(u8, self.path) catch return error.OutOfMemory;
    return self.base.vtable.canonicalize(self.base.ctx, std_io, path, allocator);
}

/// A directory of files that exist only in memory, served over `base`.
///
/// The build pipeline names every source by path. Sources the compiler
/// generates can be compiled through it without a writable directory by
/// giving them paths here.
///
/// `path` must be a resolved absolute path that nothing on disk can occupy.
/// Everything at or below it is answered from `files` alone, and every other
/// path goes to `base`. Directory listings come from `base` and never include
/// these files. Like `ReadFileOverride`, this passes itself as `ctx` to the
/// functions it does not replace, so `base` must be an implementation whose
/// vtable functions ignore `ctx`.
pub const VirtualDir = struct {
    path: []const u8,
    files: []const File,
    base: Self,

    /// One in-memory file; `path` is resolved, absolute, and below the
    /// directory's.
    pub const File = struct {
        path: []const u8,
        content: []const u8,
    };

    const Entry = union(enum) {
        file: File,
        directory,
        missing,
    };

    /// The returned context borrows `self` until its last use.
    pub fn io(self: *const @This()) Self {
        var v = self.base.vtable;
        v.readFile = &virtualDirReadFile;
        v.readFileInto = &virtualDirReadFileInto;
        v.fileExists = &virtualDirFileExists;
        v.stat = &virtualDirStat;
        v.canonicalize = &virtualDirCanonicalize;
        v.mapFilePrivate = &virtualDirMapFilePrivate;
        return .{ .ctx = @ptrCast(@constCast(self)), .vtable = v, .std_io = self.base.std_io, .gpa = self.base.gpa, .arena = self.base.arena };
    }

    fn fromCtx(ctx: ?*anyopaque) *const VirtualDir {
        return @ptrCast(@alignCast(ctx.?));
    }

    /// What this directory holds at `path`, or null for a path outside it.
    fn find(self: *const @This(), path: []const u8) ?Entry {
        if (!isAtOrBelow(path, self.path)) return null;
        for (self.files) |file| {
            if (std.mem.eql(u8, file.path, path)) return .{ .file = file };
        }
        for (self.files) |file| {
            if (isAtOrBelow(file.path, path)) return .directory;
        }
        return .missing;
    }

    fn isAtOrBelow(path: []const u8, dir: []const u8) bool {
        if (!std.mem.startsWith(u8, path, dir)) return false;
        return path.len == dir.len or std.fs.path.isSep(path[dir.len]);
    }
};

fn virtualDirReadFile(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) ReadError![]u8 {
    const self = VirtualDir.fromCtx(ctx);
    const entry = self.find(path) orelse return self.base.vtable.readFile(self.base.ctx, std_io, path, allocator);
    return switch (entry) {
        .file => |file| allocator.dupe(u8, file.content),
        .directory => error.IoError,
        .missing => error.FileNotFound,
    };
}

fn virtualDirReadFileInto(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, buffer: []u8) ReadError!usize {
    const self = VirtualDir.fromCtx(ctx);
    const entry = self.find(path) orelse return self.base.vtable.readFileInto(self.base.ctx, std_io, path, buffer);
    switch (entry) {
        .file => |file| {
            const len = @min(buffer.len, file.content.len);
            @memcpy(buffer[0..len], file.content[0..len]);
            return len;
        },
        .directory => return error.IoError,
        .missing => return error.FileNotFound,
    }
}

fn virtualDirFileExists(ctx: ?*anyopaque, std_io: std.Io, path: []const u8) bool {
    const self = VirtualDir.fromCtx(ctx);
    const entry = self.find(path) orelse return self.base.vtable.fileExists(self.base.ctx, std_io, path);
    return entry != .missing;
}

fn virtualDirStat(ctx: ?*anyopaque, std_io: std.Io, path: []const u8) StatError!FileInfo {
    const self = VirtualDir.fromCtx(ctx);
    const entry = self.find(path) orelse return self.base.vtable.stat(self.base.ctx, std_io, path);
    return switch (entry) {
        .file => |file| .{ .kind = .file, .size = file.content.len, .mtime_ns = null },
        .directory => .{ .kind = .directory, .size = 0, .mtime_ns = null },
        .missing => error.FileNotFound,
    };
}

fn virtualDirCanonicalize(ctx: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    const self = VirtualDir.fromCtx(ctx);
    const entry = self.find(path) orelse return self.base.vtable.canonicalize(self.base.ctx, std_io, path, allocator);
    return switch (entry) {
        .file, .directory => allocator.dupe(u8, path),
        .missing => error.FileNotFound,
    };
}

fn virtualDirMapFilePrivate(ctx: ?*anyopaque, std_io: std.Io, path: []const u8) ?MappedFile {
    const self = VirtualDir.fromCtx(ctx);
    if (self.find(path) != null) return null;
    return self.base.vtable.mapFilePrivate(self.base.ctx, std_io, path);
}

const is_freestanding = builtin.os.tag == .freestanding;

// --- Static vtable instances ---

const os_vtable = VTable{
    .readFile = &osReadFile,
    .readFileInto = &osReadFileInto,
    .writeFile = &osWriteFile,
    .writeTempFile = &osWriteTempFile,
    .writeFileStream = &osWriteFileStream,
    .fileExists = &osFileExists,
    .stat = &osStat,
    .listDir = &osListDir,
    .listDirTop = &osListDirTop,
    .dirName = &osDirName,
    .baseName = &osBaseName,
    .joinPath = &osJoinPath,
    .canonicalize = &osCanonicalize,
    .makePath = &osMakePath,
    .rename = &osRename,
    .hardLink = &osHardLink,
    .getEnvVar = &osGetEnvVar,
    .queryEnvVar = &osQueryEnvVar,
    .fetchUrl = &osFetchUrl,
    .deleteFile = &osDeleteFile,
    .deleteDir = &osDeleteDir,
    .deleteTree = &osDeleteTree,
    .createDir = &osCreateDir,
    .copyFile = &osCopyFile,
    .timestampNow = &osTimestampNow,
    .writeStdout = &osWriteStdout,
    .writeStderr = &osWriteStderr,
    .readStdin = &osReadStdin,
    .isTty = &osIsTty,
    .terminalWidth = &osTerminalWidth,
    .mapFilePrivate = &osMapFilePrivate,
};

const testing_vtable = VTable{
    .readFile = &testingReadFile,
    .readFileInto = &testingReadFileInto,
    .writeFile = &testingWriteFile,
    .fileExists = &testingFileExists,
    .stat = &testingStat,
    .listDir = &testingListDir,
    .listDirTop = &testingListDirTop,
    .dirName = &testingDirName,
    .baseName = &testingBaseName,
    .joinPath = &testingJoinPath,
    .canonicalize = &testingCanonicalize,
    .makePath = &testingMakePath,
    .rename = &testingRename,
    .getEnvVar = &testingGetEnvVar,
    .fetchUrl = &testingFetchUrl,
    .deleteFile = &testingDeleteFile,
    .deleteDir = &testingDeleteDir,
    .deleteTree = &testingDeleteTree,
    .createDir = &testingCreateDir,
    .copyFile = &testingCopyFile,
    .timestampNow = &testingTimestampNow,
    .writeStdout = &testingWriteStdout,
    .writeStderr = &testingWriteStderr,
    .readStdin = &testingReadStdin,
    .isTty = &testingIsTty,
    .terminalWidth = &testingTerminalWidth,
};

const freestanding_vtable = VTable{
    .readFile = &freestandingReadFile,
    .readFileInto = &freestandingReadFileInto,
    .writeFile = &freestandingWriteFile,
    .writeTempFile = &freestandingWriteTempFile,
    .fileExists = &freestandingFileExists,
    .stat = &freestandingStat,
    .listDir = &freestandingListDir,
    .dirName = &freestandingDirName,
    .baseName = &freestandingBaseName,
    .joinPath = &freestandingJoinPath,
    .canonicalize = &freestandingCanonicalize,
    .makePath = &freestandingMakePath,
    .rename = &freestandingRename,
    .getEnvVar = &freestandingGetEnvVar,
    .fetchUrl = &freestandingFetchUrl,
    .deleteFile = &freestandingDeleteFile,
    .deleteDir = &freestandingDeleteDir,
    .deleteTree = &freestandingDeleteTree,
    .createDir = &freestandingCreateDir,
    .copyFile = &freestandingCopyFile,
    .timestampNow = &freestandingTimestampNow,
    .writeStdout = &freestandingWriteStdout,
    .writeStderr = &freestandingWriteStderr,
    .readStdin = &freestandingReadStdin,
    .isTty = &freestandingIsTty,
    .terminalWidth = &freestandingTerminalWidth,
};

/// Get the default implementation for the current target.
/// On wasm32-freestanding returns stubs; callers may override via `WasmFilesystem`.
pub fn default(gpa: Allocator, arena: Allocator, std_io_arg: std.Io) Self {
    if (comptime is_freestanding) {
        return .{ .ctx = null, .vtable = freestanding_vtable, .std_io = std_io_arg, .gpa = gpa, .arena = arena };
    }
    return .{ .ctx = null, .vtable = os_vtable, .std_io = std_io_arg, .gpa = gpa, .arena = arena };
}

/// Get a real OS implementation (never returns freestanding stubs).
pub fn os(gpa: Allocator, arena: Allocator, std_io_arg: std.Io) Self {
    return .{ .ctx = null, .vtable = os_vtable, .std_io = std_io_arg, .gpa = gpa, .arena = arena };
}

/// Get a test implementation where every I/O call panics.
/// Override individual vtable fields in your test to provide mock behavior.
pub fn testing(gpa: Allocator, arena: Allocator) Self {
    return .{ .ctx = null, .vtable = testing_vtable, .std_io = undefined, .gpa = gpa, .arena = arena };
}

/// Write data to a file path relative to the current working directory.
/// Exposed so backend/eval code can write files without a full CoreCtx instance.
pub fn writeFileCwd(io: std.Io, sub_path: []const u8, data: []const u8) std.Io.Dir.WriteFileError!void {
    return std.Io.Dir.cwd().writeFile(io, .{ .sub_path = sub_path, .data = data });
}

// --- OS implementations ---

fn osMapFilePrivate(_: ?*anyopaque, std_io: std.Io, path: []const u8) ?MappedFile {
    if (comptime !can_map_files) return null;

    var file = std.Io.Dir.cwd().openFile(std_io, path, .{}) catch return null;
    defer file.close(std_io);

    const info = file.stat(std_io) catch return null;
    const size = std.math.cast(usize, info.size) orelse return null;
    // mmap rejects a zero length; an empty file has no bytes worth mapping.
    if (size == 0) return null;

    // Copy-on-write: writes into the mapping stay process-private and never
    // reach the file on disk.
    const prot: std.posix.PROT = .{ .READ = true, .WRITE = true };
    const flags: std.posix.MAP = .{ .TYPE = .PRIVATE };
    const region = std.posix.mmap(null, size, prot, flags, file.handle, 0) catch return null;
    return .{ .region = region, .file_len = size };
}

fn osReadFile(_: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) ReadError![]u8 {
    return std.Io.Dir.cwd().readFileAlloc(std_io, path, allocator, .limited(max_file_size)) catch |err| return switch (err) {
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.ConnectionResetByPeer,
        error.DeviceBusy,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileTooBig,
        error.InputOutput,
        error.IsDir,
        error.LockViolation,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotOpenForReading,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SocketUnconnected,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => error.IoError,
        // A path that descends through a file names nothing.
        error.FileNotFound, error.NotDir => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
        error.OutOfMemory => error.OutOfMemory,
        error.StreamTooLong => error.StreamTooLong,
    };
}

fn osReadFileInto(_: ?*anyopaque, std_io: std.Io, path: []const u8, buffer: []u8) ReadError!usize {
    const file = std.Io.Dir.cwd().openFile(std_io, path, .{}) catch |err| return switch (err) {
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.DeviceBusy,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileTooBig,
        error.IsDir,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => error.IoError,
        // A path that descends through a file names nothing.
        error.FileNotFound, error.NotDir => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
    defer file.close(std_io);
    return file.readPositionalAll(std_io, buffer, 0) catch return error.IoError;
}

/// Per-request ceiling from the host's file-write ABI or kernel, independent
/// of partial progress. Linux's MAX_RW_COUNT uses the kernel's page size.
fn fileWriteRequestLimit(comptime os_tag: std.Target.Os.Tag, page_size: usize) usize {
    return switch (os_tag) {
        .linux => @as(usize, std.math.maxInt(i32)) & ~(page_size - 1),
        .driverkit, .ios, .maccatalyst, .macos, .tvos, .visionos, .watchos => std.math.maxInt(i32),
        // NtWriteFile takes ULONG.
        .windows => std.math.maxInt(std.os.windows.ULONG),
        // Direct fd_write returns u32, but wasi-libc's writev exposes that
        // count through ssize_t. Respect both limits when linking libc.
        .wasi => if (builtin.link_libc) @min(std.math.maxInt(u32), std.math.maxInt(isize)) else std.math.maxInt(u32),
        // POSIX writev limits the total iovec length to SSIZE_MAX.
        .freebsd, .openbsd, .netbsd, .dragonfly, .illumos, .haiku, .hurd => std.math.maxInt(isize),
        .freestanding, .other, .wiiu, .@"switch", .gba, .psx, .tios, .ashetos, .contiki, .fuchsia, .hermit, .managarm, .plan9, .rtems, .serenity, .uefi, .@"3ds", .ps3, .ps4, .ps5, .psp, .vita, .emscripten, .amdhsa, .amdpal, .cuda, .mesa3d, .nvcl, .opencl, .opengl, .vulkan => @compileError("file-write request limit is not defined for this OS"),
    };
}

fn hostFileWriteRequestLimit() usize {
    return fileWriteRequestLimit(builtin.os.tag, if (builtin.os.tag == .linux) std.heap.pageSize() else 0);
}

fn osWriteFile(_: ?*anyopaque, std_io: std.Io, path: []const u8, data: []const u8) WriteError!void {
    const file = try std.Io.Dir.cwd().createFile(std_io, path, .{ .permissions = private_file_permissions });
    defer file.close(std_io);

    try writeFileContents(std_io, file, data);
}

fn osWriteTempFile(_: ?*anyopaque, io: std.Io, allocator: Allocator, path: []const u8, data: []const u8) (Allocator.Error || WriteError)![]u8 {
    while (true) {
        var nonce: [16]u8 = undefined;
        io.random(&nonce);
        const staging = try std.fmt.allocPrint(allocator, "{s}.{s}.tmp", .{ path, std.fmt.bytesToHex(nonce, .lower) });
        errdefer allocator.free(staging);
        const file = std.Io.Dir.cwd().createFile(io, staging, .{ .exclusive = true, .permissions = private_file_permissions }) catch |err| switch (err) {
            error.PathAlreadyExists => {
                allocator.free(staging);
                continue;
            },
            else => return err,
        };
        // Close before removing a failed write, including on Windows.
        errdefer std.Io.Dir.cwd().deleteFile(io, staging) catch {};
        {
            defer file.close(io);
            try writeFileContents(io, file, data);
        }
        return staging;
    }
}

fn writeFileContents(std_io: std.Io, file: std.Io.File, data: []const u8) WriteError!void {
    const limit = hostFileWriteRequestLimit();
    // Bound each submission to the host limit; writeStreamingAll still handles
    // partial progress below that limit. No copying or repeated truncation.
    var remaining = data;
    while (remaining.len != 0) {
        const count = @min(remaining.len, limit);
        try file.writeStreamingAll(std_io, remaining[0..count]);
        remaining = remaining[count..];
    }
}

fn missingWriteFileStream(_: ?*anyopaque, _: std.Io, _: []const u8, _: FileStream) WriteError!void {
    return error.IoError;
}

/// A buffered file writer whose every submission respects the host's
/// per-request limit, so a producer may hand it a borrowed slice of any size.
const BoundedFileWriter = struct {
    file: std.Io.File,
    io: std.Io,
    limit: usize,
    err: ?std.Io.File.Writer.Error = null,
    interface: std.Io.Writer,

    fn init(file: std.Io.File, io: std.Io, buffer: []u8) BoundedFileWriter {
        return .{
            .file = file,
            .io = io,
            .limit = hostFileWriteRequestLimit(),
            .interface = .{ .vtable = &.{ .drain = drain }, .buffer = buffer },
        };
    }

    fn drain(interface: *std.Io.Writer, data: []const []const u8, splat: usize) std.Io.Writer.Error!usize {
        const self: *BoundedFileWriter = @alignCast(@fieldParentPtr("interface", interface));
        // The buffer is far below every host limit, so it is one submission.
        self.file.writeStreamingAll(self.io, interface.buffered()) catch |err| return self.fail(err);
        interface.end = 0;
        // Submit one bounded prefix of the first non-empty slice; the caller
        // resubmits the remainder, exactly as after a short write.
        for (data, 0..) |bytes, index| {
            if (bytes.len == 0) continue;
            if (index == data.len - 1 and splat == 0) break;
            return self.file.writeStreaming(self.io, &.{}, &.{bytes[0..@min(bytes.len, self.limit)]}, 1) catch |err| return self.fail(err);
        }
        return 0;
    }

    fn fail(self: *BoundedFileWriter, err: std.Io.File.Writer.Error) std.Io.Writer.Error {
        self.err = err;
        return error.WriteFailed;
    }
};

fn osWriteFileStream(_: ?*anyopaque, std_io: std.Io, path: []const u8, stream: FileStream) WriteError!void {
    const file = try std.Io.Dir.cwd().createFile(std_io, path, .{ .permissions = private_file_permissions });
    defer file.close(std_io);

    var buffer: [8192]u8 = undefined;
    var writer = BoundedFileWriter.init(file, std_io, &buffer);
    // A producer that fails without a file error has no native cause to preserve.
    stream.write(stream.context, &writer.interface) catch return writer.err orelse error.IoError;
    writer.interface.flush() catch return writer.err orelse error.IoError;
}

fn osFileExists(_: ?*anyopaque, std_io: std.Io, path: []const u8) bool {
    std.Io.Dir.cwd().access(std_io, path, .{}) catch return false;
    return true;
}

fn osStat(_: ?*anyopaque, std_io: std.Io, path: []const u8) StatError!FileInfo {
    const s = std.Io.Dir.cwd().statFile(std_io, path, .{}) catch |err| return switch (err) {
        error.AntivirusInterference,
        error.BadPathName,
        error.Canceled,
        error.DeviceBusy,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileTooBig,
        error.IsDir,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => error.IoError,
        // A path that descends through a file names nothing.
        error.FileNotFound, error.NotDir => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
    return FileInfo{
        .kind = if (s.kind == .file) .file else if (s.kind == .directory) .directory else .other,
        .size = s.size,
        .mtime_ns = @intCast(s.mtime.nanoseconds),
    };
}

fn osListDir(_: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) ListError![]FileEntry {
    var dir = std.Io.Dir.cwd().openDir(std_io, path, .{ .iterate = true }) catch |err| return switch (err) {
        error.BadPathName,
        error.Canceled,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NotDir,
        error.PermissionDenied,
        error.ProcessFdQuotaExceeded,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        => error.IoError,
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
    defer dir.close(std_io);

    var walker = dir.walk(allocator) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
    };
    defer walker.deinit();

    var entries: std.ArrayList(FileEntry) = .empty;
    errdefer {
        for (entries.items) |entry| allocator.free(entry.path);
        entries.deinit(allocator);
    }

    while (true) {
        const next = walker.next(std_io) catch |err| switch (err) {
            error.AccessDenied,
            error.BadPathName,
            error.Canceled,
            error.FileNotFound,
            error.NetworkNotFound,
            error.NoDevice,
            error.NotDir,
            error.PermissionDenied,
            error.ProcessFdQuotaExceeded,
            error.SymLinkLoop,
            error.SystemFdQuotaExceeded,
            error.SystemResources,
            error.Unexpected,
            => return error.IoError,
            error.OutOfMemory => return error.OutOfMemory,
        };
        const entry = next orelse break;
        const kind: FileKind = if (entry.kind == .file) .file else if (entry.kind == .directory) .directory else .other;
        const owned_path = std.fs.path.join(allocator, &.{ path, entry.path }) catch return error.OutOfMemory;
        entries.append(allocator, .{ .path = owned_path, .kind = kind }) catch {
            allocator.free(owned_path);
            return error.OutOfMemory;
        };
    }

    return entries.toOwnedSlice(allocator) catch return error.OutOfMemory;
}

fn osListDirTop(_: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) ListError![]FileEntry {
    var dir = std.Io.Dir.cwd().openDir(std_io, path, .{ .iterate = true }) catch |err| return switch (err) {
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
        else => error.IoError,
    };
    defer dir.close(std_io);

    var entries: std.ArrayList(FileEntry) = .empty;
    errdefer {
        for (entries.items) |entry| allocator.free(entry.path);
        entries.deinit(allocator);
    }

    var it = dir.iterate();
    while (true) {
        const next = it.next(std_io) catch return error.IoError;
        const entry = next orelse break;
        const kind: FileKind = if (entry.kind == .file)
            .file
        else if (entry.kind == .directory)
            .directory
        else
            .other;
        const owned_path = std.fs.path.join(allocator, &.{ path, entry.name }) catch return error.OutOfMemory;
        entries.append(allocator, .{ .path = owned_path, .kind = kind }) catch {
            allocator.free(owned_path);
            return error.OutOfMemory;
        };
    }

    return entries.toOwnedSlice(allocator) catch return error.OutOfMemory;
}

fn osDirName(_: ?*anyopaque, _: std.Io, path: []const u8) ?[]const u8 {
    return std.fs.path.dirname(path);
}

fn osBaseName(_: ?*anyopaque, _: std.Io, path: []const u8) []const u8 {
    return std.fs.path.basename(path);
}

fn osJoinPath(_: ?*anyopaque, _: std.Io, parts: []const []const u8, allocator: Allocator) Allocator.Error![]const u8 {
    return std.fs.path.join(allocator, parts);
}

fn osCanonicalize(_: ?*anyopaque, std_io: std.Io, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    if (comptime builtin.link_libc and builtin.os.tag != .windows and builtin.os.tag != .wasi) {
        return osCanonicalizeLibc(path, allocator);
    }

    var buffer: [std.Io.Dir.max_path_bytes]u8 = @as([std.Io.Dir.max_path_bytes]u8, @splat(0));
    const len = std.Io.Dir.cwd().realPathFile(std_io, path, &buffer) catch |err| return switch (err) {
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
        else => error.IoError,
    };
    return allocator.dupe(u8, buffer[0..len]) catch error.OutOfMemory;
}

fn osCanonicalizeLibc(path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    if (std.mem.findScalar(u8, path, 0) != null) return error.IoError;
    if (path.len >= std.posix.PATH_MAX) return error.IoError;

    var path_buffer: [std.posix.PATH_MAX]u8 = @as([std.posix.PATH_MAX]u8, @splat(0));
    @memcpy(path_buffer[0..path.len], path);
    const path_z = path_buffer[0..path.len :0];

    var resolved_buffer: [std.posix.PATH_MAX]u8 = @as([std.posix.PATH_MAX]u8, @splat(0));
    while (true) {
        if (std.c.realpath(path_z, resolved_buffer[0..].ptr)) |resolved| {
            std.debug.assert(resolved == resolved_buffer[0..].ptr);
            const len = std.mem.findScalar(u8, &resolved_buffer, 0) orelse resolved_buffer.len;
            return allocator.dupe(u8, resolved_buffer[0..len]) catch error.OutOfMemory;
        }

        const err = @as(std.posix.E, @fromBackingInt(@intCast(std.c._errno().*)));
        if (err == .INTR) continue;
        if (err == .NOENT or err == .NOTDIR) return error.FileNotFound;
        if (err == .ACCES) return error.AccessDenied;
        return error.IoError;
    }
}

fn osMakePath(_: ?*anyopaque, std_io: std.Io, path: []const u8) MakePathError!void {
    _ = try std.Io.Dir.cwd().createDirPathStatus(std_io, path, private_dir_permissions);
}

fn osRename(_: ?*anyopaque, std_io: std.Io, old_path: []const u8, new_path: []const u8) RenameError!void {
    return std.Io.Dir.cwd().rename(old_path, std.Io.Dir.cwd(), new_path, std_io);
}

fn osHardLink(_: ?*anyopaque, std_io: std.Io, old_path: []const u8, new_path: []const u8) HardLinkError!void {
    if (comptime builtin.os.tag == .windows) return windowsHardLink(old_path, new_path);
    return std.Io.Dir.cwd().hardLink(old_path, .cwd(), new_path, std_io, .{});
}

/// `std.Io` reports hard links as unsupported on Windows, so this asks NTFS
/// directly, as `CreateHardLinkW` does: open the existing file without data
/// access, sharing every mode so open readers and linkers are unaffected, and
/// add the new name with `FileLinkInformation`. ReplaceIfExists is false, so an
/// existing name is never unlinked or replaced; it fails as a collision. The
/// new name refers to the same file record, so removing or renaming any other
/// name leaves the file's bytes reachable through it.
fn windowsHardLink(old_path: []const u8, new_path: []const u8) HardLinkError!void {
    const w = std.os.windows;
    const cwd = std.Io.Dir.cwd().handle;
    const old_w = try std.Io.Threaded.sliceToPrefixedFileW(cwd, old_path, .{});
    const new_w = try std.Io.Threaded.sliceToPrefixedFileW(cwd, new_path, .{});
    const attributes: w.OBJECT.ATTRIBUTES = .{
        .RootDirectory = if (std.fs.path.isAbsoluteWindowsWtf16(old_w.span())) null else cwd,
        .ObjectName = @constCast(&old_w.string()),
    };
    var io_status: w.IO_STATUS_BLOCK = undefined;
    var handle: w.HANDLE = undefined;
    const opened = w.ntdll.NtCreateFile(
        &handle,
        .{
            .SPECIFIC = .{ .FILE = .{ .WRITE_ATTRIBUTES = true } },
            .STANDARD = .{ .SYNCHRONIZE = true },
        },
        &attributes,
        &io_status,
        null,
        .{ .NORMAL = true },
        .VALID_FLAGS,
        .OPEN,
        .{
            .NON_DIRECTORY_FILE = true,
            .IO = .SYNCHRONOUS_NONALERT,
            .OPEN_REPARSE_POINT = true,
        },
        null,
        0,
    );
    if (opened != .SUCCESS) return windowsHardLinkFailure(opened);
    defer w.CloseHandle(handle);

    // FILE_LINK_INFORMATION: ReplaceIfExists (a BOOLEAN padded to the
    // pointer's alignment), RootDirectory, FileNameLength, FileName.
    const LinkInformation = extern struct {
        replace_if_exists: w.BOOLEAN,
        root_directory: ?w.HANDLE,
        file_name_length: w.ULONG,
        file_name: [w.PATH_MAX_WIDE]w.WCHAR,
    };
    const new_name = new_w.span();
    var info: LinkInformation = .{
        .replace_if_exists = .FALSE,
        .root_directory = if (std.fs.path.isAbsoluteWindowsWtf16(new_name)) null else cwd,
        .file_name_length = @intCast(new_name.len * @sizeOf(w.WCHAR)),
        .file_name = undefined,
    };
    @memcpy(info.file_name[0..new_name.len], new_name);
    // NtSetInformationFile rejects a length below the documented struct's
    // ABI size, whose FileName holds one character.
    const documented_size = std.mem.alignForward(usize, @offsetOf(LinkInformation, "file_name") + @sizeOf(w.WCHAR), @alignOf(LinkInformation));
    const length = @max(documented_size, @offsetOf(LinkInformation, "file_name") + info.file_name_length);
    const linked = w.ntdll.NtSetInformationFile(handle, &io_status, &info, @intCast(length), .Link);
    if (linked != .SUCCESS) return windowsHardLinkFailure(linked);
}

/// The failure an unsuccessful status from opening the existing file or adding
/// its new name reports. NTSTATUS is an open set of codes, so this is a table of
/// the documented causes; every other status is unexpected.
fn windowsHardLinkFailure(status: std.os.windows.NTSTATUS) HardLinkError {
    const causes = [_]struct { std.os.windows.NTSTATUS, HardLinkError }{
        .{ .OBJECT_NAME_COLLISION, error.PathAlreadyExists },
        .{ .OBJECT_NAME_NOT_FOUND, error.FileNotFound },
        .{ .OBJECT_PATH_NOT_FOUND, error.FileNotFound },
        .{ .DELETE_PENDING, error.FileNotFound },
        .{ .OBJECT_NAME_INVALID, error.BadPathName },
        .{ .ACCESS_DENIED, error.AccessDenied },
        .{ .SHARING_VIOLATION, error.AccessDenied },
        .{ .NOT_A_DIRECTORY, error.NotDir },
        .{ .NOT_SAME_DEVICE, error.CrossDevice },
        .{ .TOO_MANY_LINKS, error.LinkQuotaExceeded },
        .{ .DISK_FULL, error.NoSpaceLeft },
        .{ .MEDIA_WRITE_PROTECTED, error.ReadOnlyFileSystem },
        .{ .NOT_SUPPORTED, error.OperationUnsupported },
        .{ .INVALID_DEVICE_REQUEST, error.OperationUnsupported },
    };
    for (causes) |cause| if (cause[0] == status) return cause[1];
    return std.os.windows.unexpectedStatus(status);
}

fn missingHardLink(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) HardLinkError!void {
    return error.OperationUnsupported;
}

fn osGetEnvVar(_: ?*anyopaque, _: std.Io, key: []const u8, allocator: Allocator) GetEnvVarError![]u8 {
    const key_z = allocator.dupeSentinel(u8, key, 0) catch return error.OutOfMemory;
    defer allocator.free(key_z);
    const value = std.c.getenv(key_z) orelse return error.EnvironmentVariableMissing;
    return allocator.dupe(u8, std.mem.span(value)) catch return error.OutOfMemory;
}

fn osQueryEnvVar(_: ?*anyopaque, _: std.Io, key: [:0]const u8, query: EnvVarQuery) bool {
    const value = std.c.getenv(key) orelse return false;
    const bytes = std.mem.span(value);
    return switch (query) {
        .non_empty => bytes.len > 0,
        .equals => |expected| std.mem.eql(u8, bytes, expected),
    };
}

fn missingEnvVarQuery(_: ?*anyopaque, _: std.Io, _: [:0]const u8, _: EnvVarQuery) bool {
    return false;
}

fn missingListDirTop(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ListError![]FileEntry {
    return error.FileNotFound;
}

/// fetchUrl is intentionally a stub in the default OS vtable.
/// Real HTTP download support is injected by BuildEnv.init() using nativeFetchUrl.
/// Callers constructing their own Io for download support should set vtable.fetchUrl
/// to a suitable implementation before use.
fn osFetchUrl(_: ?*anyopaque, _: std.Io, _: Allocator, _: []const u8, _: []const u8, _: ?u64) FetchUrlError!u64 {
    return error.Unsupported;
}

fn osWriteStdout(_: ?*anyopaque, std_io: std.Io, data: []const u8) StdioError!void {
    return osWriteStream(std.Io.File.stdout(), std_io, data);
}

fn osWriteStderr(_: ?*anyopaque, std_io: std.Io, data: []const u8) StdioError!void {
    return osWriteStream(std.Io.File.stderr(), std_io, data);
}

fn osWriteStream(file: std.Io.File, std_io: std.Io, data: []const u8) StdioError!void {
    file.writeStreamingAll(std_io, data) catch |err| return switch (err) {
        error.AccessDenied,
        error.Canceled,
        error.DeviceBusy,
        error.DiskQuota,
        error.FileBusy,
        error.FileTooBig,
        error.InputOutput,
        error.LockViolation,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotOpenForWriting,
        error.PermissionDenied,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => error.IoError,
        error.BrokenPipe => error.BrokenPipe,
    };
}

fn osReadStdin(_: ?*anyopaque, std_io: std.Io, buf: []u8) StdioError!usize {
    return std.Io.File.stdin().readStreaming(std_io, &.{buf}) catch return error.IoError;
}

fn osIsTty(_: ?*anyopaque, std_io: std.Io) bool {
    return std.Io.File.stdout().isTty(std_io) catch false;
}

fn osTerminalWidth(_: ?*anyopaque, std_io: std.Io) ?u16 {
    return switch (builtin.os.tag) {
        .windows => winTerminalWidth(std_io),
        .wasi, .freestanding, .wiiu, .@"switch", .gba, .psx, .tios, .ashetos => null,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .freebsd,
        .openbsd,
        .netbsd,
        .driverkit,
        .ios,
        .linux,
        .macos,
        .maccatalyst,
        .tvos,
        .visionos,
        .watchos,
        .uefi,
        .@"3ds",
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => posixTerminalWidth(),
    };
}

/// POSIX (macOS, Linux, BSD): query stderr's window size via TIOCGWINSZ.
fn posixTerminalWidth() ?u16 {
    var ws: std.posix.winsize = undefined;
    const rc = std.c.ioctl(std.Io.File.stderr().handle, std.posix.T.IOCGWINSZ, @intFromPtr(&ws));
    if (rc != 0 or ws.col == 0) return null;
    return ws.col;
}

/// Windows: query the console screen buffer for the visible window width.
fn winTerminalWidth(std_io: std.Io) ?u16 {
    var info = std.os.windows.CONSOLE.USER_IO.GET_SCREEN_BUFFER_INFO;
    const result = info.operate(std_io, std.Io.File.stderr()) catch return null;
    if (result != .SUCCESS) return null;
    const cols = info.Data.dwWindowSize.X;
    return if (cols > 0) @intCast(cols) else null;
}

fn osDeleteFile(_: ?*anyopaque, std_io: std.Io, path: []const u8) DeleteError!void {
    std.Io.Dir.cwd().deleteFile(std_io, path) catch |err| return switch (err) {
        error.BadPathName,
        error.Canceled,
        error.FileBusy,
        error.FileSystem,
        error.IsDir,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NotDir,
        error.PermissionDenied,
        error.ReadOnlyFileSystem,
        error.SymLinkLoop,
        error.SystemResources,
        error.Unexpected,
        => error.IoError,
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
}

fn osDeleteDir(_: ?*anyopaque, std_io: std.Io, path: []const u8) DeleteError!void {
    std.Io.Dir.cwd().deleteDir(std_io, path) catch |err| return switch (err) {
        error.BadPathName,
        error.Canceled,
        error.DirNotEmpty,
        error.FileBusy,
        error.FileSystem,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NotDir,
        error.PermissionDenied,
        error.ReadOnlyFileSystem,
        error.SymLinkLoop,
        error.SystemResources,
        error.Unexpected,
        => error.IoError,
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
}

fn osDeleteTree(_: ?*anyopaque, std_io: std.Io, path: []const u8) DeleteError!void {
    std.Io.Dir.cwd().deleteTree(std_io, path) catch |err| return switch (err) {
        error.BadPathName,
        error.Canceled,
        error.FileBusy,
        error.FileSystem,
        error.FileTooBig,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NotDir,
        error.PermissionDenied,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        => error.IoError,
        error.AccessDenied => error.AccessDenied,
    };
}

fn osCreateDir(_: ?*anyopaque, std_io: std.Io, path: []const u8) MakePathError!void {
    std.Io.Dir.cwd().createDir(std_io, path, private_dir_permissions) catch |err| return switch (err) {
        error.BadPathName,
        error.Canceled,
        error.DiskQuota,
        error.FileNotFound,
        error.LinkQuotaExceeded,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.ReadOnlyFileSystem,
        error.SymLinkLoop,
        error.SystemResources,
        error.Unexpected,
        => error.IoError,
        error.AccessDenied => error.AccessDenied,
    };
}

fn osCopyFile(_: ?*anyopaque, std_io: std.Io, src_path: []const u8, dst_path: []const u8) CopyError!void {
    std.Io.Dir.cwd().copyFile(src_path, std.Io.Dir.cwd(), dst_path, std_io, .{}) catch |err| return switch (err) {
        error.AntivirusInterference,
        error.BadPathName,
        error.BrokenPipe,
        error.Canceled,
        error.ConnectionResetByPeer,
        error.CrossDevice,
        error.DeviceBusy,
        error.DirNotEmpty,
        error.DiskQuota,
        error.FileBusy,
        error.FileLocksUnsupported,
        error.FileTooBig,
        error.HardwareFailure,
        error.InputOutput,
        error.InvalidFileName,
        error.IsDir,
        error.LinkQuotaExceeded,
        error.LockViolation,
        error.NameTooLong,
        error.NetworkNotFound,
        error.NoDevice,
        error.NoSpaceLeft,
        error.NotDir,
        error.NotOpenForReading,
        error.NotOpenForWriting,
        error.OperationUnsupported,
        error.PathAlreadyExists,
        error.PermissionDenied,
        error.PipeBusy,
        error.ProcessFdQuotaExceeded,
        error.ReadOnlyFileSystem,
        error.SocketUnconnected,
        error.Streaming,
        error.SymLinkLoop,
        error.SystemFdQuotaExceeded,
        error.SystemResources,
        error.Unexpected,
        error.WouldBlock,
        => error.IoError,
        error.FileNotFound => error.FileNotFound,
        error.AccessDenied => error.AccessDenied,
    };
}

fn osTimestampNow(_: ?*anyopaque, std_io: std.Io) i128 {
    return std.Io.Timestamp.now(std_io, .real).nanoseconds;
}

// --- Testing implementations—panic on every call ---

fn testingReadFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ReadError![]u8 {
    @panic("readFile should not be called in this test");
}

fn testingReadFileInto(_: ?*anyopaque, _: std.Io, _: []const u8, _: []u8) ReadError!usize {
    @panic("readFileInto should not be called in this test");
}

fn testingWriteFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) WriteError!void {
    @panic("writeFile should not be called in this test");
}

fn testingWriteTempFile(_: ?*anyopaque, _: std.Io, _: Allocator, _: []const u8, _: []const u8) (Allocator.Error || WriteError)![]u8 {
    @panic("writeTempFile should not be called in this test");
}

fn testingFileExists(_: ?*anyopaque, _: std.Io, _: []const u8) bool {
    @panic("fileExists should not be called in this test");
}

fn testingStat(_: ?*anyopaque, _: std.Io, _: []const u8) StatError!FileInfo {
    @panic("stat should not be called in this test");
}

fn testingListDir(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ListError![]FileEntry {
    @panic("listDir should not be called in this test");
}

fn testingListDirTop(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ListError![]FileEntry {
    @panic("listDirTop should not be called in this test");
}

fn testingDirName(_: ?*anyopaque, _: std.Io, path: []const u8) ?[]const u8 {
    if (std.mem.findScalarLast(u8, path, '/')) |last_slash| {
        if (last_slash == 0) return "/";
        return path[0..last_slash];
    }
    return null;
}

fn testingBaseName(_: ?*anyopaque, _: std.Io, path: []const u8) []const u8 {
    if (std.mem.findScalarLast(u8, path, '/')) |last_slash| {
        return path[last_slash + 1 ..];
    }
    return path;
}

fn testingJoinPath(_: ?*anyopaque, _: std.Io, parts: []const []const u8, allocator: Allocator) Allocator.Error![]const u8 {
    return std.fs.path.join(allocator, parts);
}

fn testingCanonicalize(_: ?*anyopaque, _: std.Io, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    // Tests have no real filesystem to resolve against; the lexically
    // normalized path is the canonical form, matching the identity fallback
    // used for paths with no on-disk resolution.
    return std.fs.path.resolve(allocator, &.{path}) catch error.OutOfMemory;
}

fn testingMakePath(_: ?*anyopaque, _: std.Io, _: []const u8) MakePathError!void {
    @panic("makePath should not be called in this test");
}

fn testingRename(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) RenameError!void {
    @panic("rename should not be called in this test");
}

fn testingGetEnvVar(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) GetEnvVarError![]u8 {
    return error.EnvironmentVariableMissing;
}

fn testingFetchUrl(_: ?*anyopaque, _: std.Io, _: Allocator, _: []const u8, _: []const u8, _: ?u64) FetchUrlError!u64 {
    return error.Unsupported;
}

fn testingWriteStdout(_: ?*anyopaque, _: std.Io, _: []const u8) StdioError!void {
    @panic("writeStdout should not be called in this test");
}

fn testingWriteStderr(_: ?*anyopaque, _: std.Io, _: []const u8) StdioError!void {
    @panic("writeStderr should not be called in this test");
}

fn testingReadStdin(_: ?*anyopaque, _: std.Io, _: []u8) StdioError!usize {
    @panic("readStdin should not be called in this test");
}

fn testingIsTty(_: ?*anyopaque, _: std.Io) bool {
    return false;
}

fn testingTerminalWidth(_: ?*anyopaque, _: std.Io) ?u16 {
    return null;
}

fn testingDeleteFile(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    @panic("deleteFile should not be called in this test");
}

fn testingDeleteDir(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    @panic("deleteDir should not be called in this test");
}

fn testingDeleteTree(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    @panic("deleteTree should not be called in this test");
}

fn testingCreateDir(_: ?*anyopaque, _: std.Io, _: []const u8) MakePathError!void {
    @panic("createDir should not be called in this test");
}

fn testingCopyFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) CopyError!void {
    @panic("copyFile should not be called in this test");
}

fn testingTimestampNow(_: ?*anyopaque, _: std.Io) i128 {
    @panic("timestampNow should not be called in this test");
}

// --- Freestanding implementations—
// Used on wasm32-freestanding where there is no real filesystem or stdio.
// Callers must override with a proper implementation (e.g. WasmFilesystem).

fn freestandingReadFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ReadError![]u8 {
    return error.FileNotFound;
}

fn freestandingReadFileInto(_: ?*anyopaque, _: std.Io, _: []const u8, _: []u8) ReadError!usize {
    return error.FileNotFound;
}

fn freestandingWriteFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) WriteError!void {
    return error.AccessDenied;
}

fn freestandingWriteTempFile(_: ?*anyopaque, _: std.Io, _: Allocator, _: []const u8, _: []const u8) (Allocator.Error || WriteError)![]u8 {
    return error.AccessDenied;
}

fn freestandingFileExists(_: ?*anyopaque, _: std.Io, _: []const u8) bool {
    return false;
}

fn freestandingStat(_: ?*anyopaque, _: std.Io, _: []const u8) StatError!FileInfo {
    return error.FileNotFound;
}

fn freestandingListDir(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) ListError![]FileEntry {
    return error.FileNotFound;
}

fn freestandingDirName(_: ?*anyopaque, _: std.Io, path: []const u8) ?[]const u8 {
    if (std.mem.findScalarLast(u8, path, '/')) |last_slash| {
        if (last_slash == 0) return "/";
        return path[0..last_slash];
    }
    return null;
}

fn freestandingBaseName(_: ?*anyopaque, _: std.Io, path: []const u8) []const u8 {
    if (std.mem.findScalarLast(u8, path, '/')) |last_slash| {
        return path[last_slash + 1 ..];
    }
    return path;
}

fn freestandingJoinPath(_: ?*anyopaque, _: std.Io, parts: []const []const u8, allocator: Allocator) Allocator.Error![]const u8 {
    var total: usize = 0;
    for (parts, 0..) |part, i| {
        total += part.len;
        if (i < parts.len - 1) total += 1;
    }
    const buf = try allocator.alloc(u8, total);
    var pos: usize = 0;
    for (parts, 0..) |part, i| {
        @memcpy(buf[pos..][0..part.len], part);
        pos += part.len;
        if (i < parts.len - 1) {
            buf[pos] = '/';
            pos += 1;
        }
    }
    return buf;
}

fn freestandingCanonicalize(_: ?*anyopaque, _: std.Io, path: []const u8, allocator: Allocator) CanonicalizeError![]const u8 {
    // Best-effort on freestanding: return a copy of the input unchanged.
    return allocator.dupe(u8, path) catch return error.OutOfMemory;
}

fn freestandingMakePath(_: ?*anyopaque, _: std.Io, _: []const u8) MakePathError!void {
    return error.AccessDenied;
}

fn freestandingRename(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) RenameError!void {
    return error.AccessDenied;
}

fn freestandingGetEnvVar(_: ?*anyopaque, _: std.Io, _: []const u8, _: Allocator) GetEnvVarError![]u8 {
    return error.EnvironmentVariableMissing;
}

fn freestandingFetchUrl(_: ?*anyopaque, _: std.Io, _: Allocator, _: []const u8, _: []const u8, _: ?u64) FetchUrlError!u64 {
    return error.Unsupported;
}

fn freestandingWriteStdout(_: ?*anyopaque, _: std.Io, _: []const u8) StdioError!void {
    return error.IoError;
}

fn freestandingWriteStderr(_: ?*anyopaque, _: std.Io, _: []const u8) StdioError!void {
    return error.IoError;
}

fn freestandingReadStdin(_: ?*anyopaque, _: std.Io, _: []u8) StdioError!usize {
    return 0;
}

fn freestandingIsTty(_: ?*anyopaque, _: std.Io) bool {
    return false;
}

fn freestandingTerminalWidth(_: ?*anyopaque, _: std.Io) ?u16 {
    return null;
}

fn freestandingDeleteFile(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    return error.AccessDenied;
}

fn freestandingDeleteDir(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    return error.AccessDenied;
}

fn freestandingDeleteTree(_: ?*anyopaque, _: std.Io, _: []const u8) DeleteError!void {
    return error.AccessDenied;
}

fn freestandingCreateDir(_: ?*anyopaque, _: std.Io, _: []const u8) MakePathError!void {
    return error.AccessDenied;
}

fn freestandingCopyFile(_: ?*anyopaque, _: std.Io, _: []const u8, _: []const u8) CopyError!void {
    return error.AccessDenied;
}

fn freestandingTimestampNow(_: ?*anyopaque, _: std.Io) i128 {
    return 0;
}

// --- Tests ---

test "os() creates an Io that can call dirName and baseName" {
    const fs = os(std.testing.allocator, std.testing.allocator, std.Io.Threaded.global_single_threaded.io());
    try std.testing.expectEqualStrings("foo", fs.dirName("foo/bar").?);
    try std.testing.expectEqualStrings("bar", fs.baseName("foo/bar"));
}

test "default() returns an Io" {
    const fs = default(std.testing.allocator, std.testing.allocator, std.Io.Threaded.global_single_threaded.io());
    try std.testing.expect(fs.dirName("a/b") != null);
    try std.testing.expectEqualStrings("b", fs.baseName("a/b"));
}

test "OS stats and reads find nothing at a path whose parent is a file" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const fs = os(allocator, allocator, io);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(root);
    try tmp.dir.writeFile(io, .{ .sub_path = "file", .data = "" });
    const path = try std.fs.path.join(allocator, &.{ root, "file", "child" });
    defer allocator.free(path);
    try std.testing.expectError(error.FileNotFound, fs.stat(path));
    try std.testing.expectError(error.FileNotFound, fs.readFile(path, allocator));
    var buffer: [1]u8 = undefined;
    try std.testing.expectError(error.FileNotFound, fs.readFileInto(path, &buffer));
}

test "VirtualDir serves its own files and leaves every other path to its base" {
    const gpa = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(std.testing.io, .{ .sub_path = "real.roc", .data = "real" });
    const real_path = try tmp.dir.realPathFileAlloc(std.testing.io, "real.roc", gpa);
    defer gpa.free(real_path);

    // Below a regular file, where nothing on disk can be.
    const dir_path = try std.fs.path.join(gpa, &.{ real_path, "virtual" });
    defer gpa.free(dir_path);
    const sub_path = try std.fs.path.join(gpa, &.{ dir_path, "sub" });
    defer gpa.free(sub_path);
    const file_path = try std.fs.path.join(gpa, &.{ sub_path, "main.roc" });
    defer gpa.free(file_path);
    const missing_path = try std.fs.path.join(gpa, &.{ dir_path, "su" });
    defer gpa.free(missing_path);

    const dir = VirtualDir{
        .path = dir_path,
        .files = &.{.{ .path = file_path, .content = "virtual" }},
        .base = os(gpa, gpa, std.testing.io),
    };
    const fs = dir.io();

    for ([_]struct { []const u8, []const u8 }{ .{ real_path, "real" }, .{ file_path, "virtual" } }) |case| {
        const path, const content = case;
        const read = try fs.readFile(path, gpa);
        defer gpa.free(read);
        try std.testing.expectEqualStrings(content, read);
        var buffer: [16]u8 = undefined;
        try std.testing.expectEqualStrings(content, buffer[0..try fs.readFileInto(path, &buffer)]);
        try std.testing.expect(fs.fileExists(path));
        const info = try fs.stat(path);
        try std.testing.expectEqual(FileKind.file, info.kind);
        try std.testing.expectEqual(content.len, info.size);
        const canonical = try fs.canonicalize(path, gpa);
        defer gpa.free(canonical);
        try std.testing.expectEqualStrings(path, canonical);
    }

    for ([_][]const u8{ dir_path, sub_path }) |path| {
        try std.testing.expect(fs.fileExists(path));
        try std.testing.expectEqual(FileKind.directory, (try fs.stat(path)).kind);
        try std.testing.expectError(error.IoError, fs.readFile(path, gpa));
        const canonical = try fs.canonicalize(path, gpa);
        defer gpa.free(canonical);
        try std.testing.expectEqualStrings(path, canonical);
    }

    try std.testing.expect(!fs.fileExists(missing_path));
    try std.testing.expectError(error.FileNotFound, fs.readFile(missing_path, gpa));
    try std.testing.expectError(error.FileNotFound, fs.stat(missing_path));
    try std.testing.expectError(error.FileNotFound, fs.canonicalize(missing_path, gpa));
    try std.testing.expectEqual(@as(?MappedFile, null), fs.mapFilePrivate(file_path));
}

test "OS filesystem mutations preserve NotDir" {
    // Windows reports different errors for non-directory path components.
    if (builtin.os.tag != .linux and builtin.os.tag != .macos) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const fs = os(allocator, allocator, io);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(root);
    try tmp.dir.writeFile(io, .{ .sub_path = "not_a_directory", .data = "" });
    try tmp.dir.writeFile(io, .{ .sub_path = "source", .data = "" });
    const blocked_path = try std.fs.path.join(allocator, &.{ root, "not_a_directory", "child" });
    defer allocator.free(blocked_path);
    const source_path = try std.fs.path.join(allocator, &.{ root, "source" });
    defer allocator.free(source_path);

    try std.testing.expectError(error.NotDir, fs.writeFile(blocked_path, "data"));
    try std.testing.expectError(error.NotDir, fs.makePath(blocked_path));
    try std.testing.expectError(error.NotDir, fs.rename(source_path, blocked_path));
}

test "OS hardLink names one file through removal of other names and never replaces a name" {
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const fs = os(allocator, a, io);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", a);
    const original = try std.fs.path.join(a, &.{ root, "original" });
    const alias = try std.fs.path.join(a, &.{ root, "alias" });
    const pin = try std.fs.path.join(a, &.{ root, "pin" });
    const other = try std.fs.path.join(a, &.{ root, "other" });
    try fs.writeFile(original, "linked bytes");
    try fs.writeFile(other, "other bytes");

    try fs.hardLink(original, alias);
    try std.testing.expectError(error.PathAlreadyExists, fs.hardLink(original, other));
    try std.testing.expectEqualStrings("other bytes", try fs.readFile(other, a));
    try std.testing.expectError(error.FileNotFound, fs.hardLink(try std.fs.path.join(a, &.{ root, "missing" }), pin));

    // A reader keeps its handle while the file gains a name and loses two.
    const reader = try std.Io.Dir.cwd().openFile(io, alias, .{});
    defer reader.close(io);
    try fs.hardLink(alias, pin);
    try fs.deleteFile(original);
    try fs.deleteFile(alias);
    var buffer: [32]u8 = undefined;
    const count = try reader.readPositionalAll(io, &buffer, 0);
    try std.testing.expectEqualStrings("linked bytes", buffer[0..count]);
    try std.testing.expectEqualStrings("linked bytes", try fs.readFile(pin, a));
}

test "OS writeFile preserves IsDir" {
    // Opening a directory for writing has platform-specific error semantics.
    if (builtin.os.tag != .linux and builtin.os.tag != .macos) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    const fs = os(allocator, allocator, io);
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", allocator);
    defer allocator.free(root);

    try std.testing.expectError(error.IsDir, fs.writeFile(root, "data"));
}

const BoundedWriteTestIo = struct {
    data: []const u8,
    limit: usize,
    written: usize = 0,
    calls: usize = 0,
    creates: usize = 0,
    closes: usize = 0,
    short_writes: bool = false,
    fail_on_call: ?usize = null,

    fn createFile(context: ?*anyopaque, _: std.Io.Dir, _: []const u8, options: std.Io.Dir.CreateFileOptions) std.Io.File.OpenError!std.Io.File {
        const self: *@This() = @ptrCast(@alignCast(context.?));
        std.debug.assert(options.truncate);
        self.creates += 1;
        return .{ .handle = std.mem.zeroes(std.Io.File.Handle), .flags = .{ .nonblocking = false } };
    }

    fn close(context: ?*anyopaque, files: []const std.Io.File) void {
        const self: *@This() = @ptrCast(@alignCast(context.?));
        self.closes += files.len;
    }

    fn operate(context: ?*anyopaque, operation: std.Io.Operation) std.Io.Cancelable!std.Io.Operation.Result {
        const self: *@This() = @ptrCast(@alignCast(context.?));
        const request = switch (operation) {
            .file_write_streaming => |request| request,
            .file_read_streaming, .device_io_control, .net_receive, .net_send, .net_read, .net_write => std.debug.panic("BoundedWriteTestIo serves only streaming file writes, got {t}", .{std.meta.activeTag(operation)}),
        };
        std.debug.assert(request.header.len == 0 and request.data.len == 1 and request.splat == 1);
        const bytes = request.data[0];
        if (bytes.len > self.limit) return .{ .file_write_streaming = error.FileTooBig };
        std.debug.assert(bytes.ptr == self.data[self.written..].ptr);
        std.debug.assert(bytes.len <= self.data.len - self.written);
        self.calls += 1;
        if (self.fail_on_call == self.calls) return .{ .file_write_streaming = error.DiskQuota };
        const count = if (self.short_writes) @max(1, bytes.len / 2) else bytes.len;
        self.written += count;
        return .{ .file_write_streaming = count };
    }

    fn run(self: *@This()) WriteError!void {
        var vtable = std.testing.io.vtable.*;
        vtable.dirCreateFile = createFile;
        vtable.fileClose = close;
        vtable.operate = operate;
        const io: std.Io = .{ .userdata = self, .vtable = &vtable };
        const fs = os(std.testing.allocator, std.testing.allocator, io);
        try fs.writeFile("bounded-write", self.data);
    }
};

test "OS writeTempFile retries exclusive collisions and cleans only its closed file" {
    const Hook = struct {
        creates: usize = 0,
        closes: usize = 0,
        deletes: usize = 0,
        fail_write: bool,

        fn random(context: ?*anyopaque, buffer: []u8) void {
            const self: *@This() = @ptrCast(@alignCast(context.?));
            @memset(buffer, @intCast(self.creates));
        }

        fn create(context: ?*anyopaque, dir: std.Io.Dir, path: []const u8, options: std.Io.Dir.CreateFileOptions) std.Io.File.OpenError!std.Io.File {
            const self: *@This() = @ptrCast(@alignCast(context.?));
            std.debug.assert(options.exclusive);
            self.creates += 1;
            return std.testing.io.vtable.dirCreateFile(std.testing.io.userdata, dir, path, options);
        }

        fn close(context: ?*anyopaque, files: []const std.Io.File) void {
            const self: *@This() = @ptrCast(@alignCast(context.?));
            self.closes += files.len;
            std.testing.io.vtable.fileClose(std.testing.io.userdata, files);
        }

        fn delete(context: ?*anyopaque, dir: std.Io.Dir, path: []const u8) std.Io.Dir.DeleteFileError!void {
            const self: *@This() = @ptrCast(@alignCast(context.?));
            std.debug.assert(self.closes == 1);
            std.debug.assert(std.mem.endsWith(u8, path, ".01010101010101010101010101010101.tmp"));
            self.deletes += 1;
            return std.testing.io.vtable.dirDeleteFile(std.testing.io.userdata, dir, path);
        }

        fn operate(context: ?*anyopaque, operation: std.Io.Operation) std.Io.Cancelable!std.Io.Operation.Result {
            const self: *@This() = @ptrCast(@alignCast(context.?));
            if (self.fail_write) return .{ .file_write_streaming = error.DiskQuota };
            return std.testing.io.vtable.operate(std.testing.io.userdata, operation);
        }
    };
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    for ([_]bool{ false, true }) |fail_write| {
        var tmp = std.testing.tmpDir(.{});
        defer tmp.cleanup();
        const root = try tmp.dir.realPathFileAlloc(io, ".", allocator);
        defer allocator.free(root);
        const path = try std.fs.path.join(allocator, &.{ root, "pack.rpk" });
        defer allocator.free(path);
        const collision = try std.fmt.allocPrint(allocator, "{s}.00000000000000000000000000000000.tmp", .{path});
        defer allocator.free(collision);
        const base = os(allocator, allocator, io);
        try base.writeFile(collision, "another writer");
        var hook = Hook{ .fail_write = fail_write };
        var vtable = io.vtable.*;
        vtable.random = &Hook.random;
        vtable.dirCreateFile = &Hook.create;
        vtable.fileClose = &Hook.close;
        vtable.dirDeleteFile = &Hook.delete;
        vtable.operate = &Hook.operate;
        const fs = os(allocator, allocator, .{ .userdata = &hook, .vtable = &vtable });
        if (fail_write) {
            try std.testing.expectError(error.DiskQuota, fs.writeTempFile(allocator, path, "complete"));
            try std.testing.expectEqual(@as(usize, 1), hook.deletes);
        } else {
            const staging = try fs.writeTempFile(allocator, path, "complete");
            defer allocator.free(staging);
            const bytes = try base.readFile(staging, allocator);
            defer allocator.free(bytes);
            try std.testing.expectEqualStrings("complete", bytes);
            try base.deleteFile(staging);
            try std.testing.expectEqual(@as(usize, 0), hook.deletes);
        }
        try std.testing.expectEqual(@as(usize, 2), hook.creates);
        try std.testing.expectEqual(@as(usize, 1), hook.closes);
        try std.testing.expect(!base.fileExists(path));
        const untouched = try base.readFile(collision, allocator);
        defer allocator.free(untouched);
        try std.testing.expectEqualStrings("another writer", untouched);
    }
}

test "OS writeFile bounds large writes and preserves short-write progress" {
    if (comptime (builtin.os.tag != .linux and !builtin.os.tag.isDarwin()) or @bitSizeOf(usize) < 64) return error.SkipZigTest;
    const limit = fileWriteRequestLimit(builtin.os.tag, std.heap.pageSize());
    // Reserve address space only. Neither the writer nor the mock reads the
    // bytes, so multi-gigabyte boundary cases require no resident memory.
    const bytes = try std.posix.mmap(null, 2 * limit + 17, .{}, .{ .TYPE = .PRIVATE, .ANONYMOUS = true }, -1, 0);
    defer std.posix.munmap(bytes);
    for ([_]bool{ false, true }) |short_writes| {
        for ([_]usize{ 0, 1, limit - 1, limit, limit + 1, bytes.len }) |size| {
            var mock = BoundedWriteTestIo{ .data = bytes[0..size], .limit = limit, .short_writes = short_writes };
            try mock.run();
            try std.testing.expectEqual(size, mock.written);
            try std.testing.expectEqual(@as(usize, 1), mock.creates);
            try std.testing.expectEqual(@as(usize, 1), mock.closes);
            if (!short_writes) try std.testing.expectEqual(try std.math.divCeil(usize, size, limit), mock.calls);
        }
    }
}

test "OS writeFile propagates a later chunk error and closes the file" {
    if (comptime (builtin.os.tag != .linux and !builtin.os.tag.isDarwin()) or @bitSizeOf(usize) < 64) return error.SkipZigTest;
    const limit = fileWriteRequestLimit(builtin.os.tag, std.heap.pageSize());
    const bytes = try std.posix.mmap(null, limit + 17, .{}, .{ .TYPE = .PRIVATE, .ANONYMOUS = true }, -1, 0);
    defer std.posix.munmap(bytes);
    var mock = BoundedWriteTestIo{ .data = bytes, .limit = limit, .fail_on_call = 2 };
    try std.testing.expectError(error.DiskQuota, mock.run());
    try std.testing.expectEqual(limit, mock.written);
    try std.testing.expectEqual(@as(usize, 2), mock.calls);
    try std.testing.expectEqual(@as(usize, 1), mock.creates);
    try std.testing.expectEqual(@as(usize, 1), mock.closes);
}

test "OS writeFileStream bounds a producer's large borrowed slice" {
    if (comptime (builtin.os.tag != .linux and !builtin.os.tag.isDarwin()) or @bitSizeOf(usize) < 64) return error.SkipZigTest;
    const limit = fileWriteRequestLimit(builtin.os.tag, std.heap.pageSize());
    const bytes = try std.posix.mmap(null, 2 * limit, .{}, .{ .TYPE = .PRIVATE, .ANONYMOUS = true }, -1, 0);
    defer std.posix.munmap(bytes);
    const Producer = struct {
        fn write(raw: *const anyopaque, destination: *std.Io.Writer) std.Io.Writer.Error!void {
            const data: *const []const u8 = @ptrCast(@alignCast(raw));
            try destination.writeAll(data.*);
        }
    };
    // Both submissions exceed the writer's buffer, so the reserved bytes are
    // never read and each request is the producer's own borrowed memory.
    var mock = BoundedWriteTestIo{ .data = bytes, .limit = limit };
    var vtable = std.testing.io.vtable.*;
    vtable.dirCreateFile = BoundedWriteTestIo.createFile;
    vtable.fileClose = BoundedWriteTestIo.close;
    vtable.operate = BoundedWriteTestIo.operate;
    const fs = os(std.testing.allocator, std.testing.allocator, .{ .userdata = &mock, .vtable = &vtable });
    const data: []const u8 = bytes;
    try fs.writeFileStream("bounded-stream", .{ .context = @ptrCast(&data), .write = Producer.write });
    try std.testing.expectEqual(bytes.len, mock.written);
    try std.testing.expectEqual(@as(usize, 2), mock.calls);
    try std.testing.expectEqual(@as(usize, 1), mock.creates);
    try std.testing.expectEqual(@as(usize, 1), mock.closes);
}

test "file write request limits follow the target ABI and Linux page size" {
    try std.testing.expectEqual(@as(usize, 0x7ffff000), fileWriteRequestLimit(.linux, 4096));
    try std.testing.expectEqual(@as(usize, 0x7fffc000), fileWriteRequestLimit(.linux, 16384));
    try std.testing.expectEqual(@as(usize, 0x7fff0000), fileWriteRequestLimit(.linux, 65536));
    try std.testing.expectEqual(@as(usize, 0x7fffffff), fileWriteRequestLimit(.macos, 0));
    try std.testing.expectEqual(@as(usize, 0xffffffff), fileWriteRequestLimit(.windows, 0));
    const wasi_limit: usize = if (builtin.link_libc and @bitSizeOf(usize) == 32) 0x7fffffff else 0xffffffff;
    try std.testing.expectEqual(wasi_limit, fileWriteRequestLimit(.wasi, 0));
    try std.testing.expectEqual(@as(usize, std.math.maxInt(isize)), fileWriteRequestLimit(.freebsd, 0));
}

test "testing() has safe pure methods" {
    const fs = testing(std.testing.allocator, std.testing.allocator);
    try std.testing.expectEqualStrings("b", fs.baseName("a/b"));
    try std.testing.expect(!fs.isTty());
}

test "freestanding stubs return expected errors" {
    const fs = Self{ .ctx = null, .vtable = freestanding_vtable, .std_io = undefined, .gpa = std.testing.allocator, .arena = std.testing.allocator };
    try std.testing.expectError(error.FileNotFound, fs.readFile("x", std.testing.allocator));
    try std.testing.expectError(error.AccessDenied, fs.writeFile("x", "y"));
    try std.testing.expect(!fs.fileExists("x"));
    try std.testing.expectError(error.FileNotFound, fs.stat("x"));
    try std.testing.expectError(error.FileNotFound, fs.listDir("x", std.testing.allocator));
    try std.testing.expectError(error.AccessDenied, fs.makePath("x"));
    try std.testing.expectError(error.AccessDenied, fs.rename("x", "y"));
    try std.testing.expectError(error.IoError, fs.writeStdout("hi"));
    try std.testing.expectError(error.IoError, fs.writeStderr("hi"));
    try std.testing.expect(!fs.isTty());
}

test "freestanding dirName and baseName" {
    const fs = Self{ .ctx = null, .vtable = freestanding_vtable, .std_io = undefined, .gpa = std.testing.allocator, .arena = std.testing.allocator };
    try std.testing.expectEqualStrings("/usr", fs.dirName("/usr/bin").?);
    try std.testing.expectEqualStrings("bin", fs.baseName("/usr/bin"));
    try std.testing.expectEqualStrings("/", fs.dirName("/bin").?);
    try std.testing.expect(fs.dirName("nodir") == null);
    try std.testing.expectEqualStrings("nodir", fs.baseName("nodir"));
}

test "freestanding joinPath" {
    const fs = Self{ .ctx = null, .vtable = freestanding_vtable, .std_io = undefined, .gpa = std.testing.allocator, .arena = std.testing.allocator };
    const joined = try fs.joinPath(&.{ "a", "b", "c" }, std.testing.allocator);
    defer std.testing.allocator.free(joined);
    try std.testing.expectEqualStrings("a/b/c", joined);
}

test "freestanding readStdin returns 0" {
    const fs = Self{ .ctx = null, .vtable = freestanding_vtable, .std_io = undefined, .gpa = std.testing.allocator, .arena = std.testing.allocator };
    var buf: [16]u8 = undefined;
    const n = try fs.readStdin(&buf);
    try std.testing.expectEqual(@as(usize, 0), n);
}

test "freestanding canonicalize returns copy of input" {
    const fs = Self{ .ctx = null, .vtable = freestanding_vtable, .std_io = undefined, .gpa = std.testing.allocator, .arena = std.testing.allocator };
    const result = try fs.canonicalize("/some/path", std.testing.allocator);
    defer std.testing.allocator.free(result);
    try std.testing.expectEqualStrings("/some/path", result);
}

//! The decompressor `unbundle` reads a package through, as a `std.Io.Reader`.
//!
//! Native compilers use the C library `bundle` compresses with. It isn't
//! available to WebAssembly modules, which use the standard library's decoder;
//! that one spends about twenty times as many instructions per byte.

const std = @import("std");
const base = @import("base");
const builtin = @import("builtin");
const format = @import("format.zig");
const Allocator = std.mem.Allocator;

/// The decompressor for this target. Both reject a frame whose window is
/// larger than `format.WINDOW_LOG_MAX` allows.
pub const Decompressor = if (builtin.target.cpu.arch.isWasm()) StdDecompressor else CDecompressor;

/// The most earlier output a zstd frame can refer back to.
const WINDOW_LEN: u32 = 1 << format.WINDOW_LOG_MAX;

/// Decompression by the standard library.
const StdDecompressor = struct {
    decompress: std.compress.zstd.Decompress,

    /// Each block is decoded after the window it can refer to, and the window
    /// slides to the front of the buffer when the next block does not fit. The
    /// space for a second window makes that happen once per window of output.
    /// With only one block of space, every block would copy the whole window.
    const BUFFER_SIZE: usize = 2 * WINDOW_LEN + std.compress.zstd.block_size_max;

    /// `self` must not move until `deinit`.
    pub fn init(self: *StdDecompressor, allocator: Allocator, input: *std.Io.Reader) Allocator.Error!void {
        const buffer = try allocator.alloc(u8, BUFFER_SIZE);
        self.decompress = .init(input, buffer, .{ .window_len = WINDOW_LEN });
    }

    pub fn deinit(self: *StdDecompressor, allocator: Allocator) void {
        allocator.free(self.decompress.reader.buffer);
    }

    pub fn reader(self: *StdDecompressor) *std.Io.Reader {
        return &self.decompress.reader;
    }

    /// Whether reading failed because the decoder could not allocate. This one
    /// allocates only in `init`.
    pub fn outOfMemory(_: *const StdDecompressor) bool {
        return false;
    }
};

/// Decompression by the C library. It allocates the window each frame
/// declares, and decodes straight into the consumer's buffer.
const CDecompressor = struct {
    stream: *DStream,
    input: *std.Io.Reader,
    /// Whether the last call filled the output it was given, so more may be
    /// waiting inside the decoder.
    output_pending: bool,
    /// Whether the input so far ends exactly where a frame does.
    at_frame_end: bool,
    /// Whether reading failed because the decoder could not allocate.
    out_of_memory: bool,
    interface: std.Io.Reader,

    /// `self` must not move until `deinit`.
    pub fn init(self: *CDecompressor, _: Allocator, input: *std.Io.Reader) Allocator.Error!void {
        const stream = ZSTD_createDStream() orelse return error.OutOfMemory;
        if (ZSTD_isError(ZSTD_DCtx_setParameter(stream, WINDOW_LOG_MAX_PARAMETER, format.WINDOW_LOG_MAX)) != 0) {
            base.invariant("unbundle invariant violated: zstd rejected the largest window", .{});
        }
        self.* = .{
            .stream = stream,
            .input = input,
            .output_pending = false,
            .at_frame_end = true,
            .out_of_memory = false,
            .interface = .{ .vtable = &.{ .stream = read }, .buffer = &.{}, .seek = 0, .end = 0 },
        };
    }

    pub fn deinit(self: *CDecompressor, _: Allocator) void {
        _ = ZSTD_freeDStream(self.stream);
    }

    pub fn reader(self: *CDecompressor) *std.Io.Reader {
        return &self.interface;
    }

    pub fn outOfMemory(self: *const CDecompressor) bool {
        return self.out_of_memory;
    }

    fn read(r: *std.Io.Reader, w: *std.Io.Writer, limit: std.Io.Limit) std.Io.Reader.StreamError!usize {
        const self: *CDecompressor = @alignCast(@fieldParentPtr("interface", r));
        const destination = limit.slice(try w.writableSliceGreedy(1));
        if (destination.len == 0) return 0;
        while (true) {
            if (!self.output_pending and self.input.bufferedLen() == 0) {
                self.input.fillMore() catch |err| switch (err) {
                    error.EndOfStream => return if (self.at_frame_end) error.EndOfStream else error.ReadFailed,
                    error.ReadFailed => return error.ReadFailed,
                };
            }
            const source = self.input.buffered();
            var in: InBuffer = .{ .src = source.ptr, .size = source.len, .pos = 0 };
            var out: OutBuffer = .{ .dst = destination.ptr, .size = destination.len, .pos = 0 };
            const remaining = ZSTD_decompressStream(self.stream, &out, &in);
            if (ZSTD_isError(remaining) != 0) {
                self.out_of_memory = ZSTD_getErrorCode(remaining) == ERROR_MEMORY_ALLOCATION;
                return error.ReadFailed;
            }
            self.input.toss(in.pos);
            self.output_pending = out.pos == out.size;
            // A call that neither reads nor writes says nothing new about where
            // the input stands.
            if (in.pos != 0 or out.pos != 0) self.at_frame_end = remaining == 0;
            if (out.pos != 0) {
                w.advance(out.pos);
                return out.pos;
            }
        }
    }

    // The stable streaming API of `zstd.h`.
    const DStream = opaque {};
    const InBuffer = extern struct { src: ?*const anyopaque, size: usize, pos: usize };
    const OutBuffer = extern struct { dst: ?*anyopaque, size: usize, pos: usize };
    /// `ZSTD_d_windowLogMax`
    const WINDOW_LOG_MAX_PARAMETER: c_uint = 100;
    /// `ZSTD_error_memory_allocation`
    const ERROR_MEMORY_ALLOCATION: c_uint = 64;

    extern fn ZSTD_createDStream() callconv(.c) ?*DStream;
    extern fn ZSTD_freeDStream(stream: *DStream) callconv(.c) usize;
    extern fn ZSTD_DCtx_setParameter(stream: *DStream, parameter: c_uint, value: c_int) callconv(.c) usize;
    extern fn ZSTD_decompressStream(stream: *DStream, output: *OutBuffer, input: *InBuffer) callconv(.c) usize;
    extern fn ZSTD_isError(code: usize) callconv(.c) c_uint;
    extern fn ZSTD_getErrorCode(code: usize) callconv(.c) c_uint;
};

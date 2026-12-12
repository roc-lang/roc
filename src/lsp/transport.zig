//! JSON-RPC transport layer for encoding and decoding LSP messages over streams.

const std = @import("std");

/// Builds a JSON-RPC transport to decode requests and encode response for the LSP.
pub fn Transport(comptime ReaderType: type, comptime WriterType: type) type {
    return struct {
        const Self = @This();
        allocator: std.mem.Allocator,
        std_io: std.Io,
        reader: ReaderType,
        writer: WriterType,
        log_file: ?std.Io.File = null,
        /// Messages are read on the server's reader task and written on its
        /// main task, and both log to `log_file`.
        log_mutex: std.Io.Mutex = .init,

        pub const ReadMessageError = std.mem.Allocator.Error || error{
            EndOfStream,
            MissingContentLength,
            InvalidHeader,
            HeaderTooLong,
            PayloadTooLarge,
        };

        pub const WriteMessageError = error{ OutOfMemory, WriteFailed };

        const max_header_line = 8 * 1024;
        const max_payload_size: usize = 16 * 1024 * 1024;

        pub fn init(allocator: std.mem.Allocator, std_io: std.Io, reader: ReaderType, writer: WriterType, log_file: ?std.Io.File) Self {
            return .{
                .allocator = allocator,
                .std_io = std_io,
                .reader = reader,
                .writer = writer,
                .log_file = log_file,
            };
        }

        pub fn deinit(self: *Self) void {
            if (self.log_file) |*file| {
                file.close(self.std_io);
                self.log_file = null;
            }
        }

        pub fn readMessage(self: *Self) ReadMessageError![]u8 {
            var line_buffer: std.ArrayList(u8) = .empty;
            defer line_buffer.deinit(self.allocator);

            var content_length: ?usize = null;
            while (true) {
                const maybe_line = try self.readHeaderLine(&line_buffer);
                const line = maybe_line orelse return error.EndOfStream;
                if (line.len == 0) break;

                const colon_index = std.mem.findScalar(u8, line, ':') orelse return error.InvalidHeader;
                const name = std.mem.trim(u8, line[0..colon_index], " \t");
                const value = std.mem.trim(u8, line[(colon_index + 1)..], " \t");

                if (std.ascii.eqlIgnoreCase(name, "content-length")) {
                    // A second length would leave the message's end ambiguous.
                    if (content_length != null) return error.InvalidHeader;
                    const parsed = std.fmt.parseInt(usize, value, 10) catch return error.InvalidHeader;
                    if (parsed > max_payload_size) {
                        return error.PayloadTooLarge;
                    }
                    content_length = parsed;
                }
            }

            const length = content_length orelse return error.MissingContentLength;
            var payload = try self.allocator.alloc(u8, length);
            errdefer self.allocator.free(payload);

            var offset: usize = 0;
            while (offset < length) {
                const written = try self.readSome(payload[offset..]);
                if (written == 0) return error.EndOfStream;
                offset += written;
            }

            self.logMessage("IN", payload);
            return payload;
        }

        /// Whether input the reader already received is waiting to be read,
        /// so the next read will not wait for the client.
        pub fn hasBufferedInput(self: *Self) bool {
            if (@hasDecl(ReaderType, "bufferedLen")) {
                return self.reader.bufferedLen() != 0;
            } else if (@hasField(ReaderType, "interface")) {
                return self.reader.interface.bufferedLen() != 0;
            } else {
                @compileError("ReaderType must provide either a bufferedLen method or expose an interface field");
            }
        }

        pub fn sendBytes(self: *Self, payload: []const u8) WriteMessageError!void {
            var header_buffer: [64]u8 = undefined;
            const header = std.fmt.bufPrint(&header_buffer, "Content-Length: {d}\r\n\r\n", .{payload.len}) catch return error.WriteFailed;
            try self.writeAll(header);
            if (payload.len != 0) {
                try self.writeAll(payload);
            }
            self.logMessage("OUT", payload);
            try self.flushWriter();
        }

        pub fn sendJson(self: *Self, value: anytype) WriteMessageError!void {
            const payload = try encodeJson(self.allocator, value);
            defer self.allocator.free(payload);
            try self.sendBytes(payload);
        }

        fn readHeaderLine(self: *Self, buffer: *std.ArrayList(u8)) ReadMessageError!?[]const u8 {
            buffer.clearRetainingCapacity();

            var saw_any = false;
            while (true) {
                var byte_buf: [1]u8 = undefined;
                const amount = try self.readSome(&byte_buf);
                if (amount == 0) {
                    if (!saw_any) return null;
                    return error.EndOfStream;
                }
                saw_any = true;

                const byte = byte_buf[0];
                if (byte == '\n') break;

                if (buffer.items.len >= max_header_line) return error.HeaderTooLong;
                try buffer.append(self.allocator, byte);
            }

            if (buffer.items.len > 0 and buffer.items[buffer.items.len - 1] == '\r') {
                buffer.items.len -= 1;
            }

            return buffer.items;
        }

        /// A `std.Io.Writer` write may return 0 without reaching the end of the stream, e.g. when it
        /// only drained its buffer, which `std.Io.File.Writer` does on Windows. `writeAll` retries.
        fn writeAll(self: *Self, bytes: []const u8) WriteMessageError!void {
            if (@hasDecl(WriterType, "writeAll")) {
                self.writer.writeAll(bytes) catch return error.WriteFailed;
            } else if (@hasField(WriterType, "interface")) {
                (&self.writer.interface).writeAll(bytes) catch return error.WriteFailed;
            } else {
                @compileError("WriterType must provide either a writeAll method or expose an interface field");
            }
        }

        fn readSome(self: *Self, buffer: []u8) ReadMessageError!usize {
            if (@hasDecl(ReaderType, "read")) {
                return self.reader.read(buffer) catch return error.EndOfStream;
            } else if (@hasDecl(ReaderType, "readSliceShort")) {
                return (&self.reader).readSliceShort(buffer) catch return error.EndOfStream;
            } else if (@hasField(ReaderType, "interface")) {
                return (&self.reader.interface).readSliceShort(buffer) catch return error.EndOfStream;
            } else {
                @compileError("ReaderType must provide either a read method, readSliceShort, or expose an interface field");
            }
        }

        fn flushWriter(self: *Self) WriteMessageError!void {
            if (@hasDecl(WriterType, "flush")) {
                self.writer.flush() catch return error.WriteFailed;
            } else if (@hasField(WriterType, "interface")) {
                (&self.writer.interface).flush() catch return error.WriteFailed;
            }
        }

        fn logMessage(self: *Self, direction: []const u8, payload: []const u8) void {
            var log_file = self.log_file orelse return;
            self.log_mutex.lockUncancelable(self.std_io);
            defer self.log_mutex.unlock(self.std_io);
            var header_buffer: [128]u8 = undefined;
            const header = std.fmt.bufPrint(
                &header_buffer,
                "[{d}] {s} ({d} bytes)\n",
                .{ @divTrunc(std.Io.Timestamp.now(self.std_io, .real).nanoseconds, 1_000_000), direction, payload.len },
            ) catch return;
            log_file.writeStreamingAll(self.std_io, header) catch return;
            log_file.writeStreamingAll(self.std_io, payload) catch return;
            log_file.writeStreamingAll(self.std_io, "\n---\n") catch return;
            log_file.sync(self.std_io) catch {};
        }
    };
}

fn encodeJson(allocator: std.mem.Allocator, value: anytype) error{OutOfMemory}![]u8 {
    var writer: std.Io.Writer.Allocating = .init(allocator);
    defer writer.deinit();
    std.json.Stringify.value(value, .{}, &writer.writer) catch return error.OutOfMemory;
    return writer.toOwnedSlice();
}

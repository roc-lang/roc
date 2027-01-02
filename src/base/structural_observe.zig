//! Generic Zig comptime structural serializer and self-describing S-expr schema
//! emitter for compiler observation points.
//!
//! Design goals:
//! - Independent of compiler IR details: changing a field or variant of
//!   `LIR.CFStmt` or `Mono.ExprData` updates the emitted schema and payload
//!   automatically with zero edits here.
//! - Bespoke non-JSON S-expr text format:
//!   - Stream mode (`Stream`): emits each schema once per unique hash,
//!       (roc-schema 1 (hash "<sha256>") (types ...) (root ...))
//!     followed by compact observation frames:
//!       (roc-obs 1 (point "<name>") (schema "<sha256>") (data <Value>))
//!   - Standalone mode (`emitFrame`): embeds the schema inline for single-frame
//!     captures:
//!       (roc-observe 1 (point "<name>") (schema-hash "<sha256>") (schema ...) (data <Value>))
//! - No leaky storage slabs: a stage provides a small `Context` with optional
//!   `MappedType(comptime T: type) ?type` and `emitMapped(ctx, T, val, emitter)`
//!   hooks to resolve storage indirections (such as `LIR.StmtRowId(Row)` -> `?Row`,
//!   typed spans -> slices, or interned strings/names -> `Str`) without switching
//!   on IR variants.
//! - Built-in support for `collections.CompactOptionalPayload(T)` so every
//!   `OptionalId`, `OptionalU32`, `OptionalEnum`, and `OptionalStruct` across
//!   the compiler emits directly as `(opt <Payload>)`.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const dev_diagnostics = @import("dev_diagnostics.zig");
const Sha256 = @import("sha256.zig").Sha256;

const Allocator = std.mem.Allocator;

/// Explicit UTF-8 / text string wrapper emitted as `str` (`"..."`).
pub const Str = struct {
    bytes: []const u8,
};

/// Explicit raw byte-slice wrapper emitted as `bytes` (`#x"..."`).
pub const Bytes = struct {
    bytes: []const u8,
};

/// Pre-serialized value of type `T`, captured before an in-place store
/// mutation and embedded transparently into a later event with `T`'s schema.
pub fn PreEncoded(comptime T: type) type {
    return struct {
        /// Underlying schema type represented by `bytes`.
        pub const structural_pre_encoded_payload = T;
        bytes: []const u8,
    };
}

/// Serialize `value: T` into `out` using `ctx` so the encoded snapshot can be
/// embedded later as `PreEncoded(T)` without reading mutated store rows.
pub fn preEncode(
    allocator: Allocator,
    ctx: anytype,
    comptime T: type,
    value: T,
    out: *std.ArrayList(u8),
) Allocator.Error!PreEncoded(T) {
    const start = out.items.len;
    var emitter: DataEmitter(@TypeOf(ctx)) = .{ .allocator = allocator, .ctx = ctx, .out = out };
    try emitter.emit(T, value);
    return .{ .bytes = out.items[start..] };
}

/// Correlation metadata carried on every emitted observation frame.
pub const Meta = struct {
    run: u64 = 0,
    stage: u32 = 0,
};

// Counters are 32-bit because wasm32 compilers have no 64-bit atomics.
var next_run_id: std.atomic.Value(u32) = .init(0);
var next_stage_id: std.atomic.Value(u32) = .init(0);
var active_run_id: std.atomic.Value(u32) = .init(0);
var active_stage_id: std.atomic.Value(u32) = .init(0);

/// Allocate a fresh monotonic lowering-run identifier for correlating
/// observations emitted across stages of one lowering.
pub fn beginRun() u64 {
    const id = next_run_id.fetchAdd(1, .monotonic) + 1;
    active_run_id.store(id, .monotonic);
    return id;
}

/// Allocate a fresh monotonic stage ordinal within a process.
pub fn nextStage() u32 {
    const id = next_stage_id.fetchAdd(1, .monotonic) + 1;
    active_stage_id.store(id, .monotonic);
    return id;
}

/// The most recent run and stage ordinals started in this process, for
/// worker-lane events such as `lir.pass` and `range.round`.
pub fn activeMeta() Meta {
    return .{
        .run = active_run_id.load(.monotonic),
        .stage = active_stage_id.load(.monotonic),
    };
}

/// Empty context for plain Zig types that need no storage resolution.
pub const PlainContext = struct {};

/// Stateful stream writer that emits each `(roc-schema 1 ...)` definition once
/// per unique schema hash, then emits compact `(roc-obs 1 ...)` frames
/// referencing that hash.
pub const Stream = struct {
    allocator: Allocator,
    out: std.ArrayList(u8) = .empty,
    emitted_schemas: std.AutoHashMapUnmanaged([Sha256.digest_length]u8, void) = .empty,

    pub fn deinit(self: *Stream) void {
        self.out.deinit(self.allocator);
        self.emitted_schemas.deinit(self.allocator);
    }

    /// Emit one observation to the stream, prepending its `(roc-schema 1 ...)`
    /// block if this schema hash has not yet been emitted on this stream.
    pub fn emit(
        self: *Stream,
        point: []const u8,
        ctx: anytype,
        comptime T: type,
        value: T,
    ) Allocator.Error!void {
        return self.emitWithMeta(point, .{}, ctx, T, value);
    }

    /// Emit one observation with explicit correlation metadata (`Meta`).
    pub fn emitWithMeta(
        self: *Stream,
        point: []const u8,
        meta: Meta,
        ctx: anytype,
        comptime T: type,
        value: T,
    ) Allocator.Error!void {
        const Ctx = @TypeOf(ctx);

        var schema_buf: std.ArrayList(u8) = .empty;
        defer schema_buf.deinit(self.allocator);
        try writeSchemaDefs(self.allocator, Ctx, T, &schema_buf);

        var digest: [Sha256.digest_length]u8 = undefined;
        Sha256.hash(schema_buf.items, &digest, .{});
        const hash_hex = std.fmt.bytesToHex(digest, .lower);

        const gop = try self.emitted_schemas.getOrPut(self.allocator, digest);
        if (!gop.found_existing) {
            try self.out.appendSlice(self.allocator, "(roc-schema 1\n  (hash \"");
            try self.out.appendSlice(self.allocator, &hash_hex);
            try self.out.appendSlice(self.allocator, "\")\n");
            try self.out.appendSlice(self.allocator, schema_buf.items);
            try self.out.appendSlice(self.allocator, ")\n");
        }

        try self.out.appendSlice(self.allocator, "(roc-obs 1\n  (point ");
        try writeQuotedString(self.allocator, &self.out, point);
        try self.out.print(self.allocator, ")\n  (meta (run {d}) (stage {d}))\n  (schema \"", .{ meta.run, meta.stage });
        try self.out.appendSlice(self.allocator, &hash_hex);
        try self.out.appendSlice(self.allocator, "\")\n  (data ");

        var emitter: DataEmitter(Ctx) = .{ .allocator = self.allocator, .ctx = ctx, .out = &self.out };
        try emitter.emit(T, value);
        try self.out.appendSlice(self.allocator, ")\n)\n");
    }
};

/// Parsed `ROC_OBSERVE` specification: either `<path>` (observe all points) or
/// `<filter>@<path>` where `<filter>` is a comma-separated list of exact point
/// names or trailing-`*` prefixes (e.g. `lir.final,lifted.*@/tmp/out.obs`).
pub const ObserveSpec = struct {
    filter: ?[]const u8,
    path: []const u8,

    /// Parse a `ROC_OBSERVE` environment value into its optional point filter and path.
    pub fn parse(raw: []const u8) ObserveSpec {
        if (std.mem.findScalar(u8, raw, '@')) |at| {
            return .{ .filter = raw[0..at], .path = raw[at + 1 ..] };
        }
        return .{ .filter = null, .path = raw };
    }

    /// Report whether `point` matches this specification's filter.
    pub fn matches(self: ObserveSpec, point: []const u8) bool {
        const filter = self.filter orelse return true;
        if (filter.len == 0) return true;
        var it = std.mem.splitScalar(u8, filter, ',');
        while (it.next()) |pat| {
            if (pat.len == 0) continue;
            if (pat[pat.len - 1] == '*') {
                if (std.mem.startsWith(u8, point, pat[0 .. pat.len - 1])) return true;
            } else if (std.mem.eql(u8, point, pat)) {
                return true;
            }
        }
        return false;
    }
};

/// Whether `ROC_OBSERVE` file output is supported on this host (uses libc `open`).
const file_sink_supported = builtin.os.tag != .windows;

/// Whether the process-wide `ROC_OBSERVE` developer diagnostic is enabled for any point.
pub fn fileSinkEnabled() bool {
    if (comptime !dev_diagnostics.available or !file_sink_supported) return false;
    return dev_diagnostics.get(.observe) != null;
}

/// Whether `ROC_OBSERVE` is enabled and its point filter matches `point`.
pub fn fileSinkEnabledFor(point: []const u8) bool {
    if (comptime !dev_diagnostics.available or !file_sink_supported) return false;
    const raw = dev_diagnostics.get(.observe) orelse return false;
    const spec = ObserveSpec.parse(raw);
    return spec.path.len > 0 and spec.matches(point);
}

const file_sink_state = struct {
    var mutex: std.atomic.Mutex = .unlocked;
    var emitted_schemas: std.AutoHashMapUnmanaged([Sha256.digest_length]u8, void) = .empty;

    fn lock() void {
        while (!mutex.tryLock()) std.atomic.spinLoopHint();
    }
};

/// Append one observation frame (and its schema block, once per process) to the
/// file named by `ROC_OBSERVE`, using a single `O_APPEND` write so parallel
/// workers never interleave records.
pub fn emitToFileSink(
    allocator: Allocator,
    point: []const u8,
    meta: Meta,
    ctx: anytype,
    comptime T: type,
    value: T,
) Allocator.Error!void {
    if (comptime !dev_diagnostics.available or !file_sink_supported) return;
    const raw = dev_diagnostics.get(.observe) orelse return;
    const spec = ObserveSpec.parse(raw);
    if (spec.path.len == 0 or !spec.matches(point)) return;
    const Ctx = @TypeOf(ctx);

    var schema_buf: std.ArrayList(u8) = .empty;
    defer schema_buf.deinit(allocator);
    try writeSchemaDefs(allocator, Ctx, T, &schema_buf);

    var digest: [Sha256.digest_length]u8 = undefined;
    Sha256.hash(schema_buf.items, &digest, .{});
    const hash_hex = std.fmt.bytesToHex(digest, .lower);

    {
        file_sink_state.lock();
        defer file_sink_state.mutex.unlock();
        const gop = file_sink_state.emitted_schemas.getOrPut(std.heap.page_allocator, digest) catch return;
        if (!gop.found_existing) {
            var schema_record: std.ArrayList(u8) = .empty;
            defer schema_record.deinit(allocator);
            try schema_record.appendSlice(allocator, "(roc-schema 1\n  (hash \"");
            try schema_record.appendSlice(allocator, &hash_hex);
            try schema_record.appendSlice(allocator, "\")\n");
            try schema_record.appendSlice(allocator, schema_buf.items);
            try schema_record.appendSlice(allocator, ")\n");
            // Write the schema before releasing the lock so no sibling worker
            // can append a `(roc-obs ...)` referencing `digest` ahead of it.
            appendBytesToFile(spec.path, schema_record.items);
        }
    }

    var record: std.ArrayList(u8) = .empty;
    defer record.deinit(allocator);
    try record.appendSlice(allocator, "(roc-obs 1\n  (point ");
    try writeQuotedString(allocator, &record, point);
    try record.print(allocator, ")\n  (meta (run {d}) (stage {d}))\n  (schema \"", .{ meta.run, meta.stage });
    try record.appendSlice(allocator, &hash_hex);
    try record.appendSlice(allocator, "\")\n  (data ");

    var emitter: DataEmitter(Ctx) = .{ .allocator = allocator, .ctx = ctx, .out = &record };
    try emitter.emit(T, value);
    try record.appendSlice(allocator, ")\n)\n");

    appendBytesToFile(spec.path, record.items);
}

fn appendBytesToFile(path: []const u8, bytes: []const u8) void {
    if (comptime !file_sink_supported) return;
    var path_buffer: [4096]u8 = undefined;
    const path_z = std.fmt.bufPrintSentinel(&path_buffer, "{s}", .{path}, 0) catch return;
    const fd = std.c.open(path_z, .{ .ACCMODE = .WRONLY, .CREAT = true, .APPEND = true, .CLOEXEC = true }, @as(std.c.mode_t, 0o644));
    if (fd < 0) return;
    defer _ = std.c.close(fd);
    var written: usize = 0;
    while (written < bytes.len) {
        const result = std.c.write(fd, bytes[written..].ptr, bytes.len - written);
        if (result <= 0) return;
        written += @intCast(result);
    }
}

/// Emit one complete self-describing standalone observation frame for `value: T`
/// at `point` (with its schema embedded inline).
pub fn emitFrame(
    allocator: Allocator,
    point: []const u8,
    ctx: anytype,
    comptime T: type,
    value: T,
    out: *std.ArrayList(u8),
) Allocator.Error!void {
    const Ctx = @TypeOf(ctx);

    var schema_buf: std.ArrayList(u8) = .empty;
    defer schema_buf.deinit(allocator);
    try writeSchemaDefs(allocator, Ctx, T, &schema_buf);

    var digest: [Sha256.digest_length]u8 = undefined;
    Sha256.hash(schema_buf.items, &digest, .{});
    const hash_hex = std.fmt.bytesToHex(digest, .lower);

    try out.appendSlice(allocator, "(roc-observe 1\n  (point ");
    try writeQuotedString(allocator, out, point);
    try out.appendSlice(allocator, ")\n  (schema-hash \"");
    try out.appendSlice(allocator, &hash_hex);
    try out.appendSlice(allocator, "\")\n  (schema\n");
    try out.appendSlice(allocator, schema_buf.items);
    try out.appendSlice(allocator, "  )\n  (data ");

    var emitter: DataEmitter(Ctx) = .{ .allocator = allocator, .ctx = ctx, .out = out };
    try emitter.emit(T, value);
    try out.appendSlice(allocator, ")\n)\n");
}

/// Write only the canonical `(type ...)` and `(root ...)` definitions for `T`.
pub fn writeSchemaDefs(
    allocator: Allocator,
    comptime Ctx: type,
    comptime T: type,
    out: *std.ArrayList(u8),
) Allocator.Error!void {
    var collector: SchemaCollector(Ctx) = .{ .allocator = allocator, .out = out };
    defer collector.deinit();
    try collector.ensureType(T);
    try out.appendSlice(allocator, "    (root ");
    try collector.writeTypeRef(T);
    try out.appendSlice(allocator, ")\n");
}

fn mappedType(comptime Ctx: type, comptime T: type) ?type {
    const base_ctx = if (@typeInfo(Ctx) == .pointer) @typeInfo(Ctx).pointer.child else Ctx;
    if (@typeInfo(base_ctx) == .@"struct" and @hasDecl(base_ctx, "MappedType")) {
        return base_ctx.MappedType(T);
    }
    return null;
}

fn compactOptionalPayload(comptime T: type) ?type {
    return collections.CompactOptionalPayload(T);
}

fn preEncodedPayload(comptime T: type) ?type {
    if (@typeInfo(T) == .@"struct" and @hasDecl(T, "structural_pre_encoded_payload")) {
        return T.structural_pre_encoded_payload;
    }
    return null;
}

fn isByteSlice(comptime T: type) bool {
    const info = @typeInfo(T);
    return info == .pointer and info.pointer.size == .slice and info.pointer.child == u8;
}

fn isByteArray(comptime T: type) bool {
    const info = @typeInfo(T);
    return info == .array and info.array.child == u8;
}

/// Named types that are emitted as top-level `(type "<Name>" ...)` declarations.
/// Anonymous inline structs/unions/enums (which carry compiler-generated numeric
/// suffixes such as `__struct_10148`) are inlined inside their enclosing type so
/// `schema-hash` stays stable across unrelated source edits and builds.
fn isNamedSchemaType(comptime Ctx: type, comptime T: type) bool {
    if (T == Str or T == Bytes) return false;
    if (preEncodedPayload(T) != null) return false;
    if (mappedType(Ctx, T) != null) return false;
    if (compactOptionalPayload(T) != null) return false;
    return switch (@typeInfo(T)) {
        .@"struct" => std.mem.find(u8, @typeName(T), "__struct_") == null,
        .@"union" => std.mem.find(u8, @typeName(T), "__union_") == null,
        .@"enum" => std.mem.find(u8, @typeName(T), "__enum_") == null,
        .type, .void, .bool, .noreturn, .int, .float, .pointer, .array, .comptime_float, .comptime_int, .undefined, .null, .optional, .error_union, .error_set, .@"fn", .@"opaque", .frame, .@"anyframe", .vector, .enum_literal, .spirv => false,
    };
}

fn SchemaCollector(comptime Ctx: type) type {
    return struct {
        const Self = @This();

        allocator: Allocator,
        out: *std.ArrayList(u8),
        seen: std.StringHashMapUnmanaged(void) = .empty,

        fn deinit(self: *Self) void {
            self.seen.deinit(self.allocator);
        }

        fn ensureType(self: *Self, comptime T: type) Allocator.Error!void {
            @setEvalBranchQuota(200_000);
            if (comptime T == Str or T == Bytes) return;
            if (comptime preEncodedPayload(T)) |Payload| {
                return self.ensureType(Payload);
            }
            if (comptime mappedType(Ctx, T)) |Mapped| {
                return self.ensureType(Mapped);
            }
            if (comptime compactOptionalPayload(T)) |Payload| {
                return self.ensureType(Payload);
            }
            const info = @typeInfo(T);
            switch (info) {
                .void, .bool, .int, .float => {},
                .optional => |opt| try self.ensureType(opt.child),
                .pointer => |ptr| {
                    if (ptr.size != .slice) @compileError("structural_observe: unsupported non-slice pointer type " ++ @typeName(T));
                    if (ptr.child != u8) try self.ensureType(ptr.child);
                },
                .array => |arr| {
                    if (arr.child != u8) try self.ensureType(arr.child);
                },
                .@"enum" => {
                    if (comptime !isNamedSchemaType(Ctx, T)) return;
                    const name = @typeName(T);
                    if (self.seen.contains(name)) return;
                    try self.seen.put(self.allocator, name, {});
                    try self.out.appendSlice(self.allocator, "    (type ");
                    try writeQuotedString(self.allocator, self.out, name);
                    try self.out.append(self.allocator, ' ');
                    try self.writeInlineEnum(T);
                    try self.out.appendSlice(self.allocator, ")\n");
                },
                .@"struct" => |s| {
                    if (comptime !isNamedSchemaType(Ctx, T)) {
                        inline for (s.field_names, s.field_types, 0..) |_, FieldT, idx| {
                            if (!s.field_attrs[idx].@"comptime") try self.ensureType(FieldT);
                        }
                        return;
                    }
                    const name = @typeName(T);
                    if (self.seen.contains(name)) return;
                    try self.seen.put(self.allocator, name, {});
                    inline for (s.field_names, s.field_types, 0..) |_, FieldT, idx| {
                        if (!s.field_attrs[idx].@"comptime") {
                            try self.ensureType(FieldT);
                        }
                    }
                    try self.out.appendSlice(self.allocator, "    (type ");
                    try writeQuotedString(self.allocator, self.out, name);
                    try self.out.append(self.allocator, ' ');
                    try self.writeInlineStruct(T);
                    try self.out.appendSlice(self.allocator, ")\n");
                },
                .@"union" => |u| {
                    if (u.tag_type == null) @compileError("structural_observe: untagged union not supported: " ++ @typeName(T));
                    if (comptime !isNamedSchemaType(Ctx, T)) {
                        inline for (u.field_types) |FieldT| try self.ensureType(FieldT);
                        return;
                    }
                    const name = @typeName(T);
                    if (self.seen.contains(name)) return;
                    try self.seen.put(self.allocator, name, {});
                    inline for (u.field_types) |FieldT| {
                        try self.ensureType(FieldT);
                    }
                    try self.out.appendSlice(self.allocator, "    (type ");
                    try writeQuotedString(self.allocator, self.out, name);
                    try self.out.append(self.allocator, ' ');
                    try self.writeInlineUnion(T);
                    try self.out.appendSlice(self.allocator, ")\n");
                },
                .type, .noreturn, .comptime_float, .comptime_int, .undefined, .null, .error_union, .error_set, .@"fn", .@"opaque", .frame, .@"anyframe", .vector, .enum_literal, .spirv => @compileError("structural_observe: unsupported type " ++ @typeName(T)),
            }
        }

        fn writeIntName(self: *Self, comptime IntT: type) Allocator.Error!void {
            const i = @typeInfo(IntT).int;
            const prefix: u8 = if (i.signedness == .signed) 'i' else 'u';
            try self.out.print(self.allocator, "{c}{d}", .{ prefix, i.bits });
        }

        fn writeInlineEnum(self: *Self, comptime T: type) Allocator.Error!void {
            const e = @typeInfo(T).@"enum";
            if (e.mode == .exhaustive) {
                try self.out.appendSlice(self.allocator, "(enum");
                inline for (e.field_names) |tag_name| {
                    try self.out.append(self.allocator, ' ');
                    try writeQuotedString(self.allocator, self.out, tag_name);
                }
                try self.out.append(self.allocator, ')');
            } else {
                try self.out.appendSlice(self.allocator, "(id ");
                try self.writeIntName(e.tag_type);
                try self.out.append(self.allocator, ')');
            }
        }

        fn writeInlineStruct(self: *Self, comptime T: type) Allocator.Error!void {
            const s = @typeInfo(T).@"struct";
            try self.out.appendSlice(self.allocator, "(struct");
            inline for (s.field_names, s.field_types, 0..) |field_name, FieldT, idx| {
                if (!s.field_attrs[idx].@"comptime") {
                    try self.out.appendSlice(self.allocator, " (field ");
                    try writeQuotedString(self.allocator, self.out, field_name);
                    try self.out.append(self.allocator, ' ');
                    try self.writeTypeRef(FieldT);
                    try self.out.append(self.allocator, ')');
                }
            }
            try self.out.append(self.allocator, ')');
        }

        fn writeInlineUnion(self: *Self, comptime T: type) Allocator.Error!void {
            const u = @typeInfo(T).@"union";
            try self.out.appendSlice(self.allocator, "(union");
            inline for (u.field_names, u.field_types) |case_name, FieldT| {
                try self.out.appendSlice(self.allocator, " (case ");
                try writeQuotedString(self.allocator, self.out, case_name);
                try self.out.append(self.allocator, ' ');
                try self.writeTypeRef(FieldT);
                try self.out.append(self.allocator, ')');
            }
            try self.out.append(self.allocator, ')');
        }

        fn writeTypeRef(self: *Self, comptime T: type) Allocator.Error!void {
            if (comptime T == Str) return self.out.appendSlice(self.allocator, "str");
            if (comptime T == Bytes) return self.out.appendSlice(self.allocator, "bytes");
            if (comptime preEncodedPayload(T)) |Payload| {
                return self.writeTypeRef(Payload);
            }
            if (comptime mappedType(Ctx, T)) |Mapped| {
                return self.writeTypeRef(Mapped);
            }
            if (comptime compactOptionalPayload(T)) |Payload| {
                try self.out.appendSlice(self.allocator, "(opt ");
                try self.writeTypeRef(Payload);
                return self.out.append(self.allocator, ')');
            }
            if (comptime isNamedSchemaType(Ctx, T)) {
                try self.out.appendSlice(self.allocator, "(ref ");
                try writeQuotedString(self.allocator, self.out, @typeName(T));
                return self.out.append(self.allocator, ')');
            }
            const info = @typeInfo(T);
            switch (info) {
                .void => try self.out.appendSlice(self.allocator, "void"),
                .bool => try self.out.appendSlice(self.allocator, "bool"),
                .int => try self.writeIntName(T),
                .float => |f| try self.out.print(self.allocator, "f{d}", .{f.bits}),
                .optional => |opt| {
                    try self.out.appendSlice(self.allocator, "(opt ");
                    try self.writeTypeRef(opt.child);
                    try self.out.append(self.allocator, ')');
                },
                .pointer => |ptr| {
                    if (comptime isByteSlice(T)) {
                        try self.out.appendSlice(self.allocator, "bytes");
                    } else {
                        try self.out.appendSlice(self.allocator, "(list ");
                        try self.writeTypeRef(ptr.child);
                        try self.out.append(self.allocator, ')');
                    }
                },
                .array => |arr| {
                    if (comptime isByteArray(T)) {
                        try self.out.print(self.allocator, "(bytes {d})", .{arr.len});
                    } else {
                        try self.out.print(self.allocator, "(array {d} ", .{arr.len});
                        try self.writeTypeRef(arr.child);
                        try self.out.append(self.allocator, ')');
                    }
                },
                .@"enum" => try self.writeInlineEnum(T),
                .@"struct" => try self.writeInlineStruct(T),
                .@"union" => try self.writeInlineUnion(T),
                .type, .noreturn, .comptime_float, .comptime_int, .undefined, .null, .error_union, .error_set, .@"fn", .@"opaque", .frame, .@"anyframe", .vector, .enum_literal, .spirv => @compileError("structural_observe: unsupported ref type " ++ @typeName(T)),
            }
        }
    };
}

/// Value emitter passed to `Context.emitMapped` so stage resolvers can stream
/// borrowed spans or resolved rows without intermediate allocations.
pub fn DataEmitter(comptime Ctx: type) type {
    return struct {
        const Self = @This();

        allocator: Allocator,
        ctx: Ctx,
        out: *std.ArrayList(u8),

        pub fn emitStr(self: *Self, text: []const u8) Allocator.Error!void {
            try writeQuotedString(self.allocator, self.out, text);
        }

        pub fn emitBytes(self: *Self, raw: []const u8) Allocator.Error!void {
            try writeHexBytes(self.allocator, self.out, raw);
        }

        pub fn emitSlice(self: *Self, comptime Elem: type, items: []const Elem) Allocator.Error!void {
            try self.out.append(self.allocator, '(');
            for (items, 0..) |item, idx| {
                if (idx != 0) try self.out.append(self.allocator, ' ');
                try self.emit(Elem, item);
            }
            try self.out.append(self.allocator, ')');
        }

        pub fn emit(self: *Self, comptime T: type, value: T) Allocator.Error!void {
            @setEvalBranchQuota(200_000);
            if (comptime T == Str) return self.emitStr(value.bytes);
            if (comptime T == Bytes) return self.emitBytes(value.bytes);
            if (comptime preEncodedPayload(T) != null) {
                return self.out.appendSlice(self.allocator, value.bytes);
            }
            if (comptime mappedType(Ctx, T) != null) {
                return self.ctx.emitMapped(T, value, self);
            }
            if (comptime compactOptionalPayload(T)) |Payload| {
                return self.emit(?Payload, value.get());
            }

            const info = @typeInfo(T);
            switch (info) {
                .void => try self.out.appendSlice(self.allocator, "()"),
                .bool => try self.out.appendSlice(self.allocator, if (value) "true" else "false"),
                .int => try self.out.print(self.allocator, "{d}", .{value}),
                .float => |f| switch (f.bits) {
                    32 => try self.out.print(self.allocator, "0x{x:0>8}", .{@as(u32, @bitCast(value))}),
                    64 => try self.out.print(self.allocator, "0x{x:0>16}", .{@as(u64, @bitCast(value))}),
                    else => @compileError("structural_observe: unsupported float width " ++ @typeName(T)),
                },
                .optional => |opt| {
                    if (value) |present| {
                        try self.out.appendSlice(self.allocator, "(some ");
                        try self.emit(opt.child, present);
                        try self.out.append(self.allocator, ')');
                    } else {
                        try self.out.appendSlice(self.allocator, "none");
                    }
                },
                .pointer => |ptr| {
                    if (ptr.size != .slice) @compileError("structural_observe: unsupported pointer " ++ @typeName(T));
                    if (comptime isByteSlice(T)) {
                        try self.emitBytes(value);
                    } else {
                        try self.emitSlice(ptr.child, value);
                    }
                },
                .array => |arr| {
                    if (comptime isByteArray(T)) {
                        try self.emitBytes(&value);
                    } else {
                        try self.emitSlice(arr.child, &value);
                    }
                },
                .@"enum" => |e| {
                    if (e.mode == .exhaustive) {
                        try self.out.appendSlice(self.allocator, @tagName(value));
                    } else {
                        try self.out.print(self.allocator, "{d}", .{@backingInt(value)});
                    }
                },
                .@"struct" => |s| {
                    try self.out.append(self.allocator, '(');
                    var first = true;
                    inline for (s.field_names, s.field_types, 0..) |field_name, FieldT, idx| {
                        if (!s.field_attrs[idx].@"comptime") {
                            if (!first) try self.out.append(self.allocator, ' ');
                            first = false;
                            try self.out.append(self.allocator, '(');
                            try self.out.appendSlice(self.allocator, field_name);
                            try self.out.append(self.allocator, ' ');
                            try self.emit(FieldT, @field(value, field_name));
                            try self.out.append(self.allocator, ')');
                        }
                    }
                    try self.out.append(self.allocator, ')');
                },
                .@"union" => |u| {
                    const Tag = u.tag_type orelse @compileError("structural_observe: untagged union " ++ @typeName(T));
                    const active = std.meta.activeTag(value);
                    inline for (u.field_names, u.field_types) |case_name, FieldT| {
                        if (active == @field(Tag, case_name)) {
                            try self.out.append(self.allocator, '(');
                            try self.out.appendSlice(self.allocator, case_name);
                            if (FieldT != void) {
                                try self.out.append(self.allocator, ' ');
                                try self.emit(FieldT, @field(value, case_name));
                            }
                            try self.out.append(self.allocator, ')');
                            return;
                        }
                    }
                    unreachable; // the loop compares the active tag with every field of `T`
                },
                .type, .noreturn, .comptime_float, .comptime_int, .undefined, .null, .error_union, .error_set, .@"fn", .@"opaque", .frame, .@"anyframe", .vector, .enum_literal, .spirv => @compileError("structural_observe: unsupported value type " ++ @typeName(T)),
            }
        }
    };
}

fn writeQuotedString(allocator: Allocator, out: *std.ArrayList(u8), bytes: []const u8) Allocator.Error!void {
    try out.append(allocator, '"');
    for (bytes) |b| switch (b) {
        '"' => try out.appendSlice(allocator, "\\\""),
        '\\' => try out.appendSlice(allocator, "\\\\"),
        '\n' => try out.appendSlice(allocator, "\\n"),
        '\r' => try out.appendSlice(allocator, "\\r"),
        '\t' => try out.appendSlice(allocator, "\\t"),
        0x20...0x21, 0x23...0x5b, 0x5d...0x7e => try out.append(allocator, b),
        else => try out.print(allocator, "\\x{x:0>2}", .{b}),
    };
    try out.append(allocator, '"');
}

fn writeHexBytes(allocator: Allocator, out: *std.ArrayList(u8), raw: []const u8) Allocator.Error!void {
    try out.appendSlice(allocator, "#x\"");
    const hex = "0123456789abcdef";
    for (raw) |b| {
        try out.append(allocator, hex[b >> 4]);
        try out.append(allocator, hex[b & 0x0f]);
    }
    try out.append(allocator, '"');
}

test "structural_observe emits schema, hash, and data for structs, unions, optionals, and compact optionals" {
    const NodeId = enum(u32) { _ };
    const OptNodeId = collections.OptionalId(NodeId);
    const Mode = enum(u8) { fast, safe };
    const Expr = union(enum) {
        empty: void,
        lit: i64,
        call: struct {
            callee: NodeId,
            mode: Mode,
            next: OptNodeId,
            label: Str,
            digest: [4]u8,
        },
    };

    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(std.testing.allocator);

    const sample: Expr = .{
        .call = .{
            .callee = @fromBackingInt(7),
            .mode = .safe,
            .next = OptNodeId.some(@fromBackingInt(9)),
            .label = .{ .bytes = "hello \"world\"\n" },
            .digest = .{ 0xde, 0xad, 0xbe, 0xef },
        },
    };
    try emitFrame(std.testing.allocator, "test.expr", PlainContext{}, Expr, sample, &out);

    const text = out.items;
    try std.testing.expect(std.mem.find(u8, text, "(roc-observe 1\n  (point \"test.expr\")") != null);
    try std.testing.expect(std.mem.find(u8, text, "__struct_") == null);
    try std.testing.expect(std.mem.find(u8, text, "(id u32)") != null);
    try std.testing.expect(std.mem.find(u8, text, "(enum \"fast\" \"safe\")") != null);
    try std.testing.expect(std.mem.find(u8, text, "(field \"next\" (opt (ref ") != null);
    try std.testing.expect(std.mem.find(u8, text, "(data (call ((callee 7) (mode safe) (next (some 9)) (label \"hello \\\"world\\\"\\n\") (digest #x\"deadbeef\"))))") != null);
}

test "structural_observe Stream emits each schema once per unique hash" {
    const Item = struct { x: u32, ok: bool };
    var stream: Stream = .{ .allocator = std.testing.allocator };
    defer stream.deinit();

    try stream.emit("stage.a", PlainContext{}, Item, .{ .x = 1, .ok = true });
    try stream.emit("stage.b", PlainContext{}, Item, .{ .x = 2, .ok = false });

    try std.testing.expectEqual(@as(usize, 1), std.mem.count(u8, stream.out.items, "(roc-schema 1"));
    try std.testing.expectEqual(@as(usize, 2), std.mem.count(u8, stream.out.items, "(roc-obs 1"));
}

test "ObserveSpec parses optional point filter and matches exact and prefix patterns" {
    const all = ObserveSpec.parse("/tmp/all.obs");
    try std.testing.expect(all.filter == null);
    try std.testing.expectEqualStrings("/tmp/all.obs", all.path);
    try std.testing.expect(all.matches("lir.final"));
    try std.testing.expect(all.matches("lifted.after_lift"));

    const filtered = ObserveSpec.parse("lir.final,lifted.*@/tmp/sub.obs");
    try std.testing.expectEqualStrings("/tmp/sub.obs", filtered.path);
    try std.testing.expect(filtered.matches("lir.final"));
    try std.testing.expect(filtered.matches("lifted.after_lift"));
    try std.testing.expect(filtered.matches("lifted.after_spec_constr"));
    try std.testing.expect(!filtered.matches("lir.pass"));
    try std.testing.expect(!filtered.matches("range.round"));
}

test "PreEncoded preserves schema identity while freezing pre-mutation snapshots" {
    const allocator = std.testing.allocator;
    const Direct = struct { before: []const u32, after: []const u32 };
    const Frozen = struct { before: PreEncoded([]const u32), after: PreEncoded([]const u32) };

    var before_buf: std.ArrayList(u8) = .empty;
    defer before_buf.deinit(allocator);
    var after_buf: std.ArrayList(u8) = .empty;
    defer after_buf.deinit(allocator);
    var values = [_]u32{ 1, 2, 3 };
    const before = try preEncode(allocator, PlainContext{}, []const u32, &values, &before_buf);
    values[1] = 99;
    const after = try preEncode(allocator, PlainContext{}, []const u32, &values, &after_buf);

    var direct_schema: std.ArrayList(u8) = .empty;
    defer direct_schema.deinit(allocator);
    try writeSchemaDefs(allocator, PlainContext, Direct, &direct_schema);

    var frozen_schema: std.ArrayList(u8) = .empty;
    defer frozen_schema.deinit(allocator);
    try writeSchemaDefs(allocator, PlainContext, Frozen, &frozen_schema);

    try std.testing.expect(std.mem.find(u8, frozen_schema.items, "PreEncoded(") == null);
    try std.testing.expect(std.mem.find(u8, frozen_schema.items, "(field \"before\" (list u32))") != null);
    try std.testing.expect(std.mem.find(u8, direct_schema.items, "(field \"before\" (list u32))") != null);

    var frame: std.ArrayList(u8) = .empty;
    defer frame.deinit(allocator);
    try emitFrame(allocator, "test.freeze", PlainContext{}, Frozen, .{ .before = before, .after = after }, &frame);
    try std.testing.expect(std.mem.find(u8, frame.items, "(before (1 2 3))") != null);
    try std.testing.expect(std.mem.find(u8, frame.items, "(after (1 99 3))") != null);
}

test "structural_observe context maps storage spans inline and detects schema evolution via schema-hash" {
    const ElemId = enum(u32) { _ };
    const ElemSpan = extern struct { start: u32, len: u32 };
    const RowV1 = struct { items: ElemSpan };
    const RowV2 = struct { items: ElemSpan, flag: bool };

    const Ctx = struct {
        backing: []const ElemId,

        pub fn MappedType(comptime T: type) ?type {
            if (T == ElemSpan) return []const ElemId;
            return null;
        }

        pub fn emitMapped(self: *const @This(), comptime T: type, value: T, emitter: anytype) Allocator.Error!void {
            if (T == ElemSpan) {
                return emitter.emitSlice(ElemId, self.backing[value.start..][0..value.len]);
            }
            @compileError("unexpected mapped type");
        }
    };

    const backing = [_]ElemId{ @fromBackingInt(10), @fromBackingInt(20), @fromBackingInt(30) };
    const ctx: Ctx = .{ .backing = &backing };

    var out1: std.ArrayList(u8) = .empty;
    defer out1.deinit(std.testing.allocator);
    try emitFrame(std.testing.allocator, "row", &ctx, RowV1, .{ .items = .{ .start = 1, .len = 2 } }, &out1);

    var out2: std.ArrayList(u8) = .empty;
    defer out2.deinit(std.testing.allocator);
    try emitFrame(std.testing.allocator, "row", &ctx, RowV2, .{ .items = .{ .start = 1, .len = 2 }, .flag = true }, &out2);

    try std.testing.expect(std.mem.find(u8, out1.items, "(data ((items (20 30))))") != null);
    try std.testing.expect(std.mem.find(u8, out2.items, "(data ((items (20 30)) (flag true)))") != null);

    // Schema hash changes automatically when a field is added with zero observer edits.
    const h1_start = std.mem.find(u8, out1.items, "(schema-hash \"").?;
    const h2_start = std.mem.find(u8, out2.items, "(schema-hash \"").?;
    try std.testing.expect(!std.mem.eql(u8, out1.items[h1_start .. h1_start + 78], out2.items[h2_start .. h2_start + 78]));
}

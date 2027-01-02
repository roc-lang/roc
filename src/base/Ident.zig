//! Any text in a Roc source file that has significant content.
//!
//! During tokenization, all variable names, record field names, type names, etc. are interned
//! into a deduplicated collection, the [Ident.Store]. On interning, each Ident gets a unique ID
//! that represents that string, which can be used to look up the string value in the [Ident.Store]
//! in constant time. Storing IDs in each IR instead of strings also uses less memory in the IRs.

const std = @import("std");
const invariant = @import("invariant.zig").invariant;
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");

const collections = @import("collections");

const SmallStringInterner = @import("SmallStringInterner.zig");

const CompactWriter = collections.CompactWriter;

const Ident = @This();
const TextRankCache = @import("TextRankCache.zig");

/// Whether to enable debug store tracking. This adds a Debug-only check that
/// verifies Idx values are only looked up in the store that created them.
const enable_store_tracking = builtin.mode == .debug;

/// Method name for addition - used by + operator desugaring
pub const PLUS_METHOD_NAME = "plus";
/// Method name for negation - used by unary - operator desugaring
pub const NEGATE_METHOD_NAME = "negate";
/// Method name for equality - used by == desugaring and structural equality
pub const IS_EQ_METHOD_NAME = "is_eq";
/// Method name for hashing - used by structural hashing
pub const TO_HASH_METHOD_NAME = "to_hash";
/// Method name a type provides to parse itself from an encoding
pub const PARSER_FOR_METHOD_NAME = "parser_for";
/// Method name a type provides to encode itself into an encoding
pub const ENCODER_FOR_METHOD_NAME = "encoder_for";
/// Method name a type provides to be built from a number literal
pub const FROM_NUMERAL_METHOD_NAME = "from_numeral";
/// Method name a type provides to be built from a quoted literal
pub const FROM_QUOTE_METHOD_NAME = "from_quote";

/// The words reserved everywhere in a Roc file, none of which can be a name.
/// The tokenizer's keyword table covers exactly these.
pub const reserved_words = [_][]const u8{
    "and",   "as",   "break", "continue", "crash", "dbg",   "else", "expect", "expect!", "exposing",
    "for",   "for!", "if",    "import",   "in",    "match", "or",   "return", "var",     "where",
    "while",
};

/// Whether identifier text is a word the language reserves.
pub fn isReservedWord(text: []const u8) bool {
    for (reserved_words) |word| {
        if (textEql(word, text)) return true;
    }
    return false;
}

/// Compare two identifier texts exactly.
pub fn textEql(a: []const u8, b: []const u8) bool {
    return std.mem.eql(u8, a, b);
}

/// Order two identifier texts by ascending byte value. This is the canonical
/// order of record fields and tags: rows are sorted and merged by it, and tag
/// discriminants number the tags of a union in it.
pub fn textOrder(a: []const u8, b: []const u8) std.math.Order {
    return std.mem.order(u8, a, b);
}

/// Whether `a` comes before `b` in `textOrder`.
pub fn textLessThan(a: []const u8, b: []const u8) bool {
    return textOrder(a, b) == .lt;
}

/// Check whether identifier text starts with a fixed prefix.
pub fn textStartsWith(text: []const u8, prefix: []const u8) bool {
    return std.mem.startsWith(u8, text, prefix);
}

/// Check whether identifier text ends with a fixed suffix.
pub fn textEndsWith(text: []const u8, suffix: []const u8) bool {
    return std.mem.endsWith(u8, text, suffix);
}

/// The original text of the identifier.
raw_text: []const u8,

/// Attributes of the identifier such as if it is effectful or ignored.
attributes: Attributes,

/// Create a new identifier from a string.
pub fn for_text(text: []const u8) Ident {
    return Ident{
        .raw_text = text,
        .attributes = Attributes.fromString(text),
    };
}

/// Errors that can occur when creating an identifier from text.
pub const Error = error{
    /// The identifier text is empty.
    EmptyText,
    /// The identifier text contains null bytes.
    ContainsNullByte,
    /// The identifier text contains control characters that could cause issues.
    ContainsControlCharacters,
};

/// Create a new identifier from a byte slice with validation.
/// Returns an error if the bytes are malformed or the Ident is invalid.
pub fn from_bytes(bytes: []const u8) Error!Ident {
    // Validate the bytes
    if (bytes.len == 0) {
        return Error.EmptyText;
    }

    // Check for null bytes (causes crashes in string interner)
    if (std.mem.findScalar(u8, bytes, 0) != null) {
        return Error.ContainsNullByte;
    }

    // Check for other problematic control characters including space, tab, newline, and carriage return
    for (bytes) |byte| {
        if (byte < 32 or byte == ' ' or byte == '\t' or byte == '\n' or byte == '\r') {
            return Error.ContainsControlCharacters;
        }
    }

    return Ident{
        .raw_text = bytes,
        .attributes = Attributes.fromString(bytes),
    };
}

/// The index from the store, with the attributes packed into unused bytes.
///
/// With 29-bits for the ID we can store up to 536,870,912 identifiers.
pub const Idx = packed struct(u32) {
    attributes: Attributes,
    idx: u29,

    /// No identifier: the all-zero word. The interner reserves serial index
    /// zero, so no interned identifier has it.
    pub const NONE: Idx = .{ .attributes = .{ .effectful = false, .ignored = false }, .idx = 0 };

    pub fn eql(self: Idx, other: Idx) bool {
        if (comptime builtin.mode == .debug) {
            if (self.idx == other.idx) {
                std.debug.assert(@as(u3, @bitCast(self.attributes)) == @as(u3, @bitCast(other.attributes)));
            }
        }
        return @as(u32, @bitCast(self)) == @as(u32, @bitCast(other));
    }

    pub fn isNone(self: Idx) bool {
        return self.eql(NONE);
    }

    /// Direct-column index for this identifier: its bits, attributes included,
    /// so that `fromDenseIndex` restores it exactly.
    pub fn denseIndex(self: Idx) u32 {
        return @bitCast(self);
    }

    /// The identifier whose `denseIndex` is `dense_index`.
    pub fn fromDenseIndex(dense_index: usize) Idx {
        return @bitCast(@as(u32, @intCast(dense_index)));
    }

    /// Custom formatter for std.fmt - allows printing with `{}`
    pub fn format(
        self: Idx,
        comptime _: []const u8,
        _: std.fmt.FormatOptions,
        writer: anytype,
    ) Allocator.Error!void {
        // Extract from packed struct to avoid formatting issues
        const idx_val: u32 = @intCast(self.idx);
        try writer.print("Ident({?})", .{idx_val});
    }
};

/// Identifier attributes packed into an identifier index.
pub const Attributes = packed struct(u3) {
    effectful: bool,
    ignored: bool,
    /// Reserved to preserve the serialized identifier layout.
    reserved: bool = false,

    pub fn fromString(text: []const u8) Attributes {
        return .{
            .effectful = std.mem.endsWith(u8, text, "!"),
            .ignored = std.mem.startsWith(u8, text, "_"),
            .reserved = false,
        };
    }
};

/// An interner for identifier names.
pub const Store = struct {
    interner: SmallStringInterner,
    next_unique_name: u32 = 0,
    /// Owned transient scratch, omitted from both serialized representations.
    /// Frozen views can own this scratch separately from their backing bytes.
    text_rank: ?*TextRankCache = null,

    /// Debug-only: verify `idx` was produced by this store. An Idx is a serial
    /// index into this store's interner, so an Idx from a larger store can point
    /// past this interner's entries and is caught by the bounds check.
    fn verifyIdx(self: *const Store, idx: Idx) void {
        if (enable_store_tracking) {
            if (!self.interner.isInBounds(@fromBackingInt(@as(u32, idx.idx)))) {
                invariant(
                    "Ident.Idx lookup in wrong store: index {d} is not a valid " ++
                        "entry in this interner. It was created by a different store.",
                    .{idx.idx},
                );
            }
        }
    }

    /// Serialized representation of an Ident.Store
    /// Uses extern struct to guarantee consistent field layout across optimization levels.
    pub const Serialized = extern struct {
        interner: SmallStringInterner.Serialized,
        next_unique_name: u32,

        /// Serialize a Store into this Serialized struct, appending data to the writer
        pub fn serialize(
            self: *Serialized,
            store: *const Store,
            allocator: std.mem.Allocator,
            writer: *CompactWriter,
        ) std.mem.Allocator.Error!void {
            try self.interner.serialize(&store.interner, allocator, writer);
            self.next_unique_name = store.next_unique_name;
        }

        /// Deserialize into a Store value (no in-place modification of cache buffer).
        /// The base parameter is the base address of the serialized buffer in memory.
        pub fn deserializeInto(self: *const Serialized, base: usize) Store {
            return Store{
                .interner = self.interner.deserializeInto(base),
                .next_unique_name = self.next_unique_name,
            };
            // Note: We don't register deserialized stores for debug tracking.
            // This is fine because the debug tracking is meant to catch bugs during fresh compilation.
        }
    };

    /// Initialize the memory for an `Ident.Store` with a specific capacity.
    pub fn initCapacity(gpa: std.mem.Allocator, capacity: usize) std.mem.Allocator.Error!Store {
        const text_rank = try TextRankCache.create(gpa);
        errdefer text_rank.destroy();
        return .{
            .interner = try SmallStringInterner.initCapacity(gpa, capacity),
            .text_rank = text_rank,
        };
    }

    /// Deinitialize the memory for an `Ident.Store`.
    pub fn deinit(self: *Store, gpa: std.mem.Allocator) void {
        self.deinitTextRanks();
        self.interner.deinit(gpa);
    }

    /// Clone this store into fresh owned memory.
    pub fn clone(self: *const Store, gpa: std.mem.Allocator) std.mem.Allocator.Error!Store {
        const text_rank = try TextRankCache.create(gpa);
        errdefer text_rank.destroy();
        var interner = try self.interner.clone(gpa);
        errdefer interner.deinit(gpa);
        return .{
            .text_rank = text_rank,
            .interner = interner,
            .next_unique_name = self.next_unique_name,
        };
    }

    /// Insert a new identifier into the store.
    pub fn insert(self: *Store, gpa: std.mem.Allocator, ident: Ident) std.mem.Allocator.Error!Idx {
        const idx = try self.interner.insert(gpa, ident.raw_text);
        // The 29-bit id space is the store's capacity.
        const narrow = std.math.cast(u29, @backingInt(idx)) orelse return error.OutOfMemory;

        const result = Idx{
            .attributes = ident.attributes,
            .idx = narrow,
        };

        return result;
    }

    /// Give an owned view of frozen names reusable rank scratch without copying
    /// or modifying its backing bytes. The ranks themselves are still lazy.
    pub fn enableTextRanks(self: *Store, gpa: Allocator) Allocator.Error!void {
        if (self.text_rank == null) self.text_rank = try TextRankCache.create(gpa);
    }

    /// Release transient ranks independently of buffer-owned identifier bytes.
    pub fn deinitTextRanks(self: *Store) void {
        if (self.text_rank) |cache| cache.destroy();
        self.text_rank = null;
    }

    /// Look up an identifier in the store without inserting.
    /// Returns the index if found, null if not found.
    /// Unlike insert, this never modifies the store (no resize, no insertion).
    /// Useful for deserialized stores that cannot be grown.
    pub fn lookup(self: *const Store, ident: Ident) ?Idx {
        const idx = self.interner.lookup(ident.raw_text) orelse return null;

        return Idx{
            .attributes = ident.attributes,
            .idx = @as(u29, @intCast(@backingInt(idx))),
        };
    }

    /// Generate a new identifier that is unique within this module.
    ///
    /// We keep a counter per `Ident.Store` that gets incremented each
    /// time this method is called. The new ident is named based on said
    /// counter, which cannot overlap with user-defined idents since those
    /// cannot start with a digit.
    pub fn genUnique(self: *Store, gpa: std.mem.Allocator) std.mem.Allocator.Error!Idx {
        var id = self.next_unique_name;
        self.next_unique_name += 1;

        // Manually render the text into a buffer to avoid allocating
        // a string, as the string interner will copy the text anyway.

        var digit_index: u8 = 9;
        // The max u32 value is 4294967295 which is 10 digits
        var str_buffer = [_]u8{ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 };
        // Special case for 0
        if (id == 0) {
            str_buffer[digit_index] = '0';
            digit_index -= 1;
        } else {
            while (id > 0) {
                const digit = id % 10;
                str_buffer[digit_index] = @as(u8, @intCast(digit)) + '0';

                id = (id - digit) / 10;
                digit_index -= 1;
            }
        }

        const name = str_buffer[digit_index + 1 ..];

        const idx = try self.interner.insert(gpa, name);
        const narrow = std.math.cast(u29, @backingInt(idx)) orelse return error.OutOfMemory;

        const attributes = Attributes{
            .effectful = false,
            .ignored = false,
            .reserved = false,
        };

        const result = Idx{
            .attributes = attributes,
            .idx = narrow,
        };

        return result;
    }

    /// Get the text for an identifier.
    pub fn getText(self: *const Store, idx: Idx) []u8 {
        self.verifyIdx(idx);
        return self.interner.getText(@fromBackingInt(@intCast(@as(u32, idx.idx))));
    }

    /// Compare the texts behind two identifiers from this store.
    pub fn idxTextEql(self: *const Store, a: Idx, b: Idx) bool {
        self.verifyIdx(a);
        self.verifyIdx(b);
        return a.idx == b.idx;
    }

    /// Compare the texts behind two identifiers from this store.
    pub fn idxTextLessThan(self: *const Store, a: Idx, b: Idx) bool {
        self.verifyIdx(a);
        self.verifyIdx(b);
        if (self.text_rank) |cache| {
            if (cache.leading(self.rankLimit())) |ranks| {
                // An identifier added after the ranks were prepared has none.
                if (@max(a.idx, b.idx) < ranks.len) return ranks[a.idx] < ranks[b.idx];
            }
        }
        return textLessThan(self.getText(a), self.getText(b));
    }

    /// The text order of the identifiers below the returned length, which is at
    /// least half of them: `a` sorts before `b` when `ranks[a.idx]` is less
    /// than `ranks[b.idx]`. An identifier at or past that length was added
    /// after the ranks were prepared and must be compared by text. Adding it
    /// left the earlier ranks usable, because it cannot change which of two
    /// earlier identifiers comes first (see `TextRankCache.leading`).
    ///
    /// Ranks are prepared again only once the store has doubled since, so a
    /// store that grows between requests is ranked in time proportional to its
    /// size. Views without owned scratch borrow the caller's cache; serialized
    /// bytes are never mutated.
    pub fn leadingTextRanks(self: *const Store, scratch: *TextRankCache) Allocator.Error![]const u32 {
        const Context = struct {
            store: *const Store,
            pub fn text(ctx: @This(), index: u32) []const u8 {
                return ctx.store.interner.getText(@fromBackingInt(@intCast(index)));
            }
            pub fn next(_: @This(), index: u32, _: []const u8) u32 {
                return index + 1;
            }
        };
        const cache = self.text_rank orelse scratch;
        if (cache.leading(self.rankLimit())) |ranks| return ranks;
        return cache.ensure(1, self.rankLimit(), self.interner.entry_count, Context{ .store = self });
    }

    /// One past the largest identifier index: ranks are indexed by `Idx.idx`,
    /// and serial indices start at 1.
    fn rankLimit(self: *const Store) usize {
        return @as(usize, self.interner.entry_count) + 1;
    }

    /// Check if an identifier text already exists in the store.
    pub fn contains(self: *const Store, text: []const u8) bool {
        return self.interner.contains(text);
    }

    /// Find an identifier by its string, returning its index if it exists.
    /// This is different from insert in that it's guaranteed not to modify the store.
    pub fn findByString(self: *const Store, text: []const u8) ?Idx {
        // Look up in the interner without inserting
        const result = self.interner.findStringOrSlot(text);
        const interner_idx = result.idx orelse return null;

        // Create an Idx with inferred attributes from the text
        return Idx{
            .attributes = Attributes.fromString(text),
            .idx = @as(u29, @intCast(@backingInt(interner_idx))),
        };
    }

    /// Return the already-interned Builtin module identifier.
    pub fn builtinModuleIdent(self: *const Store) Idx {
        return self.findByString("Builtin") orelse unreachable; // ModuleEnv.init interns "Builtin" through CommonIdents.insert
    }

    /// Return the already-interned Builtin.Num.Dec type identifier.
    pub fn builtinDecTypeIdent(self: *const Store) Idx {
        return self.findByString("Builtin.Num.Dec") orelse unreachable; // ModuleEnv.init interns the Dec qualified name through CommonIdents.insert
    }

    /// Return the already-interned Builtin.Str type identifier.
    pub fn builtinStrTypeIdent(self: *const Store) Idx {
        return self.findByString("Builtin.Str") orelse unreachable; // ModuleEnv.init interns the Str qualified name through CommonIdents.insert
    }
};

test "from_bytes validates empty text" {
    const result = Ident.from_bytes("");
    try std.testing.expectError(Ident.Error.EmptyText, result);
}

test "from_bytes validates null bytes" {
    const text_with_null = "hello\x00world";
    const result = Ident.from_bytes(text_with_null);
    try std.testing.expectError(Ident.Error.ContainsNullByte, result);
}

test "from_bytes validates control characters" {
    const text_with_control = "hello\x01world";
    const result = Ident.from_bytes(text_with_control);
    try std.testing.expectError(Ident.Error.ContainsControlCharacters, result);
}

test "from_bytes disallows common whitespace" {
    const text_with_space = "hello world";
    const result = Ident.from_bytes(text_with_space);
    try std.testing.expect(result == Ident.Error.ContainsControlCharacters);

    const text_with_tab = "hello\tworld";
    const result2 = Ident.from_bytes(text_with_tab);
    try std.testing.expect(result2 == Ident.Error.ContainsControlCharacters);
}

test "from_bytes creates valid identifier" {
    const result = try Ident.from_bytes("valid_name!");
    try std.testing.expectEqualStrings("valid_name!", result.raw_text);
    try std.testing.expect(result.attributes.effectful == true);
    try std.testing.expect(result.attributes.ignored == false);
    try std.testing.expect(result.attributes.reserved == false);
}

test "from_bytes creates ignored identifier" {
    const result = try Ident.from_bytes("_ignored");
    try std.testing.expectEqualStrings("_ignored", result.raw_text);
    try std.testing.expect(result.attributes.effectful == false);
    try std.testing.expect(result.attributes.ignored == true);
    try std.testing.expect(result.attributes.reserved == false);
}

test "from_bytes preserves dollar-prefixed identifier text" {
    const result = try Ident.from_bytes("$reusable");
    try std.testing.expectEqualStrings("$reusable", result.raw_text);
    try std.testing.expect(result.attributes.effectful == false);
    try std.testing.expect(result.attributes.ignored == false);
    try std.testing.expect(result.attributes.reserved == false);
}

test "Ident.Store empty CompactWriter roundtrip" {
    const gpa = std.testing.allocator;

    // Create an empty Store
    var original = try Ident.Store.initCapacity(gpa, 0);
    defer original.deinit(gpa);

    // Create a temp file
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    const io = std.testing.io;
    const file = try tmp_dir.dir.createFile(io, "test_empty_store.dat", .{ .read = true });
    defer file.close(io);

    // Serialize using CompactWriter with arena allocator
    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_allocator = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_allocator);

    const serialized = try writer.appendAlloc(arena_allocator, Ident.Store.Serialized);
    try serialized.serialize(&original, arena_allocator, &writer);

    // Write to file
    try writer.writeGather(file, io);

    // Read back
    const file_size = writer.total_bytes;

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", file_size);
    defer gpa.free(buffer);

    _ = try file.readPositionalAll(io, buffer, 0);
    const bytes_read = file_size;
    try std.testing.expectEqual(writer.total_bytes, bytes_read);

    // Deserialize
    // The Store struct should be at the beginning (it was appended first)
    const deserialized_serialized: *const Ident.Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var deserialized_value = deserialized_serialized.deserializeInto(@intFromPtr(buffer.ptr));
    const deserialized = &deserialized_value;

    // Verify empty - no text, and the interner's `ends` holds only the leading 0
    try std.testing.expectEqual(@as(usize, 0), deserialized.interner.bytes.len());
    try std.testing.expectEqual(@as(usize, 1), deserialized.interner.ends.len());
    try std.testing.expectEqual(@as(u32, 0), deserialized.interner.entry_count);
    try std.testing.expectEqual(@as(u32, 0), deserialized.next_unique_name);
}

test "Ident.Store basic CompactWriter roundtrip" {
    const gpa = std.testing.allocator;

    // Create original store and add some identifiers
    var original = try Ident.Store.initCapacity(gpa, 16);
    defer original.deinit(gpa);

    const ident1 = Ident.for_text("hello");
    const ident2 = Ident.for_text("world!");
    const ident3 = Ident.for_text("_ignored");

    const idx1 = try original.insert(gpa, ident1);
    const idx2 = try original.insert(gpa, ident2);
    const idx3 = try original.insert(gpa, ident3);

    // Verify the attributes in the indices
    try std.testing.expect(!idx1.attributes.effectful);
    try std.testing.expect(!idx1.attributes.ignored);
    try std.testing.expect(idx2.attributes.effectful);
    try std.testing.expect(!idx2.attributes.ignored);
    try std.testing.expect(!idx3.attributes.effectful);
    try std.testing.expect(idx3.attributes.ignored);

    // Create a temp file
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    const io = std.testing.io;
    const file = try tmp_dir.dir.createFile(io, "test_basic_store.dat", .{ .read = true });
    defer file.close(io);

    // Serialize using CompactWriter with arena allocator
    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_allocator = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_allocator);

    const serialized = try writer.appendAlloc(arena_allocator, Ident.Store.Serialized);
    try serialized.serialize(&original, arena_allocator, &writer);

    // Write to file
    try writer.writeGather(file, io);

    // Read back
    const file_size = writer.total_bytes;

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", file_size);
    defer gpa.free(buffer);

    _ = try file.readPositionalAll(io, buffer, 0);
    const bytes_read = file_size;
    try std.testing.expectEqual(writer.total_bytes, bytes_read);

    // Deserialize
    // The Store struct should be at the beginning (it was appended first)
    const deserialized_serialized: *const Ident.Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var deserialized_value = deserialized_serialized.deserializeInto(@intFromPtr(buffer.ptr));
    const deserialized = &deserialized_value;

    // Verify the index is valid
    if (!deserialized.interner.isInBounds(@fromBackingInt(@as(u32, idx1.idx)))) {
        return error.InvalidIndex;
    }

    // Verify the identifiers are accessible
    try std.testing.expectEqualStrings("hello", deserialized.getText(idx1));
    try std.testing.expectEqualStrings("world!", deserialized.getText(idx2));
    try std.testing.expectEqualStrings("_ignored", deserialized.getText(idx3));

    // Verify next_unique_name is preserved
    try std.testing.expectEqual(original.next_unique_name, deserialized.next_unique_name);

    // Verify the interner's entry count is preserved
    try std.testing.expectEqual(@as(u32, 3), deserialized.interner.entry_count);
}

test "Ident.Store with genUnique CompactWriter roundtrip" {
    const gpa = std.testing.allocator;

    // Create store and generate unique identifiers
    var original = try Ident.Store.initCapacity(gpa, 10);
    defer original.deinit(gpa);

    // Add some regular identifiers
    const ident1 = Ident.for_text("regular");
    const idx1 = try original.insert(gpa, ident1);

    // Generate unique identifiers
    const unique1 = try original.genUnique(gpa);
    const unique2 = try original.genUnique(gpa);
    const unique3 = try original.genUnique(gpa);

    // Verify unique names are correct
    try std.testing.expectEqualStrings("0", original.getText(unique1));
    try std.testing.expectEqualStrings("1", original.getText(unique2));
    try std.testing.expectEqualStrings("2", original.getText(unique3));

    // Verify next_unique_name was incremented
    try std.testing.expectEqual(@as(u32, 3), original.next_unique_name);

    // Create a temp file
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    const io = std.testing.io;
    const file = try tmp_dir.dir.createFile(io, "test_unique_store.dat", .{ .read = true });
    defer file.close(io);

    // Serialize using arena allocator
    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_allocator = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_allocator);

    const serialized = try writer.appendAlloc(arena_allocator, Ident.Store.Serialized);
    try serialized.serialize(&original, arena_allocator, &writer);

    // Write to file
    try writer.writeGather(file, io);

    // Read back
    const file_size = writer.total_bytes;

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", file_size);
    defer gpa.free(buffer);

    _ = try file.readPositionalAll(io, buffer, 0);
    const bytes_read = file_size;
    try std.testing.expectEqual(writer.total_bytes, bytes_read);

    // Deserialize
    // The Store struct should be at the beginning (it was appended first)
    const deserialized_serialized: *const Ident.Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var deserialized_value = deserialized_serialized.deserializeInto(@intFromPtr(buffer.ptr));
    const deserialized = &deserialized_value;

    // Verify all identifiers

    try std.testing.expectEqualStrings("regular", deserialized.getText(idx1));
    try std.testing.expectEqualStrings("0", deserialized.getText(unique1));
    try std.testing.expectEqualStrings("1", deserialized.getText(unique2));
    try std.testing.expectEqualStrings("2", deserialized.getText(unique3));

    // Verify next_unique_name is preserved
    try std.testing.expectEqual(@as(u32, 3), deserialized.next_unique_name);
}

test "Ident.Store CompactWriter roundtrip" {
    const gpa = std.testing.allocator;

    // Create and populate store
    var original = try Ident.Store.initCapacity(gpa, 5);
    defer original.deinit(gpa);

    const idx1 = try original.insert(gpa, Ident.for_text("test1"));
    const idx2 = try original.insert(gpa, Ident.for_text("test2"));
    try std.testing.expect(@backingInt(@as(SmallStringInterner.Idx, @fromBackingInt(@intCast(@as(u32, idx1.idx))))) <
        @backingInt(@as(SmallStringInterner.Idx, @fromBackingInt(@intCast(@as(u32, idx2.idx))))));

    // Create a temp file
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    const io = std.testing.io;
    const file = try tmp_dir.dir.createFile(io, "test_frozen_store.dat", .{ .read = true });
    defer file.close(io);

    // Serialize using arena allocator
    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_allocator = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_allocator);

    const serialized = try writer.appendAlloc(arena_allocator, Ident.Store.Serialized);
    try serialized.serialize(&original, arena_allocator, &writer);

    // Write to file
    try writer.writeGather(file, io);

    // Read back
    const file_size = writer.total_bytes;

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", file_size);
    defer gpa.free(buffer);

    _ = try file.readPositionalAll(io, buffer, 0);
    const bytes_read = file_size;
    try std.testing.expectEqual(writer.total_bytes, bytes_read);

    // Deserialize
    // The Store struct should be at the beginning (it was appended first)
    const deserialized_serialized: *const Ident.Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var deserialized_value = deserialized_serialized.deserializeInto(@intFromPtr(buffer.ptr));
    const deserialized = &deserialized_value;

    // Verify the identifiers are accessible
    try std.testing.expectEqualStrings("test1", deserialized.getText(idx1));
    try std.testing.expectEqualStrings("test2", deserialized.getText(idx2));

    // Verify the interner's entry count is preserved
    try std.testing.expectEqual(@as(u32, 2), deserialized.interner.entry_count);
}

test "Ident.Store comprehensive CompactWriter roundtrip" {
    const gpa = std.testing.allocator;

    // Create store with various identifiers
    var original = try Ident.Store.initCapacity(gpa, 20);
    defer original.deinit(gpa);

    // Test various identifier types and edge cases
    // Note: SmallStringInterner reserves index 0, so serial indices start at 1
    const test_idents = [_]struct { text: []const u8, expected_idx: u32 }{
        .{ .text = "hello", .expected_idx = 1 },
        .{ .text = "world!", .expected_idx = 2 },
        .{ .text = "_ignored", .expected_idx = 3 },
        .{ .text = "a", .expected_idx = 4 }, // single character
        .{ .text = "very_long_identifier_name_that_might_cause_issues", .expected_idx = 5 },
        .{ .text = "effectful!", .expected_idx = 6 },
        .{ .text = "_", .expected_idx = 7 }, // Just underscore
        .{ .text = "CamelCase", .expected_idx = 8 },
        .{ .text = "snake_case", .expected_idx = 9 },
        .{ .text = "SCREAMING_CASE", .expected_idx = 10 },
        .{ .text = "hello", .expected_idx = 1 }, // duplicate, should reuse
    };

    var indices = std.ArrayList(Ident.Idx).empty;
    defer indices.deinit(gpa);

    for (test_idents) |test_ident| {
        const ident = Ident.for_text(test_ident.text);
        const idx = try original.insert(gpa, ident);
        try indices.append(gpa, idx);
        // Verify the index matches expectation
        try std.testing.expectEqual(test_ident.expected_idx, idx.idx);
    }

    // Add some unique names
    const unique1 = try original.genUnique(gpa);
    const unique2 = try original.genUnique(gpa);

    // Verify the interner's hash map is populated
    try std.testing.expect(original.interner.entry_count > 0);

    // Create a temp file
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    const io = std.testing.io;
    const file = try tmp_dir.dir.createFile(io, "test_comprehensive_store.dat", .{ .read = true });
    defer file.close(io);

    // Serialize using arena allocator
    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_allocator = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_allocator);

    const serialized = try writer.appendAlloc(arena_allocator, Ident.Store.Serialized);
    try serialized.serialize(&original, arena_allocator, &writer);

    // Write to file
    try writer.writeGather(file, io);

    // Read back
    const file_size = writer.total_bytes;

    const buffer = try gpa.alignedAlloc(u8, std.mem.Alignment.@"16", file_size);
    defer gpa.free(buffer);

    _ = try file.readPositionalAll(io, buffer, 0);
    const bytes_read = file_size;
    try std.testing.expectEqual(writer.total_bytes, bytes_read);

    // Deserialize
    // The Store struct should be at the beginning (it was appended first)
    const deserialized_serialized: *const Ident.Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var deserialized_value = deserialized_serialized.deserializeInto(@intFromPtr(buffer.ptr));
    const deserialized = &deserialized_value;

    // Verify all identifiers (skip duplicate at end)
    for (test_idents[0..10], 0..) |test_ident, i| {
        const idx = indices.items[i];
        const text = deserialized.getText(idx);
        try std.testing.expectEqualStrings(test_ident.text, text);
    }

    // Verify unique names
    try std.testing.expectEqualStrings("0", deserialized.getText(unique1));
    try std.testing.expectEqualStrings("1", deserialized.getText(unique2));

    // Verify the interner's entry count is preserved
    // We inserted 10 unique strings + 2 generated unique names = 12 total
    try std.testing.expectEqual(@as(u32, 12), deserialized.interner.entry_count);

    // Verify next_unique_name
    try std.testing.expectEqual(@as(u32, 2), deserialized.next_unique_name);
}

test "identifier text ranks preserve byte order as the store grows" {
    const gpa = std.testing.allocator;
    var store = try Store.initCapacity(gpa, 8);
    defer store.deinit(gpa);
    var scratch = TextRankCache.init(gpa);
    defer scratch.deinit();
    const texts = [_][]const u8{ "ab", "a", "é", "z", "あ", "_a", "a!", "\xff" };
    var ids: [texts.len]Idx = undefined;
    for (texts, &ids) |text, *id| id.* = try store.insert(gpa, Ident.for_text(text));
    const Order = struct {
        fn expectExact(order_store: *const Store, all: []const Idx, ranks: []const u32) error{TestExpectedEqual}!void {
            for (all) |a| for (all) |b| {
                const expected = textLessThan(order_store.getText(a), order_store.getText(b));
                try std.testing.expectEqual(expected, order_store.idxTextLessThan(a, b));
                if (@max(a.idx, b.idx) < ranks.len) try std.testing.expectEqual(expected, ranks[a.idx] < ranks[b.idx]);
            };
        }
    };
    const prepared = try store.leadingTextRanks(&scratch);
    try std.testing.expectEqual(store.rankLimit(), prepared.len);
    try Order.expectExact(&store, &ids, prepared);

    // The first ranks serve the store until it has doubled, and later
    // identifiers are ordered against them by text.
    var all: std.ArrayList(Idx) = .empty;
    defer all.deinit(gpa);
    try all.appendSlice(gpa, &ids);
    const generation = store.text_rank.?.generation.load(.acquire);
    while (store.rankLimit() < 2 * prepared.len) {
        try all.append(gpa, if (all.items.len == ids.len) try store.insert(gpa, Ident.for_text("A")) else try store.genUnique(gpa));
        try Order.expectExact(&store, all.items, try store.leadingTextRanks(&scratch));
        try std.testing.expectEqual(generation, store.text_rank.?.generation.load(.acquire));
    }
    try all.append(gpa, try store.genUnique(gpa));
    const refreshed = try store.leadingTextRanks(&scratch);
    try std.testing.expectEqual(store.rankLimit(), refreshed.len);
    try Order.expectExact(&store, all.items, refreshed);

    var cloned = try store.clone(gpa);
    defer cloned.deinit(gpa);
    try std.testing.expectEqualSlices(u32, refreshed[1..], (try cloned.leadingTextRanks(&scratch))[1..]);
    try std.testing.expect(cloned.text_rank != store.text_rank);
}

test "identifier ranks are transient across serialization" {
    const gpa = std.testing.allocator;
    var store = try Store.initCapacity(gpa, 8);
    defer store.deinit(gpa);
    const a = try store.insert(gpa, Ident.for_text("prefix"));
    const b = try store.insert(gpa, Ident.for_text("pre"));
    var scratch = TextRankCache.init(gpa);
    defer scratch.deinit();
    _ = try store.leadingTextRanks(&scratch);
    var arena = std.heap.ArenaAllocator.init(gpa);
    defer arena.deinit();
    var writer = CompactWriter.init();
    const header = try writer.appendAlloc(arena.allocator(), Store.Serialized);
    try header.serialize(&store, arena.allocator(), &writer);
    const buffer = try gpa.alignedAlloc(u8, .@"16", writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);
    const serialized: *const Store.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded = serialized.deserializeInto(@intFromPtr(buffer.ptr));
    defer loaded.deinitTextRanks();
    try std.testing.expect(loaded.text_rank == null);
    const ranks = try loaded.leadingTextRanks(&scratch);
    try std.testing.expect(ranks[b.idx] < ranks[a.idx]);
    try std.testing.expect(loaded.idxTextLessThan(b, a));
    try std.testing.expect(loaded.text_rank == null);

    // A loaded module can share one lazy rank generation across independent
    // key builders without copying the interner's borrowed columns.
    try loaded.enableTextRanks(gpa);
    const shared = try loaded.leadingTextRanks(&scratch);
    const cache = loaded.text_rank.?;
    try loaded.enableTextRanks(gpa);
    try std.testing.expectEqual(cache, loaded.text_rank.?);
    try std.testing.expectEqual(shared.ptr, (try loaded.leadingTextRanks(&scratch)).ptr);
    try std.testing.expect(shared[b.idx] < shared[a.idx]);
    try std.testing.expectEqual(@as(u32, 0), loaded.interner.bytes.capacity);
}

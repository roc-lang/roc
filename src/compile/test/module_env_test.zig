//! Tests for ModuleEnv serialization and type S-expression rendering.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const collections = @import("collections");
const types = @import("types");

const CIR = can.CIR;
const CompactWriter = collections.CompactWriter;
const Ident = base.Ident;
const ModuleEnv = can.ModuleEnv;
const testing = std.testing;

/// Counts the releases of a loaded entry, which is a heap buffer here.
const CountedRelease = struct {
    var count: usize = 0;

    fn release(bytes: []align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8, allocator: std.mem.Allocator) void {
        count += 1;
        allocator.free(bytes);
    }
};

test "a ModuleEnv loaded in place grows by copying and releases its entry once" {
    const gpa = std.testing.allocator;
    const source = "x = 1\n";

    var original = try ModuleEnv.init(gpa, source);
    defer original.deinit();
    try original.initCIRFields("Loaded");
    const x = try original.insertIdent(Ident.for_text("x"));
    const literal = try original.insertString("literal");
    const first_var = try original.types.fresh();

    var writer = CompactWriter.init();
    defer writer.deinit(gpa);
    const serialized = try writer.appendAlloc(gpa, ModuleEnv.Serialized);
    try serialized.serialize(&original, gpa, &writer);
    const buffer = try gpa.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
    _ = try writer.writeToBuffer(buffer);

    const loaded: *const ModuleEnv.Serialized = @ptrCast(@alignCast(buffer.ptr));
    try loaded.validate(buffer.len);
    var env = loaded.deserializeInPlace(@intFromPtr(buffer.ptr), gpa, source, "Loaded", .writable) catch |err| {
        gpa.free(buffer);
        return err;
    };
    env.loaded_entry = .{ .bytes = buffer, .release = &CountedRelease.release };
    CountedRelease.count = 0;

    // Existing entries come back where they were written.
    try testing.expectEqual(x, try env.insertIdent(Ident.for_text("x")));
    try testing.expectEqual(literal, try env.insertString("literal"));
    try testing.expect(!env.types.isSealed());

    // New entries grow the borrowed lists into owned memory.
    const y = try env.insertIdent(Ident.for_text("y"));
    const another = try env.insertString("another");
    const second_var = try env.types.fresh();
    try testing.expectEqualStrings("y", env.getIdent(y));
    try testing.expectEqualStrings("another", env.getString(another));
    try testing.expect(env.types.resolveVar(second_var).is_root);
    try testing.expect(env.types.resolveVar(first_var).is_root);
    try testing.expectEqual(x, try env.insertIdent(Ident.for_text("x")));

    // `deinit` frees the grown copies, then the entry, exactly once.
    env.deinit();
    try testing.expectEqual(@as(usize, 1), CountedRelease.count);
}

test "ModuleEnv.Serialized roundtrip" {
    const gpa = std.testing.allocator;
    const source = "hello world\ntest line 2\n";

    var original = try ModuleEnv.init(gpa, source);
    defer original.deinit();

    try original.initCIRFields("TestModule");

    const hello_idx = try original.insertIdent(Ident.for_text("hello"));
    const world_idx = try original.insertIdent(Ident.for_text("world"));
    try original.setDiagnosticHostedReturn(@fromBackingInt(@intCast(42)), hello_idx);
    _ = try original.insertString("test string");

    try original.addExposedById(hello_idx);
    try original.setExposedValueNodeIndexById(hello_idx, 42);
    original.ensureExposedSorted(gpa);

    try original.common.calcLineStarts(gpa);
    try original.recordRejectedStaticDispatch(@fromBackingInt(@intCast(1234)));
    try original.recordBindingScheme(@fromBackingInt(@intCast(42)));
    try original.recordBindingScheme(@fromBackingInt(@intCast(7)));
    try original.recordBindingScheme(@fromBackingInt(@intCast(42)));
    try original.recordBindingSchemeCodecRequirement(@fromBackingInt(@intCast(42)), @fromBackingInt(@intCast(90)), @fromBackingInt(@intCast(12)), 34, false, false, false);
    try original.recordBindingSchemeCodecRequirement(@fromBackingInt(@intCast(7)), @fromBackingInt(@intCast(91)), @fromBackingInt(@intCast(56)), 78, true, true, true);
    try original.recordBindingSchemeCodecRequirement(@fromBackingInt(@intCast(42)), @fromBackingInt(@intCast(90)), @fromBackingInt(@intCast(13)), 35, false, false, false);
    try original.recordBindingSchemeCodecRequirement(@fromBackingInt(@intCast(42)), @fromBackingInt(@intCast(90)), @fromBackingInt(@intCast(12)), 34, false, false, false);
    original.top_level_value_defs = .{ .span = .{ .start = 17, .len = 2 } };
    original.value_binding_defs = .{ .span = .{ .start = 23, .len = 4 } };
    _ = try original.bodyless_local_defs.append(gpa, @fromBackingInt(29));
    _ = try original.provided_low_level_defs.append(gpa, .{
        .def_idx = 7,
        .op = .num_int_add_wrap,
    });
    _ = try original.provided_low_level_defs.append(gpa, .{
        .def_idx = 11,
        .op = .num_bitwise_xor,
    });

    const import_json = try original.imports.getOrPut(gpa, &original.common, "json.Json");
    try std.testing.expectEqual(@as(u32, 1), @backingInt(try original.imports.getOrPut(gpa, &original.common, "core.List")));
    const import_json_duplicate = try original.imports.getOrPut(gpa, &original.common, "json.Json");
    try std.testing.expectEqual(import_json, import_json_duplicate);
    try std.testing.expectEqual(@as(usize, 2), original.imports.imports.len());

    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_alloc = arena.allocator();

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    const tmp_file = try tmp_dir.dir.createFile(std.testing.io, "test.compact", .{ .read = true });
    defer tmp_file.close(std.testing.io);

    var writer = CompactWriter.init();
    defer writer.deinit(arena_alloc);

    const serialized = try writer.appendAlloc(arena_alloc, ModuleEnv.Serialized);
    try serialized.serialize(&original, arena_alloc, &writer);

    // Write to file
    try writer.writeGather(tmp_file, std.testing.io);

    // Read back
    const file_size = writer.total_bytes;
    const buffer = try gpa.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, @intCast(file_size));
    defer gpa.free(buffer);
    _ = try tmp_file.readPositionalAll(std.testing.io, buffer, 0);

    const deserialized_ptr: *ModuleEnv.Serialized = @ptrCast(@alignCast(buffer.ptr));
    try deserialized_ptr.validate(buffer.len);
    var corrupt_serialized = deserialized_ptr.*;
    corrupt_serialized.common.idents.interner.bytes.len = std.math.maxInt(u64);
    try std.testing.expectError(error.CorruptArtifact, corrupt_serialized.validate(buffer.len));

    var loaded_env = try deserialized_ptr.deserializeInPlace(@intFromPtr(buffer.ptr), gpa, source, "TestModule", .sealed);
    defer loaded_env.deinit();
    const env = &loaded_env;

    try std.testing.expectEqual(original.common.idents.interner.entry_count, env.common.idents.interner.entry_count);
    try std.testing.expectEqualStrings("hello", original.getIdent(hello_idx));
    try std.testing.expectEqualStrings("world", original.getIdent(world_idx));
    try std.testing.expectEqualStrings("hello", env.getIdent(hello_idx));
    try std.testing.expectEqualStrings("world", env.getIdent(world_idx));
    try std.testing.expectEqual(hello_idx, env.diagnosticHostedReturn(@fromBackingInt(@intCast(42))).?);
    try std.testing.expect(env.diagnosticHostedReturn(@fromBackingInt(@intCast(41))) == null);
    try std.testing.expect(env.diagnosticHostedReturn(@fromBackingInt(@intCast(43))) == null);

    try std.testing.expectEqual(@as(usize, 1), env.common.exposed_items.count());
    try std.testing.expectEqual(@as(?u32, 42), env.common.exposed_items.getValueNodeIndexById(gpa, @as(u32, @bitCast(hello_idx))));

    try std.testing.expectEqual(original.common.line_starts.len(), env.common.line_starts.len());
    for (original.common.line_starts.items(), env.common.line_starts.items()) |expected, actual| {
        try std.testing.expectEqual(expected, actual);
    }
    try std.testing.expectEqualStrings("TestModule", env.module_name);

    try std.testing.expectEqual(@as(usize, 2), env.imports.imports.len());
    try std.testing.expectEqualStrings("json.Json", env.common.strings.get(env.imports.imports.items()[0]));
    try std.testing.expectEqualStrings("core.List", env.common.strings.get(env.imports.imports.items()[1]));
    try std.testing.expectEqual(@as(?can.CIR.Import.Idx, @fromBackingInt(1)), env.imports.find(env.imports.imports.items()[1]));
    try std.testing.expectEqual(@as(usize, 1), env.rejectedStaticDispatches().len);
    try std.testing.expectEqual(@as(types.Var, @fromBackingInt(@intCast(1234))), env.rejectedStaticDispatches()[0].fnVar());
    try std.testing.expect(env.nodeIsBindingScheme(@fromBackingInt(@intCast(7))));
    try std.testing.expect(env.nodeIsBindingScheme(@fromBackingInt(@intCast(42))));
    try std.testing.expect(!env.nodeIsBindingScheme(@fromBackingInt(@intCast(41))));
    try std.testing.expectEqual(@as(usize, 2), env.binding_schemes.items().len);
    const codec_requirements_7 = env.bindingSchemeCodecRequirementsForNode(@fromBackingInt(@intCast(7)));
    try std.testing.expectEqual(@as(usize, 1), codec_requirements_7.len);
    try std.testing.expectEqual(@as(u32, 91), codec_requirements_7[0].scheme_root);
    try std.testing.expectEqual(@as(u32, 56), codec_requirements_7[0].receiver_var);
    try std.testing.expectEqual(@as(u32, 78), codec_requirements_7[0].constraint_index);
    try std.testing.expectEqual(@as(u32, 1), codec_requirements_7[0].requires_instantiation);
    try std.testing.expectEqual(@as(u32, 1), codec_requirements_7[0].is_synthetic);
    try std.testing.expectEqual(@as(u32, 1), codec_requirements_7[0].validation_only);
    const codec_requirements_42 = env.bindingSchemeCodecRequirementsForNode(@fromBackingInt(@intCast(42)));
    try std.testing.expectEqual(@as(usize, 2), codec_requirements_42.len);
    try std.testing.expectEqual(@as(u32, 90), codec_requirements_42[0].scheme_root);
    try std.testing.expectEqual(@as(u32, 12), codec_requirements_42[0].receiver_var);
    try std.testing.expectEqual(@as(u32, 34), codec_requirements_42[0].constraint_index);
    try std.testing.expectEqual(@as(u32, 0), codec_requirements_42[0].validation_only);
    try std.testing.expectEqual(@as(u32, 13), codec_requirements_42[1].receiver_var);
    try std.testing.expectEqual(@as(u32, 35), codec_requirements_42[1].constraint_index);
    try std.testing.expectEqual(@as(usize, 0), env.bindingSchemeCodecRequirementsForNode(@fromBackingInt(@intCast(41))).len);
    try std.testing.expectEqual(original.top_level_value_defs.span, env.top_level_value_defs.span);
    try std.testing.expectEqual(original.value_binding_defs.span, env.value_binding_defs.span);
    try std.testing.expectEqualSlices(CIR.Def.Idx, &.{@fromBackingInt(29)}, env.bodyless_local_defs.items());
    try std.testing.expectEqual(base.LowLevel.num_int_add_wrap, env.providedLowLevelForDef(@fromBackingInt(@intCast(7))).?);
    try std.testing.expectEqual(base.LowLevel.num_bitwise_xor, env.providedLowLevelForDef(@fromBackingInt(@intCast(11))).?);
    try std.testing.expect(env.providedLowLevelForDef(@fromBackingInt(@intCast(9))) == null);

    // Verify original data before serialization was correct
    // initCIRFields inserts the module name ("TestModule") into the interner, so we have 3 total: hello, world, TestModule
    // ModuleEnv.init() also interns 16 well-known identifiers: Try, OutOfRange, Builtin, plus, minus, times, div_by, div_trunc_by, rem_by, negate, not, is_lt, is_lte, is_gt, is_gte, is_eq
    // Plus 19 type identifiers: Str, Builtin.Try, Builtin.Num.Numeral, Builtin.Str, List, Box, Builtin.Num.{U8, I8, U16, I16, U32, I32, U64, I64, U128, I128, F32, F64, Dec}
    // Plus 3 field/tag identifiers: before_dot, after_dot, ProvidedByCompiler
    // Plus 7 more identifiers: tag, payload, is_negative, digits_before_pt, digits_after_pt, box, unbox
    // Plus 2 Try tag identifiers: Ok, Err
    // Plus 1 method identifier: from_numeral
    // Plus 1 interpolation method identifier: from_interpolation
    // Plus 2 Bool tag identifiers: True, False
    // Plus 6 from_utf8 identifiers: byte_index, string, is_ok, problem_code, problem, index
    // Plus 2 synthetic identifiers for ? operator desugaring: #ok, #err
    // Plus 1 synthetic identifier for .. implicit rigids in open tag unions or records
    // Plus 1 synthetic identifier for rigid presence vars of ?: optional fields
    // Plus 1 error tag for optional field access on an absent field: MissingField
    // Plus 2 numeric method identifiers: abs, abs_diff
    // Plus 1 inspect method identifier: to_inspect
    // Plus 23 unqualified builtin type names: Num, Bool, U8, U16, U32, U64, U128, I8, I16, I32, I64, I128, F32, F64, Dec,
    // and the eight integer SIMD vector types.
    // Plus 2 fully qualified builtin type names: Builtin.List, Builtin.Box
    // Plus the Stream type name, unqualified and fully qualified: Stream, Builtin.Stream
    // Plus 2 fully qualified Box intrinsic method names: Builtin.Box.box, Builtin.Box.unbox
    // Plus 1 fully qualified Bool type name: Builtin.Bool
    // Plus 4 fully qualified Crypto builtin type names: SHA256/BLAKE3 Digest and Hasher
    // Plus the fully qualified Range type name and 2 range method identifiers:
    // Builtin.Num.Range, range_exclusive_to, range_inclusive_to
    // Count reflects the merged builtin set, including structural parser/encoder
    // method identifiers, Builtin.Json.Encoding's parse/encode helpers, and Crypto.
    try testing.expectEqual(@as(u32, 125), original.common.idents.interner.entry_count);
    try testing.expectEqualStrings("hello", original.getIdent(hello_idx));
    try testing.expectEqualStrings("world", original.getIdent(world_idx));

    // Verify imports before serialization
    try testing.expectEqual(import_json, import_json_duplicate); // Deduplication should work
    try testing.expectEqual(@as(usize, 2), original.imports.imports.len()); // Should have 2 unique imports

    // First verify that the CommonEnv data was preserved after deserialization
    // Should have same identifiers as original, including the builtin structural method identifiers.
    // (Note: "Try" is now shared with well-known identifiers, reducing total by 1)
    try testing.expectEqual(@as(u32, 125), env.common.idents.interner.entry_count);

    try testing.expectEqual(@as(usize, 1), env.common.exposed_items.count());
    try testing.expectEqual(@as(?u32, 42), env.common.exposed_items.getValueNodeIndexById(gpa, @as(u32, @bitCast(hello_idx))));

    try testing.expectEqual(@as(usize, 3), env.common.line_starts.len());
    try testing.expectEqual(@as(u32, 0), env.common.line_starts.items()[0]);
    try testing.expectEqual(@as(u32, 12), env.common.line_starts.items()[1]);
    try testing.expectEqual(@as(u32, 24), env.common.line_starts.items()[2]);

    try testing.expectEqualStrings(source, env.common.source);
    try testing.expectEqualStrings("TestModule", env.module_name);

    // Verify imports were preserved after deserialization
    try testing.expectEqual(@as(usize, 2), env.imports.imports.len());

    // Verify the import strings are correct (they reference string indices in the string store)
    const import_str1 = env.common.strings.get(env.imports.imports.items()[0]);
    const import_str2 = env.common.strings.get(env.imports.imports.items()[1]);

    try testing.expectEqualStrings("json.Json", import_str1);
    try testing.expectEqualStrings("core.List", import_str2);

    // The serialized lookup table finds each import by its interned name.
    const json_string_idx = env.imports.imports.items()[0];
    const import_json_cached = env.imports.find(json_string_idx).?;
    try testing.expectEqual(@as(u32, 0), @backingInt(import_json_cached));
}

test "ModuleEnv.Serialized finalizes method metadata tables before writing" {
    const gpa = std.testing.allocator;
    const source = "";

    var original = try ModuleEnv.init(gpa, source);
    defer original.deinit();

    try original.initCIRFields("Test");
    try original.common.calcLineStarts(gpa);

    const get_ident = try original.insertIdent(Ident.for_text("get"));
    const set_ident = try original.insertIdent(Ident.for_text("set"));
    const get_qualified = try original.insertIdent(Ident.for_text("Local.get"));
    const set_qualified = try original.insertIdent(Ident.for_text("Local.set"));
    const owner_stmt: CIR.Statement.Idx = @fromBackingInt(@intCast(1));

    try original.registerMethodIdentForOwner(owner_stmt, set_ident, set_qualified);
    try original.registerMethodDefForOwner(owner_stmt, set_ident, .{
        .type_node_idx = @fromBackingInt(@intCast(2)),
        .def_idx = @fromBackingInt(@intCast(2)),
    });
    try original.registerMethodIdentForOwner(owner_stmt, get_ident, get_qualified);
    try original.registerMethodDefForOwner(owner_stmt, get_ident, .{
        .type_node_idx = @fromBackingInt(@intCast(1)),
        .def_idx = @fromBackingInt(@intCast(1)),
    });
    original.finalizeMethodTables();

    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_alloc = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_alloc);

    const serialized = try writer.appendAlloc(arena_alloc, ModuleEnv.Serialized);
    try serialized.serialize(&original, arena_alloc, &writer);

    try std.testing.expect(serialized.method_idents.sorted);
    try std.testing.expect(serialized.method_idents.deduplicated);
    try std.testing.expectEqual(@as(u64, 2), serialized.method_idents.entries_len);

    try std.testing.expect(serialized.method_defs.sorted);
    try std.testing.expect(serialized.method_defs.deduplicated);
    try std.testing.expectEqual(@as(u64, 2), serialized.method_defs.entries_len);
}

test "ModuleEnv.Serialized roundtrip preserves file dependency states" {
    const gpa = std.testing.allocator;
    const source = "";

    var original = try ModuleEnv.init(gpa, source);
    defer original.deinit();

    try original.initCIRFields("Test");

    const present_idx = try original.recordFileDependency("data.txt", 0, 0);
    const present_hash = @as([32]u8, @splat(0x11));
    original.setFileDependencyContentHash(present_idx, present_hash);

    const missing_idx = try original.recordFileDependency("missing.txt", 0, 0);
    original.setFileDependencyMissing(missing_idx);

    const unreadable_idx = try original.recordFileDependency("denied.txt", 0, 0);
    original.setFileDependencyUnreadable(unreadable_idx);

    var arena = collections.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_alloc = arena.allocator();

    var writer = CompactWriter.init();
    defer writer.deinit(arena_alloc);

    const serialized = try writer.appendAlloc(arena_alloc, ModuleEnv.Serialized);
    try serialized.serialize(&original, arena_alloc, &writer);

    const buffer = try gpa.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
    defer gpa.free(buffer);
    _ = try writer.writeToBuffer(buffer);

    const deserialized_ptr: *ModuleEnv.Serialized = @ptrCast(@alignCast(buffer.ptr));
    var loaded_env = try deserialized_ptr.deserializeInPlace(@intFromPtr(buffer.ptr), gpa, source, "Test", .sealed);
    defer loaded_env.deinit();
    const env = &loaded_env;

    const deps = env.file_dependencies.items();
    try testing.expectEqual(@as(usize, 3), deps.len);

    try testing.expectEqual(ModuleEnv.FileDependencyState.present, deps[0].state);
    try testing.expectEqualStrings("data.txt", env.fileDependencyRelativePath(deps[0]));
    try testing.expectEqualSlices(u8, &present_hash, &deps[0].content_hash);

    try testing.expectEqual(ModuleEnv.FileDependencyState.missing, deps[1].state);
    try testing.expectEqualStrings("missing.txt", env.fileDependencyRelativePath(deps[1]));

    try testing.expectEqual(ModuleEnv.FileDependencyState.unreadable, deps[2].state);
    try testing.expectEqualStrings("denied.txt", env.fileDependencyRelativePath(deps[2]));
}

test "ModuleEnv pushExprTypesToSExprTree extracts and formats types" {
    const gpa = std.testing.allocator;

    var env = try ModuleEnv.init(gpa, "hello");
    defer env.deinit();

    const str_literal_idx = try env.insertString("hello");
    const str_ident = try env.insertIdent(Ident.for_text("Str"));
    const builtin_ident = try env.internModuleIdentity(&(@as([32]u8, @splat(0x66))), Ident.Idx.NONE);

    const segment_idx = try env.addExpr(.{ .e_str_segment = .{ .literal = str_literal_idx } }, base.Region.from_raw_offsets(0, 5));
    const segments = try env.store.appendExprSpan(&.{segment_idx});
    const expr_idx = try env.addExpr(.{ .e_str = .{ .span = segments } }, base.Region.from_raw_offsets(0, 5));

    // Type variables are indexed by node, and node zero is the store's
    // reserved node.
    _ = try env.types.freshFromContent(.err);
    const segment_var = try env.types.freshFromContent(.err);
    try std.testing.expectEqual(ModuleEnv.varFrom(segment_idx), segment_var);

    const expr_var = try env.types.freshFromContent(.err);
    try std.testing.expectEqual(ModuleEnv.varFrom(expr_idx), expr_var);

    const str_content = try env.types.mkNominal(
        types.TypeIdent{ .ident_idx = str_ident },
        &.{},
        builtin_ident,
        false,
    );
    try env.types.setVarContent(expr_var, str_content);

    var tree = base.SExprTree.init(gpa);
    defer tree.deinit();

    try env.pushTypesToSExprTree(expr_idx, &tree);

    // Convert tree to string.
    // fromArrayList takes ownership of the ArrayList buffer immediately, so
    // we must call toArrayList() explicitly before inspecting the result.
    var result = std.ArrayList(u8).empty;
    defer result.deinit(gpa);
    {
        var aw: std.Io.Writer.Allocating = .fromArrayList(gpa, &result);
        try tree.toStringPretty(&aw.writer, .include_linecol);
        result = aw.toArrayList();
    }

    // Verify the output contains the type information
    const result_str = result.items;

    try testing.expect(std.mem.find(u8, result_str, "(expr") != null);
    try testing.expect(std.mem.find(u8, result_str, "(type") != null);
    try testing.expect(std.mem.find(u8, result_str, "Str") != null);
}

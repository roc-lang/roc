//! A compile-time value must reach the runtime program the same way on every
//! path that produces one: the program a build continues once compile-time
//! evaluation has completed (specialized from the stored values) and
//! the program lowered from checked modules whose values the constant store
//! restores. Each test drives the first path through `ProgramSession`, as
//! `roc build` does, and the second through `lowerCheckedModulesToLir`, so a
//! divergence between them fails here instead of in a binary's size.

const std = @import("std");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;
const static_data_exports = @import("static_data");
const collections = @import("collections");
const GuardedList = collections.GuardedList;

const platform_files = [_]struct { path: []const u8, source: []const u8 }{
    .{ .path = ".roc_echo_platform/main.roc", .source =
    \\platform ""
    \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
    \\    exposes [Echo]
    \\    packages {}
    \\    provides { "roc_main": main_for_host! }
    \\    hosted { "roc_echo_line": Echo.line! }
    \\import Echo
    \\main_for_host! : List(Str) => I8
    \\main_for_host! = |args|
    \\    match main!(args) {
    \\        Ok({}) => 0
    \\        Err(Exit(code)) => code
    \\        Err(other) => {
    \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
    \\            1
    \\        }
    \\    }
    },
    .{ .path = ".roc_echo_platform/Echo.roc", .source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    },
};

/// The runtime target of an optimized build: expects omitted, so the runtime
/// program is a separate consumer of the evaluation's specialization, and
/// builtin wrappers inlined, so a list operation's runtime uniqueness check
/// sits in the procedure that calls the builtin.
fn optimizedTarget(inline_mode: lir.CheckedPipeline.InlineMode) lir.CheckedPipeline.TargetConfig {
    // An optimized build specializes ARC modes, as `--opt=size` and
    // `--opt=speed` do.
    return .{ .inline_expects = .omit, .inline_mode = inline_mode, .specialize_arc_modes = true, .prove_uniqueness = true };
}

/// Both runtime programs of one app. The coordinator and the builtin
/// modules it reads live on the heap: a coordinator records its own address
/// on the thread that runs it, so it never moves.
const Lowered = struct {
    builtin_modules: *eval.BuiltinModules,
    coord: *Coordinator,
    continued: lir.CheckedPipeline.LoweredProgram,
    restored: lir.CheckedPipeline.LoweredProgram,
    /// The continued program's materialized static data: the image a build
    /// links.
    image: []static_data_exports.StaticDataExport,

    fn deinit(self: *Lowered) void {
        static_data_exports.deinitStaticData(std.testing.allocator, self.image);
        self.restored.deinit();
        self.continued.deinit();
        self.coord.deinit();
        std.testing.allocator.destroy(self.coord);
        self.builtin_modules.deinit();
        std.testing.allocator.destroy(self.builtin_modules);
    }
};

const LowerBothPathsError = std.mem.Allocator.Error ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.WriteFileError ||
    std.Io.Dir.RealPathFileAllocError ||
    eval.BuiltinModules.InitError ||
    std.Thread.SpawnError ||
    Coordinator.AppDiscoveryError ||
    @import("../coordinator.zig").CoordinatorError ||
    lir.CheckedPipeline.LowerResourceError ||
    error{ TestUnexpectedResult, TestExpectedEqual };

/// Which program the runtime consumer continues (design.md "Compile-Time
/// Evaluation Under `.lss`").
const RuntimeStages = std.meta.Tag(eval.CompileTimeFinalization.ProgramSession.RuntimeStages);

fn lowerBothPaths(gpa: std.mem.Allocator, arena: std.mem.Allocator, tmp_dir: std.testing.TmpDir, source: []const u8, inline_mode: lir.CheckedPipeline.InlineMode, expected_stages: RuntimeStages) LowerBothPathsError!Lowered {
    const io = std.testing.io;
    try tmp_dir.dir.createDirPath(io, ".roc_echo_platform");
    for (platform_files) |file| try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = file.source });
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source });
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", arena);

    const builtin_modules = try gpa.create(eval.BuiltinModules);
    errdefer gpa.destroy(builtin_modules);
    builtin_modules.* = try eval.BuiltinModules.init(gpa, std.testing.io);
    errdefer builtin_modules.deinit();
    const coord = try gpa.create(Coordinator);
    errdefer gpa.destroy(coord);
    coord.* = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.os(gpa, gpa, io),
        .lss,
    );
    errdefer coord.deinit();
    coord.enable_hosted_transform = true;
    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    if (coord.hasUserErrors()) return error.TestUnexpectedResult;

    coord.runtime_lowering = .{ .target = optimizedTarget(inline_mode) };
    try coord.finishCheckedProgram(.executable_artifacts);
    if (coord.hasUserErrors()) return error.TestUnexpectedResult;
    const session = &coord.program_session.?;
    // When the Solved program evaluated a pending compile-time root, the
    // runtime consumer continues a program specialized again from the
    // stored values; when every root completed in value form, it continues
    // the one specialization.
    try std.testing.expectEqual(expected_stages, std.meta.activeTag(session.runtime_stages));
    try std.testing.expect(session.runtime_prepared != null);
    var continued = try session.takeRuntime(gpa, session.runtime_roots, optimizedTarget(inline_mode));
    errdefer continued.deinit();

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtime_requests.items());
    defer gpa.free(lir_roots);
    var restored = try lir.CheckedPipeline.lowerCheckedModulesToLir(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        .{
            .requests = lir_roots,
            .include_provided_data_exports = true,
            .include_internal_static_data = true,
        },
        .{ .target_usize = base.target.TargetUsize.native, .inline_mode = inline_mode, .specialize_arc_modes = true, .prove_uniqueness = true },
    );
    errdefer restored.deinit();
    const image = static_data_exports.buildStaticData(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        &continued,
        roc_target.RocTarget.detectNative(),
        .{ .include_provided_exports = true },
    ) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.UnsupportedTarget => return error.TestUnexpectedResult,
    };
    return .{ .builtin_modules = builtin_modules, .coord = coord, .continued = continued, .restored = restored, .image = image };
}

fn countListSlots(result: *const lir.Program.Result) usize {
    var count: usize = 0;
    for (result.static_data_values.items) |slot| {
        if (result.layouts.getLayout(slot.layout_idx).tag == .list) count += 1;
    }
    return count;
}

fn countLowLevel(result: *const lir.Program.Result, op: lir.LIR.LowLevel) usize {
    var count: usize = 0;
    for (result.store.getCFStmts()) |stmt| {
        if (stmt == .assign_low_level and stmt.assign_low_level.op == op) count += 1;
    }
    return count;
}

test "two equal compile-time tables freeze to one backing in the continued runtime program" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\first : List(U32)
        \\first = List.repeat(0.U32, 1000)
        \\second : List(U32)
        \\second = List.repeat(0.U32, 1000)
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.get(first, List.len(args))))
        \\    Echo.line!(Str.inspect(List.get(second, List.len(args))))
        \\    Ok({})
        \\}
    , .wrappers, .respecialized);
    defer lowered.deinit();

    const continued = &lowered.continued;
    // Each table is its own root with its own descriptor, and the two
    // descriptors name one 4000-byte backing.
    var backings: usize = 0;
    var descriptor_targets: [2]?u32 = .{ null, null };
    var descriptors: usize = 0;
    for (lowered.image) |item| {
        if (item.value_id) |slot| {
            const layout_idx = continued.lir_result.static_data_values.items[@backingInt(slot)].layout_idx;
            if (continued.lir_result.layouts.getLayout(layout_idx).tag != .list) continue;
            try std.testing.expectEqual(@as(usize, 1), item.relocations.len);
            if (descriptors < descriptor_targets.len) descriptor_targets[descriptors] = @backingInt(item.relocations[0].target.data_symbol);
            descriptors += 1;
        } else if (item.bytes.len >= 4000) {
            backings += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 2), descriptors);
    try std.testing.expectEqual(@as(usize, 1), backings);
    try std.testing.expectEqual(descriptor_targets[0], descriptor_targets[1]);
    // Neither path rebuilds a table of copies at its reads.
    try std.testing.expectEqual(@as(usize, 0), countLowLevel(&continued.lir_result, .list_append_unsafe));
    try std.testing.expectEqual(@as(usize, 0), countLowLevel(&lowered.restored.lir_result, .list_append_unsafe));
    try std.testing.expect(countListSlots(&lowered.restored.lir_result) > 0);
}

test "distinct constant images emit one copy of their imported file" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    const payload = "shared file bytes, long enough that every target needs an allocation";
    try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "asset.bin", .data = payload });
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\import "asset.bin" as asset : List(U8)
        \\first = [asset, [1.U8]]
        \\second = [[2.U8], asset]
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.get(first, List.len(args))))
        \\    Echo.line!(Str.inspect(List.get(second, List.len(args))))
        \\    Ok({})
        \\}
    , .wrappers, .evaluation);
    defer lowered.deinit();
    var copies: usize = 0;
    for (lowered.image) |node| copies += std.mem.count(u8, node.bytes, payload);
    try std.testing.expectEqual(@as(usize, 1), copies);
}

test "an empty compile-time list stays immutable even when a consumer appends" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    // The roots only the expects read make the evaluation's program intern
    // three list layouts before the buffer's.
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\names : List(Str)
        \\names = ["a", "b"]
        \\shorts : List(U16)
        \\shorts = [1, 2, 3]
        \\bytes : List(U8)
        \\bytes = [4, 5, 6, 7]
        \\buffer : List(U64)
        \\buffer = List.with_capacity(64)
        \\expect List.len(names) == 2
        \\expect List.len(shorts) == 3
        \\expect List.len(bytes) == 4
        \\main! = |args| {
        \\    # The appended value comes from the arguments, so the read of
        \\    # `buffer` stays in the runtime program rather than folding.
        \\    Echo.line!(Str.inspect(List.append(buffer, List.len(args))))
        \\    Ok({})
        \\}
    , .wrappers, .respecialized);
    defer lowered.deinit();

    for ([_]*const lir.Program.Result{ &lowered.continued.lir_result, &lowered.restored.lir_result }) |result| {
        // The completed empty value remains a slot. Only the program's
        // append may allocate; no capacity request reconstructs the read.
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_with_capacity));
        try std.testing.expect(countListSlots(result) > 0);
    }
}

/// The proven-unique masks of every list operation that may runtime-check
/// an argument's uniqueness, in statement order.
fn checkedListOpUniqueMasks(result: *const lir.Program.Result, out: *std.ArrayList(u64), allocator: std.mem.Allocator) std.mem.Allocator.Error!void {
    for (result.store.getCFStmts()) |stmt| {
        if (stmt != .assign_low_level) continue;
        const assign = stmt.assign_low_level;
        if (!std.mem.startsWith(u8, @tagName(assign.op), "list_") or result.store.stmtRow(assign.rc_effect).may_runtime_uniqueness_check_args == 0) continue;
        try out.append(allocator, result.store.stmtRowOrDefault(assign.extra).unique_args);
    }
}

test "a compile-time table only read stays immutable data" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\table : List(U32)
        \\table = List.repeat(0.U32, 1000)
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.get(table, List.len(args))))
        \\    Echo.line!(Str.inspect(List.get(table, List.len(args) + 1)))
        \\    Ok({})
        \\}
    , .wrappers, .respecialized);
    defer lowered.deinit();
    for ([_]*const lir.Program.Result{ &lowered.continued.lir_result, &lowered.restored.lir_result }) |result| {
        // Both reads borrow the same immutable table.
        try std.testing.expect(countListSlots(result) > 0);
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_append_unsafe));
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_with_capacity));
    }
}

test "a compile-time table consumed by a write stays immutable and requires copy-on-write" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\table : List(U32)
        \\table = List.repeat(0.U32, 1000)
        \\main! = |args| {
        \\    written = List.append(table, List.len(args).to_u32_wrap())
        \\    Echo.line!(Str.inspect(List.get(written, 0)))
        \\    Ok({})
        \\}
    , .wrappers, .respecialized);
    defer lowered.deinit();
    for ([_]*const lir.Program.Result{ &lowered.continued.lir_result, &lowered.restored.lir_result }) |result| {
        // An update cannot turn the read into a constructor or make the
        // immutable table uniquely owned.
        try std.testing.expect(countListSlots(result) > 0);
        try std.testing.expect(countLowLevel(result, .list_append_unsafe) >= 1);
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_append_range_within_unsafe));
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_with_capacity));
        var masks: std.ArrayList(u64) = .empty;
        defer masks.deinit(gpa);
        try checkedListOpUniqueMasks(result, &masks, gpa);
        // The append's reserve is the one checked list operation, and its
        // immutable input must not be proven unique.
        try std.testing.expectEqual(@as(usize, 1), masks.items.len);
        try std.testing.expectEqual(@as(u64, 0), masks.items[0] & 1);
    }
}

test "a compile-time table consumed through an uninlined builtin wrapper stays immutable" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\table : List(U32)
        \\table = List.repeat(0.U32, 1000)
        \\main! = |args| {
        \\    written = List.append(table, List.len(args).to_u32_wrap())
        \\    Echo.line!(Str.inspect(List.get(written, 0)))
        \\    Ok({})
        \\}
    , .none, .respecialized);
    defer lowered.deinit();
    for ([_]*const lir.Program.Result{ &lowered.continued.lir_result, &lowered.restored.lir_result }) |result| {
        // Calling through a wrapper does not authorize reconstruction.
        try std.testing.expect(countListSlots(result) > 0);
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_append_range_within_unsafe));
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_with_capacity));
    }
}

test "a compile-time table re-bound through a helper starts from immutable data" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\table : List(U32)
        \\table = List.repeat(0.U32, 1000)
        \\step : List(U32), U64 -> { table : List(U32), sum : U64 }
        \\step = |t, i| { table: List.append(t, i.to_u32_wrap()), sum: i }
        \\main! = |args| {
        \\    var $t = table
        \\    var $i = 0
        \\    while $i < List.len(args) {
        \\        r = step($t, $i)
        \\        $t = r.table
        \\        $i = $i + 1
        \\    }
        \\    Echo.line!(Str.inspect(List.get($t, 0)))
        \\    Ok({})
        \\}
    , .wrappers, .respecialized);
    defer lowered.deinit();
    for ([_]*const lir.Program.Result{ &lowered.continued.lir_result, &lowered.restored.lir_result }) |result| {
        // The loop starts from the immutable table. Later iterations may
        // reuse a copy made by the update, but never reconstruct the constant.
        try std.testing.expect(countListSlots(result) > 0);
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_append_range_within_unsafe));
        try std.testing.expectEqual(@as(usize, 0), countLowLevel(result, .list_with_capacity));
    }
}

/// The constant-aggregate shapes whose lowering must not grow with their
/// element count.
const AggregateShape = enum {
    /// `List.repeat` of a list: one row shared by every element.
    nested_rows,
    /// `List.repeat` of a heap string.
    heap_strings,
    /// `List.repeat` of a record holding a heap string.
    string_records,
    /// A literal list of distinct scalars.
    literal_scalars,
    /// A literal count of copies of a value known only at runtime.
    runtime_repeat,
};

const row_len = 260;

fn aggregateSource(arena: std.mem.Allocator, shape: AggregateShape, count: usize) std.mem.Allocator.Error![]const u8 {
    const header =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\
    ;
    const read =
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.get(m, List.len(args))))
        \\    Ok({})
        \\}
        \\
    ;
    return switch (shape) {
        .nested_rows => try std.fmt.allocPrint(arena, "{s}m = List.repeat(List.repeat(1.U64, {d}), {d})\n{s}", .{ header, row_len, count, read }),
        .heap_strings => try std.fmt.allocPrint(arena, "{s}m = List.repeat(\"a string too long to be stored inline\", {d})\n{s}", .{ header, count, read }),
        .string_records => try std.fmt.allocPrint(arena, "{s}m = List.repeat({{ name: \"a record name too long to be inline\", n: 7.U32 }}, {d})\n{s}", .{ header, count, read }),
        .literal_scalars => blk: {
            var items: std.ArrayList(u8) = .empty;
            for (0..count) |index| try items.print(arena, "{d}, ", .{index * 7 + 1});
            break :blk try std.fmt.allocPrint(arena, "{s}m : List(U64)\nm = [{s}]\n{s}", .{ header, items.items, read });
        },
        // The label gives the build a compile-time root, so it continues
        // from an evaluation as every build with constants does.
        .runtime_repeat => try std.fmt.allocPrint(arena,
            \\{s}label = "copies"
            \\main! = |args| {{
            \\    Echo.line!(label)
            \\    m = List.repeat(List.len(args), {d})
            \\    Echo.line!(Str.inspect(List.get(m, List.len(args))))
            \\    Ok({{}})
            \\}}
            \\
        , .{ header, count }),
    };
}

/// What a constant aggregate's lowering costs the program that runs it.
const ProgramSize = struct {
    statements: usize = 0,
    widest_frame: usize = 0,
    widest_list: usize = 0,
};

fn programSize(result: *lir.Program.Result) std.mem.Allocator.Error!ProgramSize {
    var size: ProgramSize = .{};
    for (result.store.getProcSpecs()) |proc| {
        size.widest_frame = @max(size.widest_frame, proc.frame_locals.len);
        // Initializer procedures count too: moving per-element code out of
        // the entrypoint still makes every later pass process it.
        const body = proc.body.get() orelse continue;
        var statements = try lir.BodyClone.ReachableStmts.init(&result.store, body);
        defer statements.deinit();
        while (try statements.next()) |_| size.statements += 1;
    }
    for (result.store.getCFStmts()) |stmt| {
        if (stmt == .assign_list) size.widest_list = @max(size.widest_list, stmt.assign_list.elems.len);
    }
    return size;
}

/// Calls that pass a local holding the integer literal `value`.
fn callsPassingIntLiteral(gpa: std.mem.Allocator, result: *const lir.Program.Result, value: i128) std.mem.Allocator.Error!usize {
    var holders: collections.DenseMapUnmanaged(lir.LIR.LocalId, void) = .empty;
    defer holders.deinit(gpa);
    for (result.store.getCFStmts()) |stmt| {
        if (stmt != .assign_literal) continue;
        const literal: i128 = switch (stmt.assign_literal.value) {
            .i64_literal => |int| int.value,
            .i128_literal => |id| result.store.stmtRow(id).value,
            .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => continue,
        };
        if (literal == value) try holders.put(gpa, stmt.assign_literal.target, {});
    }
    var count: usize = 0;
    for (result.store.getCFStmts()) |stmt| {
        if (stmt != .assign_call) continue;
        const args = result.store.getLocalSpan(stmt.assign_call.args);
        for (0..GuardedList.borrowLen(args)) |index| {
            if (holders.contains(GuardedList.at(args, index))) {
                count += 1;
                break;
            }
        }
    }
    return count;
}

const small_count = 100;
const large_count = 500;

test "a constant aggregate's image does not grow with its copies, and every constant aggregate costs the runtime program the same at any item count" {
    if (is_freestanding) return error.SkipZigTest;
    const gpa = std.testing.allocator;
    inline for (@typeInfo(AggregateShape).@"enum".field_names) |field_name| {
        const shape = @field(AggregateShape, field_name);
        var sizes: [2]ProgramSize = undefined;
        var restored_sizes: [2]ProgramSize = undefined;
        for ([_]usize{ small_count, large_count }, 0..) |count, index| {
            var arena = base.SingleThreadArena.init(gpa);
            defer arena.deinit();
            var tmp_dir = std.testing.tmpDir(.{});
            defer tmp_dir.cleanup();
            // A literal list and a string literal are in value form, which
            // the checked-value writer completes with no program; every other
            // shape's constant is evaluated by the Solved program.
            const expected_stages: RuntimeStages = switch (shape) {
                .literal_scalars, .runtime_repeat => .evaluation,
                .nested_rows, .heap_strings, .string_records => .respecialized,
            };
            var lowered = try lowerBothPaths(gpa, arena.allocator(), tmp_dir, try aggregateSource(arena.allocator(), shape, count), .none, expected_stages);
            defer lowered.deinit();
            sizes[index] = try programSize(&lowered.continued.lir_result);
            restored_sizes[index] = try programSize(&lowered.restored.lir_result);
            const continued = &lowered.continued;
            switch (shape) {
                .runtime_repeat => {
                    // The copies are made by one call that takes the count,
                    // the builtin's, not by per-element stores.
                    try std.testing.expectEqual(@as(usize, 1), try callsPassingIntLiteral(gpa, &continued.lir_result, count));
                },
                .literal_scalars => {
                    // The packed buffer is emitted once.
                    var buffers: usize = 0;
                    for (lowered.image) |item| {
                        if (item.bytes.len >= count * @sizeOf(u64)) buffers += 1;
                    }
                    try std.testing.expectEqual(@as(usize, 1), buffers);
                },
                .nested_rows => {
                    // The value is one stored image: the outer list's
                    // descriptor, its items, and the one row every item
                    // names, so the block's pointers are the descriptor's
                    // and one per item, and they point at two places.
                    var block: ?static_data_exports.StaticDataExport = null;
                    for (lowered.image) |item| {
                        if (item.relocations.len == count + 1) block = item;
                    }
                    const pointers = (block orelse return error.TestUnexpectedResult).relocations;
                    var targets: [2]i64 = .{ pointers[0].addend, pointers[0].addend };
                    for (pointers) |relocation| {
                        try std.testing.expectEqual(pointers[0].target_symbol_name, relocation.target_symbol_name);
                        if (relocation.addend != targets[0]) {
                            if (targets[1] == targets[0]) targets[1] = relocation.addend;
                            try std.testing.expectEqual(targets[1], relocation.addend);
                        }
                    }
                    try std.testing.expect(targets[0] != targets[1]);
                },
                .heap_strings, .string_records => {},
            }
        }
        // The runtime program restores a completed value from the constant
        // store, as one restored from the store without an evaluation does.
        // A packed list is a literal, a runtime repeat is one call, and every
        // other constant list is frozen straight from its stored node, so no
        // item becomes a local or a statement.
        try std.testing.expectEqual(sizes[0], sizes[1]);
        try std.testing.expectEqual(restored_sizes[0], restored_sizes[1]);
        try std.testing.expect(sizes[1].widest_frame < small_count);
        try std.testing.expect(sizes[1].widest_list < small_count);
    }
}

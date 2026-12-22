//! Tests for compile-time evaluation of selected top-level-equivalent locals.

const std = @import("std");
const base = @import("base");
const builtins = @import("builtins");
const compiler_identity = @import("compiler_identity");
const can = @import("can");
const check = @import("check");
const collections = @import("collections");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");

const Coordinator = @import("../coordinator.zig").Coordinator;
const CoreCtx = @import("ctx").CoreCtx;
const static_data_exports = @import("static_data");

const HoistedConstantsTestError = std.mem.Allocator.Error ||
    lir.CheckedPipeline.LowerResourceError ||
    Coordinator.AppDiscoveryError ||
    check.CheckedArtifact.CompileTimeFinalizer.Error ||
    eval.BuiltinModules.InitError ||
    std.Io.Dir.CreateDirPathError ||
    std.Io.Dir.RealPathFileAllocError ||
    std.Io.Dir.WriteFileError ||
    std.Io.File.Writer.Error ||
    std.Thread.SpawnError ||
    error{
        AfterRootHadNoRequest,
        BeforeRootHadNoRequest,
        BuiltinLowLevelAnnotationMustBeFunction,
        DownloadFailed,
        ExportedRuntimeEntrypointNotFound,
        ExpectedPlatformString,
        FileError,
        HoistedConstWasNotI64,
        HoistedConstWasNotScalar,
        HoistedRootDidNotStoreConstNode,
        HoistedRootKindMismatch,
        HoistedTemplateWasNotStored,
        Internal,
        InvalidDependency,
        InvalidNullByteInPath,
        InvalidUrl,
        Issue806MissingStackProbe,
        Issue806UnsafeLargeStackCallArgument,
        Issue806UnsafeLargeStackCallReturn,
        Issue806UnsafeLargeStackJoinParam,
        Issue806UnsafeLargeStackPatternPayload,
        Issue806UnsafeLargeStackReturn,
        Issue806UnsafeLargeStackSetLocalCopy,
        Issue806UnsafeLargeStackStructAssign,
        Issue806UnsafeLargeStackTagAssign,
        LowLevelOperationsNotFound,
        NoCacheDir,
        NoPackageSource,
        OutOfMemory,
        PatternExtractionMissingCheckedRootPattern,
        PatternExtractionMissingSourcePattern,
        PatternExtractionResultWasNotHoisted,
        PathOutsideWorkspace,
        RootDidNotStoreConstNode,
        StaticDataInitializerCountMismatch,
        StaticDataInitializerRequestOrderMismatch,
        StaticDataLiteralNotFound,
        StaticDataSymbolNotFound,
        TestExpectedEqual,
        TestUnexpectedResult,
        UnexpectedLowLevel,
        UnsupportedBuiltinAnnotationOnly,
        UnsupportedHeader,
        UnsupportedTarget,
        WriteFailed,
    };

var shared_test_builtins: ?eval.BuiltinModules = null;
var shared_test_builtins_mutex: std.Io.Mutex = .init;

fn sharedBuiltinModules() eval.BuiltinModules.InitError!*eval.BuiltinModules {
    shared_test_builtins_mutex.lockUncancelable(std.testing.io);
    defer shared_test_builtins_mutex.unlock(std.testing.io);

    if (shared_test_builtins == null) {
        shared_test_builtins = try eval.BuiltinModules.init(std.heap.page_allocator, std.testing.io);
    }

    return &shared_test_builtins.?;
}

test "hoisted local constants are finalized and restored during runtime lowering" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\top_a = 40.I64
        \\top_b = top_a + 1.I64
        \\
        \\top_callable = if 1.I64 == 1.I64 {
        \\    |n| n + 1.I64
        \\} else {
        \\    |n| n + 2.I64
        \\}
        \\
        \\top_add_five = |n| n + 5.I64
        \\top_add_five_alias = top_add_five
        \\
        \\indirect_top_helper = |n| {
        \\    indirect_local = 123.I64
        \\    indirect_local + n
        \\}
        \\
        \\indirect_top_value = indirect_top_helper(333.I64)
        \\
        \\DispatchBox := [Val(I64)].{
        \\    add = |DispatchBox.Val(n), delta| DispatchBox.Val(n + delta)
        \\    unwrap = |DispatchBox.Val(n)| n
        \\}
        \\
        \\main! = |args| {
        \\    x = top_b + 1.I64
        \\    y = x + 1.I64
        \\    called = top_callable(41.I64)
        \\    called_unique = top_add_five(72.I64)
        \\    called_alias = top_add_five_alias(73.I64)
        \\    dispatched = DispatchBox.Val(89.I64).add(2.I64).unwrap()
        \\    block_value = {
        \\        block_x = 52.I64
        \\        block_y = block_x + 1.I64
        \\        block_y
        \\    }
        \\    { z } = { z: 44.I64 }
        \\    pair = (40.I64, 6.I64)
        \\    (left, right) = pair
        \\    tuple_total = left + right
        \\    Ok(tag_value) = Ok(45.I64)
        \\    Ok(_) = List.get([1.I64], 0)
        \\    Ok(_items) = List.get([[]], 0)
        \\    match_tuple_total = match (50.I64, 8.I64) {
        \\        (match_left, match_right) => match_left + match_right + List.len(args).to_i64_wrap()
        \\    }
        \\    alias_total = match 46.I64 {
        \\        _n as whole => whole + List.len(args).to_i64_wrap()
        \\    }
        \\    rest_total = match [40.I64, 2.I64] {
        \\        [.. as rest] => List.len(rest).to_i64_wrap() + List.len(args).to_i64_wrap()
        \\    }
        \\    closed_match_input : Try(I64, I64)
        \\    closed_match_input = Ok(40.I64)
        \\    closed_match_total = match closed_match_input {
        \\        Ok(n) => n + 2.I64
        \\        Err(code) => code
        \\    }
        \\    _ = y + List.len(args).to_i64_wrap()
        \\    _ = called + List.len(args).to_i64_wrap()
        \\    _ = called_unique + List.len(args).to_i64_wrap()
        \\    _ = called_alias + List.len(args).to_i64_wrap()
        \\    _ = dispatched + List.len(args).to_i64_wrap()
        \\    _ = indirect_top_value + List.len(args).to_i64_wrap()
        \\    _ = block_value + List.len(args).to_i64_wrap()
        \\    _ = z + tuple_total + List.len(args).to_i64_wrap()
        \\    _ = tag_value + List.len(args).to_i64_wrap()
        \\    _ = match_tuple_total
        \\    _ = alias_total
        \\    _ = rest_total
        \\    _ = closed_match_total + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
        \\main_alias! = main!
        \\
        \\main_for_host! : List(Str) => I8
        \\main_for_host! = |args|
        \\    match main_alias!(args) {
        \\        Ok({}) => 0
        \\        Err(Exit(code)) => code
        \\        Err(other) => {
        \\            Echo.line!("Program exited with error: ${Str.inspect(other)}")
        \\            1
        \\        }
        \\    }
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    if (coord.hasUserErrors()) {
        var debug_reports = coord.iterReports();
        while (debug_reports.next()) |entry| {
            std.debug.print("pre-finalize report: {s} in {s}\n", .{ entry.report.title, entry.module_name });
        }
    }
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const app_artifact = coord.appRootCheckedArtifact();
    const app_view = check.CheckedArtifact.importedView(app_artifact);
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const root_view = check.CheckedArtifact.importedView(root);
    const app = if (root_view.hoisted_constants.entries.items().len >= 2)
        root_view
    else
        findHoistedArtifact(imports, 2) orelse
            findHoistedArtifact(relations, 2) orelse
            return error.AppHoistedConstantsNotFound;

    try expectCompileTimeRootKindsPresent(app);
    try expectCompileTimeRootKindsPresent(app_view);
    try expectExportedRuntimeEntrypoint(app_artifact);
    try expectPendingProcedureAliasRoot(root, "main_alias!");

    const top_a = findStoredCompileTimeRootI64(app_view, .constant, 40) orelse return error.TopLevelFortyNotFound;
    const top_b = findStoredCompileTimeRootI64(app_view, .constant, 41) orelse return error.TopLevelFortyOneNotFound;
    _ = findStoredCompileTimeRootI64(app_view, .constant, 456) orelse return error.IndirectTopLevelConstNotFound;
    const tuple_left = findStoredI64(app_view, 40) orelse return error.HoistedTupleLeftExtractionNotFound;
    const tuple_right = findStoredI64(app_view, 6) orelse return error.HoistedTupleRightExtractionNotFound;
    const record_extraction = findStoredI64(app_view, 44) orelse return error.HoistedRecordExtractionNotFound;
    const tag_extraction = findStoredI64(app_view, 45) orelse return error.HoistedTagPayloadExtractionNotFound;
    const match_tuple_left = findStoredI64(app_view, 50) orelse return error.HoistedMatchTupleLeftExtractionNotFound;
    const match_tuple_right = findStoredI64(app_view, 8) orelse return error.HoistedMatchTupleRightExtractionNotFound;
    const match_alias = findStoredI64(app_view, 46) orelse return error.HoistedMatchAliasExtractionNotFound;
    const ordinary_call = findStoredI64(app_view, 77) orelse return error.HoistedOrdinaryCallNotFound;
    const block_value = findStoredI64(app_view, 53) orelse return error.HoistedBlockValueNotFound;
    // `indirect_local` is a value-form binding only runtime code reads, so its
    // body keeps it (design.md "Value-Form Expressions Stay In Their Bodies").
    if (findStoredI64(app_view, 123) != null) return error.ValueFormLocalWasHoisted;
    try std.testing.expect(app_artifact.compile_time_roots.inline_literals.items().len >= 1);
    _ = findStoredI64(app_view, 91) orelse return error.HoistedStaticDispatchCallNotFound;
    try std.testing.expect(countStoredHoistedI64(app_view, 42) >= 2);
    try std.testing.expect(countCompileTimeRootKind(app_artifact, .callable_binding) >= 1);
    try expectPendingProcedureAliasRoot(app_artifact, "top_add_five_alias");
    try std.testing.expect(countHoistedMatchRoots(app_artifact) >= 1);

    try expectRootRequestBefore(app_artifact, top_a.id, top_b.id);
    try expectRootRequestBefore(app_artifact, top_b.id, tuple_left.root);
    try expectRootRequestBefore(app_artifact, top_b.id, tuple_right.root);
    try expectRootRequestBefore(app_artifact, top_b.id, record_extraction.root);
    try expectRootRequestBefore(app_artifact, top_b.id, tag_extraction.root);
    try expectRootRequestBefore(app_artifact, top_b.id, match_tuple_left.root);
    try expectRootRequestBefore(app_artifact, top_b.id, match_tuple_right.root);
    try expectRootRequestBefore(app_artifact, top_b.id, match_alias.root);
    try expectRootRequestBefore(app_artifact, top_b.id, ordinary_call.root);
    try expectRootRequestBefore(app_artifact, top_b.id, block_value.root);
    try expectPatternExtractionRoots(app_artifact);

    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        .{ .requests = lir_roots },
        .{ .target_usize = base.target.TargetUsize.native },
    );
    defer lowered.deinit();
}

test "imported checked bodies restore their module's hoisted constants" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\import Helper
        \\
        \\main! = |args| {
        \\    local_from_import = Helper.base + 1.I64
        \\    value = Helper.helper(List.len(args).to_i64_wrap())
        \\    _ = local_from_import + List.len(args).to_i64_wrap()
        \\    _ = value
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "Helper.roc",
        .data =
        \\Helper := [].{
        \\    base = 41.I64
        \\
        \\    helper : I64 -> I64
        \\    helper = |arg| {
        \\        x = 41.I64
        \\        y = x + 1.I64
        \\        y + arg
        \\    }
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const app_artifact = coord.appRootCheckedArtifact();
    const app_view = check.CheckedArtifact.importedView(app_artifact);
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const helper = findHoistedArtifact(imports, 2) orelse return error.ImportedHoistedConstantsNotFound;

    const app_imported_const_use = findStoredI64(app_view, 42) orelse return error.AppHoistedImportedConstUseNotFound;
    const forty_one = findStoredI64(helper, 41) orelse return error.ImportedHoistedFortyOneNotFound;
    const forty_two = findStoredI64(helper, 42) orelse return error.ImportedHoistedFortyTwoNotFound;
    try std.testing.expectEqual(
        check.CheckedArtifact.CompileTimeRootKind.hoisted_constant,
        app_artifact.compile_time_roots.root(app_imported_const_use.root).kind,
    );
    try std.testing.expect(@backingInt(forty_one.root) < @backingInt(forty_two.root));

    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        .{ .requests = lir_roots },
        .{ .target_usize = base.target.TargetUsize.native },
    );
    defer lowered.deinit();
}

test "hoisted list constants lower to internal static data in request order" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\numbers = [11.I64, 22.I64, 33.I64, 44.I64]
        \\more_numbers = [55.I64, 66.I64]
        \\
        \\main! = |args| {
        \\    var $sum = List.len(args).to_i64_wrap()
        \\    for n in numbers {
        \\        $sum = $sum + n
        \\    }
        \\    for n in more_numbers {
        \\        $sum = $sum + n
        \\    }
        \\    _ = $sum
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        .x64linux,
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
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
        .{ .target_usize = base.target.TargetUsize.u64 },
    );
    defer lowered.deinit();

    if (lowered.lir_result.static_data_values.items.len != 2) return error.StaticDataInitializerCountMismatch;
    // Each list is a stored image, which static data freezes straight from
    // the store: no initializer builds it.
    for (lowered.lir_result.static_data_values.items) |value| {
        try std.testing.expect(value.initializer.get() == null and value.stored != null);
    }
    try expectStaticDataLiteralPresent(&lowered.lir_result);

    const exports = try static_data_exports.buildStaticData(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        &lowered,
        .x64linux,
        .{ .include_provided_exports = true },
    );
    defer static_data_exports.deinitStaticData(gpa, exports);

    for (lowered.lir_result.static_data_values.items, 0..) |_, index| {
        const static_data_id: lir.LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
        const expected_symbol = try lir.Program.staticDataSymbolName(gpa, static_data_id);
        defer gpa.free(expected_symbol);

        for (exports) |static_export| {
            if (!std.mem.eql(u8, static_export.symbol_name, expected_symbol)) continue;

            try std.testing.expect(static_export.bytes.len != 0);
            try std.testing.expect(static_export.alignment != 0);
            try std.testing.expect(static_export.is_global);
            try std.testing.expect(!static_export.is_exported);
            return;
        }
    }
    return error.StaticDataSymbolNotFound;
}

test "hoisted Dec and I128 list constants keep their elements 16-aligned in static data" {
    // Packed scalar lists share the string-literal blobs, so a blob can hold
    // 16-byte elements; LLVM reads a constant list of them with aligned
    // vector loads, so an element 8 bytes off a 16-byte boundary faults
    // wherever the linker happens to place the blob on one.
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\decs : List(Dec)
        \\decs = [1.5, 2.5, 3.5]
        \\wides = [11.I128, 22.I128, 33.I128]
        \\
        \\main! = |args| {
        \\    var $d = 0.5
        \\    for n in decs {
        \\        $d = $d + n
        \\    }
        \\    var $w = 0.I128
        \\    for n in wides {
        \\        $w = $w + n
        \\    }
        \\    _ = List.len(args)
        \\    _ = $d
        \\    _ = $w
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        .x64linux,
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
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
        .{ .target_usize = base.target.TargetUsize.u64 },
    );
    defer lowered.deinit();

    const exports = try static_data_exports.buildStaticData(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        &lowered,
        .x64linux,
        .{ .include_provided_exports = true },
    );
    defer static_data_exports.deinitStaticData(gpa, exports);

    // The elements as they are stored: Dec is an i128 scaled by 10^18.
    var dec_elements: [3 * 16]u8 = undefined;
    var wide_elements: [3 * 16]u8 = undefined;
    for ([_]i128{ 1_500_000_000_000_000_000, 2_500_000_000_000_000_000, 3_500_000_000_000_000_000 }, 0..) |value, i| {
        std.mem.writeInt(i128, dec_elements[i * 16 ..][0..16], value, .little);
    }
    for ([_]i128{ 11, 22, 33 }, 0..) |value, i| {
        std.mem.writeInt(i128, wide_elements[i * 16 ..][0..16], value, .little);
    }
    try expectElementsSixteenAligned(exports, &dec_elements);
    try expectElementsSixteenAligned(exports, &wide_elements);
}

/// The export holding `elements` places them 16-aligned: the export is
/// aligned to at least 16, and they start at a multiple of 16 within it.
fn expectElementsSixteenAligned(exports: []const static_data_exports.StaticDataExport, elements: []const u8) error{ StaticDataElementsMisaligned, StaticDataElementsNotFound }!void {
    for (exports) |static_export| {
        const at = std.mem.find(u8, static_export.bytes, elements) orelse continue;
        if (static_export.alignment < 16 or at % 16 != 0) {
            std.debug.print("{s}: elements at byte {d} of an export aligned to {d} (symbol_offset {d})\n", .{ static_export.symbol_name, at, static_export.alignment, static_export.symbol_offset });
            return error.StaticDataElementsMisaligned;
        }
        return;
    }
    return error.StaticDataElementsNotFound;
}

test "inline list iter constants lower to internal static data" {
    try expectInlineListStaticDataLiteral(
        std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    var $sum = List.len(args).to_i64_wrap()
        \\    for n in [11.I64, 22.I64, 33.I64, 44.I64].iter() {
        \\        $sum = $sum + n
        \\    }
        \\    _ = $sum
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    );
}

test "inline list for constants lower to internal static data" {
    try expectInlineListStaticDataLiteral(
        std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    var $sum = List.len(args).to_i64_wrap()
        \\    for n in [11.I64, 22.I64, 33.I64, 44.I64] {
        \\        $sum = $sum + n
        \\    }
        \\    _ = $sum
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    );
}

fn expectInlineListStaticDataLiteral(gpa: std.mem.Allocator, source: []const u8) HoistedConstantsTestError!void {
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data = source,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        .x64linux,
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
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
        .{
            .target_usize = base.target.TargetUsize.u32,
            .inline_mode = .wrappers,
            .list_in_place_map = true,
            .tag_reachability = true,
        },
    );
    defer lowered.deinit();

    try std.testing.expectEqual(@as(usize, 1), lowered.lir_result.static_data_values.items.len);
    try expectStaticInitializersMaterializationOnly(&lowered.lir_result);
    try expectStaticDataLiteralPresent(&lowered.lir_result);
}

// https://github.com/roc-lang/roc/issues/11376
// Growing a folded list of records should grow static data, not executable IR.
test "issue 11376: folded record List.repeat does not grow LIR per element" {
    const small = try repeatedRecordListLirSize(4);
    const larger = try repeatedRecordListLirSize(16);
    try std.testing.expectEqual(small, larger);
}

fn repeatedRecordListLirSize(comptime count: usize) HoistedConstantsTestError!usize {
    const source = std.fmt.comptimePrint(
        \\app [main!] {{ pf: platform "./.roc_echo_platform/main.roc" }}
        \\import pf.Echo
        \\seqs = List.repeat({{ litrunlen_and_length: 0.U32, offset: 0.U16, offset_slot: 0.U16 }}, {d})
        \\main! = |args| {{
        \\    Echo.line!(Str.inspect(List.get(seqs, List.len(args))))
        \\    Ok({{}})
        \\}}
    , .{count});
    return try lowerEchoApp(source, struct {
        fn inspect(result: *lir.Program.Result) HoistedConstantsTestError!usize {
            // The folded table rides in static data at any element count.
            try expectLowLevelAbsent(result, .list_with_capacity);
            try expectLowLevelAbsent(result, .list_append_unsafe);
            try std.testing.expect(result.static_data_values.items.len > 0);
            return try reachableStatementCount(result);
        }
    }.inspect);
}

test "a compile-time list of copies of one scalar is static data, not a per-read rebuild" {
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\table = List.repeat(0.U32, 6)
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.get(table, List.len(args))))
        \\    Ok({})
        \\}
    , struct {
        fn inspect(result: *lir.Program.Result) HoistedConstantsTestError!usize {
            // The table rides in static data; reading it must not reserve and
            // fill a fresh list.
            try expectLowLevelAbsent(result, .list_with_capacity);
            try expectLowLevelAbsent(result, .list_append_unsafe);
            try std.testing.expect(result.static_data_values.items.len > 0);
            return 0;
        }
    }.inspect);
}

// Repro for https://github.com/roc-lang/roc/issues/12294
test "issue 12294: a restored list of boxed capturing closures is static data, not a per-read rebuild" {
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\handlers : List(Box(({} -> U64)))
        \\handlers = {
        \\    n = 42
        \\    [Box.box(|{}| n)]
        \\}
        \\main! = |args| {
        \\    kept = List.drop_first(handlers, List.len(args) - List.len(args))
        \\    Echo.line!(List.len(kept).to_str())
        \\    Ok({})
        \\}
    , struct {
        fn inspect(result: *lir.Program.Result) HoistedConstantsTestError!usize {
            // The list, the box, and the closure's capture record ride in
            // static data; reading the constant must not rebuild them.
            try expectLowLevelAbsent(result, .list_with_capacity);
            try expectLowLevelAbsent(result, .list_append_unsafe);
            try std.testing.expect(result.static_data_values.items.len > 0);
            return 0;
        }
    }.inspect);
}

fn expectRestoredSelfReadingClosuresStatic(result: *lir.Program.Result) HoistedConstantsTestError!usize {
    // The closure reads `handlers` as a top-level constant, the way its
    // compile-time evaluation did, so the list it sits in stays static data.
    try expectLowLevelAbsent(result, .list_with_capacity);
    try expectLowLevelAbsent(result, .list_append_unsafe);
    try std.testing.expect(result.static_data_values.items.len > 0);
    return 0;
}

test "a restored list of boxed closures that read their own constant is static data" {
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\handlers : List(Box((U64 -> U64)))
        \\handlers = [Box.box(|k| List.len(handlers) + k)]
        \\main! = |args| {
        \\    kept = List.drop_first(handlers, List.len(args) - List.len(args))
        \\    Echo.line!(List.len(kept).to_str())
        \\    Ok({})
        \\}
    , expectRestoredSelfReadingClosuresStatic);
}

test "a restored list of boxed capturing closures that read their own constant is static data" {
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\handlers : List(Box((U64 -> U64)))
        \\handlers = {
        \\    n = 42
        \\    [Box.box(|k| if k == 0 n else List.len(handlers) + k)]
        \\}
        \\main! = |args| {
        \\    kept = List.drop_first(handlers, List.len(args) - List.len(args))
        \\    Echo.line!(List.len(kept).to_str())
        \\    Ok({})
        \\}
    , expectRestoredSelfReadingClosuresStatic);
}

test "an empty compile-time list with capacity reads immutable data without a capacity request" {
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\buffer : List(U64)
        \\buffer = List.with_capacity(64)
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(List.append(buffer, List.len(args))))
        \\    Ok({})
        \\}
    , struct {
        fn inspect(result: *lir.Program.Result) HoistedConstantsTestError!usize {
            try std.testing.expect(result.static_data_values.items.len > 0);
            try expectLowLevelAbsent(result, .list_with_capacity);
            return 0;
        }
    }.inspect);
}

test "a compile-time record of an empty list and a scalar reads immutable data" {
    // The record is read whole: a field projection of a completed record
    // is its own compile-time root, evaluated from the frozen record,
    // whose empty list's descriptor records its capacity.
    _ = try lowerEchoApp(
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\state : { items : List(U64), count : U64 }
        \\state = { items: List.with_capacity(8), count: 3 }
        \\fill : { items : List(U64), count : U64 }, U64 -> U64
        \\fill = |record, n| List.len(List.append(record.items, n)) + record.count
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(fill(state, List.len(args))))
        \\    Ok({})
        \\}
    , struct {
        fn inspect(result: *lir.Program.Result) HoistedConstantsTestError!usize {
            try std.testing.expect(result.static_data_values.items.len > 0);
            try expectLowLevelAbsent(result, .list_with_capacity);
            return 0;
        }
    }.inspect);
}

test "an empty list with capacity in a record frozen into static data keeps its capacity" {
    // The completed empty list's descriptor records the capacity it was
    // evaluated with and points at an allocation holding no items, with no
    // runtime capacity request, including when stored inside a record.
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\state : { name : Str, items : List(Str) }
        \\state = { name: "a", items: List.with_capacity(4) }
        \\
        \\fill : { name : Str, items : List(Str) }, Str -> U64
        \\fill = |record, item| List.len(List.prepend(record.items, item)) + Str.count_utf8_bytes(record.name)
        \\
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(fill(state, List.len(args).to_str())))
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        .x64linux,
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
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
        .{ .target_usize = base.target.TargetUsize.u64 },
    );
    defer lowered.deinit();
    try expectLowLevelAbsent(&lowered.lir_result, .list_with_capacity);

    const exports = try static_data_exports.buildStaticData(
        gpa,
        .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
            .imports = imports,
        },
        &lowered,
        .x64linux,
        .{ .include_provided_exports = true },
    );
    defer static_data_exports.deinitStaticData(gpa, exports);

    // Every list field of a frozen record: a relocated pointer just past the
    // header of an allocation with no items, zero length, and a capacity of
    // four.
    const layouts = &lowered.lir_result.layouts;
    var frozen_lists: usize = 0;
    for (lowered.lir_result.static_data_values.items, 0..) |value, index| {
        const record = layouts.getLayout(value.layout_idx);
        if (record.tag != .struct_) continue;
        const struct_idx = record.getStruct().idx;
        const symbol = try lir.Program.staticDataSymbolName(gpa, @fromBackingInt(@intCast(index)));
        defer gpa.free(symbol);
        const static_export = for (exports) |static_export| {
            if (std.mem.eql(u8, static_export.symbol_name, symbol)) break static_export;
        } else return error.StaticDataSymbolNotFound;
        for (0..layouts.getStructData(struct_idx).getFields().count) |field| {
            const field_index: u32 = @intCast(field);
            if (layouts.getLayout(layouts.getStructFieldLayout(struct_idx, field_index)).tag != .list) continue;
            const offset = static_export.symbol_offset + layouts.getStructFieldOffset(struct_idx, field_index);
            const size = layouts.getStructFieldSize(struct_idx, field_index);
            try std.testing.expectEqual(@as(u32, 24), size);
            const words = static_export.bytes[offset..][0..size];
            try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, words[8..16], .little));
            try std.testing.expectEqual(builtins.list.RocList.encodeCapacityForWidth(4), std.mem.readInt(u64, words[16..24], .little));
            var pointers: usize = 0;
            for (static_export.relocations) |relocation| {
                if (relocation.offset != offset) continue;
                const target = for (exports) |candidate| {
                    if (std.mem.eql(u8, candidate.symbol_name, relocation.target_symbol_name)) break candidate;
                } else return error.StaticDataSymbolNotFound;
                // The pointer sits just past a static refcount word.
                const items: usize = @intCast(@as(i64, target.symbol_offset) + relocation.addend);
                try std.testing.expectEqual(@as(u64, 0), std.mem.readInt(u64, target.bytes[items - 8 ..][0..8], .little));
                pointers += 1;
            }
            try std.testing.expectEqual(@as(usize, 1), pointers);
            frozen_lists += 1;
        }
    }
    try std.testing.expectEqual(@as(usize, 1), frozen_lists);
}

/// Checks and lowers an app over the echo platform, handing the lowered
/// program to `inspect` while it is alive.
fn lowerEchoApp(source: []const u8, comptime inspect: fn (*lir.Program.Result) HoistedConstantsTestError!usize) HoistedConstantsTestError!usize {
    const gpa = std.testing.allocator;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data = source,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        .x64linux,
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const root = coord.executableRootCheckedArtifact();
    const imports = try coord.collectImportedArtifactViews(arena, root);
    const relations = try coord.collectRelationArtifactViews(arena, root);
    const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root.root_requests.runtimeRequests());
    defer gpa.free(lir_roots);

    var lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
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
        .{
            .target_usize = base.target.TargetUsize.u64,
        },
    );
    defer lowered.deinit();
    return try inspect(&lowered.lir_result);
}

fn reachableStatementCount(result: *lir.Program.Result) HoistedConstantsTestError!usize {
    // Include initializer procedures: moving per-element code out of the runtime
    // entrypoint still makes the compiler process it (the regression in #11376).
    var statement_count: usize = 0;
    for (result.store.getProcSpecs()) |proc| {
        const body = proc.body.get() orelse continue;
        var statements = try lir.BodyClone.ReachableStmts.init(&result.store, body);
        defer statements.deinit();
        while (try statements.next()) |_| statement_count += 1;
    }
    return statement_count;
}

fn expectLowLevelAbsent(result: *const lir.Program.Result, op: lir.LIR.LowLevel) HoistedConstantsTestError!void {
    for (result.store.getCFStmts()) |stmt| {
        if (stmt == .assign_low_level and stmt.assign_low_level.op == op) return error.UnexpectedLowLevel;
    }
}

test "Boxy recursive callable evaluation templates instantiate their open result row" {
    try @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions(
        \\pick : U64 -> [A, B]
        \\pick = {
        \\    z = 0
        \\    |n| if n == z { A } else if n == 1 { B } else { pick(n - 2) }
        \\}
        \\main! = |args| {
        \\    echo!(Str.inspect(pick(args.len())))
        \\    echo!(Str.inspect(pick(args.len() + 1)))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .boxy });
}

test "computed callable aliases retain evaluation requests while proven forwards omit them" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "Aliases.roc", .data =
        \\module [computed, alias, forwarded]
        \\make : () -> (U64 -> U64)
        \\make = || |n| n + 1
        \\direct : U64 -> U64
        \\direct = |n| n
        \\computed = make()
        \\alias = computed
        \\forwarded = direct
    });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Aliases.roc", gpa);
    defer gpa.free(path);
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        var build = try @import("../compile_build.zig").BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
        defer build.deinit();
        try build.build(path);
        const artifact = build.findModuleByPath(path).?.semanticData().?.checked_artifact.?;
        var evaluated: usize = 0;
        var forwarded: usize = 0;
        for (artifact.callable_eval_templates.templates.items()) |template| {
            const requested = for (artifact.root_requests.compile_time_schedule.items()) |order| {
                if (artifact.root_requests.requests.items()[order].compile_time_root.get() == template.root) break true;
            } else false;
            if (template.forwarded_lookup != .none) {
                forwarded += 1;
                try std.testing.expect(!requested);
            } else {
                evaluated += 1;
                try std.testing.expect(requested);
                try std.testing.expect(!artifact.compile_time_roots.root(template.root).needsEvaluation(strategy));
            }
        }
        try std.testing.expectEqual(@as(usize, 2), evaluated);
        try std.testing.expectEqual(@as(usize, 1), forwarded);
    }
}

test "callable binding with alias annotation is const-evaluated" {
    // Regression test: a function-typed top-level def whose annotation
    // mentions a type alias (here `MyErr`) must still be scheduled for
    // compile-time evaluation when the alias expands to a fully concrete
    // type. The internal type store conservatively marks any type that
    // mentions an alias as needing instantiation; if the published checked
    // type inherits that flag, the def is kept template-only and silently
    // degrades to runtime construction (observed with Json.parser_camel()).
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\MyErr : [Small(Str)]
        \\
        \\make_validator = |limit| {
        \\    |n| if n > limit { Ok(n) } else { Err(Small("too small")) }
        \\}
        \\
        \\validate : I64 -> Try(I64, MyErr)
        \\validate = make_validator(0.I64)
        \\
        \\main! = |args| {
        \\    validated = match validate(List.len(args).to_i64_wrap()) {
        \\        Ok(n) => n
        \\        Err(Small(_)) => 0.I64
        \\    }
        \\    _ = validated
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    // `validate`'s result row is implicitly open, so the binding is a
    // polymorphic constant (design.md "Polymorphic Constants"): each of its
    // instances, the canonical one and `main!`'s, is evaluated and stored.
    const app_artifact = coord.appRootCheckedArtifact();
    var saw_callable_binding = false;
    for (app_artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .callable_binding) continue;
        saw_callable_binding = true;
        var instances: usize = 0;
        for (app_artifact.compile_time_roots.roots.items()) |instance| {
            const argument = instance.literal_argument orelse continue;
            if (argument.site.kind != .constant_instance or argument.site.node != @backingInt(root.id)) continue;
            instances += 1;
            // An instance root stores its function value as a node of the
            // constant store.
            if (instance.payload != .const_node) return error.CallableBindingConstFnNotStored;
        }
        if (instances == 0) return error.CallableBindingConstFnNotStored;
    }
    try std.testing.expect(saw_callable_binding);
}

test "hoisted constant crash reports original source region" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    x = 1.I64 // 0.I64
        \\    _ = x + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (!std.mem.eql(u8, entry.report.title, "Compile Time Crash")) continue;
        found = true;
        const region = entry.report.getRegionInfo() orelse return error.ComptimeCrashReportHadNoRegion;
        try std.testing.expectEqual(@as(u32, 6), region.start_line_idx);
        try std.testing.expectEqual(@as(u32, 6), region.end_line_idx);
        try std.testing.expectEqualStrings("main", entry.module_name);
    }
    try std.testing.expect(found);
}

test "inlined hoisted constant crash reports hoisted source region" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\helper : I64 -> I64
        \\helper = |n| {
        \\    x = 1.I64 // 0.I64
        \\    n + x
        \\}
        \\
        \\value = helper(41.I64)
        \\
        \\main! = |args| {
        \\    _ = value + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (!std.mem.eql(u8, entry.report.title, "Compile Time Crash")) continue;
        found = true;
        const region = entry.report.getRegionInfo() orelse return error.ComptimeCrashReportHadNoRegion;
        try std.testing.expectEqual(@as(u32, 7), region.start_line_idx);
        try std.testing.expectEqual(@as(u32, 7), region.end_line_idx);
        try std.testing.expectEqualStrings("main", entry.module_name);
    }
    try std.testing.expect(found);
}

test "hoisted pattern extraction and validation failures report original destructure regions" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    x : Try(I64, Str)
        \\    x = Err("bad")
        \\    Ok(_) = x
        \\    Ok(foo) = x
        \\    _ = foo + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found_validation = false;
    var found_extraction = false;
    var diagnostic_count: usize = 0;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (!std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) continue;
        diagnostic_count += 1;
        const region = entry.report.getRegionInfo() orelse return error.NonExhaustiveDestructureReportHadNoRegion;
        if (region.start_line_idx == 8 and region.end_line_idx == 8) {
            found_validation = true;
        } else if (region.start_line_idx == 9 and region.end_line_idx == 9) {
            found_extraction = true;
        }
        try std.testing.expectEqualStrings("main", entry.module_name);
    }
    try std.testing.expectEqual(@as(usize, 2), diagnostic_count);
    try std.testing.expect(found_validation);
    try std.testing.expect(found_extraction);
}

test "hoisted pattern extraction base match failure reports match" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    x : Try(I64, Str)
        \\    x = Err("bad")
        \\    Ok(foo) = match x {
        \\        Ok(n) => Ok(n)
        \\    }
        \\    _ = foo + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found_match = false;
    var found_destructure = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Match")) {
            found_match = true;
            try std.testing.expectEqualStrings("main", entry.module_name);
        }
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) {
            found_destructure = true;
        }
    }
    try std.testing.expect(found_match);
    try std.testing.expect(!found_destructure);
}

test "hoisted pattern extraction successful base match resolves pending diagnostics" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    x : Try(I64, Str)
        \\    x = Ok(41.I64)
        \\    Ok(foo) = match x {
        \\        Ok(n) => Ok(n)
        \\    }
        \\    _ = foo + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(!coord.hasUserErrors());
}

test "hoisted roots admit non-concrete transient locals without losing validation" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    _ = [
        \\        {
        \\            xs = []
        \\            List.len(xs).to_i64_wrap()
        \\        },
        \\        List.len(args).to_i64_wrap(),
        \\    ]
        \\    _ = {
        \\        Ok(_) = (0xFF.U32).to_u8_try()
        \\        []
        \\    }
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    try std.testing.expect(!coord.hasUserErrors());
    const artifact = coord.appRootCheckedArtifact();
    var found = false;
    var found_validation = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind == .hoisted_validation) found_validation = true;
        if (root.kind != .hoisted_constant or root.source != .hoisted) continue;
        if (root.payload != .const_node) continue;
        found = true;
    }
    try std.testing.expect(found);
    try std.testing.expect(found_validation);
}

// Repro for https://github.com/roc-lang/roc/issues/10721
test "issue 10721: compile-time known destructure of a match-returned closure resolves" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\to_u8_clamp = |limit| {
        \\    match limit.to_u8_try() {
        \\        Ok(limit_u8) => Ok(|v| if v < limit v.to_u8_wrap() else limit_u8)
        \\        Err(_) => Err(LimitTooBig)
        \\    }
        \\}
        \\
        \\f = || {
        \\    Ok(converter) = to_u8_clamp(0xFF.U32)
        \\    converter(120)
        \\}
        \\
        \\main! = |_| {
        \\    Echo.line!(Str.inspect(f()))
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    var found_non_exhaustive = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) found_non_exhaustive = true;
    }
    try std.testing.expect(!found_non_exhaustive);
    try std.testing.expect(!coord.hasUserErrors());

    const artifact = coord.appRootCheckedArtifact();
    var found_maximal_data_root = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.source != .hoisted) continue;
        if (root.kind == .hoisted_constant) found_maximal_data_root = true;
        try std.testing.expect(root.kind != .callable_binding);
        try std.testing.expect(root.kind != .hoisted_validation);
    }
    try std.testing.expect(found_maximal_data_root);
}

// Repro for https://github.com/roc-lang/roc/issues/10721
test "issue 10721: compile-time known destructure inside an effectful body resolves" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |_| {
        \\    Ok(_) = (0xFF.U32).to_u8_try()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    var found_non_exhaustive = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) found_non_exhaustive = true;
    }
    try std.testing.expect(!found_non_exhaustive);
    try std.testing.expect(!coord.hasUserErrors());

    const artifact = coord.appRootCheckedArtifact();
    var found_validation_root = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .hoisted_validation) continue;
        try std.testing.expectEqual(check.CheckedArtifact.CompileTimeRootPayload.discarded, root.payload);
        const body = root.hoisted_body orelse return error.ExpectedHoistedValidationBody;
        try std.testing.expect(body == .pattern_validation);
        try std.testing.expect(body.pattern_validation.erase_runtime);
        found_validation_root = true;
    }
    try std.testing.expect(found_validation_root);
}

test "issue 10721: compile-time validation reports a known failing destructure" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |_| {
        \\    Ok(_) = (0x1FF.U32).to_u8_try()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found_non_exhaustive = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) found_non_exhaustive = true;
    }
    try std.testing.expect(found_non_exhaustive);
}

test "issue 10892: effects and dbg before a destructure do not block compile-time validation" {
    const ok = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |_| {
        \\    Echo.line!("before")
        \\    dbg 1.I64
        \\    Ok(byte) = (0xFF.U32).to_u8_try()
        \\    Echo.line!(byte.to_str())
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{}, ok);

    const failing = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |_| {
        \\    Echo.line!("before")
        \\    dbg 1.I64
        \\    Ok(byte) = (0x1FF.U32).to_u8_try()
        \\    Echo.line!(byte.to_str())
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_errors = true, .non_exhaustive = true, .empirical = true }, failing);
}

test "guarded roots validate destructures inside runtime-controlled branches" {
    const ok = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    if List.is_empty(args) {
        \\        Echo.line!("none")
        \\    } else {
        \\        Ok(byte) = (0xFF.U32).to_u8_try()
        \\        Echo.line!(byte.to_str())
        \\    }
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{}, ok);

    const failing = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    if List.is_empty(args) {
        \\        Echo.line!("none")
        \\    } else {
        \\        Ok(byte) = (0x1FF.U32).to_u8_try()
        \\        Echo.line!(byte.to_str())
        \\    }
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_errors = true, .non_exhaustive = true, .empirical = true, .has_runtime_roots = true }, failing);
}

test "a guarded root that crashes at compile time is left to runtime" {
    const crash_helper = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\unreachable : Str -> U64
        \\unreachable = |msg| crash msg
        \\
        \\main! = |args| {
        \\    n = if List.is_empty(args) { 1 } else { unreachable("args are not supported") }
        \\    Echo.line!(n.to_str())
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_runtime_roots = true }, crash_helper);

    // The destructure's diagnostic is decided statically, exactly as when its
    // right-hand side is not compile-time known.
    const crashing_rhs = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\bad : U64 -> Try(U64, [Zero])
        \\bad = |_| crash "bad"
        \\
        \\main! = |args| {
        \\    if List.is_empty(args) {
        \\        Echo.line!("none")
        \\    } else {
        \\        Ok(n) = bad(1)
        \\        Echo.line!(n.to_str())
        \\    }
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_errors = true, .non_exhaustive = true, .has_runtime_roots = true }, crashing_rhs);
}

test "a hoisted call of a function field read from a value checking rejected reports nothing more" {
    // `f`'s right-hand side is a type mismatch, so its evaluation fails and
    // no lambda reaches `g`. Evaluating `(f.g)(1)` reads `f` first, which
    // fails with `f`'s own error: nothing beyond that mismatch is reported.
    const result = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\f : { g : U8 -> Str }
        \\f = { g: |n| n }
        \\
        \\main! = |_args| {
        \\    Echo.line!((f.g)(1))
        \\    Ok({})
        \\}
    );
    try std.testing.expect(result.has_errors);
    try std.testing.expect(!result.comptime_crash);
}

const EchoAppCheck = struct {
    has_errors: bool = false,
    non_exhaustive: bool = false,
    empirical: bool = false,
    comptime_crash: bool = false,
    has_runtime_roots: bool = false,
};

fn checkEchoApp(gpa: std.mem.Allocator, source: []const u8) HoistedConstantsTestError!EchoAppCheck {
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{ .sub_path = "main.roc", .data = source });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    var result = EchoAppCheck{ .has_errors = coord.hasUserErrors() };
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (std.mem.eql(u8, entry.report.title, "Non Exhaustive Destructure")) {
            result.non_exhaustive = true;
            if (try reportContains(gpa, entry.report, "empirically during compile-time evaluation")) result.empirical = true;
        }
        if (std.mem.eql(u8, entry.report.title, "Compile Time Crash")) result.comptime_crash = true;
    }
    for (coord.appRootCheckedArtifact().compile_time_roots.roots.items()) |root| {
        if (root.payload == .runtime) result.has_runtime_roots = true;
    }
    return result;
}

test "issue 10721: runtime-dependent callable use keeps one validating extraction root" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\to_u8_clamp = |limit| {
        \\    match limit.to_u8_try() {
        \\        Ok(limit_u8) => Ok(|v| if v < limit v.to_u8_wrap() else limit_u8)
        \\        Err(_) => Err(LimitTooBig)
        \\    }
        \\}
        \\
        \\f = |runtime_value| {
        \\    Ok(converter) = to_u8_clamp(0xFF.U32)
        \\    converter(runtime_value)
        \\}
        \\
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(f(List.len(args).to_u32_wrap())))
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    try std.testing.expect(!coord.hasUserErrors());

    const artifact = coord.appRootCheckedArtifact();
    var validating_extraction_roots: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.source != .hoisted) continue;
        if (root.kind == .hoisted_validation) return error.DuplicateValidationRoot;
        if (root.kind != .callable_binding) continue;
        const body = root.hoisted_body orelse return error.ExpectedHoistedCallableBody;
        if (body != .pattern_extraction) continue;
        try std.testing.expect(root.payload == .fn_value);
        validating_extraction_roots += 1;
    }
    try std.testing.expectEqual(@as(usize, 1), validating_extraction_roots);
}

test "a callable extraction root decides its destructure by evaluation" {
    // The root evaluates the destructure, and runtime code reads the root's
    // callable instead of running it, so the failure is found empirically.
    const failing_extraction = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\to_u8_clamp = |limit| {
        \\    match limit.to_u8_try() {
        \\        Ok(limit_u8) => Ok(|v| if v < limit v.to_u8_wrap() else limit_u8)
        \\        Err(_) => Err(LimitTooBig)
        \\    }
        \\}
        \\
        \\f = |runtime_value| {
        \\    Ok(converter) = to_u8_clamp(0x1FF.U32)
        \\    converter(runtime_value)
        \\}
        \\
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(f(List.len(args).to_u32_wrap())))
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_errors = true, .non_exhaustive = true, .empirical = true }, failing_extraction);

    // A destructure inside a function the root's callable holds runs wherever
    // runtime code calls it, so it is decided statically.
    const destructure_in_extracted_function = try checkEchoApp(std.testing.allocator,
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\f = |runtime_value| {
        \\    Ok(converter) = Ok(|v| {
        \\        Ok(small) = if v > 10 Err(TooBig) else Ok(v)
        \\        small
        \\    })
        \\    converter(runtime_value)
        \\}
        \\
        \\main! = |args| {
        \\    Echo.line!(Str.inspect(f(List.len(args).to_u32_wrap())))
        \\    Ok({})
        \\}
    );
    try std.testing.expectEqual(EchoAppCheck{ .has_errors = true, .non_exhaustive = true }, destructure_in_extracted_function);
}

test "a match on a constant with a guard selects a hoisted root" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\main! = |args| {
        \\    result = match 5.I64 {
        \\        x if x > 0 => "positive"
        \\        _ => "non-positive"
        \\    }
        \\    _ = List.len(args)
        \\    Echo.line!(result)
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(!coord.hasUserErrors());

    const artifact = coord.appRootCheckedArtifact();
    var found_hoisted_root = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind == .hoisted_constant) found_hoisted_root = true;
    }
    try std.testing.expect(found_hoisted_root);
}

test "hoisted successful call does not clear runtime reachable helper exhaustiveness" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\helper : Try(I64, Str) -> I64
        \\helper = |result|
        \\    match result {
        \\        Ok(n) => n
        \\    }
        \\
        \\main! = |args| {
        \\    x = helper(Ok(1.I64))
        \\    runtime_input = if List.len(args) == 0 {
        \\        Ok(2.I64)
        \\    } else {
        \\        Err("runtime")
        \\    }
        \\    _ = helper(runtime_input)
        \\    _ = x + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (!std.mem.eql(u8, entry.report.title, "Non Exhaustive Match")) continue;
        found = true;
        try std.testing.expectEqualStrings("main", entry.module_name);
    }
    try std.testing.expect(found);
}

test "hoisted failing call into runtime reachable helper reports static diagnostic" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\helper : Try(I64, Str) -> I64
        \\helper = |result|
        \\    match result {
        \\        Ok(n) => n
        \\    }
        \\
        \\main! = |args| {
        \\    x = helper(Err("compile-time"))
        \\    runtime_input = if List.len(args) == 0 {
        \\        Ok(2.I64)
        \\    } else {
        \\        Err("runtime")
        \\    }
        \\    _ = helper(runtime_input)
        \\    _ = x + List.len(args).to_i64_wrap()
        \\    Echo.line!("done")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);
    try std.testing.expect(coord.hasUserErrors());

    var found = false;
    var report_iter = coord.iterReports();
    while (report_iter.next()) |entry| {
        if (!std.mem.eql(u8, entry.report.title, "Non Exhaustive Match")) continue;
        found = true;
        try std.testing.expectEqualStrings("main", entry.module_name);
        try expectReportDoesNotContain(gpa, entry.report, "empirically during compile-time evaluation");
    }
    try std.testing.expect(found);
}

fn findHoistedArtifact(
    views: []const check.CheckedArtifact.ImportedModuleView,
    min_count: usize,
) ?check.CheckedArtifact.ImportedModuleView {
    for (views) |view| {
        if (view.hoisted_constants.entries.items().len >= min_count) return view;
    }
    return null;
}

fn expectCompileTimeRootKindsPresent(
    artifact: check.CheckedArtifact.ImportedModuleView,
) HoistedConstantsTestError!void {
    var saw_top_level_constant = false;
    var saw_top_level_callable = false;
    var saw_hoisted_constant = false;

    for (artifact.compile_time_roots.roots.items()) |root| {
        switch (root.kind) {
            .constant => {
                saw_top_level_constant = true;
            },
            .callable_binding => {
                saw_top_level_callable = true;
            },
            .hoisted_constant => {
                saw_hoisted_constant = true;
            },
            .hoisted_validation,
            .expect,
            .numeral_conversion,
            .quote_conversion,
            .interpolation_conversion,
            .literal_argument,
            .repl_expr,
            => {},
        }
    }

    try std.testing.expect(saw_top_level_constant);
    try std.testing.expect(saw_top_level_callable);
    try std.testing.expect(saw_hoisted_constant);
}

fn expectPendingProcedureAliasRoot(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    source_name: []const u8,
) HoistedConstantsTestError!void {
    for (artifact.top_level_values.entries.items()) |entry| {
        if (!std.mem.eql(u8, artifact.canonical_names.exportNameText(entry.source_name), source_name)) continue;
        const root_id = artifact.compile_time_roots.lookupIdByPattern(entry.pattern) orelse {
            try std.testing.expect(false);
            return;
        };
        const root = artifact.compile_time_roots.root(root_id);
        try std.testing.expectEqual(check.CheckedArtifact.CompileTimeRootKind.callable_binding, root.kind);
        try std.testing.expectEqual(check.CheckedArtifact.CompileTimeRootPayload.pending, root.payload);
        try std.testing.expect(compileTimeRequestIndexForRoot(artifact, root.id) == null);
        return;
    }
    try std.testing.expect(false);
}

fn expectExportedRuntimeEntrypoint(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
) HoistedConstantsTestError!void {
    for (artifact.root_requests.runtime_orders.items()) |root_order| {
        const root = artifact.root_requests.requests.items()[root_order];
        if (root.kind == .runtime_entrypoint and
            root.abi == .roc and
            root.exposure == .exported and
            root.procedure_binding != null)
        {
            return;
        }
    }
    return error.ExportedRuntimeEntrypointNotFound;
}

fn expectRootRequestBefore(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    before: check.CheckedArtifact.ComptimeRootId,
    after: check.CheckedArtifact.ComptimeRootId,
) HoistedConstantsTestError!void {
    const before_index = compileTimeRequestIndexForRoot(artifact, before) orelse return error.BeforeRootHadNoRequest;
    const after_index = compileTimeRequestIndexForRoot(artifact, after) orelse return error.AfterRootHadNoRequest;
    try std.testing.expect(before_index < after_index);
}

fn compileTimeRequestIndexForRoot(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    root_id: check.CheckedArtifact.ComptimeRootId,
) ?usize {
    const root = artifact.compile_time_roots.root(root_id);
    for (artifact.root_requests.compile_time_schedule.items(), 0..) |request_order, i| {
        const request = artifact.root_requests.requests.items()[request_order];
        if (rootRequestMatchesCompileTimeRoot(root, request)) return i;
    }
    return null;
}

fn rootRequestMatchesCompileTimeRoot(
    root: check.CheckedArtifact.CompileTimeRoot,
    request: check.CheckedArtifact.RootRequest,
) bool {
    if (!compileTimeRootKindMatchesRequest(root.kind, request.kind)) return false;
    if (!rootSourceMatches(root.source, request.source)) return false;
    return true;
}

fn compileTimeRootKindMatchesRequest(
    root_kind: check.CheckedArtifact.CompileTimeRootKind,
    request_kind: check.CheckedArtifact.RootRequestKind,
) bool {
    return switch (root_kind) {
        .constant, .hoisted_constant, .hoisted_validation => request_kind == .compile_time_constant,
        .callable_binding => request_kind == .compile_time_callable,
        .expect => request_kind == .test_expect,
        .repl_expr => request_kind == .repl_expr,
        .numeral_conversion, .quote_conversion, .interpolation_conversion, .literal_argument => request_kind == .compile_time_constant,
    };
}

fn rootSourceMatches(
    a: check.CheckedArtifact.RootSource,
    b: check.CheckedArtifact.RootSource,
) bool {
    if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
    return switch (a) {
        .def => |def| def == b.def,
        .expr => |expr| expr == b.expr,
        .statement => |statement| statement == b.statement,
        .required_binding => |required_binding| required_binding == b.required_binding,
        .hoisted => |hoisted| hoisted.index == b.hoisted.index and hoisted.expr == b.hoisted.expr,
        .literal => |literal| std.meta.eql(literal, b.literal),
        .literal_argument => |owner| owner == b.literal_argument,
    };
}

fn expectPatternExtractionRoots(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
) HoistedConstantsTestError!void {
    var extraction_count: usize = 0;

    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .hoisted_constant) continue;
        const body = root.hoisted_body orelse continue;
        const extraction = switch (body) {
            .expr => continue,
            .pattern_extraction => |payload| payload,
            .pattern_validation, .pattern_error, .valueless_binding => continue,
        };
        extraction_count += 1;

        try std.testing.expectEqual(extraction.result_pattern, root.source_pattern.get() orelse return error.PatternExtractionMissingSourcePattern);
        const checked_result_pattern = root.pattern.get() orelse return error.PatternExtractionMissingCheckedRootPattern;
        try std.testing.expectEqual(extraction.result_pattern, checked_result_pattern);

        // The root evaluates the match of its base expression against the
        // scrutinee pattern that lowering builds from this description.
        try std.testing.expectEqual(extraction.base_expr, root.rootExpr());
        try std.testing.expectEqual(@as(?can.CIR.Expr.Idx, null), root.evaluatedExpr());
        const parts = root.bodyParts();
        try std.testing.expectEqual(@as(?can.CIR.Expr.Idx, extraction.base_expr), parts.expr);
        try std.testing.expectEqual(@as(?can.CIR.Pattern.Idx, extraction.scrutinee_pattern), parts.pattern);

        // The extracted value is the hoisted constant of the result pattern.
        const result_const = artifact.hoisted_constants.lookupByPattern(extraction.result_pattern) orelse
            return error.PatternExtractionResultWasNotHoisted;
        try std.testing.expectEqual(root.id, result_const.root);
    }

    try std.testing.expect(extraction_count >= 4);
}

fn writeEchoPlatform(dir: anytype) HoistedConstantsTestError!void {
    try dir.createDirPath(std.testing.io, ".roc_echo_platform");
    try dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/main.roc",
        .data =
        \\platform ""
        \\    requires {} { main! : List(Str) => Try({}, [Exit(I8), ..]) }
        \\    exposes [Echo]
        \\    packages {}
        \\    provides { "roc_main": main_for_host! }
        \\    hosted { "roc_echo_line": Echo.line! }
        \\
        \\import Echo
        \\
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
        ,
    });
    try dir.writeFile(std.testing.io, .{
        .sub_path = ".roc_echo_platform/Echo.roc",
        .data =
        \\Echo := [].{
        \\    line! : Str => {}
        \\}
        ,
    });
}

fn expectReportDoesNotContain(
    allocator: std.mem.Allocator,
    report: *const @import("reporting").Report,
    needle: []const u8,
) HoistedConstantsTestError!void {
    try std.testing.expect(!try reportContains(allocator, report, needle));
}

fn reportContains(
    allocator: std.mem.Allocator,
    report: *const @import("reporting").Report,
    needle: []const u8,
) HoistedConstantsTestError!bool {
    var rendered = std.array_list.Managed(u8).init(allocator);
    defer rendered.deinit();

    var unmanaged = rendered.moveToUnmanaged();
    defer rendered = unmanaged.toManaged(allocator);

    var writer_alloc = std.Io.Writer.Allocating.fromArrayList(allocator, &unmanaged);
    defer unmanaged = writer_alloc.toArrayList();

    report.render(&writer_alloc.writer, .markdown) catch |err| switch (err) {
        error.OutOfMemory,
        error.WriteFailed,
        => return error.OutOfMemory,
    };

    return std.mem.find(u8, writer_alloc.written(), needle) != null;
}

fn findStoredCompileTimeRootI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    kind: check.CheckedArtifact.CompileTimeRootKind,
    expected: i64,
) ?check.CheckedArtifact.CompileTimeRoot {
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != kind) continue;
        if (rootStoredI64(artifact, root)) |actual| {
            if (actual == expected) return root;
        } else |_| {}
    }
    return null;
}

fn findStoredI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    expected: i64,
) ?check.CheckedArtifact.HoistedConstEntry {
    for (artifact.hoisted_constants.entries.items()) |entry| {
        if (storedI64(artifact, entry)) |actual| {
            if (actual == expected) return entry;
        } else |_| {}
    }
    return null;
}

fn countStoredHoistedI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    expected: i64,
) usize {
    var count: usize = 0;
    for (artifact.hoisted_constants.entries.items()) |entry| {
        if (storedI64(artifact, entry)) |actual| {
            if (actual == expected) count += 1;
        } else |_| {}
    }
    return count;
}

/// The hoisted constant roots that evaluate a match: a source `match`
/// expression, or the match of a pattern extraction.
fn countHoistedMatchRoots(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
) usize {
    const store = &artifact.moduleEnvConst().store;
    var count: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .hoisted_constant) continue;
        const evaluates_match = if (root.evaluatedExpr()) |evaluated| store.getExpr(evaluated) == .e_match else root.hoisted_body.? == .pattern_extraction;
        if (evaluates_match) count += 1;
    }
    return count;
}

fn countCompileTimeRootKind(
    artifact: *const check.CheckedArtifact.CheckedModuleArtifact,
    kind: check.CheckedArtifact.CompileTimeRootKind,
) usize {
    var count: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind == kind) count += 1;
    }
    return count;
}

fn expectStaticDataLiteralPresent(result: *const lir.Program.Result) HoistedConstantsTestError!void {
    for (result.store.getCFStmts()) |stmt| {
        switch (stmt) {
            .assign_literal => |assign| switch (assign.value) {
                .static_data => return,
                .i64_literal,
                .i128_literal,
                .f64_literal,
                .f32_literal,
                .dec_literal,
                .str_literal,
                .bytes_literal,
                .proc_ref,
                => {},
            },
            .init_uninitialized,
            .assign_ref,
            .dyn,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .switch_stmt,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .join,
            .jump,
            .ret,
            .crash,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            => {},
        }
    }
    return error.StaticDataLiteralNotFound;
}

fn expectStaticInitializersMaterializationOnly(result: *const lir.Program.Result) HoistedConstantsTestError!void {
    for (result.static_data_values.items) |value| {
        try std.testing.expect(result.store.getProcSpecImmediate(value.initializer.get().?).is_static_initializer);
    }
}

fn storedI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    entry: check.CheckedArtifact.HoistedConstEntry,
) HoistedConstantsTestError!i64 {
    const root = artifact.compile_time_roots.root(entry.root);
    if (root.kind != .hoisted_constant) return error.HoistedRootKindMismatch;

    const node_from_root = switch (root.payload) {
        .const_node => |node| node,
        .pending,
        .unevaluated,
        .fn_value,
        .discarded,
        .expect,
        .runtime,
        => return error.HoistedRootDidNotStoreConstNode,
    };
    const template = artifact.const_templates.get(entry.const_ref);
    const node_from_template = switch (template.state) {
        .stored_const => |stored| stored.node,
        .reserved,
        .eval_template,
        .unimplemented,
        => return error.HoistedTemplateWasNotStored,
    };
    try std.testing.expectEqual(node_from_root, node_from_template);

    return scalarConstNodeI64(artifact, node_from_root);
}

fn rootStoredI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    root: check.CheckedArtifact.CompileTimeRoot,
) HoistedConstantsTestError!i64 {
    const node = switch (root.payload) {
        .const_node => |const_node| const_node,
        .pending,
        .unevaluated,
        .fn_value,
        .discarded,
        .expect,
        .runtime,
        => return error.RootDidNotStoreConstNode,
    };
    return scalarConstNodeI64(artifact, node);
}

fn scalarConstNodeI64(
    artifact: check.CheckedArtifact.ImportedModuleView,
    node: check.CheckedArtifact.ConstNodeId,
) HoistedConstantsTestError!i64 {
    // A number is data alone, stored as its image.
    const image = artifact.const_store.imageOf(node) orelse return error.HoistedConstWasNotScalar;
    const literal = artifact.const_store.imageLiteral(image) orelse return error.HoistedConstWasNotI64;
    return switch (literal) {
        .scalar => |scalar| if (scalar == .i64) scalar.i64 else error.HoistedConstWasNotI64,
        .tag, .str => error.HoistedConstWasNotI64,
    };
}

test "issue 9733: nested expect statements remain inline" {
    // https://github.com/roc-lang/roc/issues/9733
    // Only the outer expect is an execution root. The nested expect executes as
    // part of that root and is counted through runtime test observation.
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\expect {
        \\    expect 3.I64 == 4.I64
        \\    5.I64 == 5.I64
        \\}
        \\
        \\main! = |_args| Ok({})
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const app_artifact = coord.appRootCheckedArtifact();

    try std.testing.expectEqual(
        @as(usize, 1),
        countCompileTimeRootKind(app_artifact, .expect),
    );
}

test "issue 11376: packed products stay compact in both lowering strategies" {
    const harness = @import("lower_to_lir_harness.zig");
    const Inspector = struct {
        var count: usize = 0;
        fn inspect(store: *const lir.LirStore, _: *const @import("layout").Store) harness.LowerToLirHarnessError!void {
            count = store.cfStmtCount();
        }
    };
    inline for (.{ base.SpecializationStrategy.lss, base.SpecializationStrategy.boxy }) |strategy| {
        inline for (.{ base.target.TargetUsize.u32, base.target.TargetUsize.u64 }) |target| {
            var small: usize = 0;
            inline for (.{ 4, 16 }) |count| {
                const source = std.fmt.comptimePrint(
                    \\Pair := {{ a: U8, z: U64 }}
                    \\xs = List.repeat({{ a: 3.U8, b: (17.U16, 2.5.F32), c: Pair.{{a: 9, z: 42}} }}, {d})
                    \\main! = |args| {{
                    \\    echo!(Str.inspect(List.get(xs, args.len())))
                    \\    Ok({{}})
                    \\}}
                , .{count});
                try harness.expectLirInspectionWithOptions(source, .{ .specialization_strategy = strategy, .target_usize = target, .include_internal_static_data = true }, Inspector.inspect);
                if (count == 4) small = Inspector.count else try std.testing.expectEqual(small, Inspector.count);
            }
        }
    }
}

test "issue 13609: a valueless top-level value's local functions take the value's name" {
    const gpa = std.testing.allocator;

    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try writeEchoPlatform(tmp_dir.dir);
    // `x` and `y` always crash, so each is evaluated by both a constant's root
    // and a hoisted root over the same expression, and both roots' scans
    // reach the local functions declared there. `f` captures nothing and is
    // promoted to a procedure of its own; `g` captures `k` and stays a nested
    // procedure. Each keeps the name the constant's scan gives it, which
    // begins with the constant's; the hoisted root alone has no name to give.
    // The values are evaluated at compile time, so the names are read from
    // the checked module.
    try tmp_dir.dir.writeFile(std.testing.io, .{
        .sub_path = "main.roc",
        .data =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\x = {
        \\    f = |n| n + 1
        \\    if f(1) > 0 { crash "a" } else { crash "b" }
        \\}
        \\
        \\y = {
        \\    k = 3
        \\    g = |n| n + k
        \\    if g(1) > 0 { crash "c" } else { crash "d" }
        \\}
        \\
        \\main! = |_args| {
        \\    Echo.line!("hi")
        \\    Ok({})
        \\}
        ,
    });
    const app_path = try tmp_dir.dir.realPathFileAlloc(std.testing.io, "main.roc", gpa);
    defer gpa.free(app_path);

    var arena_impl = collections.SingleThreadArena.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const builtin_modules = try sharedBuiltinModules();

    var coord = try Coordinator.init(
        gpa,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.default(gpa, arena, std.testing.io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;

    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try coord.finishCheckedProgram(.none);

    const artifact = coord.appRootCheckedArtifact();
    var hoisted_roots: usize = 0;
    var def_roots: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.source == .hoisted) hoisted_roots += 1;
        if (root.source == .def) def_roots += 1;
    }
    try std.testing.expect(hoisted_roots >= 2);
    try std.testing.expect(def_roots >= 2);

    var names: std.ArrayList(u8) = .empty;
    defer names.deinit(gpa);
    var promoted_named = false;
    for (artifact.checked_procedure_templates.promoted.items()) |entry| {
        const name = artifact.canonical_names.exportNameText(entry.source_name.get().?);
        try names.print(gpa, "  promoted {s}\n", .{name});
        if (std.mem.eql(u8, name, "x.f")) promoted_named = true;
    }
    var site_named = false;
    var site_unprefixed = false;
    for (artifact.nested_proc_sites.sites.items()) |site| {
        const name = artifact.canonical_names.exportNameText(site.source_name.get().?);
        try names.print(gpa, "  site {s}\n", .{name});
        if (std.mem.eql(u8, name, "y.g")) site_named = true;
        if (std.mem.eql(u8, name, "g")) site_unprefixed = true;
    }
    if (!promoted_named or !site_named or site_unprefixed) std.debug.print("expected `x.f` and `y.g` only; names:\n{s}", .{names.items});
    try std.testing.expect(promoted_named);
    try std.testing.expect(site_named);
    try std.testing.expect(!site_unprefixed);
}

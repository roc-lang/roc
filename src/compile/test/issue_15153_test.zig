//! repro for https://github.com/roc-lang/roc/issues/15153
//!
//! Each lambda of a deeply nested expression is a worker its module's Boxy
//! unit exports, and the unit's table needs name it to the units that read
//! them. Writing and reading those names costs in proportion to the number of
//! lambdas, and takes the same stack however deeply the lambdas nest.
const std = @import("std");
const base = @import("base");
const check = @import("check");
const compiler_identity = @import("compiler_identity");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");
const static_data_exports = @import("static_data");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const LowerToLirHarnessError = @import("lower_to_lir_harness.zig").LowerToLirHarnessError;
const is_freestanding = @import("../threading.zig").is_freestanding;

const Allocator = std.mem.Allocator;
const Artifact = check.CheckedArtifact.CheckedModuleArtifact;
const ImportedModuleView = check.CheckedArtifact.ImportedModuleView;

const TestError = LowerToLirHarnessError || std.Io.Writer.Error || error{
    LambdaNamesGrewSuperlinearly,
    LoweringStackGrewWithNesting,
};

/// How many lambdas nest, doubling each time.
const depths = [3]usize{ 64, 128, 256 };

const platform_files = [_]struct { path: []const u8, source: []const u8 }{
    .{ .path = "platform/main.roc", .source =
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
    \\        Err(_) => 1
    \\    }
    },
    .{ .path = "platform/Echo.roc", .source =
    \\Echo := [].{
    \\    line! : Str => {}
    \\}
    },
};

/// `apply(|_| apply(|_| ... 1.U64 ..., 0.U64), 0.U64)`, `depth` lambdas deep.
fn writeApp(writer: *std.Io.Writer, depth: usize) std.Io.Writer.Error!void {
    try writer.writeAll(
        \\app [main!] { pf: platform "./platform/main.roc" }
        \\
        \\import pf.Echo
        \\
        \\apply = |f, x| f(x)
        \\
        \\main! = |_args| {
        \\    a =
    );
    try writer.writeAll(" ");
    for (0..depth) |_| try writer.writeAll("apply(|_| ");
    try writer.writeAll("1.U64");
    for (0..depth) |_| try writer.writeAll(", 0.U64)");
    try writer.writeAll(
        \\
        \\    Echo.line!(Str.inspect(a))
        \\    Ok({})
        \\}
        \\
    );
}

/// Records the deepest stack address memory is requested from.
const StackWatermark = struct {
    child: Allocator,
    deepest: usize = std.math.maxInt(usize),

    fn allocator(self: *StackWatermark) Allocator {
        return .{ .ptr = self, .vtable = &.{ .alloc = alloc, .resize = resize, .remap = remap, .free = free } };
    }

    fn note(self: *StackWatermark) void {
        self.deepest = @min(self.deepest, @frameAddress());
    }

    fn alloc(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
        const self: *StackWatermark = @ptrCast(@alignCast(ctx));
        self.note();
        return self.child.rawAlloc(len, alignment, ret_addr);
    }

    fn resize(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
        const self: *StackWatermark = @ptrCast(@alignCast(ctx));
        self.note();
        return self.child.rawResize(memory, alignment, new_len, ret_addr);
    }

    fn remap(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
        const self: *StackWatermark = @ptrCast(@alignCast(ctx));
        self.note();
        return self.child.rawRemap(memory, alignment, new_len, ret_addr);
    }

    fn free(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
        const self: *StackWatermark = @ptrCast(@alignCast(ctx));
        self.child.rawFree(memory, alignment, ret_addr);
    }
};

const Measurement = struct {
    /// Bytes of the app unit's table needs, which the units calling its
    /// workers read.
    table_needs: usize = 0,
    /// Stack taken by lowering the app's unit, which writes them.
    app_stack: usize = 0,
    /// Stack taken by lowering the program's root unit, which reads
    /// them.
    root_stack: usize = 0,
};

/// Append `artifact` to `order` after every unit it depends on.
fn appendAfterDependencies(
    allocator: Allocator,
    coord: *Coordinator,
    artifact: *const Artifact,
    placed: *std.AutoHashMapUnmanaged([32]u8, void),
    order: *std.ArrayList(*const Artifact),
) (Allocator.Error || error{TestUnexpectedResult})!void {
    if ((try placed.getOrPut(allocator, artifact.key.bytes)).found_existing) return;
    const dependency_keys = try coord.unitDependencyKeys(allocator, artifact);
    defer allocator.free(dependency_keys);
    for (dependency_keys) |key| {
        const dependency = coord.checkedArtifactByKey(.{ .bytes = key }) orelse return error.TestUnexpectedResult;
        // A module with platform requirements has no unit of its own.
        if (dependency.platform_type_inputs.requirements.items().len != 0) continue;
        try appendAfterDependencies(allocator, coord, dependency, placed, order);
    }
    try order.append(allocator, artifact);
}

/// Lower the app's program as `roc build --specialize=no` does, each module's
/// unit after the units it depends on and the root unit last.
fn measure(depth: usize) TestError!Measurement {
    const boxy = @import("postcheck").Boxy;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(io, "platform");
    for (platform_files) |file| try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = file.source });
    var source: std.Io.Writer.Allocating = .init(allocator);
    defer source.deinit();
    try writeApp(&source.writer, depth);
    try tmp_dir.dir.writeFile(io, .{ .sub_path = "main.roc", .data = source.written() });
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", allocator);
    defer allocator.free(app_path);

    var builtin_modules = try eval.BuiltinModules.init(allocator, io);
    defer builtin_modules.deinit();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        &builtin_modules,
        compiler_identity.compatibilityId(),
        null,
        CoreCtx.os(allocator, allocator, io),
        .boxy,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    var arena_impl = base.SingleThreadArena.init(allocator);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();
    try coord.start();
    try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());

    const app = coord.appRootCheckedArtifact();
    const root = coord.executableRootCheckedArtifact();
    var placed: std.AutoHashMapUnmanaged([32]u8, void) = .empty;
    defer placed.deinit(allocator);
    var order: std.ArrayList(*const Artifact) = .empty;
    defer order.deinit(allocator);
    try appendAfterDependencies(allocator, &coord, app, &placed, &order);

    const views = try allocator.alloc(ImportedModuleView, order.items.len + 1);
    defer allocator.free(views);
    for (order.items, views[0..order.items.len]) |artifact, *view| view.* = check.CheckedArtifact.importedView(artifact);
    views[order.items.len] = check.CheckedArtifact.importedView(root);
    var names = try lir.CheckedPipeline.BoxyModuleNames.fromViews(allocator, views);
    defer names.deinit(allocator);
    var interfaces = lir.CheckedPipeline.BoxyExportInterfaces.init(allocator, io);
    defer interfaces.deinit();

    var measurement: Measurement = .{};
    const stack_top = @frameAddress();
    for (order.items) |artifact| {
        var watermark: StackWatermark = .{ .child = allocator };
        var unit = try boxy.run(watermark.allocator(), .{
            .modules = .{ .root = check.CheckedArtifact.loweringView(artifact), .imports = try coord.collectImportedArtifactViews(arena, artifact) },
            .roots = .{ .requests = &.{} },
            .target_usize = base.target.TargetUsize.native,
            .unit = .{ .module = .{
                .imports = &interfaces,
                .root = false,
                .names = &names,
                .hosted_bindings = try coord.libraryHostedBindings(artifact, arena),
            } },
        });
        defer unit.lir_result.deinit();
        defer unit.runtime_schemas.deinit();
        defer static_data_exports.deinitStaticData(watermark.allocator(), unit.static_data);
        defer if (unit.retained) |retained| retained.deinit();
        try interfaces.putUnit(&unit.lir_result);
        if (artifact != app) continue;

        var needs = unit.lir_result.boxy_table_needs.valueIterator();
        while (needs.next()) |bytes| measurement.table_needs += bytes.len;
        measurement.app_stack = stack_top - watermark.deepest;
    }

    const root_requests = try lir.CheckedPipeline.selectPlatformEntrypointRoots(allocator, root.root_requests.runtimeRequests());
    defer allocator.free(root_requests);
    var watermark: StackWatermark = .{ .child = allocator };
    var unit = try boxy.run(watermark.allocator(), .{
        .modules = .{
            .root = check.CheckedArtifact.loweringViewWithRelations(root, try coord.collectRelationArtifactViews(arena, root)),
            .imports = try coord.collectImportedArtifactViews(arena, root),
        },
        .roots = .{ .requests = root_requests },
        .target_usize = base.target.TargetUsize.native,
        .unit = .{ .module = .{ .imports = &interfaces, .root = true, .names = &names } },
    });
    defer unit.lir_result.deinit();
    defer unit.runtime_schemas.deinit();
    defer static_data_exports.deinitStaticData(watermark.allocator(), unit.static_data);
    defer if (unit.retained) |retained| retained.deinit();
    measurement.root_stack = stack_top - watermark.deepest;
    return measurement;
}

/// Fail when the bytes grow by more over the second doubling of the depth
/// than three times what they grew over the first. Linear growth doubles
/// between the two, and quadratic growth quadruples.
fn expectLinear(label: []const u8, bytes: [3]usize) error{LambdaNamesGrewSuperlinearly}!void {
    const first_stretch = bytes[1] -| bytes[0];
    const second_stretch = bytes[2] -| bytes[1];
    if (second_stretch > first_stretch * 3) {
        std.debug.print("{s}: {d}, {d} and {d} bytes at {d}, {d} and {d} nested lambdas\n", .{
            label, bytes[0], bytes[1], bytes[2], depths[0], depths[1], depths[2],
        });
        return error.LambdaNamesGrewSuperlinearly;
    }
}

/// Fail when lowering's stack use follows the depth: fewer bytes per added
/// lambda than any stack frame takes are allowed.
fn expectFlatStack(label: []const u8, shallow: usize, deep: usize) error{LoweringStackGrewWithNesting}!void {
    const added_lambdas = depths[2] - depths[0];
    if (deep -| shallow > added_lambdas * 16) {
        std.debug.print("{s}: {d} bytes of stack at {d} nested lambdas and {d} at {d}\n", .{ label, shallow, depths[0], deep, depths[2] });
        return error.LoweringStackGrewWithNesting;
    }
}

test "issue 15153: naming nested lambdas between boxy units grows linearly with their number" {
    if (is_freestanding) return error.SkipZigTest;
    var table_needs: [3]usize = undefined;
    for (depths, &table_needs) |depth, *bytes| bytes.* = (try measure(depth)).table_needs;
    try std.testing.expect(table_needs[0] != 0);
    try expectLinear("table needs", table_needs);
}

test "issue 15153: lowering nested lambdas under boxy takes the same stack at every depth" {
    if (is_freestanding) return error.SkipZigTest;
    const shallow = try measure(depths[0]);
    const deep = try measure(depths[2]);
    try expectFlatStack("the root unit's lowering", shallow.root_stack, deep.root_stack);
    try expectFlatStack("the app unit's lowering", shallow.app_stack, deep.app_stack);
}

//! Regression test for issue #11259: a typed string literal whose nominal type
//! has an ill-typed `from_quote` must report the error in the method instead
//! of reaching Monotype lowering with an unresolved dispatch plan.
//! repro for https://github.com/roc-lang/roc/issues/11259

const std = @import("std");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const BuildEnv = compile_build.BuildEnv;

test "issue 11259: typed string literal with an ill-typed from_quote reports rather than aborting publication" {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();

    try tmp_dir.dir.writeFile(io, .{
        .sub_path = "Repro.roc",
        .data =
        \\Tag := [Tag(Str)].{
        \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
        \\    from_quote = !|str| Ok(Tag(str))
        \\}
        \\
        \\single = "Roc".Tag
        \\
        \\multi =
        \\    \\line one
        \\    \\line two
        \\    .Tag
        \\
        ,
    });

    const cwd = try tmp_dir.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const module_path = try tmp_dir.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(module_path);

    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build_env.deinit();
    try build_env.build(module_path);

    const drained = try build_env.drainReports();
    defer build_env.freeDrainedReports(drained);

    var found_method_error = false;
    for (drained) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Operator Used On Function")) found_method_error = true;
        }
    }
    try std.testing.expect(found_method_error);
}

const rejected_quote_method =
    \\Tag := [Tag(Str)].{
    \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
    \\    from_quote = !|str| Ok(Tag(str))
    \\}
    \\
;

test "issue 11259: shared rejected conversions poison enclosing roots and preserve independent constants" {
    try expectConversionRecovery(rejected_quote_method ++
        \\bad = ["one".Tag, "two".Tag]
        \\good = 123.U64
        \\
    , null, .{ .rejections = 2 });
}

test "issue 11259: aliases of rejected conversions preserve independent constants" {
    try expectConversionRecovery(rejected_quote_method ++
        \\alias = bad
        \\bad = "one".Tag
        \\good = 123.U64
        \\
    , null, .{ .rejections = 1 });
}

test "issue 11259: a conversion selected before its method body is rejected does not evaluate" {
    try expectConversionRecovery("bad = \"one\".Tag\n" ++ rejected_quote_method ++
        \\good = 123.U64
        \\
    , null, .{ .rejections = 1 });
}

test "issue 11259: an imported rejected conversion preserves independent constants" {
    try expectConversionRecovery(
        \\import Broken
        \\bad : Broken.Tag
        \\bad = "one"
        \\good = 123.U64
        \\
    , "module [Tag]\n" ++ rejected_quote_method, .{ .rejections = 1 });
}

test "issue 11259: a rejected numeral conversion preserves independent constants" {
    try expectConversionRecovery(
        \\Tag := [Tag(U64)].{
        \\    from_numeral : Numeral -> Try(Tag, [InvalidNumeral(Str)])
        \\    from_numeral = !|_| Ok(Tag(0))
        \\}
        \\bad = 1.Tag
        \\good = 123.U64
        \\
    , null, .{ .rejections = 1 });
}

test "issue 11259: valid conversions still evaluate" {
    try expectConversionRecovery(
        \\Tag := [Tag(Str)].{
        \\    from_quote : Str -> Try(Tag, [BadQuotedBytes(Str)])
        \\    from_quote = |str| Ok(Tag(str))
        \\}
        \\value = "one".Tag
        \\good = 123.U64
        \\
    , null, .{ .rejections = 0 });
}

test "issue 11259: recovery preserves an independent recursive constant" {
    try expectConversionRecovery(rejected_quote_method ++
        \\Node := { next : {} -> Node }
        \\recursive : Node
        \\recursive = { next: |_| recursive }
        \\bad = "one".Tag
        \\good = 123.U64
        \\
    , null, .{ .rejections = 1, .independent_expr = "{ next: |_| recursive }" });
}

test "issue 11259: diagnostic propagation reaches a cycle through a delayed body" {
    try expectConversionRecovery(rejected_quote_method ++
        \\Node := { next : {} -> Node, value : Tag }
        \\alias = recursive
        \\recursive : Node
        \\recursive = { next: |_| recursive, value: "one".Tag }
        \\good = 123.U64
        \\
    , null, .{ .rejections = 1 });
}

test "issue 11259: rejected conversions remain lowerable runtime errors" {
    const harness = @import("lower_to_lir_harness.zig");
    for ([_]@import("base").SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try harness.expectLowersToLirWithOptions(rejected_quote_method ++
            \\main! = |_args| {
            \\    _ = "one".Tag
            \\    Ok({})
            \\}
            \\
        , .{ .allow_user_errors = true, .specialization_strategy = strategy });
    }
}

const RecoveryExpectation = struct {
    rejections: usize,
    independent_expr: ?[]const u8 = null,
};

const ConversionRecoveryError = compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    error{ TestExpectedEqual, TestUnexpectedResult };

fn expectConversionRecovery(source: []const u8, imported_source: ?[]const u8, expected: RecoveryExpectation) ConversionRecoveryError!void {
    const expected_rejections = expected.rejections;
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const module_source = try std.mem.concat(gpa, u8, &.{ "module []\n", source });
    defer gpa.free(module_source);
    try tmp.dir.writeFile(io, .{ .sub_path = "Repro.roc", .data = module_source });
    if (imported_source) |imported| try tmp.dir.writeFile(io, .{ .sub_path = "Broken.roc", .data = imported });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Repro.roc", gpa);
    defer gpa.free(path);
    var build = try BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, .lss);
    defer build.deinit();
    try build.build(path);
    const reports = try build.drainReports();
    defer build.freeDrainedReports(reports);
    var method_errors: usize = 0;
    for (reports) |module_reports| {
        for (module_reports.reports) |report| {
            if (std.mem.eql(u8, report.title, "Operator Used On Function")) {
                method_errors += 1;
            } else {
                // Recovery must not add a secondary compile-time crash.
                if (report.severity != .warning) std.debug.print("unexpected report: {s}\n", .{report.title});
                try std.testing.expectEqual(.warning, report.severity);
            }
        }
    }
    try std.testing.expectEqual(@as(usize, if (expected_rejections == 0) 0 else 1), method_errors);

    const artifact = build.findModuleByPath(path).?.semanticData().?.checked_artifact.?;
    const store = &artifact.moduleEnvConst().store;
    var rejected: usize = 0;
    for (artifact.static_dispatch_plans.plans.items()) |plan| {
        if (plan.resolution == .checked_error) rejected += 1;
    }
    try std.testing.expectEqual(expected_rejections, rejected);

    var found_good = false;
    var found_independent = expected.independent_expr == null;
    var completed_conversions: usize = 0;
    for (artifact.compile_time_roots.roots.items()) |root| {
        const root_node: u32 = switch (root.source) {
            .literal => |literal| literal.node(),
            // A literal argument root converts its literal at its edge and
            // evaluates no node of the module's bodies.
            .literal_argument => continue,
            .def, .expr, .statement, .required_binding, .hoisted => @backingInt(root.rootExpr()),
        };
        const region = store.getNodeRegion(@fromBackingInt(root_node));
        const expr_source = module_source[region.start.offset..region.end.offset];
        const independent = if (expected.independent_expr) |text| std.mem.eql(u8, expr_source, text) else false;
        if (independent) {
            try std.testing.expect(root.payload == .const_node);
            try std.testing.expect(artifact.const_store.get(root.payload.const_node) != .checked_error);
            found_independent = true;
        }
        // Every other constant evaluated at compile time reaches the rejected
        // code and stores the crash, without reporting the problem a second
        // time.
        if (expected_rejections != 0 and !independent and !std.mem.eql(u8, expr_source, "123.U64") and
            root.kind == .constant and root.request_eligibility == .eligible)
        {
            try std.testing.expect(root.payload == .const_node);
            try std.testing.expect(artifact.const_store.get(root.payload.const_node) == .checked_error);
        }
        if (std.mem.eql(u8, expr_source, "123.U64")) {
            try std.testing.expectEqual(.eligible, root.request_eligibility);
            try std.testing.expect(root.payload == .const_node);
            found_good = true;
        }
        if (root.kind == .quote_conversion and root.payload == .const_node and
            artifact.const_store.get(root.payload.const_node) != .checked_error) completed_conversions += 1;
    }
    try std.testing.expect(found_good);
    try std.testing.expect(found_independent);
    try std.testing.expectEqual(@as(usize, if (expected_rejections == 0) 1 else 0), completed_conversions);
}

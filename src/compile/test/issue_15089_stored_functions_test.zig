//! Tests that a top-level constant whose value holds functions is evaluated
//! and stored without an annotation, under both specialization strategies.
//!
//! A constant that is not stored has its body expanded at each read, so a
//! chain of constants that each read the one before twice would double the
//! work at each link, and a crash in a constant nothing reads would go
//! unreported.

const std = @import("std");
const base = @import("base");
const lir = @import("lir");
const roc_target = @import("roc_target");
const compile_build = @import("../compile_build.zig");
const harness = @import("lower_to_lir_harness.zig");

const TestError = harness.LowerToLirHarnessError || compile_build.InitError || compile_build.BuildRootError ||
    std.Io.Dir.WriteFileError || std.Io.Dir.RealPathFileAllocError ||
    std.mem.Allocator.Error ||
    error{ TestExpectedEqual, TestUnexpectedResult };

/// Build a module whose `links` unannotated records each store both functions
/// of the record before, and whose last constant calls one of them. Every
/// constant must be stored, so reading one never expands its body.
fn expectChainStored(links: usize, strategy: base.SpecializationStrategy) TestError!void {
    const gpa = std.testing.allocator;
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();

    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\module [result]
        \\
        \\step : U64 -> U64
        \\step = |n| n + 1
        \\
        \\h0 = { a: step, b: |n| step(n) + 1 }
        \\
    );
    for (1..links) |i| try source.print(gpa, "h{d} = {{ a: h{d}.b, b: h{d}.a }}\n", .{ i, i - 1, i - 1 });
    try source.print(gpa, "\nresult : U64\nresult = (h{d}.a)(40)\n", .{links - 1});
    try tmp.dir.writeFile(io, .{ .sub_path = "Stored.roc", .data = source.items });
    const cwd = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(cwd);
    const path = try tmp.dir.realPathFileAlloc(io, "Stored.roc", gpa);
    defer gpa.free(path);

    var build = try compile_build.BuildEnv.init(gpa, .single_threaded, 1, roc_target.RocTarget.detectNative(), cwd, io, strategy);
    defer build.deinit();
    try build.build(path);
    const coord = build.coordinator.?;
    try std.testing.expect(!coord.hasUserErrors());
    const artifact = artifact: {
        var packages = coord.packages.iterator();
        while (packages.next()) |package| {
            for (package.value_ptr.*.modules.items) |*module| {
                if (std.mem.eql(u8, module.name, "Stored")) break :artifact module.checkedArtifact().?;
            }
        }
        return error.TestUnexpectedResult;
    };

    var constants: usize = 0;
    var found_result = false;
    for (artifact.compile_time_roots.roots.items()) |root| {
        if (root.kind != .constant) continue;
        constants += 1;
        try std.testing.expectEqual(.eligible, root.request_eligibility);
        const payload = root.payloadFor(strategy);
        try std.testing.expect(payload == .const_node);
        const image = artifact.const_store.image(artifact.const_store.imageOf(payload.const_node) orelse continue);
        const expected: u64 = if (links % 2 == 1) 41 else 42;
        if (std.mem.readInt(u64, image.bytes[0..8], .little) == expected) found_result = true;
    }
    try std.testing.expectEqual(links + 1, constants);
    try std.testing.expect(found_result);
}

test "issue 15089: unannotated constants that hold functions are stored (lss)" {
    try expectChainStored(9, .lss);
    try expectChainStored(60, .lss);
}

test "issue 15089: unannotated constants that hold functions are stored (boxy)" {
    try expectChainStored(9, .boxy);
    try expectChainStored(60, .boxy);
}

/// What lambda-set instance discovery numbers when a program reads the last
/// of `links` constants, each a function made from the one before.
fn numberedTerms(links: usize) TestError!usize {
    const gpa = std.testing.allocator;
    var source: std.ArrayList(u8) = .empty;
    defer source.deinit(gpa);
    try source.appendSlice(gpa,
        \\make : (U64 -> U64) -> (U64 -> U64)
        \\make = |f| |n| f(n) + 1
        \\
        \\h0 : U64 -> U64
        \\h0 = |n| n
        \\
    );
    for (1..links) |i| try source.print(gpa, "h{d} : U64 -> U64\nh{d} = make(h{d})\n", .{ i, i, i - 1 });
    try source.print(gpa, "\nmain! = |args| {{\n    echo!(h{d}(List.len(args)).to_str())\n    Ok({{}})\n}}\n", .{links - 1});
    var metrics: lir.CheckedPipeline.WorkMetrics = .{};
    try harness.expectLowersToLirWithOptions(source.items, .{ .work_metrics_out = &metrics });
    // Each link holds a different function, so each is an instance.
    try std.testing.expect(metrics.lambda_instances >= links - 1);
    return metrics.lambda_instance_terms;
}

test "issue 15089: telling apart a chain of functions made from functions is linear work" {
    const at_16 = try numberedTerms(16);
    const at_32 = try numberedTerms(32);
    const at_64 = try numberedTerms(64);
    try std.testing.expect(at_32 > at_16);
    try std.testing.expect(at_64 - at_32 <= 2 * (at_32 - at_16) + 8);
}

const unread_crash_source =
    \\step : U64 -> U64
    \\step = |n| n + 1
    \\
    \\limit : U64
    \\limit = 0
    \\
    \\checked_limit : U64 -> U64
    \\checked_limit = |n| if n == 0 { crash "limit must not be zero" } else n
    \\
    \\handlers = { step: step, size: checked_limit(limit) }
    \\
    \\main! = |_args| Ok({})
;

fn expectReportsUnreadCrash(strategy: base.SpecializationStrategy) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(unread_crash_source, .{
        .specialization_strategy = strategy,
        .allow_user_errors = true,
        .expected_report_title = "Compile Time Crash",
    });
}

test "issue 15089: a crash in an unread, unannotated constant that holds a function is reported (lss)" {
    try expectReportsUnreadCrash(.lss);
}

test "issue 15089: a crash in an unread, unannotated constant that holds a function is reported (boxy)" {
    try expectReportsUnreadCrash(.boxy);
}

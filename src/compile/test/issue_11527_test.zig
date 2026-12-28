//! Regression for #11527: reading a small uniform compile-time list constant
//! must not construct the list again, and so allocate, at every use.

const std = @import("std");
const base = @import("base");
const compiler_identity = @import("compiler_identity");
const eval = @import("eval");
const lir = @import("lir");
const roc_target = @import("roc_target");
const CoreCtx = @import("ctx").CoreCtx;
const Coordinator = @import("../coordinator.zig").Coordinator;
const is_freestanding = @import("../threading.zig").is_freestanding;
const harness = @import("lower_to_lir_harness.zig");

fn countLowLevelOps(result: *const lir.Program.Result, op: lir.LIR.LowLevel) usize {
    var count: usize = 0;
    for (result.store.getCFStmts()) |stmt| {
        if (stmt == .assign_low_level and stmt.assign_low_level.op == op) count += 1;
    }
    return count;
}

fn expectConstantListNotRebuilt(target: lir.CheckedPipeline.TargetConfig) (harness.LowerToLirHarnessError || error{SkipZigTest})!void {
    if (is_freestanding) return error.SkipZigTest;
    const allocator = std.testing.allocator;
    const io = std.testing.io;
    var tmp_dir = std.testing.tmpDir(.{});
    defer tmp_dir.cleanup();
    try tmp_dir.dir.createDirPath(io, ".roc_echo_platform");
    const files = [_]struct { path: []const u8, source: []const u8 }{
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
        .{ .path = "main.roc", .source =
        \\app [main!] { pf: platform "./.roc_echo_platform/main.roc" }
        \\import pf.Echo
        \\space_bytes : List(U8)
        \\space_bytes = [32]
        \\main! = |args| {
        \\    n = List.len(args)
        \\    Echo.line!(Str.inspect(List.get(space_bytes, n)))
        \\    Echo.line!(Str.inspect(List.get(space_bytes, n + 1)))
        \\    Ok({})
        \\}
        },
    };
    for (files) |file| try tmp_dir.dir.writeFile(io, .{ .sub_path = file.path, .data = file.source });
    const app_path = try tmp_dir.dir.realPathFileAlloc(io, "main.roc", allocator);
    defer allocator.free(app_path);

    var builtin_modules = try eval.BuiltinModules.init(allocator, std.testing.io);
    defer builtin_modules.deinit();
    var coord = try Coordinator.init(
        allocator,
        .single_threaded,
        1,
        roc_target.RocTarget.detectNative(),
        &builtin_modules,
        compiler_identity.compiler_compatibility_id,
        null,
        CoreCtx.os(allocator, allocator, io),
        .lss,
    );
    defer coord.deinit();
    coord.enable_hosted_transform = true;
    var arena = base.SingleThreadArena.init(allocator);
    defer arena.deinit();
    try coord.start();
    try coord.discoverAppFromPath(arena.allocator(), .{ .entry_path = app_path });
    try coord.coordinatorLoop();
    try std.testing.expect(!coord.hasUserErrors());

    coord.runtime_lowering = .{ .target = target };
    try coord.finishCheckedProgram(.executable_artifacts);
    try std.testing.expect(!coord.hasUserErrors());
    const session = &coord.program_session.?;
    // The `.boxy` evaluator completed `space_bytes` before the Solved
    // program was specialized, so that program restores the stored value
    // and the runtime consumer continues it (design.md "Compile-Time
    // Evaluation Under `.lss`").
    try std.testing.expect(session.runtime_stages == .evaluation);
    try std.testing.expect(space_bytes_evaluated: {
        for (coord.appRootCheckedArtifact().compile_time_roots.roots.items()) |root| {
            if (root.kind == .constant and root.payload == .const_node) break :space_bytes_evaluated true;
        }
        break :space_bytes_evaluated false;
    });

    var runtime = try session.takeRuntime(allocator, session.runtime_roots, target);
    defer runtime.deinit();

    // A one-byte immutable constant rides in static data, so reading it must
    // not reserve and fill a fresh list per use. `list_with_capacity` and
    // `list_append_unsafe` are the repeat loop a uniform list's construction
    // lowers to; any occurrence in the runtime program means the constant is
    // reallocated as it is read.
    // https://github.com/roc-lang/roc/issues/11527
    try std.testing.expectEqual(@as(usize, 0), countLowLevelOps(&runtime.lir_result, .list_with_capacity));
    try std.testing.expectEqual(@as(usize, 0), countLowLevelOps(&runtime.lir_result, .list_append_unsafe));
    // The reads are still served, from immutable data: a static-data slot,
    // or a packed byte literal backed by static bytes.
    try std.testing.expect(countStaticListReads(&runtime.lir_result) > 0);
}

fn countStaticListReads(result: *const lir.Program.Result) usize {
    var count: usize = 0;
    for (result.store.getCFStmts()) |stmt| {
        if (stmt != .assign_literal) continue;
        switch (stmt.assign_literal.value) {
            .static_data, .bytes_literal => count += 1,
            .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .proc_ref => {},
        }
    }
    return count;
}

test "issue 11527: a dev build does not rebuild a small uniform compile-time list constant at every use" {
    try expectConstantListNotRebuilt(.{ .inline_mode = .wrappers, .spec_constr_clone_inlining = .no_calls });
}

test "issue 11527: an optimized build does not rebuild a small uniform compile-time list constant at every use" {
    try expectConstantListNotRebuilt(.{ .inline_mode = .wrappers, .spec_constr_clone_inlining = .all_calls, .inline_expects = .omit });
}

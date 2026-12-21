//! Shared driver for the build fuzzers: generate a typed module and its
//! platform/app wrapper, then check it and lower every platform entrypoint to
//! LIR the way the `roc` command of the input's compiler configuration
//! (`CompileConfig.Build`) does.

const std = @import("std");
const build_options = @import("build_options");
const builtin = @import("builtin");
const base = @import("base");
const lir = @import("lir");
const BuildWrapperGenerator = @import("BuildWrapperGenerator.zig");
const CompileConfig = @import("CompileConfig.zig");
const FuzzHarness = @import("FuzzHarness.zig");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

/// What the generated program is allowed to contain.
pub const Mode = enum {
    /// Only well-typed programs: any blocking report is a failure.
    well_typed,
    /// Programs where a few constructs are written so that checking rejects
    /// them. A rejected program must still lower to LIR, with checked
    /// crashes in place of the rejected code.
    type_errors,
};

/// Print the compiler configuration `input` selects, as the `roc` command it
/// mirrors.
pub fn describe(input: []const u8) void {
    var reader = FuzzReader.init(input);
    CompileConfig.Build.draw(&reader).print();
}

pub fn run(buf: [*]u8, len: isize, debug: bool, mode: Mode) void {
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        if (!builtin.fuzz or debug) {
            _ = build_options.debugGpaOk(gpa_impl.deinit());
        }
    }
    const gpa = if (builtin.fuzz and !debug) base.defaultGpa() else gpa_impl.allocator();

    const input = buf[0..@intCast(len)];
    var reader = FuzzReader.init(input);
    const config = CompileConfig.Build.draw(&reader);
    const selected_target = config.target;

    var module_generator = TypedCodeGenerator.init(gpa, &reader);
    defer module_generator.deinit();
    switch (mode) {
        .well_typed => {},
        .type_errors => module_generator.allowTypeErrors(reader.intRangeAtMost(u8, 1, 3)),
    }
    module_generator.generateModules() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during shared typed module generation"),
    };

    var wrapper_generator = BuildWrapperGenerator.init(gpa, &reader, &module_generator);
    defer wrapper_generator.deinit();
    wrapper_generator.generate(selected_target) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during build wrapper generation"),
    };

    const module_count = module_generator.moduleCount();
    var generated_files_buf: [TypedCodeGenerator.max_modules + 2]FuzzHarness.GeneratedFile = undefined;
    for (0..module_count) |index| {
        generated_files_buf[index] = .{ .name = module_generator.moduleFileName(index), .source = module_generator.moduleOutput(index) };
    }
    const app_index = module_count;
    generated_files_buf[app_index] = .{ .name = wrapper_generator.getAppFileName(), .source = wrapper_generator.getAppOutput() };
    generated_files_buf[app_index + 1] = .{ .name = wrapper_generator.getPlatformFileName(), .source = wrapper_generator.getPlatformOutput() };
    const generated_files = generated_files_buf[0 .. module_count + 2];
    if (debug) {
        std.debug.print("Input length: {d}, bytes consumed: {d}\n", .{ input.len, reader.position });
        FuzzHarness.printGeneratedFiles(generated_files);
    }

    const type_error_sites = module_generator.typeErrorSites();
    if (debug) {
        for (type_error_sites) |site| {
            switch (site.err) {
                .wrong_type => |wrong| {
                    var written_buf: std.ArrayList(u8) = .empty;
                    defer written_buf.deinit(gpa);
                    var expected_buf: std.ArrayList(u8) = .empty;
                    defer expected_buf.deinit(gpa);
                    module_generator.writeTypeTo(&written_buf, gpa, wrong.written) catch {};
                    module_generator.writeTypeTo(&expected_buf, gpa, wrong.expected) catch {};
                    std.debug.print("Wrote a {s} construct where {s} is required", .{ written_buf.items, expected_buf.items });
                },
                .optional_access_of_required_field,
                .required_access_of_optional_field,
                .unset_of_required_field,
                .effectful_top_level_value,
                .self_import,
                .import_cycle,
                .undeclared_value,
                .undeclared_type,
                .missing_method,
                .wrong_arity,
                .missing_or_extra_field,
                .unknown_nominal_tag,
                .mutual_top_level_values,
                .wrong_type_interpolation,
                .bare_optional_access,
                .open_row_mismatch,
                => std.debug.print("Wrote a rejected construct: {s}", .{@tagName(site.err)}),
            }
            std.debug.print(", at {s} byte {d}\n", .{ module_generator.moduleFileName(site.module), site.output_offset });
        }
    }

    const fuzz_io = std.Io.Threaded.global_single_threaded.io();
    const tmp_root = switch (mode) {
        .well_typed => "/tmp/roc-fuzz-build",
        .type_errors => "/tmp/roc-fuzz-build-errors",
    };
    const abs_paths = FuzzHarness.writeGeneratedFiles(gpa, fuzz_io, tmp_root, generated_files) catch @panic("failed to write generated build fuzz source");
    defer FuzzHarness.cleanGeneratedDirs(fuzz_io, tmp_root);
    defer FuzzHarness.freeGeneratedPaths(gpa, abs_paths);

    const cwd = std.Io.Dir.cwd().realPathFileAlloc(fuzz_io, ".", gpa) catch @panic("failed to resolve cwd");
    defer gpa.free(cwd);

    var build_env = CompileConfig.initBuildEnv(gpa, fuzz_io, cwd, config.strategy) catch @panic("OOM during BuildEnv init");
    defer build_env.deinit();

    FuzzHarness.isolatePackages(&build_env, tmp_root);

    build_env.discoverDependencies(abs_paths[app_index]) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during generated app discovery"),
        else => @panic("generated build fuzz app failed dependency discovery"),
    };

    build_env.setTarget(selected_target);
    build_env.setPostCheckPublicationMode(.executable_artifacts);
    // The runtime consumer is declared before checking, as the CLI declares
    // it, so compile-time evaluation lowers the program once for both and
    // retains the session the runtime lowering below continues.
    const runtime_lowering = config.runtimeLowering();
    build_env.setRuntimeLowering(runtime_lowering);
    build_env.compileDiscovered() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during generated app checking"),
        else => {},
    };

    // A position's generated type is not always a real constraint (an
    // unannotated record field can hold any type), so a program with an
    // ill-typed expression may still check cleanly. Either way it must lower.
    if (type_error_sites.len == 0) {
        FuzzHarness.assertNoBlockingReports(&build_env, debug, generated_files, "generated build fuzz app produced blocking report") catch |err| switch (err) {
            error.OutOfMemory => @panic("OOM while draining generated app reports"),
        };
    }

    // Every rejection, import cycles included, leaves the app checked, so the
    // program must exist and lower.
    if (!build_env.executable_artifacts_finalized) {
        if (!debug) FuzzHarness.printGeneratedFiles(generated_files);
        @panic("generated build fuzz app finished checking without a program");
    }

    // As `lowerCheckedSourceToLir` does for every command: the platform
    // entrypoints, taken from the checked program's retained session.
    const root_checked = build_env.executableRootCheckedArtifact();
    const lir_roots = lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root_checked.root_requests.runtime_requests.items()) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM while selecting LIR roots"),
    };
    defer gpa.free(lir_roots);

    const session = build_env.runtimeProgramSession() orelse unreachable; // runtime lowering is configured above
    var lowered = session.takeRuntime(
        gpa,
        .{
            .requests = lir_roots,
            .include_provided_data_exports = runtime_lowering.include_provided_data_exports,
            .include_internal_static_data = runtime_lowering.include_internal_static_data,
        },
        runtime_lowering.target,
    ) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during generated app checked-to-LIR lowering"),
        error.HostedFunctionNotBound => @panic("generated app declared a hosted function its platform header did not bind"),
        else => std.debug.panic("generated app runtime lowering failed: {s}", .{@errorName(err)}),
    };
    defer lowered.deinit();
}

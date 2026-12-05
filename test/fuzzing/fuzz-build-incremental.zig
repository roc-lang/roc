//! Stateful incremental-cache fuzzer with an exact cold-vs-warm oracle.
//!
//! Generates a well-typed multi-module Roc program and platform/app wrapper,
//! runs an initial cached build in a fresh per-iteration cache directory, then
//! performs 1 to 4 stateful steps against the same warm cache:
//!   - `rebuild_unchanged`: rebuild identical sources against the warm cache
//!   - `edit_module`: mutate one generated module (comment, whitespace, or new
//!     top-level value using generated symbols only), write it, and rebuild
//!   - `switch_command`: toggle between `check` (`.none` publication) and
//!     `build`/`run` (`.executable_artifacts` + runtime lowering)
//!   - `switch_strategy`: flip `.boxy` <-> `.lss` on the same cache
//!   - `sibling_app`: generate and write a second sibling app importing the
//!     same generated modules and platform, and build it against the warm cache
//!
//! After the initial build and after every step, runs an independent COLD
//! build (`cache_manager = null`, fresh `BuildEnv`) of the exact same current
//! sources and configuration, and asserts:
//!   - identical reports (blocking status, severities, and titles)
//!   - for lowering steps: identical lowered LIR procedures
//!     (`lir.DebugPrint.writeProc`), identical `static_data_values`
//!     (count, layouts, initializers), and identical `frozen_static_data`
//!     symbol names and bytes.
//!
//! Every iteration creates and cleans up its own `/tmp/roc-fuzz-build-incremental/<pid>*`
//! directories so disk usage never grows across AFL++ runs.
//!
//! To build just the repro executable:
//!   zig build build-repro-build-incremental
//!
//! To run one input:
//!   ./zig-out/bin/repro-build-incremental --verbose <seed_file>

const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const base = @import("base");
const compile = @import("compile");
const lir = @import("lir");
const roc_target = @import("roc_target");
const BuildWrapperGenerator = @import("BuildWrapperGenerator.zig");
const CompileConfig = @import("CompileConfig.zig");
const FuzzHarness = @import("FuzzHarness.zig");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

const tmp_root = "/tmp/roc-fuzz-build-incremental";
const max_steps: usize = 4;

const StepKind = enum(u8) {
    rebuild_unchanged = 0,
    edit_module = 1,
    switch_command = 2,
    switch_strategy = 3,
    sibling_app = 4,

    fn draw(reader: *FuzzReader) StepKind {
        const count = @typeInfo(StepKind).@"enum".field_names.len;
        return @fromBackingInt(@intCast(reader.intRangeLessThan(u8, 0, count)));
    }
};

const CommandMode = enum {
    lower,
    check,
};

const Plan = struct {
    initial_config: CompileConfig.Build,
    step_count: usize,
    steps: [max_steps]StepKind,

    fn draw(reader: *FuzzReader) Plan {
        const initial_config = CompileConfig.Build.draw(reader);
        const step_count = reader.intRangeAtMost(usize, 1, max_steps);
        var steps: [max_steps]StepKind = undefined;
        for (0..step_count) |i| {
            steps[i] = StepKind.draw(reader);
        }
        return .{
            .initial_config = initial_config,
            .step_count = step_count,
            .steps = steps,
        };
    }

    fn print(self: *const Plan) void {
        self.initial_config.print();
        std.debug.print("Incremental steps ({d}):", .{self.step_count});
        for (self.steps[0..self.step_count], 0..) |step, i| {
            std.debug.print(" {d}:{s}", .{ i + 1, @tagName(step) });
        }
        std.debug.print("\n", .{});
    }
};

const ManagedFile = struct {
    name: []u8,
    source: std.ArrayList(u8),
    abs_path: [:0]u8,

    fn deinit(self: *ManagedFile, gpa: std.mem.Allocator) void {
        gpa.free(self.name);
        self.source.deinit(gpa);
        gpa.free(self.abs_path);
    }
};

const BuildOutcome = struct {
    reports: []u8,
    has_blocking_report: bool,
    executable_artifacts_finalized: bool,
    program: ?[]u8,

    fn deinit(self: *BuildOutcome, gpa: std.mem.Allocator) void {
        gpa.free(self.reports);
        if (self.program) |prog| gpa.free(prog);
    }
};

pub export fn zig_fuzz_init() void {
    FuzzHarness.installCrashHandling();
}

pub export fn zig_fuzz_test(buf: [*]u8, len: isize) void {
    zig_fuzz_test_inner(buf, len, false);
}

/// Print the initial compiler configuration and incremental step sequence
/// selected by `input` (read by `repro-build-incremental`).
pub fn describeInput(input: []const u8) void {
    var reader = FuzzReader.init(input);
    const plan = Plan.draw(&reader);
    plan.print();
}

pub fn zig_fuzz_test_inner(buf: [*]u8, len: isize, debug: bool) void {
    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        if (!builtin.fuzz or debug) {
            _ = build_options.debugGpaOk(gpa_impl.deinit());
        }
    }
    const gpa = if (builtin.fuzz and !debug) base.defaultGpa() else gpa_impl.allocator();

    const input = buf[0..@intCast(len)];
    var reader = FuzzReader.init(input);
    const plan = Plan.draw(&reader);

    var module_generator = TypedCodeGenerator.init(gpa, &reader);
    defer module_generator.deinit();
    module_generator.generateModules() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during incremental fuzz typed module generation"),
    };

    var wrapper_generator = BuildWrapperGenerator.init(gpa, &reader, &module_generator);
    defer wrapper_generator.deinit();
    wrapper_generator.generate(plan.initial_config.target) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during incremental fuzz wrapper generation"),
    };

    const fuzz_io = std.Io.Threaded.global_single_threaded.io();
    const pid = currentProcessId();

    var case_dir_buf: [256]u8 = undefined;
    var cache_dir_buf: [256]u8 = undefined;
    var pkg_dir_buf: [256]u8 = undefined;
    const case_dir = std.fmt.bufPrint(&case_dir_buf, "{s}/{d}", .{ tmp_root, pid }) catch unreachable;
    const cache_dir = std.fmt.bufPrint(&cache_dir_buf, "{s}/{d}-cache", .{ tmp_root, pid }) catch unreachable;
    const pkg_dir = std.fmt.bufPrint(&pkg_dir_buf, "{s}/{d}-packages", .{ tmp_root, pid }) catch unreachable;

    // Remove any leftovers from a previously crashed iteration and guarantee
    // cleanup on every normal exit so AFL++ runs never leak temp/cache space.
    cleanupDirs(fuzz_io, case_dir, cache_dir, pkg_dir);
    defer cleanupDirs(fuzz_io, case_dir, cache_dir, pkg_dir);

    ensureDir(fuzz_io, tmp_root);
    ensureDir(fuzz_io, case_dir);
    ensureDir(fuzz_io, cache_dir);

    var files: std.ArrayList(ManagedFile) = .empty;
    defer {
        for (files.items) |*f| f.deinit(gpa);
        files.deinit(gpa);
    }

    const module_count = module_generator.moduleCount();
    for (0..module_count) |index| {
        appendWrittenFile(gpa, fuzz_io, case_dir, &files, module_generator.moduleFileName(index), module_generator.moduleOutput(index));
    }
    appendWrittenFile(gpa, fuzz_io, case_dir, &files, wrapper_generator.getPlatformFileName(), wrapper_generator.getPlatformOutput());
    const initial_app_idx = files.items.len;
    appendWrittenFile(gpa, fuzz_io, case_dir, &files, wrapper_generator.getAppFileName(), wrapper_generator.getAppOutput());

    if (debug) {
        std.debug.print("Input length: {d}, initial bytes consumed: {d}\n", .{ input.len, reader.position });
        printManagedFiles(files.items);
    }

    const cwd = std.Io.Dir.cwd().realPathFileAlloc(fuzz_io, ".", gpa) catch @panic("failed to resolve cwd");
    defer gpa.free(cwd);

    var current_config = plan.initial_config;
    const saved_build_target = if (current_config.command() == .build)
        current_config.target
    else
        BuildWrapperGenerator.chooseTarget(&reader);
    var command_mode: CommandMode = .lower;
    var active_app_idx: usize = initial_app_idx;

    // Step 0: initial build populates the warm cache; verify against a cold build.
    verifyWarmEqualsCold(
        gpa,
        fuzz_io,
        cwd,
        cache_dir,
        files.items,
        active_app_idx,
        current_config,
        command_mode,
        &plan,
        0,
        "initial",
        debug,
    );

    // Stateful steps 1..step_count against the same persistent cache directory.
    for (plan.steps[0..plan.step_count], 0..) |step, step_idx| {
        const step_num = step_idx + 1;
        switch (step) {
            .rebuild_unchanged => {
                if (debug) std.debug.print("Step {d}: rebuild_unchanged\n", .{step_num});
            },
            .edit_module => {
                const mod_idx = reader.intRangeLessThan(usize, 0, module_count);
                const edit_kind = mutateModule(gpa, &reader, &module_generator, mod_idx, &files.items[mod_idx].source);
                rewriteManagedFile(fuzz_io, case_dir, &files.items[mod_idx]);
                if (debug) {
                    std.debug.print("Step {d}: edit_module ({s}, mod={s})\n", .{ step_num, edit_kind, files.items[mod_idx].name });
                }
            },
            .switch_command => {
                command_mode = switch (command_mode) {
                    .lower => .check,
                    .check => .lower,
                };
                if (debug) std.debug.print("Step {d}: switch_command -> {s}\n", .{ step_num, @tagName(command_mode) });
            },
            .switch_strategy => {
                current_config.strategy = switch (current_config.strategy) {
                    .boxy => .lss,
                    .lss => .boxy,
                };
                current_config.target = switch (current_config.command()) {
                    .run => roc_target.RocTarget.detectNative(),
                    .build => saved_build_target,
                };
                if (debug) {
                    std.debug.print("Step {d}: switch_strategy -> strategy={s} opt={s} target={s}\n", .{
                        step_num,
                        @tagName(current_config.strategy),
                        @tagName(current_config.opt),
                        @tagName(current_config.target),
                    });
                }
            },
            .sibling_app => {
                wrapper_generator.generateSiblingApp() catch |err| switch (err) {
                    error.OutOfMemory => @panic("OOM generating sibling app"),
                };
                active_app_idx = files.items.len;
                appendWrittenFile(gpa, fuzz_io, case_dir, &files, wrapper_generator.getAppFileName(), wrapper_generator.getAppOutput());
                if (debug) {
                    std.debug.print("Step {d}: sibling_app -> {s}\n", .{ step_num, files.items[active_app_idx].name });
                }
            },
        }

        verifyWarmEqualsCold(
            gpa,
            fuzz_io,
            cwd,
            cache_dir,
            files.items,
            active_app_idx,
            current_config,
            command_mode,
            &plan,
            step_num,
            @tagName(step),
            debug,
        );
    }
}

fn mutateModule(
    gpa: std.mem.Allocator,
    reader: *FuzzReader,
    module_generator: *TypedCodeGenerator,
    mod_idx: usize,
    source: *std.ArrayList(u8),
) []const u8 {
    const root_syms = module_generator.moduleRootSymbols(mod_idx);
    switch (reader.intRangeAtMost(u8, 0, 2)) {
        0 => {
            // Comment mutation using a generated symbol name.
            const sym = module_generator.freshSymbol(.value);
            source.appendSlice(gpa, "\n# ") catch @panic("OOM mutating module comment");
            TypedCodeGenerator.writeSymbolTo(source, gpa, sym) catch @panic("OOM mutating module comment");
            source.append(gpa, '\n') catch @panic("OOM mutating module comment");
            return "comment";
        },
        1 => {
            // Whitespace toggle at the end of the module.
            if (source.items.len >= 2 and source.items[source.items.len - 1] == '\n' and source.items[source.items.len - 2] == '\n') {
                _ = source.pop();
            } else {
                source.append(gpa, '\n') catch @panic("OOM mutating module whitespace");
            }
            return "whitespace";
        },
        2 => {
            // Append a valid top-level constant using only generated symbols,
            // calling one of this module's pure methods when available so CTFE
            // and the checked-module cache are exercised.
            const val_sym = module_generator.freshSymbol(.value);
            if (findSimplePureMethod(module_generator, reader, mod_idx)) |method| {
                source.append(gpa, '\n') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, val_sym) catch @panic("OOM mutating module value");
                source.appendSlice(gpa, " : ") catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeTypeTo(root_syms, source, gpa, method.result_type) catch @panic("OOM mutating module value");
                source.append(gpa, '\n') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, val_sym) catch @panic("OOM mutating module value");
                source.appendSlice(gpa, " = ") catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, root_syms.typ) catch @panic("OOM mutating module value");
                source.append(gpa, '.') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, method.symbol) catch @panic("OOM mutating module value");
                source.append(gpa, '(') catch @panic("OOM mutating module value");
                for (0..method.arity) |arg_idx| {
                    if (arg_idx > 0) source.appendSlice(gpa, ", ") catch @panic("OOM mutating module value");
                    writeSimpleLiteral(gpa, reader, source, root_syms, method.param_types[arg_idx]);
                }
                source.appendSlice(gpa, ")\n") catch @panic("OOM mutating module value");
                return "top_level_call";
            } else {
                // Always valid: a top-level constant constructing the module's own root type.
                source.append(gpa, '\n') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, val_sym) catch @panic("OOM mutating module value");
                source.appendSlice(gpa, " : ") catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, root_syms.typ) catch @panic("OOM mutating module value");
                source.append(gpa, '\n') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, val_sym) catch @panic("OOM mutating module value");
                source.appendSlice(gpa, " = ") catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, root_syms.typ) catch @panic("OOM mutating module value");
                source.append(gpa, '.') catch @panic("OOM mutating module value");
                TypedCodeGenerator.writeSymbolTo(source, gpa, root_syms.tag1) catch @panic("OOM mutating module value");
                source.print(gpa, "({d})\n", .{reader.intRangeAtMost(u8, 0, 100)}) catch @panic("OOM mutating module value");
                return "top_level_const";
            }
        },
        else => unreachable,
    }
}

fn isSimpleLiteralType(typ: TypedCodeGenerator.Type) bool {
    return switch (typ) {
        .bool, .u64, .str, .root => true,
        else => false,
    };
}

fn findSimplePureMethod(
    module_generator: *const TypedCodeGenerator,
    reader: *FuzzReader,
    mod_idx: usize,
) ?TypedCodeGenerator.Method {
    var count: usize = 0;
    for (module_generator.allMethods()) |method| {
        if (method.module != mod_idx or method.effectful) continue;
        var ok = true;
        for (0..method.arity) |i| {
            if (!isSimpleLiteralType(method.param_types[i])) {
                ok = false;
                break;
            }
        }
        if (ok) count += 1;
    }
    if (count == 0) return null;

    var pick = reader.intRangeLessThan(usize, 0, count);
    for (module_generator.allMethods()) |method| {
        if (method.module != mod_idx or method.effectful) continue;
        var ok = true;
        for (0..method.arity) |i| {
            if (!isSimpleLiteralType(method.param_types[i])) {
                ok = false;
                break;
            }
        }
        if (!ok) continue;
        if (pick == 0) return method;
        pick -= 1;
    }
    unreachable;
}

fn writeSimpleLiteral(
    gpa: std.mem.Allocator,
    reader: *FuzzReader,
    output: *std.ArrayList(u8),
    root_syms: TypedCodeGenerator.RootSymbols,
    typ: TypedCodeGenerator.Type,
) void {
    switch (typ) {
        .bool => output.appendSlice(gpa, if (reader.boolean()) "True" else "False") catch @panic("OOM"),
        .u64 => output.print(gpa, "{d}", .{reader.intRangeAtMost(u8, 0, 100)}) catch @panic("OOM"),
        .str => {
            output.append(gpa, '"') catch @panic("OOM");
            const len = reader.intRangeAtMost(u8, 0, 6);
            for (0..len) |_| {
                output.append(gpa, reader.intRangeAtMost(u8, 'a', 'z')) catch @panic("OOM");
            }
            output.append(gpa, '"') catch @panic("OOM");
        },
        .root => {
            TypedCodeGenerator.writeSymbolTo(output, gpa, root_syms.typ) catch @panic("OOM");
            output.append(gpa, '.') catch @panic("OOM");
            TypedCodeGenerator.writeSymbolTo(output, gpa, root_syms.tag0) catch @panic("OOM");
        },
        else => unreachable,
    }
}

fn verifyWarmEqualsCold(
    gpa: std.mem.Allocator,
    fuzz_io: std.Io,
    cwd: []const u8,
    cache_dir: []const u8,
    files: []const ManagedFile,
    active_app_idx: usize,
    config: CompileConfig.Build,
    command_mode: CommandMode,
    plan: *const Plan,
    step_num: usize,
    step_name: []const u8,
    debug: bool,
) void {
    const active_app_path = files[active_app_idx].abs_path;

    var warm = runOneBuild(gpa, fuzz_io, cwd, cache_dir, active_app_path, config, command_mode);
    defer warm.deinit(gpa);

    var cold = runOneBuild(gpa, fuzz_io, cwd, null, active_app_path, config, command_mode);
    defer cold.deinit(gpa);

    if (warm.has_blocking_report or cold.has_blocking_report) {
        dumpFailureContext(plan, step_num, step_name, config, command_mode, files, active_app_idx, debug);
        std.debug.print("Warm reports:\n{s}\nCold reports:\n{s}\n", .{ warm.reports, cold.reports });
        @panic("incremental build fuzzer produced a blocking report on well-typed source");
    }

    if (!std.mem.eql(u8, warm.reports, cold.reports)) {
        dumpFailureContext(plan, step_num, step_name, config, command_mode, files, active_app_idx, debug);
        std.debug.print("Warm reports:\n{s}\nCold reports:\n{s}\n", .{ warm.reports, cold.reports });
        @panic("warm and cold builds produced different reports");
    }

    if (command_mode == .lower) {
        if (!warm.executable_artifacts_finalized or !cold.executable_artifacts_finalized) {
            dumpFailureContext(plan, step_num, step_name, config, command_mode, files, active_app_idx, debug);
            std.debug.panic(
                "incremental build finished without executable artifacts (warm={}, cold={})",
                .{ warm.executable_artifacts_finalized, cold.executable_artifacts_finalized },
            );
        }

        const warm_prog = warm.program.?;
        const cold_prog = cold.program.?;
        if (!std.mem.eql(u8, warm_prog, cold_prog)) {
            dumpFailureContext(plan, step_num, step_name, config, command_mode, files, active_app_idx, debug);
            printFirstDiff(cold_prog, warm_prog);
            @panic("warm and cold builds lowered different LIR / static data programs");
        }
    }
}

fn runOneBuild(
    gpa: std.mem.Allocator,
    fuzz_io: std.Io,
    cwd: []const u8,
    maybe_cache_dir: ?[]const u8,
    app_path: []const u8,
    config: CompileConfig.Build,
    command_mode: CommandMode,
) BuildOutcome {
    var build_env = CompileConfig.initBuildEnv(gpa, fuzz_io, cwd, config.strategy) catch @panic("OOM during BuildEnv init");
    defer build_env.deinit();

    FuzzHarness.isolatePackages(&build_env, tmp_root);

    if (maybe_cache_dir) |cache_dir| {
        const cm = gpa.create(compile.CacheManager) catch @panic("OOM allocating CacheManager");
        cm.* = compile.CacheManager.init(gpa, .{
            .enabled = true,
            .cache_dir = cache_dir,
        }, build_env.filesystem);
        // `BuildEnv.deinit` owns and destroys `cache_manager`.
        build_env.setCacheManager(cm);
    }

    build_env.discoverDependencies(app_path) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during incremental fuzz discovery"),
        else => std.debug.panic("incremental fuzz app failed dependency discovery: {s}", .{@errorName(err)}),
    };

    build_env.setTarget(config.target);
    const maybe_runtime_lowering: ?compile.build.RuntimeLoweringConfig = switch (command_mode) {
        .check => blk: {
            build_env.setPostCheckPublicationMode(.none);
            break :blk null;
        },
        .lower => blk: {
            build_env.setPostCheckPublicationMode(.executable_artifacts);
            const rl = config.runtimeLowering();
            build_env.setRuntimeLowering(rl);
            break :blk rl;
        },
    };

    build_env.compileDiscovered() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during incremental fuzz compileDiscovered"),
        else => {},
    };

    const drained = build_env.drainReports() catch @panic("OOM draining incremental fuzz reports");
    defer build_env.freeDrainedReports(drained);

    var reports_out: std.Io.Writer.Allocating = .init(gpa);
    defer reports_out.deinit();
    var has_blocking = false;
    for (drained) |mod| {
        for (mod.reports) |report| {
            reports_out.writer.print("{s}|{s}|{s}\n", .{ mod.abs_path, @tagName(report.severity), report.title }) catch @panic("OOM formatting reports");
            if (report.severity == .runtime_error or report.severity == .fatal) {
                has_blocking = true;
            }
        }
    }
    const reports = reports_out.toOwnedSlice() catch @panic("OOM finishing reports");
    errdefer gpa.free(reports);

    var program: ?[]u8 = null;
    if (maybe_runtime_lowering) |runtime_lowering| {
        if (build_env.executable_artifacts_finalized) {
            const root_checked = build_env.executableRootCheckedArtifact();
            const lir_roots = lir.CheckedPipeline.selectPlatformEntrypointRoots(gpa, root_checked.root_requests.runtime_requests.items()) catch @panic("OOM selecting LIR roots");
            defer gpa.free(lir_roots);

            const session = build_env.runtimeProgramSession() orelse unreachable;
            var lowered = session.takeRuntime(
                gpa,
                .{
                    .requests = lir_roots,
                    .include_provided_data_exports = runtime_lowering.include_provided_data_exports,
                    .include_internal_static_data = runtime_lowering.include_internal_static_data,
                },
                runtime_lowering.target,
            ) catch |err| switch (err) {
                error.OutOfMemory => @panic("OOM during incremental fuzz runtime lowering"),
                error.HostedFunctionNotBound => @panic("generated app declared an unbound hosted function"),
                else => std.debug.panic("incremental fuzz runtime lowering failed: {s}", .{@errorName(err)}),
            };
            defer lowered.deinit();

            var out: std.Io.Writer.Allocating = .init(gpa);
            defer out.deinit();
            const result = &lowered.lir_result;
            for (0..result.store.procSpecCount()) |index| {
                lir.DebugPrint.writeProc(gpa, &result.store, &result.layouts, @fromBackingInt(@intCast(index)), &out.writer) catch @panic("OOM printing LIR proc");
                out.writer.writeByte('\n') catch @panic("OOM printing LIR proc");
            }
            for (result.static_data_values.items, 0..) |value, index| {
                out.writer.print("static s{d} layout={d} initializer={?d}\n", .{
                    index,
                    @backingInt(value.layout_idx),
                    if (value.initializer.get()) |proc| @backingInt(proc) else null,
                }) catch @panic("OOM printing static data");
            }
            if (lowered.frozen_static_data) |frozen| {
                for (frozen.exports) |item| {
                    out.writer.print("frozen {s} {x}\n", .{ item.symbol_name, item.bytes }) catch @panic("OOM printing frozen static data");
                }
            }
            program = out.toOwnedSlice() catch @panic("OOM finishing lowered program output");
        }
    }

    return .{
        .reports = reports,
        .has_blocking_report = has_blocking,
        .executable_artifacts_finalized = build_env.executable_artifacts_finalized,
        .program = program,
    };
}

fn dumpFailureContext(
    plan: *const Plan,
    step_num: usize,
    step_name: []const u8,
    config: CompileConfig.Build,
    command_mode: CommandMode,
    files: []const ManagedFile,
    active_app_idx: usize,
    debug: bool,
) void {
    std.debug.print("\n=== Incremental Build Fuzzer Mismatch ===\n", .{});
    plan.print();
    std.debug.print(
        "Failed at step {d} ({s}): mode={s} strategy={s} opt={s} target={s} app={s}\n",
        .{
            step_num,
            step_name,
            @tagName(command_mode),
            @tagName(config.strategy),
            @tagName(config.opt),
            @tagName(config.target),
            files[active_app_idx].name,
        },
    );
    if (!debug) printManagedFiles(files);
}

fn printManagedFiles(files: []const ManagedFile) void {
    for (files) |file| {
        std.debug.print("Generated {s}:\n==========\n{s}\n==========\n\n", .{ file.name, file.source.items });
    }
}

fn printFirstDiff(cold: []const u8, warm: []const u8) void {
    var cold_lines = std.mem.splitScalar(u8, cold, '\n');
    var warm_lines = std.mem.splitScalar(u8, warm, '\n');
    var line_no: usize = 1;
    while (true) : (line_no += 1) {
        const c = cold_lines.next();
        const w = warm_lines.next();
        if (c == null and w == null) break;
        const cs = c orelse "<EOF>";
        const ws = w orelse "<EOF>";
        if (!std.mem.eql(u8, cs, ws)) {
            std.debug.print("First diff at line {d} (cold_len={d}, warm_len={d}):\n", .{ line_no, cold.len, warm.len });
            std.debug.print("  COLD: {s}\n", .{cs});
            std.debug.print("  WARM: {s}\n", .{ws});
            return;
        }
    }
}

fn appendWrittenFile(
    gpa: std.mem.Allocator,
    fuzz_io: std.Io,
    case_dir: []const u8,
    files: *std.ArrayList(ManagedFile),
    name: []const u8,
    source: []const u8,
) void {
    var dir = std.Io.Dir.openDirAbsolute(fuzz_io, case_dir, .{}) catch @panic("failed to open incremental fuzz case dir");
    defer dir.close(fuzz_io);

    dir.writeFile(fuzz_io, .{ .sub_path = name, .data = source }) catch @panic("failed to write incremental fuzz file");
    const abs_path = dir.realPathFileAlloc(fuzz_io, name, gpa) catch @panic("failed to resolve incremental fuzz file path");
    errdefer gpa.free(abs_path);

    const owned_name = gpa.dupe(u8, name) catch @panic("OOM duplicating file name");
    errdefer gpa.free(owned_name);

    var owned_source: std.ArrayList(u8) = .empty;
    owned_source.appendSlice(gpa, source) catch @panic("OOM duplicating file source");

    files.append(gpa, .{
        .name = owned_name,
        .source = owned_source,
        .abs_path = abs_path,
    }) catch @panic("OOM appending ManagedFile");
}

fn rewriteManagedFile(fuzz_io: std.Io, case_dir: []const u8, file: *const ManagedFile) void {
    var dir = std.Io.Dir.openDirAbsolute(fuzz_io, case_dir, .{}) catch @panic("failed to open incremental fuzz case dir");
    defer dir.close(fuzz_io);
    dir.writeFile(fuzz_io, .{ .sub_path = file.name, .data = file.source.items }) catch @panic("failed to rewrite mutated fuzz file");
}

fn ensureDir(fuzz_io: std.Io, path: []const u8) void {
    std.Io.Dir.createDirAbsolute(fuzz_io, path, .default_dir) catch |err| switch (err) {
        error.PathAlreadyExists => {},
        else => std.debug.panic("failed to create dir {s}: {s}", .{ path, @errorName(err) }),
    };
}

fn cleanupDirs(fuzz_io: std.Io, case_dir: []const u8, cache_dir: []const u8, pkg_dir: []const u8) void {
    std.Io.Dir.cwd().deleteTree(fuzz_io, case_dir) catch {};
    std.Io.Dir.cwd().deleteTree(fuzz_io, cache_dir) catch {};
    std.Io.Dir.cwd().deleteTree(fuzz_io, pkg_dir) catch {};
}

fn currentProcessId() u64 {
    return if (builtin.os.tag == .windows)
        std.os.windows.GetCurrentProcessId()
    else
        @intCast(std.c.getpid());
}

//! Shared differential execution harness for `fuzz-eval` and
//! `fuzz-eval-llvm`.
//!
//! Generates 1..3 well-typed Roc type modules via `TypedCodeGenerator` and a
//! pure root expression that:
//!   1. Imports all generated modules,
//!   2. Reads a runtime `U64` seed after a `dbg` barrier (so compile-time
//!      evaluation cannot constant-fold the root away),
//!   3. Feeds that runtime seed into calls of generated pure methods
//!      (instantiating generic methods with concrete pool types) and generic
//!      value-semantics helpers (`Str.inspect`, `==`, `Set.from_list`),
//!   4. Returns the inspected runtime outputs.
//!
//! Compiles the program across the strategy x opt matrix:
//!   - strategies: `.lss`, `.boxy`
//!   - opt levels: `.dev` (unoptimized lowering), `.speed` (SpecConstr,
//!     inlining, scoped GVN, sink-pure, tag reachability, range proofs,
//!     uniqueness/ARC specialization, box reuse, in-place list map)
//! and executes every lowered variant across a comptime-selected slice of
//! in-process backends (`.interpreter`, `.dev`, `.wasm`, `.llvm`).

const std = @import("std");
const builtin = @import("builtin");
const build_options = @import("build_options");
const base = @import("base");
const check = @import("check");
const eval = @import("eval");
const lir = @import("lir");
const lowering_policy = @import("lowering_policy");
const reporting = @import("reporting");
const roc_target = @import("roc_target");
const FuzzReader = @import("FuzzReader.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

const Strategy = base.SpecializationStrategy;
const OptLevel = lowering_policy.OptLevel;
const Inspected = eval.Inspected;
const InspectedRun = eval.InspectedRun;

const Symbol = TypedCodeGenerator.Symbol;
const TypeId = TypedCodeGenerator.TypeId;
const TypeTable = TypedCodeGenerator.TypeTable;
const Method = TypedCodeGenerator.Method;
const Substitution = TypedCodeGenerator.Substitution;
const Patterns = TypedCodeGenerator.Patterns;

const strategies = [_]Strategy{ .lss, .boxy };
const opt_levels = [_]OptLevel{ .dev, .speed };

const max_called_methods: usize = 8;

/// In-process execution backend for differential evaluation fuzzing.
pub const Backend = enum {
    interpreter,
    dev,
    wasm,
    llvm,

    /// Return whether this backend is implemented in the current compiler build.
    pub fn isAvailable(self: Backend) bool {
        return switch (self) {
            .interpreter => eval.backendAvailable(.interpreter),
            .dev => eval.backendAvailable(.dev),
            .wasm => eval.backendAvailable(.wasm),
            .llvm => eval.backendAvailable(.llvm),
        };
    }

    fn toRunBackend(comptime self: Backend) InspectedRun.Backend {
        return switch (self) {
            .interpreter => .interpreter,
            .dev => .dev,
            .wasm => .wasm,
            .llvm => .llvm,
        };
    }
};

const VariantLabel = struct {
    strategy: Strategy,
    opt: OptLevel,
    backend: Backend,

    fn format(self: VariantLabel, buf: *[48]u8) []const u8 {
        return std.fmt.bufPrint(buf, "{s}/{s}/{s}", .{
            @tagName(self.strategy),
            @tagName(self.opt),
            @tagName(self.backend),
        }) catch unreachable;
    }
};

const Execution = struct {
    label: VariantLabel,
    output: []u8,
    crashed: bool,
    dbg_events: [][]u8,
    expect_failures: [][]u8,

    fn fromResult(gpa: std.mem.Allocator, label: VariantLabel, result: InspectedRun.Result) std.mem.Allocator.Error!Execution {
        var dbg_list: std.ArrayList([]u8) = .empty;
        errdefer {
            for (dbg_list.items) |item| gpa.free(item);
            dbg_list.deinit(gpa);
        }
        var expect_list: std.ArrayList([]u8) = .empty;
        errdefer {
            for (expect_list.items) |item| gpa.free(item);
            expect_list.deinit(gpa);
        }

        for (result.events) |event| switch (event) {
            .dbg => |bytes| try dbg_list.append(gpa, try gpa.dupe(u8, bytes)),
            .expect_failed => |bytes| try expect_list.append(gpa, try gpa.dupe(u8, bytes)),
            .crashed, .effect => {},
        };

        const output = try gpa.dupe(u8, switch (result.outcome) {
            .returned, .crashed => |bytes| bytes,
        });
        errdefer gpa.free(output);

        return .{
            .label = label,
            .output = output,
            .crashed = result.outcome == .crashed,
            .dbg_events = try dbg_list.toOwnedSlice(gpa),
            .expect_failures = try expect_list.toOwnedSlice(gpa),
        };
    }

    fn deinit(self: *Execution, gpa: std.mem.Allocator) void {
        gpa.free(self.output);
        for (self.dbg_events) |ev| gpa.free(ev);
        gpa.free(self.dbg_events);
        for (self.expect_failures) |ev| gpa.free(ev);
        gpa.free(self.expect_failures);
    }
};

const GeneratedProgram = struct {
    imports: [TypedCodeGenerator.max_modules]Inspected.ModuleSource,
    import_names: [TypedCodeGenerator.max_modules]?[]u8,
    import_count: usize,
    root_expr: std.ArrayList(u8),
    seed_val: u64,
    called_method_count: usize,

    fn deinit(self: *GeneratedProgram, gpa: std.mem.Allocator) void {
        for (self.import_names[0..self.import_count]) |maybe_name| {
            if (maybe_name) |name| gpa.free(name);
        }
        self.root_expr.deinit(gpa);
    }

    fn importsSlice(self: *const GeneratedProgram) []const Inspected.ModuleSource {
        return self.imports[0..self.import_count];
    }
};

/// Print the differential execution matrix and runtime seed selected by `input`.
pub fn describeInput(comptime target_backends: []const Backend, input: []const u8) void {
    var reader = FuzzReader.init(input);
    const seed_val = drawSeedValue(&reader);
    std.debug.print("Differential eval matrix: strategies=[lss, boxy] opts=[dev, speed] backends=[", .{});
    var printed_any = false;
    inline for (target_backends) |backend| {
        if (backend.isAvailable()) {
            if (printed_any) std.debug.print(", ", .{});
            std.debug.print("{s}", .{@tagName(backend)});
            printed_any = true;
        }
    }
    std.debug.print("] seed={d}\n", .{seed_val});
}

fn drawSeedValue(reader: *FuzzReader) u64 {
    return reader.intRangeAtMost(u64, 1, 99);
}

fn hasBackend(comptime target_backends: []const Backend, comptime wanted: Backend) bool {
    for (target_backends) |backend| {
        if (backend == wanted) return true;
    }
    return false;
}

fn hasAnyNativeBackend(comptime target_backends: []const Backend) bool {
    for (target_backends) |backend| {
        switch (backend) {
            .interpreter, .dev, .llvm => return true,
            .wasm => {},
        }
    }
    return false;
}

fn indexOfBackend(comptime target_backends: []const Backend, comptime wanted: Backend) ?usize {
    for (target_backends, 0..) |backend, idx| {
        if (backend == wanted) return idx;
    }
    return null;
}

/// Generate a well-typed program from `buf[0..len]` and execute it across
/// every `(strategy, opt, backend)` slot in `target_backends`, asserting
/// zero checker problems, runtime seed barrier firing, exact agreement across
/// all slots, and zero memory leaks.
pub fn runDifferentialFuzz(
    comptime target_backends: []const Backend,
    buf: [*]u8,
    len: isize,
    debug: bool,
) void {
    const total_slots = strategies.len * opt_levels.len * target_backends.len;

    var gpa_impl = std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }){};
    defer {
        if (!builtin.fuzz or debug) {
            if (!build_options.debugGpaOk(gpa_impl.deinit())) {
                @panic("memory leak detected in eval differential fuzzer");
            }
        }
    }
    const gpa = if (builtin.fuzz and !debug) base.defaultGpa() else gpa_impl.allocator();

    const input = buf[0..@intCast(len)];
    var reader = FuzzReader.init(input);
    const seed_val = drawSeedValue(&reader);

    var generator = TypedCodeGenerator.init(gpa, &reader);
    defer generator.deinit();
    generator.setEvalSafeMode(true);
    generator.generateModules() catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during eval fuzz module generation"),
    };

    var program = buildRootProgram(gpa, &generator, &reader, seed_val) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during eval fuzz root expression generation"),
    };
    defer program.deinit(gpa);

    if (debug) {
        std.debug.print(
            "Input length: {d}, bytes consumed: {d}, modules: {d}, pure methods called: {d}, seed: {d}\n",
            .{ input.len, reader.position, program.import_count, program.called_method_count, program.seed_val },
        );
        printProgram(&program);
    }

    const io = std.Io.Threaded.global_single_threaded.io();
    const native_target = roc_target.RocTarget.detectNative();

    var executions: [total_slots]?Execution = @splat(null);
    defer {
        for (&executions) |*slot| {
            if (slot.*) |*exec| exec.deinit(gpa);
        }
    }
    var exec_count: usize = 0;

    for (strategies, 0..) |strategy, strategy_idx| {
        var resources = Inspected.parseProgram(gpa, .expr, program.root_expr.items, program.importsSlice(), .{
            .io = io,
            .roots = .inspected,
            .strategy = strategy,
        }) catch |err| switch (err) {
            error.OutOfMemory => @panic("OOM during eval fuzz parseProgram"),
            else => {
                if (!debug) printProgram(&program);
                std.debug.panic("eval fuzz parseProgram failed under {s}: {s}", .{ @tagName(strategy), @errorName(err) });
            },
        };
        defer Inspected.cleanupParseAndCanonical(gpa, resources);

        assertZeroCheckerProblems(gpa, &resources, &program, strategy, debug);

        const import_views = buildImportViews(gpa, &resources) catch |err| switch (err) {
            error.OutOfMemory => @panic("OOM building eval fuzz import views"),
        };
        defer gpa.free(import_views);

        const modules: lir.CheckedPipeline.CheckedModuleSet = .{
            .root = check.CheckedArtifact.loweringView(&resources.checked_artifact),
            .imports = import_views,
        };
        const runtime_requests = resources.checked_artifact.root_requests.runtimeRequests().toOwnedSlice(gpa) catch |err| switch (err) {
            error.OutOfMemory => @panic("OOM collecting eval fuzz runtime roots"),
        };
        defer gpa.free(runtime_requests);
        const roots: lir.CheckedPipeline.RootRequestSet = .{
            .requests = runtime_requests,
        };

        for (opt_levels, 0..) |opt, opt_idx| {
            // Native-width lowering shared across all requested native backends
            // (`.interpreter`, `.dev`, `.llvm`).
            if (comptime hasAnyNativeBackend(target_backends)) {
                var any_native_available = false;
                inline for (target_backends) |backend| {
                    if (comptime backend != .wasm) {
                        if (backend.isAvailable()) any_native_available = true;
                    }
                }

                if (any_native_available) {
                    const native_cfg = makeTargetConfig(opt, strategy, native_target);
                    var lowered_native = lowerProgram(gpa, modules, roots, native_cfg, &program, debug);
                    defer lowered_native.deinit();

                    const static_exports = eval.buildStaticDataForWidth(gpa, .{
                        .root = modules.root,
                        .imports = modules.imports,
                    }, &lowered_native, .native, .{}) catch |err| switch (err) {
                        error.OutOfMemory => @panic("OOM building native static data in eval fuzzer"),
                        else => {
                            if (!debug) printProgram(&program);
                            std.debug.panic(
                                "eval fuzz native static data failed under {s}/{s}: {s}",
                                .{ @tagName(strategy), @tagName(opt), @errorName(err) },
                            );
                        },
                    };
                    defer eval.deinitStaticData(gpa, static_exports);

                    const main_proc = lowered_native.main_proc orelse {
                        if (!debug) printProgram(&program);
                        std.debug.panic("eval fuzz native lowering produced no main_proc under {s}/{s}", .{ @tagName(strategy), @tagName(opt) });
                    };

                    const run_prog: InspectedRun.Program = .{
                        .store = &lowered_native.lir_result.store,
                        .layouts = &lowered_native.lir_result.layouts,
                        .erased_capture_prefix = lowered_native.lir_result.erased_capture_prefix,
                        .main_proc = main_proc,
                        .static_data = static_exports,
                        .static_data_value_count = lowered_native.lir_result.static_data_values.items.len,
                    };

                    inline for (target_backends, 0..) |backend, backend_idx| {
                        if (comptime backend != .wasm) {
                            if (backend.isAvailable()) {
                                const slot = slotIndex(target_backends.len, strategy_idx, opt_idx, backend_idx);
                                const label: VariantLabel = .{ .strategy = strategy, .opt = opt, .backend = backend };
                                executions[slot] = executeBackend(gpa, comptime backend.toRunBackend(), label, run_prog, &program, debug);
                                exec_count += 1;
                            }
                        }
                    }
                }
            }

            // 32-bit wasm lowering executed in-process via bytebox (only compiled
            // when `.wasm` is in `target_backends`).
            if (comptime hasBackend(target_backends, .wasm)) {
                const wasm_backend_idx = comptime indexOfBackend(target_backends, .wasm).?;
                if (Backend.wasm.isAvailable()) {
                    const wasm_cfg = makeTargetConfig(opt, strategy, .wasm32);
                    var lowered_wasm = lowerProgram(gpa, modules, roots, wasm_cfg, &program, debug);
                    defer lowered_wasm.deinit();

                    const wasm_exports = eval.buildStaticDataForWidth(gpa, .{
                        .root = modules.root,
                        .imports = modules.imports,
                    }, &lowered_wasm, .u32, .{}) catch |err| switch (err) {
                        error.OutOfMemory => @panic("OOM building wasm static data in eval fuzzer"),
                        else => {
                            if (!debug) printProgram(&program);
                            std.debug.panic(
                                "eval fuzz wasm static data failed under {s}/{s}: {s}",
                                .{ @tagName(strategy), @tagName(opt), @errorName(err) },
                            );
                        },
                    };
                    defer eval.deinitStaticData(gpa, wasm_exports);

                    const main_proc = lowered_wasm.main_proc orelse {
                        if (!debug) printProgram(&program);
                        std.debug.panic("eval fuzz wasm lowering produced no main_proc under {s}/{s}", .{ @tagName(strategy), @tagName(opt) });
                    };

                    const wasm_prog: InspectedRun.Program = .{
                        .store = &lowered_wasm.lir_result.store,
                        .layouts = &lowered_wasm.lir_result.layouts,
                        .erased_capture_prefix = lowered_wasm.lir_result.erased_capture_prefix,
                        .main_proc = main_proc,
                        .static_data = wasm_exports,
                        .static_data_value_count = lowered_wasm.lir_result.static_data_values.items.len,
                    };

                    const slot = slotIndex(target_backends.len, strategy_idx, opt_idx, wasm_backend_idx);
                    const label: VariantLabel = .{ .strategy = strategy, .opt = opt, .backend = .wasm };
                    executions[slot] = executeBackend(gpa, .wasm, label, wasm_prog, &program, debug);
                    exec_count += 1;
                }
            }
        }
    }

    if (exec_count == 0) @panic("eval differential fuzzer executed no backends");

    verifySeedBarrierAndAgreement(&executions, &program, debug);

    if (debug) {
        if (firstExecution(&executions)) |ref| {
            std.debug.print(
                "All {d} executions agreed (outcome={s}, dbg_events={d}, expect_failures={d}, output={s})\n",
                .{
                    exec_count,
                    if (ref.crashed) "crashed" else "returned",
                    ref.dbg_events.len,
                    ref.expect_failures.len,
                    ref.output,
                },
            );
        }
    }
}

fn slotIndex(comptime backend_count: usize, strategy_idx: usize, opt_idx: usize, backend_idx: usize) usize {
    return (strategy_idx * opt_levels.len + opt_idx) * backend_count + backend_idx;
}

fn firstExecution(executions: []const ?Execution) ?*const Execution {
    for (executions) |*slot| {
        if (slot.*) |*exec| return exec;
    }
    return null;
}

fn makeTargetConfig(opt: OptLevel, strategy: Strategy, target: roc_target.RocTarget) lir.CheckedPipeline.TargetConfig {
    var cfg = lowering_policy.checkedRuntimeLoweringConfig(.linked_output, opt, strategy, target).target;
    // Keep capture prefix at 0 so native interpreter, dev, and llvm backends
    // execute the exact same lowered LIR (matching `eval.Inspected.lowerToLirTarget`).
    cfg.erased_capture_prefix = 0;
    // Keep inline expects enabled across both dev and speed so expect-failure
    // transcripts are directly comparable across opt levels.
    cfg.inline_expects = .run;
    return cfg;
}

fn buildImportViews(
    gpa: std.mem.Allocator,
    resources: *const Inspected.ParsedResources,
) std.mem.Allocator.Error![]check.CheckedArtifact.ImportedModuleView {
    const borrowed_count: usize = if (resources.borrowed_builtin_artifact == null) 0 else 1;
    const views = try gpa.alloc(check.CheckedArtifact.ImportedModuleView, resources.import_artifacts.len + borrowed_count);
    if (resources.borrowed_builtin_artifact) |borrowed| {
        views[0] = check.CheckedArtifact.importedView(borrowed);
    }
    for (resources.import_artifacts, 0..) |*module, i| {
        views[i + borrowed_count] = check.CheckedArtifact.importedView(module);
    }
    return views;
}

fn lowerProgram(
    gpa: std.mem.Allocator,
    modules: lir.CheckedPipeline.CheckedModuleSet,
    roots: lir.CheckedPipeline.RootRequestSet,
    cfg: lir.CheckedPipeline.TargetConfig,
    program: *const GeneratedProgram,
    debug: bool,
) lir.CheckedPipeline.LoweredProgram {
    const res = switch (cfg.specialization_strategy) {
        .lss => lir.CheckedPipeline.lowerCheckedModulesToLir(gpa, modules, roots, cfg),
        .boxy => eval.CompileTimeFinalization.lowerBoxyRuntime(gpa, modules, roots, cfg),
    };
    return res catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during eval fuzz LIR lowering"),
        else => {
            if (!debug) printProgram(program);
            std.debug.panic(
                "eval fuzz LIR lowering failed under {s}/{s}: {s}",
                .{ @tagName(cfg.specialization_strategy), @tagName(cfg.target_usize), @errorName(err) },
            );
        },
    };
}

fn executeBackend(
    gpa: std.mem.Allocator,
    comptime backend_kind: InspectedRun.Backend,
    label: VariantLabel,
    run_prog: InspectedRun.Program,
    program: *const GeneratedProgram,
    debug: bool,
) Execution {
    const result = InspectedRun.run(
        gpa,
        backend_kind,
        run_prog,
        switch (backend_kind) {
            .interpreter => .reject,
            .dev, .wasm, .llvm => {},
        },
    ) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM during eval fuzz backend execution"),
        else => {
            var label_buf: [48]u8 = undefined;
            if (!debug) printProgram(program);
            std.debug.panic(
                "eval fuzz execution failed on {s}: {s}",
                .{ label.format(&label_buf), @errorName(err) },
            );
        },
    };
    defer result.deinit(gpa);

    return Execution.fromResult(gpa, label, result) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM copying eval fuzz execution result"),
    };
}

fn assertZeroCheckerProblems(
    gpa: std.mem.Allocator,
    resources: *const Inspected.ParsedResources,
    program: *const GeneratedProgram,
    strategy: Strategy,
    debug: bool,
) void {
    const has_errors = Inspected.parsedResourcesHaveErrorDiagnostics(gpa, resources) catch |err| switch (err) {
        error.OutOfMemory => @panic("OOM checking eval fuzz diagnostics"),
    };

    if (!has_errors) return;

    if (!debug) printProgram(program);
    if (Inspected.renderParsedResourcesProblemsWithConfig(gpa, resources, reporting.ReportingConfig.initMarkdown())) |rendered| {
        defer gpa.free(rendered);
        if (rendered.len > 0) {
            std.debug.print("Root checker errors under {s}:\n{s}\n", .{ @tagName(strategy), rendered });
        }
    } else |_| {}
    for (resources.extra_modules) |module| {
        var reports: std.ArrayList(reporting.Report) = .empty;
        defer check.module_reports.deinit(gpa, &reports);
        check.module_reports.appendCanonicalize(gpa, &reports, module.module_env, 0, module.module_env.module_name) catch {};
        check.module_reports.appendTypes(gpa, &reports, module.module_env, module.checker, module.module_env.module_name, &.{}, null) catch {};
        for (reports.items) |report| {
            if (report.severity.isError()) {
                std.debug.print("Module {s} error under {s}: {s}\n", .{ module.module_env.module_name, @tagName(strategy), report.title });
            }
        }
    }
    std.debug.panic(
        "eval fuzz generated program had blocking checker error(s) under {s}",
        .{@tagName(strategy)},
    );
}

fn verifySeedBarrierAndAgreement(
    executions: []const ?Execution,
    program: *const GeneratedProgram,
    debug: bool,
) void {
    var seed_buf: [32]u8 = undefined;
    const seed_decimal = std.fmt.bufPrint(&seed_buf, "{d}", .{program.seed_val}) catch unreachable;

    // 1. Verify runtime seed `dbg` event fired in every execution (proving
    //    compile-time evaluation did not constant-fold the expression away).
    for (executions) |*slot| {
        const exec = &(slot.* orelse continue);
        const saw_seed = exec.dbg_events.len >= 1 and std.mem.find(u8, exec.dbg_events[0], seed_decimal) != null;
        if (!saw_seed) {
            var label_buf: [48]u8 = undefined;
            if (!debug) printProgram(program);
            printAllExecutions(executions);
            std.debug.panic(
                "runtime seed dbg barrier missing on {s}: expected seed `{s}` in first dbg event (saw {d} dbg event(s))",
                .{ exec.label.format(&label_buf), seed_decimal, exec.dbg_events.len },
            );
        }
    }

    // 2. Compare every execution against the reference execution on outcome,
    //    output/crash text, dbg transcript, and expect_failed transcript.
    const ref = firstExecution(executions).?;
    for (executions) |*slot| {
        const exec = &(slot.* orelse continue);
        if (exec == ref) continue;

        if (ref.crashed != exec.crashed) {
            reportDivergence("outcome (returned vs crashed)", ref, exec, executions, program, debug);
        }
        if (!std.mem.eql(u8, ref.output, exec.output)) {
            reportDivergence(if (ref.crashed) "crash message" else "inspect output", ref, exec, executions, program, debug);
        }
        if (!transcriptsEqual(ref.dbg_events, exec.dbg_events)) {
            reportDivergence("dbg transcript", ref, exec, executions, program, debug);
        }
        if (!transcriptsEqual(ref.expect_failures, exec.expect_failures)) {
            reportDivergence("expect_failed transcript", ref, exec, executions, program, debug);
        }
    }
}

fn transcriptsEqual(a: []const []u8, b: []const []u8) bool {
    if (a.len != b.len) return false;
    for (a, b) |lhs, rhs| {
        if (!std.mem.eql(u8, lhs, rhs)) return false;
    }
    return true;
}

fn reportDivergence(
    what: []const u8,
    ref: *const Execution,
    actual: *const Execution,
    executions: []const ?Execution,
    program: *const GeneratedProgram,
    debug: bool,
) noreturn {
    var ref_buf: [48]u8 = undefined;
    var act_buf: [48]u8 = undefined;
    if (!debug) printProgram(program);
    printAllExecutions(executions);
    std.debug.panic(
        "differential execution divergence on {s}: {s} != {s}",
        .{ what, ref.label.format(&ref_buf), actual.label.format(&act_buf) },
    );
}

fn printProgram(program: *const GeneratedProgram) void {
    for (program.importsSlice()) |imp| {
        std.debug.print("Generated module {s}.roc:\n==========\n{s}\n==========\n\n", .{ imp.name, imp.source });
    }
    std.debug.print("Generated root expression:\n==========\n{s}\n==========\n\n", .{program.root_expr.items});
}

fn printAllExecutions(executions: []const ?Execution) void {
    std.debug.print("Differential execution results:\n", .{});
    for (executions) |*slot| {
        const exec = &(slot.* orelse continue);
        var label_buf: [48]u8 = undefined;
        std.debug.print(
            "  {s:<24} outcome={s:<8} output={s}\n",
            .{
                exec.label.format(&label_buf),
                if (exec.crashed) "crashed" else "returned",
                exec.output,
            },
        );
        std.debug.print("    dbg ({d}):", .{exec.dbg_events.len});
        for (exec.dbg_events) |ev| {
            std.debug.print(" [{s}]", .{ev});
        }
        std.debug.print("\n", .{});
        if (exec.expect_failures.len > 0) {
            std.debug.print("    expect_failed ({d}):", .{exec.expect_failures.len});
            for (exec.expect_failures) |ev| {
                std.debug.print(" [{s}]", .{ev});
            }
            std.debug.print("\n", .{});
        }
    }
    std.debug.print("\n", .{});
}

/// Build the `ModuleSource` import list and a pure, runtime-seeded root
/// expression calling generated pure methods and generic value-semantics
/// helpers using only generated userspace symbols.
fn buildRootProgram(
    gpa: std.mem.Allocator,
    generator: *TypedCodeGenerator,
    reader: *FuzzReader,
    seed_val: u64,
) std.mem.Allocator.Error!GeneratedProgram {
    const mod_count = generator.moduleCount();
    var program: GeneratedProgram = .{
        .imports = undefined,
        .import_names = @splat(null),
        .import_count = mod_count,
        .root_expr = .empty,
        .seed_val = seed_val,
        .called_method_count = 0,
    };
    errdefer program.deinit(gpa);

    for (0..mod_count) |i| {
        var name_buf: std.ArrayList(u8) = .empty;
        errdefer name_buf.deinit(gpa);
        try TypedCodeGenerator.writeSymbolTo(&name_buf, gpa, generator.moduleRootSymbol(i));
        const owned_name = try name_buf.toOwnedSlice(gpa);
        program.import_names[i] = owned_name;
        program.imports[i] = .{
            .name = owned_name,
            .source = generator.moduleOutput(i),
        };
    }

    const out = &program.root_expr;
    const types = generator.getTypeTable();
    const pool = generator.getMainPool();

    // Runtime-seed barrier: `dbg` prevents compile-time folding of `seed_sym`.
    const seed_sym = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "{\n    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.appendSlice(gpa, " : U64\n    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.appendSlice(gpa, " = {\n        dbg ");
    try out.print(gpa, "{d}.U64\n        {d}.U64\n    }}\n", .{ seed_val, seed_val });

    // Generic value-semantics helpers (all generated symbols) to exercise
    // `.boxy` descriptor-driven inspection, equality, and hashing paths.
    const inspect_fn = generator.freshSymbol(.function);
    const inspect_arg = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_fn);
    try out.appendSlice(gpa, " = |");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_arg);
    try out.appendSlice(gpa, "| Str.inspect(");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_arg);
    try out.appendSlice(gpa, ")\n");

    const eq_fn = generator.freshSymbol(.function);
    const eq_a = generator.freshSymbol(.value);
    const eq_b = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_fn);
    try out.appendSlice(gpa, " = |");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_a);
    try out.appendSlice(gpa, ", ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_b);
    try out.appendSlice(gpa, "| ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_a);
    try out.appendSlice(gpa, " == ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_b);
    try out.appendSlice(gpa, "\n");

    const set_has_fn = generator.freshSymbol(.function);
    const set_xs = generator.freshSymbol(.value);
    const set_y = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_has_fn);
    try out.appendSlice(gpa, " = |");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_xs);
    try out.appendSlice(gpa, ", ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_y);
    try out.appendSlice(gpa, "| Set.from_list(");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_xs);
    try out.appendSlice(gpa, ").contains(");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_y);
    try out.appendSlice(gpa, ")\n");

    var result_strs: std.ArrayList(Symbol) = .empty;
    defer result_strs.deinit(gpa);

    // Always exercise seed_sym through all three generic helpers so every
    // helper is live even if every generated method happens to be effectful.
    const seed_summary = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_summary);
    try out.appendSlice(gpa, " = ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_fn);
    try out.appendSlice(gpa, "((");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.appendSlice(gpa, ", ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_fn);
    try out.appendSlice(gpa, "(");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.print(gpa, ", {d}.U64), ", .{seed_val});
    try TypedCodeGenerator.writeSymbolTo(out, gpa, set_has_fn);
    try out.appendSlice(gpa, "([");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.print(gpa, "], {d}.U64)))\n", .{seed_val});
    try result_strs.append(gpa, seed_summary);

    // Collect pure methods: prioritize main module, then earlier modules.
    const all_methods = generator.allMethods();
    const main_mod: u8 = @intCast(generator.mainModule());
    var candidate_indices: [TypedCodeGenerator.max_methods]usize = undefined;
    var candidate_count: usize = 0;

    for (all_methods, 0..) |method, idx| {
        if (!method.effectful and method.module == main_mod) {
            candidate_indices[candidate_count] = idx;
            candidate_count += 1;
        }
    }
    for (all_methods, 0..) |method, idx| {
        if (!method.effectful and method.module != main_mod) {
            candidate_indices[candidate_count] = idx;
            candidate_count += 1;
        }
    }

    const call_limit = @min(candidate_count, max_called_methods);
    for (candidate_indices[0..call_limit]) |idx| {
        const method = all_methods[idx];
        const emitted = try emitPureMethodCall(
            gpa,
            out,
            generator,
            reader,
            types,
            pool,
            method,
            seed_sym,
            seed_val,
            inspect_fn,
            eq_fn,
            set_has_fn,
            &result_strs,
        );
        if (emitted) program.called_method_count += 1;
    }

    // Also evaluate 1..2 runtime-gated pool values directly so even inputs
    // with 0 pure methods exercise rich runtime nominal/compound values.
    const extra_pool_count: usize = if (program.called_method_count == 0) 2 else 1;
    for (0..extra_pool_count) |_| {
        const pool_typ = pickConcreteType(types, pool, reader);
        const val_sym = generator.freshSymbol(.value);
        try emitRuntimeGatedBinding(gpa, out, generator, reader, types, val_sym, pool_typ, seed_sym, seed_val, 1);
        try emitValueObservation(gpa, out, generator, reader, types, val_sym, pool_typ, inspect_fn, eq_fn, set_has_fn, &result_strs);
    }

    // Final root return value: a list of all runtime-observed `Str` values.
    try out.appendSlice(gpa, "    [");
    for (result_strs.items, 0..) |sym, i| {
        if (i > 0) try out.appendSlice(gpa, ", ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
    }
    try out.appendSlice(gpa, "]\n}");

    return program;
}

fn emitPureMethodCall(
    gpa: std.mem.Allocator,
    out: *std.ArrayList(u8),
    generator: *TypedCodeGenerator,
    reader: *FuzzReader,
    types: *TypeTable,
    pool: []const TypeId,
    method: Method,
    seed_sym: Symbol,
    seed_val: u64,
    inspect_fn: Symbol,
    eq_fn: Symbol,
    set_has_fn: Symbol,
    result_strs: *std.ArrayList(Symbol),
) std.mem.Allocator.Error!bool {
    if (method.effectful) return false;

    var subst: Substitution = .{};
    for (0..method.generic_var_count) |v| {
        const wk: TypedCodeGenerator.WhereKind = if (v == 0) method.where_kind else .none;
        subst.bindings[v] = pickConcreteTypeForWhere(generator, types, pool, wk, reader);
    }

    const concrete_res = try types.substitute(method.result_type, subst);
    if (types.containsEffectfulFunc(concrete_res)) return false;

    var arg_types: [TypedCodeGenerator.max_method_arity]TypeId = undefined;
    for (0..method.arity) |pi| {
        const ptyp = try types.substitute(method.param_types[pi], subst);
        if (types.containsEffectfulFunc(ptyp)) return false;
        arg_types[pi] = ptyp;
    }

    var arg_syms: [TypedCodeGenerator.max_method_arity]Symbol = undefined;
    for (0..method.arity) |pi| {
        const arg_sym = generator.freshSymbol(.value);
        arg_syms[pi] = arg_sym;
        if (method.is_recursive and pi == 0) {
            // Bounded runtime-gated recursion fuel so every recursive call
            // terminates quickly while still depending on `seed_sym`.
            const fuel_a = reader.intRangeAtMost(u8, 0, 3);
            const fuel_b = reader.intRangeAtMost(u8, 0, 3);
            try out.appendSlice(gpa, "    ");
            try TypedCodeGenerator.writeSymbolTo(out, gpa, arg_sym);
            try out.appendSlice(gpa, " : U64\n    ");
            try TypedCodeGenerator.writeSymbolTo(out, gpa, arg_sym);
            try out.appendSlice(gpa, " = if (");
            try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
            try out.print(gpa, " == {d}.U64) {d}.U64 else {d}.U64\n", .{ seed_val, fuel_a, fuel_b });
            continue;
        }
        // Always gate the first argument on the runtime seed so the call
        // cannot be folded at compile time.
        if (pi == 0 or reader.boolean()) {
            try emitRuntimeGatedBinding(gpa, out, generator, reader, types, arg_sym, arg_types[pi], seed_sym, seed_val, 1);
        } else {
            if (!types.containsOpenRow(arg_types[pi])) {
                try out.appendSlice(gpa, "    ");
                try Patterns.writeBindingSymbol(types, out, gpa, arg_sym, arg_types[pi]);
                try out.appendSlice(gpa, " : ");
                try types.writeTypeTo(out, gpa, arg_types[pi]);
                try out.appendSlice(gpa, "\n");
            }
            try out.appendSlice(gpa, "    ");
            try Patterns.writeBindingSymbol(types, out, gpa, arg_sym, arg_types[pi]);
            try out.appendSlice(gpa, " = ");
            try generator.writePureExprForType(out, gpa, reader, arg_types[pi], 1);
            try out.appendSlice(gpa, "\n");
        }
    }

    const res_sym = generator.freshSymbol(.value);
    const owner_mod = generator.moduleRootSymbol(method.module);
    if (!types.containsOpenRow(concrete_res)) {
        try out.appendSlice(gpa, "    ");
        try Patterns.writeBindingSymbol(types, out, gpa, res_sym, concrete_res);
        try out.appendSlice(gpa, " : ");
        try types.writeTypeTo(out, gpa, concrete_res);
        try out.appendSlice(gpa, "\n");
    }
    try out.appendSlice(gpa, "    ");
    try Patterns.writeBindingSymbol(types, out, gpa, res_sym, concrete_res);
    try out.appendSlice(gpa, " = ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, owner_mod);
    try out.appendSlice(gpa, ".");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, method.symbol);
    try out.appendSlice(gpa, "(");
    for (0..method.arity) |pi| {
        if (pi > 0) try out.appendSlice(gpa, ", ");
        try Patterns.writeBindingSymbol(types, out, gpa, arg_syms[pi], arg_types[pi]);
    }
    try out.appendSlice(gpa, ")\n");

    try emitValueObservation(gpa, out, generator, reader, types, res_sym, concrete_res, inspect_fn, eq_fn, set_has_fn, result_strs);
    return true;
}

/// Bind `sym : typ` to an expression whose value depends on `seed_sym` at
/// runtime so compile-time evaluation and constant folding cannot eliminate it.
fn emitRuntimeGatedBinding(
    gpa: std.mem.Allocator,
    out: *std.ArrayList(u8),
    generator: *TypedCodeGenerator,
    reader: *FuzzReader,
    types: *TypeTable,
    sym: Symbol,
    typ: TypeId,
    seed_sym: Symbol,
    seed_val: u64,
    fuel: u8,
) std.mem.Allocator.Error!void {
    if (!types.containsOpenRow(typ)) {
        try out.appendSlice(gpa, "    ");
        try Patterns.writeBindingSymbol(types, out, gpa, sym, typ);
        try out.appendSlice(gpa, " : ");
        try types.writeTypeTo(out, gpa, typ);
        try out.appendSlice(gpa, "\n");
    }
    try out.appendSlice(gpa, "    ");
    try Patterns.writeBindingSymbol(types, out, gpa, sym, typ);
    try out.appendSlice(gpa, " = ");

    if (typ == types.u64_id and reader.boolean()) {
        try out.appendSlice(gpa, "U64.plus_wrap(");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
        try out.appendSlice(gpa, ", ");
        try generator.writePureExprForType(out, gpa, reader, typ, fuel);
        try out.appendSlice(gpa, ")\n");
        return;
    }

    const branch_fuel: u8 = if (types.containsOpenRow(typ)) 0 else fuel;
    const cond_val = if (reader.boolean()) seed_val else seed_val + 1;
    try out.appendSlice(gpa, "if (");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, seed_sym);
    try out.print(gpa, " == {d}.U64) (", .{cond_val});
    try generator.writePureExprForType(out, gpa, reader, typ, branch_fuel);
    try out.appendSlice(gpa, ") else (");
    try generator.writePureExprForType(out, gpa, reader, typ, branch_fuel);
    try out.appendSlice(gpa, ")\n");
}

/// Observe a runtime value `sym : typ` via direct and generic `Str.inspect`,
/// generic equality/hashing when supported, and calling returned pure closures.
fn emitValueObservation(
    gpa: std.mem.Allocator,
    out: *std.ArrayList(u8),
    generator: *TypedCodeGenerator,
    reader: *FuzzReader,
    types: *TypeTable,
    sym: Symbol,
    typ: TypeId,
    inspect_fn: Symbol,
    eq_fn: Symbol,
    set_has_fn: Symbol,
    result_strs: *std.ArrayList(Symbol),
) std.mem.Allocator.Error!void {
    // 1. Inspect via either direct `Str.inspect` or generic `inspect_fn`.
    const rendered = generator.freshSymbol(.value);
    try out.appendSlice(gpa, "    ");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, rendered);
    try out.appendSlice(gpa, " = ");
    if (reader.boolean()) {
        try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_fn);
    } else {
        try out.appendSlice(gpa, "Str.inspect");
    }
    try out.appendSlice(gpa, "(");
    try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
    try out.appendSlice(gpa, ")\n");
    try result_strs.append(gpa, rendered);

    // 2. When the result type supports structural equality and hashing, also
    //    exercise both static and generic `==` and `Set` membership.
    if (types.isHashableEq(typ) and reader.boolean()) {
        const cmp_str = generator.freshSymbol(.value);
        try out.appendSlice(gpa, "    ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, cmp_str);
        try out.appendSlice(gpa, " = Str.inspect((");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, " == ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, ", ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, eq_fn);
        try out.appendSlice(gpa, "(");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, ", ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, "), ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, set_has_fn);
        try out.appendSlice(gpa, "([");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, "], ");
        try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
        try out.appendSlice(gpa, ")))\n");
        try result_strs.append(gpa, cmp_str);
    }

    // 3. If the value is a pure function/closure, invoke it once and inspect
    //    its return value so returned closures execute at runtime too.
    switch (types.get(typ)) {
        .func => |f| {
            if (!f.effectful and !types.containsEffectfulFunc(f.result)) {
                var all_pure_params = true;
                for (types.typesOf(f.params)) |ptyp| {
                    if (types.containsEffectfulFunc(ptyp)) {
                        all_pure_params = false;
                        break;
                    }
                }
                if (all_pure_params) {
                    const called_sym = generator.freshSymbol(.value);
                    if (!types.containsOpenRow(f.result)) {
                        try out.appendSlice(gpa, "    ");
                        try Patterns.writeBindingSymbol(types, out, gpa, called_sym, f.result);
                        try out.appendSlice(gpa, " : ");
                        try types.writeTypeTo(out, gpa, f.result);
                        try out.appendSlice(gpa, "\n");
                    }
                    try out.appendSlice(gpa, "    ");
                    try Patterns.writeBindingSymbol(types, out, gpa, called_sym, f.result);
                    try out.appendSlice(gpa, " = ");
                    try TypedCodeGenerator.writeSymbolTo(out, gpa, sym);
                    try out.appendSlice(gpa, "(");
                    for (0..f.params.len) |pi| {
                        if (pi > 0) try out.appendSlice(gpa, ", ");
                        const ptyp = types.types.items[f.params.start + pi];
                        try generator.writePureExprForType(out, gpa, reader, ptyp, 0);
                    }
                    try out.appendSlice(gpa, ")\n");

                    const called_str = generator.freshSymbol(.value);
                    try out.appendSlice(gpa, "    ");
                    try TypedCodeGenerator.writeSymbolTo(out, gpa, called_str);
                    try out.appendSlice(gpa, " = ");
                    try TypedCodeGenerator.writeSymbolTo(out, gpa, inspect_fn);
                    try out.appendSlice(gpa, "(");
                    try TypedCodeGenerator.writeSymbolTo(out, gpa, called_sym);
                    try out.appendSlice(gpa, ")\n");
                    try result_strs.append(gpa, called_str);
                }
            }
        },
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .empty_record, .list, .try_type, .box_type, .dict, .set, .record, .tuple, .tag_union, .nominal, .type_var => {},
    }
}

fn pickConcreteType(types: *const TypeTable, pool: []const TypeId, reader: *FuzzReader) TypeId {
    var buf: [32]TypeId = undefined;
    var count: usize = 0;
    for (pool) |t| {
        if (count >= buf.len) break;
        if (types.containsTypeVar(t) or types.containsEffectfulFunc(t) or types.containsOpenRow(t)) continue;
        buf[count] = t;
        count += 1;
    }
    if (count == 0) return types.u64_id;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

fn pickConcreteTypeForWhere(
    generator: *const TypedCodeGenerator,
    types: *const TypeTable,
    pool: []const TypeId,
    where_kind: TypedCodeGenerator.WhereKind,
    reader: *FuzzReader,
) TypeId {
    var buf: [32]TypeId = undefined;
    var count: usize = 0;
    for (pool) |t| {
        if (count >= buf.len) break;
        if (types.containsTypeVar(t) or types.containsEffectfulFunc(t) or types.containsOpenRow(t)) continue;
        if (!generator.satisfiesWhere(t, where_kind)) continue;
        buf[count] = t;
        count += 1;
    }
    if (count == 0) return types.u64_id;
    return buf[reader.intRangeLessThan(usize, 0, count)];
}

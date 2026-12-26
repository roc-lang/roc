//! Checks every program twice, with ground type sharing on and off (design.md
//! "Shared Ground Types"), and requires the same reports and the same types.
//!
//! The programs are every snapshot's source, the programs the CLI tests run
//! (`program_dirs`), and the multi-module programs the typed generator writes,
//! some with type errors in them. A difference is a compiler bug: there is no
//! way to exempt a program. A mistake checking makes both ways is not a
//! difference, so this test says nothing about it.
//!
//! Where two written types meet and only one names a part by an alias, a merge
//! without sharing gives both types the name, while shared types stay as they
//! were written (design.md "Shared Ground Types"). Types that differ only so
//! are counted and are no failure. A report that shows the difference is one,
//! and so is the callable of a method call or an operator, whose type comes
//! from that one use.
//!
//!   zig build run-test-ground-sharing-differential
//!   zig build run-test-ground-sharing-differential -- --filter record
//!   zig build run-test-ground-sharing-differential -- path/to/app.roc
//!   zig build run-test-ground-sharing-differential -- --filter "well-typed program 7" --show
//!
//! `types.ground_sharing` says what "off" means.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const check = @import("check");
const compile = @import("compile");
const eval = @import("eval");
const parse = @import("parse");
const reporting = @import("reporting");
const shim_io = @import("shim_io");
const types = @import("types");
const BuildWrapperGenerator = @import("BuildWrapperGenerator.zig");
const CompileConfig = @import("CompileConfig.zig");
const FuzzReader = @import("FuzzReader.zig");
const GroundTypeComparison = @import("ground_type_comparison.zig");
const TypedCodeGenerator = @import("TypedCodeGenerator.zig");

const Allocator = std.mem.Allocator;
const Can = can.Can;
const Check = check.Check;
const CoreCtx = compile.CoreCtx;
const ModuleEnv = can.ModuleEnv;
const Report = reporting.Report;
const SExprTree = base.SExprTree;

/// Lets a 32-bit Arm build ask the kernel its page size (see
/// `shim_io.page_size_max`).
pub const std_options: std.Options = .{
    .page_size_max = shim_io.page_size_max,
};

/// Lets this program turn sharing off (`types.ground_sharing`).
pub const roc_switchable_ground_sharing = true;

/// A compiler panic names the program and the setting it was checked under.
pub const panic = std.debug.FullPanic(panicNamingProgram);

threadlocal var checking: ?struct { name: []const u8, sharing: bool } = null;

fn panicNamingProgram(message: []const u8, first_trace_addr: ?usize) noreturn {
    if (checking) |current| {
        checking = null;
        std.debug.print("\nwhile checking {s} with sharing {s}:\n", .{ current.name, if (current.sharing) "on" else "off" });
    }
    std.debug.defaultPanic(message, first_trace_addr);
}

const snapshots_dir = "test/snapshots";

/// Every Roc file directly in these is a program, or a module checked as one.
const program_dirs = [_][]const u8{ "test/cli", "test/fx", "test/fx-open" };

/// How many programs each generator mode writes, and how many bytes of
/// decisions each gets.
const generated_per_mode = 60;
const generated_decision_bytes = 1536;

const SourceFile = struct { name: []const u8, source: []const u8 };

const Program = struct {
    name: []const u8,
    work: union(enum) {
        /// One module, checked as the snapshot tool checks it.
        module: struct { mode: compile.single_module.ParseMode, source: []const u8, dir: []const u8 },
        /// Files to write out and build from the one at `root`.
        files: struct { files: []const SourceFile, root: usize },
        /// A generated program.
        generated: struct { seed: u64, type_errors: bool },
        /// A program on disk.
        path: []const u8,
    },
};

const Shared = struct {
    gpa: Allocator,
    io: std.Io,
    cwd: []const u8,
    scratch_dir: []const u8,
    builtin_modules: *const eval.BuiltinModules,
    programs: []const Program,
    /// Print every program's sources and reports, not only a differing one's.
    show: bool,
    next: std.atomic.Value(usize) = .init(0),
    modules_compared: std.atomic.Value(usize) = .init(0),
    /// How many types differ only in which parts they name by an alias.
    named_differently: std.atomic.Value(usize) = .init(0),
    failures: std.atomic.Value(usize) = .init(0),
    output: std.Io.Mutex = .init,
};

/// One module as one check left it.
const CheckedModule = struct { name: []const u8, env: *ModuleEnv };

/// Everything compared about one check of one program.
const Outcome = struct {
    reports: []const u8,
    modules: []const CheckedModule,
};

pub fn main(init: std.process.Init) anyerror!void {
    var gpa_impl: std.heap.DebugAllocator(.{ .thread_safe = true, .stack_trace_frames = 0, .safety = false }) = .init;
    const gpa = gpa_impl.allocator();
    const io = init.io;
    var arena_impl = std.heap.ArenaAllocator.init(gpa);
    const arena = arena_impl.allocator();

    var filter: ?[]const u8 = null;
    var scratch_dir: ?[]const u8 = null;
    var show = false;
    var thread_count: usize = @min(std.Thread.getCpuCount() catch 1, 8);
    var programs: std.ArrayList(Program) = .empty;

    const args = try init.minimal.args.toSlice(arena);
    var index: usize = 1;
    while (index < args.len) : (index += 1) {
        const arg = args[index];
        if (std.mem.eql(u8, arg, "--filter")) {
            index += 1;
            filter = args[index];
        } else if (std.mem.eql(u8, arg, "--threads")) {
            index += 1;
            thread_count = try std.fmt.parseInt(usize, args[index], 10);
        } else if (std.mem.eql(u8, arg, "--show")) {
            show = true;
        } else if (std.mem.eql(u8, arg, "--scratch-dir")) {
            index += 1;
            scratch_dir = args[index];
        } else {
            try programs.append(arena, .{ .name = arg, .work = .{ .path = arg } });
        }
    }

    if (programs.items.len == 0) {
        try collectSnapshots(arena, io, &programs);
        for (program_dirs) |dir| try collectProgramFiles(arena, io, dir, &programs);
        for ([_]bool{ false, true }) |type_errors| {
            for (0..generated_per_mode) |seed| {
                try programs.append(arena, .{
                    .name = try std.fmt.allocPrint(arena, "generated {s} program {d}", .{ if (type_errors) "ill-typed" else "well-typed", seed }),
                    .work = .{ .generated = .{ .seed = seed, .type_errors = type_errors } },
                });
            }
        }
    }
    if (filter) |text| {
        var kept: usize = 0;
        for (programs.items) |program| {
            if (std.mem.find(u8, program.name, text) == null) continue;
            programs.items[kept] = program;
            kept += 1;
        }
        programs.shrinkRetainingCapacity(kept);
    }
    if (programs.items.len == 0) return fail("no program matches", .{});

    const cwd = try std.Io.Dir.cwd().realPathFileAlloc(io, ".", arena);
    const scratch = scratch_dir orelse return fail("--scratch-dir is required", .{});
    try std.Io.Dir.cwd().createDirPath(io, scratch);

    var builtin_modules = try eval.BuiltinModules.init(gpa, io);
    var shared: Shared = .{
        .gpa = gpa,
        .io = io,
        .cwd = cwd,
        .scratch_dir = try std.Io.Dir.cwd().realPathFileAlloc(io, scratch, arena),
        .builtin_modules = &builtin_modules,
        .show = show,
        .programs = programs.items,
    };

    const threads = try arena.alloc(std.Thread, @min(thread_count, programs.items.len));
    for (threads, 0..) |*thread, worker| {
        thread.* = try std.Thread.spawn(.{ .stack_size = worker_stack_size }, runWorker, .{ &shared, worker });
    }
    for (threads) |thread| thread.join();

    const failures = shared.failures.load(.monotonic);
    std.debug.print("{d} programs ({d} modules) checked with ground type sharing on and off, {d} differ; {d} types differ only in alias names\n", .{
        programs.items.len, shared.modules_compared.load(.monotonic), failures, shared.named_differently.load(.monotonic),
    });
    if (failures != 0) return fail("ground type sharing changed what checking a program reports or infers", .{});
}

const worker_stack_size = 512 * 1024 * 1024;

fn fail(comptime message: []const u8, args: anytype) error{GroundSharingDifferential} {
    std.debug.print("error: " ++ message ++ "\n", args);
    return error.GroundSharingDifferential;
}

fn runWorker(shared: *Shared, worker: usize) void {
    // Building a program evaluates its constants, and one that recurses
    // without end is reported, not a crash.
    _ = base.stack_overflow.installForCurrentThread();
    while (true) {
        const index = shared.next.fetchAdd(1, .monotonic);
        if (index >= shared.programs.len) return;
        compareProgram(shared, worker, shared.programs[index]) catch |err| {
            std.debug.panic("{s}: {s}", .{ shared.programs[index].name, @errorName(err) });
        };
    }
}

fn compareProgram(shared: *Shared, worker: usize, program: Program) anyerror!void {
    var arena_impl = std.heap.ArenaAllocator.init(shared.gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    var on: Run = .{ .shared = shared, .arena = arena };
    defer on.deinit();
    var off: Run = .{ .shared = shared, .arena = arena };
    defer off.deinit();

    const staged = try stage(shared, arena, worker, program);
    defer types.ground_sharing.setEnabled(true);
    types.ground_sharing.setEnabled(true);
    checking = .{ .name = program.name, .sharing = true };
    const with_sharing = try on.checkOnce(program, staged);
    types.ground_sharing.setEnabled(false);
    checking = .{ .name = program.name, .sharing = false };
    const without_sharing = try off.checkOnce(program, staged);
    checking = null;

    var differences: std.Io.Writer.Allocating = .init(arena);
    try compareOutcomes(shared, &differences.writer, with_sharing, without_sharing);
    const differs = differences.written().len != 0;
    if (!differs and !shared.show) return;

    if (differs) _ = shared.failures.fetchAdd(1, .monotonic);
    shared.output.lockUncancelable(shared.io);
    defer shared.output.unlock(shared.io);
    std.debug.print("\n=== {s} ===\n{s}", .{ program.name, differences.written() });
    if (staged) |files| if (shared.show or program.work == .generated) {
        for (files.files) |file| std.debug.print("\n--- {s}\n{s}\n", .{ file.name, file.source });
    };
    if (shared.show) std.debug.print("\n--- reports\n{s}\n", .{with_sharing.reports});
}

/// A program's files, written out where both checks read them.
const Staged = struct { files: []const SourceFile, root_path: []const u8, strategy: CompileConfig.SpecializationStrategy };

fn stage(shared: *Shared, arena: Allocator, worker: usize, program: Program) anyerror!?Staged {
    var strategy: CompileConfig.SpecializationStrategy = .boxy;
    const files: []const SourceFile, const root: usize = switch (program.work) {
        .module => return null,
        .path => |path| return .{ .files = &.{}, .root_path = try std.Io.Dir.cwd().realPathFileAlloc(shared.io, path, arena), .strategy = strategy },
        .files => |given| .{ given.files, given.root },
        .generated => |generated| blk: {
            const input = try arena.alloc(u8, generated_decision_bytes);
            var random = std.Random.DefaultPrng.init(generated.seed);
            random.random().bytes(input);
            var reader = FuzzReader.init(input);
            const config = CompileConfig.Build.draw(&reader);
            strategy = config.strategy;
            var modules = TypedCodeGenerator.init(shared.gpa, &reader);
            defer modules.deinit();
            if (generated.type_errors) modules.allowTypeErrors(reader.intRangeAtMost(u8, 1, 3));
            try modules.generateModules();
            var wrapper = BuildWrapperGenerator.init(shared.gpa, &reader, &modules);
            defer wrapper.deinit();
            try wrapper.generate(config.target);
            const written = try arena.alloc(SourceFile, modules.moduleCount() + 2);
            for (written[0..modules.moduleCount()], 0..) |*file, index| {
                file.* = .{ .name = try arena.dupe(u8, modules.moduleFileName(index)), .source = try arena.dupe(u8, modules.moduleOutput(index)) };
            }
            written[written.len - 2] = .{ .name = try arena.dupe(u8, wrapper.getAppFileName()), .source = try arena.dupe(u8, wrapper.getAppOutput()) };
            written[written.len - 1] = .{ .name = try arena.dupe(u8, wrapper.getPlatformFileName()), .source = try arena.dupe(u8, wrapper.getPlatformOutput()) };
            break :blk .{ written, written.len - 2 };
        },
    };

    const dir_path = try std.fmt.allocPrint(arena, "{s}/{d}", .{ shared.scratch_dir, worker });
    try std.Io.Dir.cwd().deleteTree(shared.io, dir_path);
    for (files) |file| {
        const path = try std.fs.path.join(arena, &.{ dir_path, file.name });
        try std.Io.Dir.cwd().createDirPath(shared.io, std.fs.path.dirname(path).?);
        try std.Io.Dir.cwd().writeFile(shared.io, .{ .sub_path = path, .data = file.source });
    }
    return .{ .files = files, .root_path = try std.fs.path.join(arena, &.{ dir_path, files[root].name }), .strategy = strategy };
}

/// One check of one program, which owns the module environments its outcome
/// names.
const Run = struct {
    shared: *Shared,
    arena: Allocator,
    build_env: ?compile.BuildEnv = null,
    module_env: ?*ModuleEnv = null,

    fn deinit(self: *Run) void {
        if (self.build_env) |*build_env| build_env.deinit();
        if (self.module_env) |module_env| module_env.deinit();
    }

    fn checkOnce(self: *Run, program: Program, staged: ?Staged) anyerror!Outcome {
        return switch (program.work) {
            .module => |module| self.checkModule(program.name, module.mode, module.source, module.dir),
            .files, .generated, .path => self.checkProgram(staged.?),
        };
    }

    fn checkProgram(self: *Run, staged: Staged) anyerror!Outcome {
        const shared = self.shared;
        self.build_env = try CompileConfig.initBuildEnv(shared.gpa, shared.io, shared.cwd, staged.strategy);
        const build_env = &self.build_env.?;
        build_env.setPostCheckPublicationMode(.none);

        var reports: std.Io.Writer.Allocating = .init(self.arena);
        build_env.build(staged.root_path) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => try reports.writer.print("build failed: {s}\n", .{@errorName(err)}),
        };
        const drained = try build_env.drainReports();
        defer build_env.freeDrainedReports(drained);
        for (drained) |module| {
            try reports.writer.print("{s}\n", .{module.abs_path});
            try writeReports(self.arena, module.reports, &reports.writer);
        }

        var modules: std.ArrayList(CheckedModule) = .empty;
        if (build_env.coordinator != null) {
            const compiled = try build_env.getCompiledModules(self.arena);
            for (compiled) |module| {
                try modules.append(self.arena, .{
                    .name = try std.fmt.allocPrint(self.arena, "{s}.{s}", .{ module.package_name, module.name }),
                    .env = module.semantic.env,
                });
            }
        }
        return .{ .reports = reports.written(), .modules = modules.items };
    }

    fn checkModule(self: *Run, name: []const u8, mode: compile.single_module.ParseMode, source: []const u8, dir: []const u8) anyerror!Outcome {
        const gpa = self.shared.gpa;
        const builtins = self.shared.builtin_modules;
        const builtin_env = builtins.builtin_module.env;
        const env = try self.arena.create(ModuleEnv);
        env.* = try ModuleEnv.init(gpa, source);
        self.module_env = env;

        const ast = try compile.single_module.parseSingleModule(gpa, env, mode, .{ .module_name = std.fs.path.stem(name) });
        defer ast.deinit();
        var reports: std.Io.Writer.Allocating = .init(self.arena);
        if (ast.source_rejected) return .{ .reports = "source rejected", .modules = &.{} };

        var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(gpa);
        defer module_envs.deinit();
        const roc_ctx = CoreCtx.default(gpa, gpa, self.shared.io);
        const imported_envs = [_]*ModuleEnv{@constCast(builtin_env)};
        var checker = switch (mode) {
            .file => try compile.package.canonicalizeAndTypeCheckModule(
                roc_ctx,
                gpa,
                env,
                ast,
                builtin_env,
                builtins.builtin_indices,
                &imported_envs,
                &module_envs,
                dir,
                .checking,
            ),
            .expr, .statement, .header => blk: {
                var czer = try Can.initModule(roc_ctx, env, ast, .{
                    .builtin_types = .{ .builtin_module_env = builtin_env, .builtin_indices = builtins.builtin_indices },
                    .is_entry_module = true,
                });
                defer czer.deinit();
                const expr = switch (mode) {
                    .expr => try czer.canonicalizeExpr(@fromBackingInt(@intCast(ast.root_node_idx))),
                    .statement => stmt: {
                        try czer.canonicalizeStatementForSnapshot(@fromBackingInt(@intCast(ast.root_node_idx)));
                        break :stmt null;
                    },
                    .header, .file => null,
                };
                try env.publishScratchDiagnostics();

                try Can.populateModuleEnvs(&module_envs, env, builtin_env, builtins.builtin_indices);
                try can.resolveDeferredFileImports(env, .{ .read = .{ .ctx = roc_ctx } });
                env.imports.clearResolvedModules();
                try env.imports.resolveImportsByExactModuleName(env, &imported_envs);
                env.imports.markUnresolvedImportsFailedBeforeChecking();
                try can.resolveDeferredImports(env, .{ .imports = .{ .resolved_store = &imported_envs } });
                var checker = try Check.init(gpa, &env.types, env, &imported_envs, &module_envs, .{
                    .bool_stmt = builtins.builtin_indices.bool_type,
                    .try_stmt = builtins.builtin_indices.try_type,
                    .str_stmt = builtins.builtin_indices.str_type,
                    .builtin_module = builtin_env,
                    .builtin_indices = builtins.builtin_indices,
                });
                errdefer checker.deinit();
                checker.fixupTypeWriter();
                if (expr) |canonicalized| try checker.checkExprRepl(canonicalized.idx) else try checker.checkFile();
                break :blk checker;
            },
        };
        defer checker.deinit();
        checker.fixupTypeWriter();

        var list: std.ArrayList(Report) = .empty;
        defer check.module_reports.deinit(gpa, &list);
        try check.module_reports.appendUnfinalizedModule(gpa, &list, ast, env, &checker, name, &.{});
        try writeReports(self.arena, list.items, &reports.writer);
        const modules = try self.arena.alloc(CheckedModule, 1);
        modules[0] = .{ .name = name, .env = env };
        return .{ .reports = reports.written(), .modules = modules };
    }
};

fn writeReports(arena: Allocator, reports: []const Report, writer: *std.Io.Writer) anyerror!void {
    var tree = SExprTree.init(arena);
    defer tree.deinit();
    try reporting.pushReportsToSExprTree(reports, &tree);
    try tree.toStringPretty(writer, .skip_linecol);
    try writer.writeAll("\n");
}

fn compareOutcomes(shared: *Shared, out: *std.Io.Writer, on: Outcome, off: Outcome) anyerror!void {
    if (!std.mem.eql(u8, on.reports, off.reports)) {
        try out.print("reports with sharing on:\n{s}\nreports with sharing off:\n{s}\n", .{ on.reports, off.reports });
    }
    if (on.modules.len != off.modules.len) {
        try out.print("{d} modules checked with sharing on, {d} with it off\n", .{ on.modules.len, off.modules.len });
        return;
    }
    for (on.modules) |module| {
        const other = for (off.modules) |candidate| {
            if (std.mem.eql(u8, module.name, candidate.name)) break candidate;
        } else {
            try out.print("module {s} was checked only with sharing on\n", .{module.name});
            continue;
        };
        try compareModules(shared, out, module, other);
        _ = shared.modules_compared.fetchAdd(1, .monotonic);
    }
}

/// How many differing types of one module are printed.
const max_printed_types = 5;

fn compareModules(shared: *Shared, out: *std.Io.Writer, on: CheckedModule, off: CheckedModule) anyerror!void {
    const on_nodes = &on.env.store.nodes;
    const off_nodes = &off.env.store.nodes;
    if (on_nodes.len() != off_nodes.len()) {
        try out.print("{s}: {d} nodes with sharing on, {d} with it off\n", .{ on.name, on_nodes.len(), off_nodes.len() });
        return;
    }
    var comparison = GroundTypeComparison.init(shared.gpa, on.env, off.env, .named);
    defer comparison.deinit();
    var unnamed = GroundTypeComparison.init(shared.gpa, on.env, off.env, .transparent);
    defer unnamed.deinit();

    var differing: usize = 0;
    for (0..@intCast(on_nodes.len())) |raw| {
        const node: can.CIR.Node.Idx = @fromBackingInt(@intCast(raw));
        const tag = on_nodes.fieldItem(.tag, node);
        const other_tag = off_nodes.fieldItem(.tag, node);
        const node_var = ModuleEnv.varFrom(node);
        var on_var = node_var;
        var off_var = node_var;
        const same_named = tag == other_tag and try comparison.sameType(node_var, node_var);
        const same = same_named or (tag == other_tag and try unnamed.sameType(node_var, node_var));
        if (same and !same_named) _ = shared.named_differently.fetchAdd(1, .monotonic);
        if (same) {
            on_var = callableOf(on.env, node, tag) orelse {
                if (callableOf(off.env, node, tag) == null) continue;
                differing += 1;
                try out.print("{s}: {s} (node {d}) states a requirement only with sharing off\n", .{ on.name, @tagName(tag), raw });
                continue;
            };
            off_var = callableOf(off.env, node, tag) orelse {
                differing += 1;
                try out.print("{s}: {s} (node {d}) states a requirement only with sharing on\n", .{ on.name, @tagName(tag), raw });
                continue;
            };
            if (try comparison.sameType(on_var, off_var)) continue;
            // A plain call's callable is the called function's written type.
            if (tag == .expr_call and try unnamed.sameType(on_var, off_var)) {
                _ = shared.named_differently.fetchAdd(1, .monotonic);
                continue;
            }
        }
        differing += 1;
        if (differing > max_printed_types) continue;
        try out.print("{s}: {s} (node {d}) at bytes {d}-{d}\n", .{
            on.name,
            @tagName(tag),
            raw,
            on.env.store.getNodeRegion(node).start.offset,
            on.env.store.getNodeRegion(node).end.offset,
        });
        if (tag != other_tag) try out.print("  node with sharing off: {s}\n", .{@tagName(other_tag)});
        try writeType(out, "on ", on.env, on_var);
        try writeType(out, "off", off.env, off_var);
        if (tag == other_tag) if (if (same and tag != .expr_call) comparison.difference else unnamed.difference) |difference| {
            try out.writeAll("  which differ in:\n");
            try writeType(out, "on ", on.env, difference.left);
            try writeType(out, "off", off.env, difference.right);
        };
    }
    if (differing > max_printed_types) try out.print("{s}: {d} types differ\n", .{ on.name, differing });
}

/// The callable of the requirement `node` states, for a node that is a method
/// call or an operator.
fn callableOf(env: *const ModuleEnv, node: can.CIR.Node.Idx, tag: can.CIR.Node.Tag) ?types.Var {
    const states_requirement = tag == .expr_dispatch_call or tag == .expr_interpolation or tag == .expr_structural_eq or
        tag == .expr_structural_hash or tag == .expr_method_eq or tag == .expr_type_dispatch_call or tag == .expr_call;
    if (!states_requirement) return null;
    const expr = env.store.getExpr(@fromBackingInt(@intCast(@backingInt(node))));
    if (expr == .e_call) return expr.e_call.constraint_fn_var;
    if (expr == .e_dispatch_call) return expr.e_dispatch_call.constraint_fn_var;
    if (expr == .e_interpolation) return expr.e_interpolation.constraint_fn_var;
    if (expr == .e_method_eq) return expr.e_method_eq.constraint_fn_var;
    if (expr == .e_type_dispatch_call) return expr.e_type_dispatch_call.constraint_fn_var;
    return null;
}

fn writeType(out: *std.Io.Writer, setting: []const u8, env: *ModuleEnv, var_: types.Var) anyerror!void {
    var writer = try env.initTypeWriter();
    defer writer.deinit();
    try out.print("  type with sharing {s}: {s} ({s})\n", .{
        setting,
        try writer.writeGet(var_, .one_line),
        @tagName(env.types.resolveVar(var_).desc.content),
    });
}

fn collectSnapshots(arena: Allocator, io: std.Io, programs: *std.ArrayList(Program)) anyerror!void {
    var dir = std.Io.Dir.cwd().openDir(io, snapshots_dir, .{ .iterate = true }) catch return fail("run this from the repository root", .{});
    defer dir.close(io);
    var walker = try dir.walk(arena);
    defer walker.deinit();
    const first = programs.items.len;
    while (try walker.next(io)) |entry| {
        if (entry.kind != .file or !std.mem.endsWith(u8, entry.path, ".md")) continue;
        const text = try dir.readFileAlloc(io, entry.path, arena, .limited(16 * 1024 * 1024));
        try appendSnapshot(arena, programs, try std.fmt.allocPrint(arena, "{s}/{s}", .{ snapshots_dir, entry.path }), text);
    }
    sortByName(programs.items[first..]);
}

fn sortByName(programs: []Program) void {
    std.mem.sort(Program, programs, {}, struct {
        fn before(_: void, a: Program, b: Program) bool {
            return std.mem.lessThan(u8, a.name, b.name);
        }
    }.before);
}

fn collectProgramFiles(arena: Allocator, io: std.Io, dir_path: []const u8, programs: *std.ArrayList(Program)) anyerror!void {
    var dir = std.Io.Dir.cwd().openDir(io, dir_path, .{ .iterate = true }) catch return fail("run this from the repository root", .{});
    defer dir.close(io);
    var entries = dir.iterate();
    const first = programs.items.len;
    while (try entries.next(io)) |entry| {
        if (entry.kind != .file or !std.mem.endsWith(u8, entry.name, ".roc")) continue;
        const source = try dir.readFileAlloc(io, entry.name, arena, .limited(16 * 1024 * 1024));
        // Checking a program that names a package by URL downloads it.
        if (std.mem.find(u8, source, "platform \"http") != null or std.mem.find(u8, source, ": \"http") != null) continue;
        const path = try std.fmt.allocPrint(arena, "{s}/{s}", .{ dir_path, entry.name });
        try programs.append(arena, .{ .name = path, .work = .{ .path = path } });
    }
    sortByName(programs.items[first..]);
}

fn section(text: []const u8, header: []const u8) ?[]const u8 {
    const start = (std.mem.find(u8, text, header) orelse return null) + header.len;
    const end = std.mem.findPos(u8, text, start, "\n~~~\n") orelse return null;
    return text[start..end];
}

fn metaValue(meta: []const u8, name: []const u8) ?[]const u8 {
    var lines = std.mem.splitScalar(u8, meta, '\n');
    while (lines.next()) |line| {
        const equals = std.mem.findScalar(u8, line, '=') orelse continue;
        if (std.mem.eql(u8, line[0..equals], name)) return line[equals + 1 ..];
    }
    return null;
}

fn appendSnapshot(arena: Allocator, programs: *std.ArrayList(Program), path: []const u8, text: []const u8) anyerror!void {
    const meta = section(text, "# META\n~~~ini\n") orelse return;
    if (metaValue(meta, "skip")) |skip| if (std.mem.eql(u8, skip, "true")) return;
    const declared = metaValue(meta, "type") orelse return fail("{s} has no type", .{path});
    const kind_text = declared[0 .. std.mem.findScalar(u8, declared, ':') orelse declared.len];
    const Kind = enum { file, snippet, package, platform, app, mono, reporting, header, expr, statement, repl, docs, dev_object };
    const kind = std.meta.stringToEnum(Kind, kind_text) orelse return fail("{s} has an unknown type: {s}", .{ path, kind_text });

    if (kind == .docs or kind == .dev_object) {
        const header = "# SOURCE\n";
        const start = std.mem.find(u8, text, header) orelse return;
        const files = try multiFileSource(arena, text[start + header.len ..]);
        if (files.len == 0) return fail("{s} has no source files", .{path});
        var root: usize = 0;
        for (files, 0..) |file, index| if (std.mem.eql(u8, file.name, "app.roc")) {
            root = index;
        };
        return programs.append(arena, .{ .name = path, .work = .{ .files = .{ .files = files, .root = root } } });
    }

    const written = section(text, "# SOURCE\n~~~roc\n") orelse return;
    const source = if (metaValue(meta, "source_escapes") != null) try std.mem.replaceOwned(u8, arena, written, "\\r", "\r") else written;
    try programs.append(arena, .{
        .name = path,
        .work = .{
            .module = .{
                .dir = std.fs.path.dirname(path).?,
                .source = if (kind == .repl) try replModule(arena, source) else source,
                .mode = switch (kind) {
                    .file, .snippet, .package, .platform, .app, .mono, .reporting, .repl => .file,
                    .header => .header,
                    .expr => .expr,
                    .statement => .statement,
                    .docs, .dev_object => unreachable, // these snapshots were added above as whole programs
                },
            },
        },
    });
}

/// The files of a multi-file snapshot, whose source section `text` starts
/// with: a `## name` heading and a code block each.
fn multiFileSource(arena: Allocator, text: []const u8) anyerror![]const SourceFile {
    var files: std.ArrayList(SourceFile) = .empty;
    var rest = text;
    while (true) {
        rest = std.mem.trimStart(u8, rest, "\r\n");
        const heading = "## ";
        const block = "~~~roc\n";
        const block_end = "\n~~~";
        if (!std.mem.startsWith(u8, rest, heading)) return files.items;
        const name_end = std.mem.findScalar(u8, rest, '\n') orelse return files.items;
        const start = (std.mem.findPos(u8, rest, name_end, block) orelse return files.items) + block.len;
        const end = std.mem.findPos(u8, rest, start, block_end) orelse return files.items;
        try files.append(arena, .{
            .name = std.mem.trim(u8, rest[heading.len..name_end], " \r"),
            .source = rest[start .. end + 1],
        });
        rest = rest[end + block_end.len ..];
    }
}

/// A REPL session as one module: its definitions, and a definition of its own
/// for each expression entered.
fn replModule(arena: Allocator, session: []const u8) anyerror![]const u8 {
    var module: std.Io.Writer.Allocating = .init(arena);
    var inputs = std.mem.splitSequence(u8, session, "»");
    _ = inputs.next();
    var count: usize = 0;
    while (inputs.next()) |raw| {
        const input = std.mem.trim(u8, raw, " \t\r\n");
        if (input.len == 0) continue;
        count += 1;
        if (try parsesAs(arena, input, .expr)) {
            try module.writer.print("repl_input_{d} = {{\n{s}\n}}\n\n", .{ count, input });
        } else {
            try module.writer.print("{s}\n\n", .{input});
        }
    }
    return module.written();
}

fn parsesAs(arena: Allocator, source: []const u8, comptime mode: compile.single_module.ParseMode) anyerror!bool {
    var common = try base.CommonEnv.init(arena, source);
    const ast = switch (mode) {
        .expr => try parse.expr(arena, &common),
        .file => try parse.file(arena, &common),
        .statement => try parse.statement(arena, &common),
        .header => try parse.header(arena, &common),
    };
    return !ast.hasErrors();
}

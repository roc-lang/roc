//! Check-only benchmark: parses, canonicalizes and type-checks Roc modules,
//! timing the type-checking phase on its own.
//!
//! Build it with an optimized compiler (`zig build build-bench-check
//! -Doptimize=ReleaseFast`); timings from a Debug build are meaningless.
//!
//! Usage: check_bench [--iters N] [--warmup N] SPEC...
//!
//! A SPEC is a path to a `.roc` file, or `gen:NAME:SIZE` for one of the
//! generated stress programs below. Each program is checked `warmup` times
//! untimed, then `iters` times timed, and the tool prints the minimum and
//! median of the check phase and of the whole parse→check pipeline.

const std = @import("std");
const base = @import("base");
const parse = @import("parse");
const can_mod = @import("can");
const check = @import("check");
const shim_io = @import("shim_io");

/// Lets a 32-bit Arm build ask the kernel its page size (see
/// `shim_io.page_size_max`).
pub const std_options: std.Options = .{
    .page_size_max = shim_io.page_size_max,
};

const CIR = can_mod.CIR;
const Can = can_mod.Can;
const ModuleEnv = can_mod.ModuleEnv;
const CoreCtx = can_mod.CoreCtx;
const builtin_static = can_mod.BuiltinStatic;
const Check = check.Check;
const compiled_builtins = @import("compiled_builtins");

const Allocator = std.mem.Allocator;

fn monotonicNs(io: std.Io) u64 {
    return @intCast(std.Io.Clock.awake.now(io).toNanoseconds());
}

/// Generated stress programs, each scaling one shape of program with SIZE so a
/// superlinear cost in the checker shows up as superlinear time.
const Generator = enum {
    /// A chain of method calls, each on the previous call's still-flex result.
    chain,
    /// Method calls on many fields of one unannotated record parameter,
    /// followed by lists that unify those fields pairwise: the record's row
    /// grows with SIZE and is unified once per field.
    fanout,
    /// Method calls on many unannotated parameters, followed by lists that
    /// unify those parameters pairwise, so many pool vars at one
    /// generalization boundary resolve to the same few roots.
    params,
    /// A long body of arithmetic on unannotated number literals.
    literals,
    /// Many top-level unannotated constants built from number literals.
    constants,
    /// A recursive group of unannotated methods on one nominal type, each
    /// calling the next through method syntax on a concrete receiver: the
    /// whole group is one strongly connected component.
    methods,
    /// A tree of unannotated generic defs (#13308, from
    /// CONTRIBUTING/profiling/check_scaling.py).
    generic_defs,
    /// Many interpolations placing requirements on one receiver (#13310,
    /// from CONTRIBUTING/profiling/check_scaling.py).
    interpolation,

    fn write(self: Generator, w: *std.Io.Writer, n: usize) std.Io.Writer.Error!void {
        switch (self) {
            .generic_defs => {
                for (0..n) |i| {
                    const left = 2 * i + 1;
                    if (left + 1 < n) {
                        try w.print("f_{d} = |x| f_{d}(x) + f_{d}(x) + {d}\n\n", .{ i, left, left + 1, i });
                    } else if (left < n) {
                        try w.print("f_{d} = |x| f_{d}(x) * 2 + {d}\n\n", .{ i, left, i });
                    } else {
                        try w.print("f_{d} = |x| x * {d} + {d}\n\n", .{ i, i % 7 + 1, i });
                    }
                }
                try w.writeAll("main : I64 -> I64\nmain = |x| f_0(x)\n");
            },
            .interpolation => {
                try w.writeAll("greet : Str -> Str\ngreet = |name| {\n\tparts = [\n");
                for (0..n) |i| try w.print("\t\t\"line {d} for ${{name}} and some literal text\",\n", .{i});
                try w.writeAll("\t]\n\tStr.join_with(parts, \"\\n\")\n}\n");
            },
            .chain => {
                try w.writeAll("f = |x| {\n    v0 = x.step()\n");
                for (1..n) |i| try w.print("    v{d} = v{d}.step()\n", .{ i, i - 1 });
                try w.print("    v{d}\n}}\n", .{n - 1});
            },
            .fanout => {
                try w.writeAll("f = |r| {\n");
                for (0..n) |i| try w.print("    a{d} = r.f{d}.m()\n", .{ i, i });
                for (0..n) |i| try w.print("    b{d} = [r.f{d}, r.f{d}]\n", .{ i, i, (i + 1) % n });
                try w.writeAll("    (");
                for (0..n) |i| try w.print("a{d}, b{d}, ", .{ i, i });
                try w.writeAll(")\n}\n");
            },
            .params => {
                try w.writeAll("f = |");
                for (0..n) |i| try w.print("p{d}, ", .{i});
                try w.writeAll("| {\n");
                for (0..n) |i| try w.print("    a{d} = p{d}.m()\n", .{ i, i });
                for (0..n) |i| try w.print("    b{d} = [p{d}, p{d}]\n", .{ i, i, (i + 1) % n });
                try w.writeAll("    (");
                for (0..n) |i| try w.print("a{d}, b{d}, ", .{ i, i });
                try w.writeAll(")\n}\n");
            },
            .literals => {
                try w.writeAll("f = |x| {\n    v0 = x + 1\n");
                for (1..n) |i| try w.print("    v{d} = v{d} * {d} + {d}\n", .{ i, i - 1, i % 7 + 1, i });
                try w.print("    v{d}\n}}\n", .{n - 1});
            },
            .constants => {
                try w.writeAll("c0 = 1\n");
                for (1..n) |i| try w.print("c{d} = c{d} * {d} + {d}\n", .{ i, i - 1, i % 7 + 1, i });
            },
            .methods => {
                try w.writeAll("Counter := { count : U64 }.{\n");
                for (0..n) |i| {
                    try w.print(
                        "    m{d} = |c| if c.count == 0 {{ 0 }} else {{ Counter.{{ count: c.count - 1 }}.m{d}() }}\n",
                        .{ i, (i + 1) % n },
                    );
                }
                try w.writeAll("}\n\nmain = Counter.{ count: 10 }.m0()\n");
            },
        }
    }
};

const Program = struct {
    name: []const u8,
    /// The module name the source is canonicalized as. A file is checked as
    /// the module its file name declares, since canonicalization resolves
    /// file-scope names against it. Generated programs are `Bench`.
    module_name: []const u8,
    source: []const u8,
};

const LoadError = error{ BadSpec, UnknownGenerator } || std.Io.Dir.ReadFileAllocError || std.fmt.ParseIntError || std.Io.Writer.Error;

fn loadProgram(gpa: Allocator, io: std.Io, spec: []const u8) LoadError!Program {
    if (std.mem.startsWith(u8, spec, "gen:")) {
        var parts = std.mem.splitScalar(u8, spec["gen:".len..], ':');
        const name = parts.next() orelse return error.BadSpec;
        const size_text = parts.next() orelse return error.BadSpec;
        const generator = std.meta.stringToEnum(Generator, name) orelse return error.UnknownGenerator;
        const size = try std.fmt.parseInt(usize, size_text, 10);
        if (size == 0) return error.BadSpec;
        var out: std.Io.Writer.Allocating = .init(gpa);
        errdefer out.deinit();
        try generator.write(&out.writer, size);
        return .{ .name = spec, .module_name = "Bench", .source = try out.toOwnedSlice() };
    }
    const source = try std.Io.Dir.cwd().readFileAlloc(io, spec, gpa, .limited(64 * 1024 * 1024));
    return .{ .name = spec, .module_name = std.fs.path.stem(spec), .source = source };
}

const RunResult = struct {
    check_ns: u64,
    total_ns: u64,
    /// Tokenizer, parser and canonicalizer diagnostics.
    pre_check_problems: usize,
    /// Type-checking problems.
    check_problems: usize,
};

/// The benchmark checks one module against Builtin alone, so a program that
/// imports any other module cannot be checked by it.
const RunError = Allocator.Error || error{UnsupportedImport};

fn runOnce(gpa: Allocator, io: std.Io, program: Program, builtin_module: *builtin_static.BuiltinModuleView) RunError!RunResult {
    const start = monotonicNs(io);
    const roc_ctx = CoreCtx.testing(gpa, gpa);
    const builtin_indices = compiled_builtins.builtinIndices(CIR);
    const module_name = program.module_name;
    const source = program.source;

    var module_env = try ModuleEnv.init(gpa, source);
    defer module_env.deinit();
    module_env.common.source = source;
    module_env.module_name = module_name;
    module_env.display_module_name_idx = try module_env.insertIdent(base.Ident.for_text(module_name));
    try module_env.common.calcLineStarts(gpa);

    const parse_ast = try parse.file(gpa, &module_env.common);
    defer parse_ast.deinit();
    parse_ast.store.emptyScratch();

    try module_env.initCIRFields(module_name);
    var can = try Can.initModule(roc_ctx, &module_env, parse_ast, .{
        .builtin_types = .{
            .builtin_module_env = builtin_module.env,
            .builtin_indices = builtin_indices,
        },
        .is_entry_module = true,
    });
    defer can.deinit();
    try can.canonicalizeFile();

    const imported_envs = [_]*const ModuleEnv{builtin_module.env};
    module_env.imports.clearResolvedModules();
    try module_env.imports.resolveImportsByExactModuleName(&module_env, &imported_envs);
    try can_mod.resolveDeferredFileImports(&module_env, .skip);
    try can_mod.resolveDeferredImports(&module_env, .{ .imports = .{ .resolved_store = &imported_envs } });
    for (module_env.imports.resolved_modules.items(), module_env.imports.imports.items()) |resolved, name| {
        if (!resolved.isNone()) continue;
        std.debug.print("check_bench: cannot check a module that imports {s}; only Builtin is available\n", .{module_env.common.getString(name)});
        return error.UnsupportedImport;
    }
    const pre_check_problems = parse_ast.tokenize_diagnostics.items.len +
        parse_ast.parse_diagnostics.items.len +
        module_env.diagnosticCount();

    var module_envs = std.AutoHashMap(base.Ident.Idx, Can.AutoImportedType).init(gpa);
    defer module_envs.deinit();

    const check_start = monotonicNs(io);
    var checker = try Check.init(gpa, &module_env.types, &module_env, &imported_envs, &module_envs, .{
        .bool_stmt = builtin_indices.bool_type,
        .try_stmt = builtin_indices.try_type,
        .str_stmt = builtin_indices.str_type,
        .builtin_module = builtin_module.env,
        .builtin_indices = builtin_indices,
    });
    defer checker.deinit();
    checker.fixupTypeWriter();
    try checker.checkFile();
    _ = try checker.problems.flushAllPendingStaticExhaustiveness();
    const end = monotonicNs(io);

    return .{
        .check_ns = end - check_start,
        .total_ns = end - start,
        .pre_check_problems = pre_check_problems,
        .check_problems = checker.problems.problems.items.len,
    };
}

fn lessThanU64(_: void, a: u64, b: u64) bool {
    return a < b;
}

fn ms(ns: u64) f64 {
    return @as(f64, @floatFromInt(ns)) / 1_000_000.0;
}

const MainError = error{MissingValue} || LoadError || RunError || Allocator.Error || std.Io.File.Writer.Error;

/// Benchmark each SPEC given on the command line and print its timings.
pub fn main(init: std.process.Init) MainError!void {
    const gpa = std.heap.smp_allocator;
    const io = init.io;
    const args = try init.minimal.args.toSlice(init.arena.allocator());

    var iters: usize = 10;
    var warmup: usize = 2;
    var specs: std.ArrayList([]const u8) = .empty;
    defer specs.deinit(gpa);

    var i: usize = 1;
    while (i < args.len) : (i += 1) {
        const arg = args[i];
        if (std.mem.eql(u8, arg, "--iters") or std.mem.eql(u8, arg, "--warmup")) {
            i += 1;
            if (i >= args.len) return error.MissingValue;
            const value = try std.fmt.parseInt(usize, args[i], 10);
            if (std.mem.eql(u8, arg, "--iters")) iters = value else warmup = value;
        } else {
            try specs.append(gpa, arg);
        }
    }
    if (specs.items.len == 0 or iters == 0) {
        std.debug.print("usage: check_bench [--iters N] [--warmup N] (FILE.roc | gen:NAME:SIZE)...\n", .{});
        std.debug.print("generators:", .{});
        inline for (comptime std.enums.values(Generator)) |g| std.debug.print(" {s}", .{@tagName(g)});
        std.debug.print("\n", .{});
        std.process.exit(2);
    }

    var builtin_module = try builtin_static.moduleView(gpa, compiled_builtins.builtin_bin[0..], "Builtin", compiled_builtins.builtin_source);
    defer builtin_module.deinit();

    var stdout_buffer: [4096]u8 = undefined;
    var stdout_writer = std.Io.File.stdout().writerStreaming(io, &stdout_buffer);
    const out = &stdout_writer.interface;
    try out.print("{s:<32} {s:>9} {s:>9} {s:>12} {s:>12} {s:>12} {s:>12}\n", .{ "program", "parse+can", "check", "check min", "check med", "total min", "total med" });
    try out.flush();

    const check_times = try gpa.alloc(u64, iters);
    defer gpa.free(check_times);
    const total_times = try gpa.alloc(u64, iters);
    defer gpa.free(total_times);

    for (specs.items) |spec| {
        const program = try loadProgram(gpa, io, spec);
        defer gpa.free(program.source);

        var last: RunResult = undefined;
        for (0..warmup) |_| _ = try runOnce(gpa, io, program, &builtin_module);
        for (0..iters) |iter| {
            last = try runOnce(gpa, io, program, &builtin_module);
            check_times[iter] = last.check_ns;
            total_times[iter] = last.total_ns;
        }
        std.mem.sort(u64, check_times, {}, lessThanU64);
        std.mem.sort(u64, total_times, {}, lessThanU64);
        try out.print("{s:<32} {d:>9} {d:>9} {d:>10.3}ms {d:>10.3}ms {d:>10.3}ms {d:>10.3}ms\n", .{
            program.name,
            last.pre_check_problems,
            last.check_problems,
            ms(check_times[0]),
            ms(check_times[iters / 2]),
            ms(total_times[0]),
            ms(total_times[iters / 2]),
        });
        try out.flush();
    }
}
